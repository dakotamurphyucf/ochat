open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module C = Agent_client
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Cont = Bonsai.Cont
module Input = Gpuio.Text_input
module Controller = Local_session.Controller
module Reading = Ochat_desktop_conversation.Conversation_view.Reading

type notice =
  { title : string
  ; detail : string
  ; tone : Desktop_theme.tone
  }

type form =
  { intent : New_session.intent
  ; navigate : Workbench.Route.t -> Workbench.action
  ; mutable workspace : string option
  ; mutable agent : string option
  ; mutable error : string option
  ; mutable busy : bool
  }

type draft =
  { mutable text : string
  ; mutable snapshot : Input.Snapshot.t option
  ; reading : Reading.t
  }

type mounted =
  { local : Local_session.t
  ; reference : P.Session_ref.t
  ; agent : string
  ; workspace : string
  ; draft : draft
  ; mutable submitting : Input.Submission.t option
  ; mutable uncertain_submission : (Controller.Pending.t * Input.Submission.t) option
  ; mutable cancelling : bool
  ; mutable history_page : C.Session_handle.history_page option
  ; mutable history_pending : bool
  }

type pending_creation =
  { session : Local_session.t
  ; receipt : Controller.Pending.t
  ; agent_name : string
  ; workspace_name : string
  }

module Draft_key = struct
  include P.Session_ref

  let hash t = Hashtbl.hash (P.Session_ref.server_id t, P.Session_ref.session_id t)
end

type t =
  { env : Eio_unix.Stdenv.base
  ; app : App.t
  ; changes : int Cont.Expert.Var.t
  ; mutable revision : int
  ; mutable host : Local_host.t option
  ; mutable host_opening : bool
  ; mutable catalog : (Local_host.Retained.t P.Page.t, P.Error.t) Result.t option
  ; mutable notice : notice option
  ; mutable form : form option
  ; mutable busy_selecting : bool
  ; mutable pending_creation : pending_creation option
  ; mutable active : mounted option
  ; drafts : (P.Session_ref.t, draft) Hashtbl.t
  ; mutable window : App.Window.t option
  ; mutable window_observer : Controller.Binding.t option
  ; mutable route : Workbench.Route.t
  ; mutable quit : (Gpuio.Window.Close_decision.t -> unit) option
  }

let create ~env ~app =
  { env
  ; app
  ; changes = Cont.Expert.Var.create 0
  ; revision = 0
  ; host = None
  ; host_opening = false
  ; catalog = None
  ; notice = None
  ; form = None
  ; busy_selecting = false
  ; pending_creation = None
  ; active = None
  ; drafts = Hashtbl.create (module Draft_key)
  ; window = None
  ; window_observer = None
  ; route = Library
  ; quit = None
  }
;;

let changes t = Cont.Expert.Var.value t.changes

let publish t =
  t.revision <- t.revision + 1;
  Cont.Expert.Var.set t.changes t.revision
;;

let active t reference =
  Option.filter t.active ~f:(fun mounted ->
    P.Session_ref.equal mounted.reference reference)
;;

let mounted t = t.active
let form t = t.form
let notice t = t.notice
let last_route t = t.route
let state mounted = Local_session.state mounted.local
let reference mounted = mounted.reference
let agent mounted = mounted.agent
let session_workspace mounted = mounted.workspace
let draft mounted = mounted.draft.text
let reading_presentation mounted = Reading.current mounted.draft.reading
let has_draft mounted = not (String.is_empty (String.strip mounted.draft.text))
let is_submitting mounted = Option.is_some mounted.submitting
let is_cancelling mounted = mounted.cancelling
let history_page mounted = mounted.history_page

let can_send mounted =
  (not (is_submitting mounted))
  && Option.is_none mounted.uncertain_submission
  && Local_session.may_send mounted.local
;;

let can_start mounted =
  (not (is_submitting mounted)) && Local_session.may_start mounted.local
;;

let same x = Option.exists ~f:(phys_equal x)
let current_form t form = same form t.form
let current_session t mounted = same mounted t.active
let endpoint t = Option.map t.host ~f:Local_host.source
let workspace t = Option.map (endpoint t) ~f:Local_host.Source.workspace_name

let format_error (error : P.Error.t) =
  match error.code with
  | Store_locked ->
    "Another OChat process owns the local session store. Close it and try again."
  | Configuration_invalid -> error.message
  | Prompt_unavailable | Prompt_not_found ->
    "This agent definition is unavailable. Choose an accessible ChatMD file."
  | Workspace_unavailable | Workspace_not_found ->
    "This workspace is unavailable. Choose an accessible workspace folder."
  | _ -> error.message
;;

let set_notice t ~title ~tone detail =
  t.notice <- Some { title; detail; tone };
  publish t
;;

let failed t ~title error = set_notice t ~title ~tone:Danger (format_error error)

let runtime_failure title =
  P.Error.create Internal_error ~message:title ~retryable:true ()
;;

let status t =
  if t.host_opening
  then "Opening local runtime"
  else if Option.is_some t.host
  then "This Mac"
  else "No runtime connected"
;;

let session_name (session : P.Session.t) =
  Option.value session.spec.display_name ~default:(P.Id.Session.to_string session.id)
;;

let session_status (session : P.Session.t) =
  match session.observed_state with
  | Stopped -> "Stopped"
  | Queued_for_slot -> "Queued"
  | Starting | Recovering -> "Starting"
  | Idle -> "Ready"
  | Running_turn _ -> "Running"
  | Compacting _ -> "Compacting"
  | Waiting_for_permission _ -> "Needs permission"
  | Stopping -> "Stopping"
  | Failed _ -> "Failed"
;;

let catalog t ~open_session =
  match t.catalog with
  | Some (Ok page) ->
    let rows =
      List.map page.items ~f:(fun retained ->
        let session = retained.Local_host.Retained.session in
        let reference = P.Session_lifecycle.Expected.reference retained.expected in
        { Session_library.key =
            Gpuio.Key.of_string_exn (P.Id.Session.to_string session.id)
        ; name = session_name session
        ; status = session_status session ^ " · This Mac"
        ; open_session = (fun () -> open_session reference)
        })
    in
    Session_library.Ready { rows; more = Option.is_some page.next_cursor }
  | Some (Error error) -> Unavailable (format_error error)
  | None when t.host_opening || Option.is_some t.host -> Loading
  | None ->
    Unavailable "Choose a local workspace and a ChatMD agent definition to open This Mac."
;;

let form_fields t (form : form) =
  let selected = endpoint t in
  let chosen get field = Option.first_some (Option.map selected ~f:get) field in
  { New_session.intent = form.intent
  ; workspace_name =
      chosen
        Local_host.Source.workspace_name
        (Option.map form.workspace ~f:Filename.basename)
  ; agent_name =
      chosen Local_host.Source.agent_name (Option.map form.agent ~f:Filename.basename)
  ; locked = Option.is_some selected
  ; busy = form.busy || t.busy_selecting
  ; checking_creation = Option.is_some t.pending_creation
  ; error = form.error
  }
;;

let show_form t ~intent ~navigate =
  Effect.of_thunk (fun () ->
    if Option.is_none t.form
    then (
      t.notice <- None;
      t.form
      <- Some
           { intent
           ; navigate
           ; workspace = None
           ; agent = None
           ; error = None
           ; busy = false
           };
      publish t))
;;

let new_session t ~navigate = show_form t ~intent:Create ~navigate
let configure t ~navigate = show_form t ~intent:Connect ~navigate

let dismiss_form t form =
  Effect.of_thunk (fun () ->
    if current_form t form && not t.busy_selecting
    then (
      t.form <- None;
      publish t))
;;

let pick t form window ~selection ~title ~accept set =
  let config =
    Gpuio.File_dialog.Open.create ~selection ~title ~accept_label:accept ()
    |> Or_error.ok_exn
  in
  let open Effect.Let_syntax in
  let%map result = Gpuio_eio.File_dialog.open_ window ~config in
  if current_form t form && Option.is_none t.host && not form.busy
  then (
    (match result with
     | Ok (Some [ path ]) ->
       set (Gpuio.File_path.to_string path);
       form.error <- None
     | Ok None | Error Closed -> ()
     | Ok (Some _) | Error _ ->
       form.error <- Some "The native picker could not open this location.");
    publish t)
;;

let pick_workspace t form window =
  pick
    t
    form
    window
    ~selection:Directories
    ~title:"Choose a local workspace"
    ~accept:"Choose workspace"
    (fun path -> form.workspace <- Some path)
;;

let pick_definition t form window =
  pick
    t
    form
    window
    ~selection:Files
    ~title:"Choose a ChatMD agent definition"
    ~accept:"Choose definition"
    (fun path -> form.agent <- Some path)
;;

let run t ~f ~deliver =
  match Scope.start (App.scope t.app) ~f ~on_result:deliver with
  | Ok _ -> ()
  | Error _ ->
    set_notice t ~title:"Operation unavailable" ~tone:Danger "The application is closing."
;;

let retire_observer t =
  Option.iter t.window_observer ~f:Controller.Binding.close;
  t.window_observer <- None
;;

let observe ~scope t mounted =
  retire_observer t;
  match Controller.bind (Local_session.controller mounted.local) with
  | Error error -> failed t ~title:"Session view unavailable" error
  | Ok binding ->
    t.window_observer <- Some binding;
    let queued = ref false in
    let wake () =
      if not !queued
      then (
        queued := true;
        Scope.Expert.enqueue scope (fun () ->
          queued := false;
          if
            same binding t.window_observer
            && current_session t mounted
            && Option.is_some (Controller.Binding.read binding)
          then publish t))
    in
    let rec watch current =
      let next =
        Controller.Binding.await_after binding (Controller.State.revision current)
      in
      Option.iter next ~f:(fun current ->
        wake ();
        watch current)
    in
    Scope.start
      scope
      ~f:(fun () -> Option.iter (Controller.Binding.read binding) ~f:watch)
      ~on_result:(fun _ -> Effect.Ignore)
    |> ignore
;;

let bind_window t window =
  retire_observer t;
  t.window <- Some window;
  let scope = App.Window.scope window in
  Option.iter t.active ~f:(fun mounted ->
    Reading.restore mounted.draft.reading;
    observe ~scope t mounted);
  let (_unregister : unit -> unit) =
    Scope.on_cancel scope (fun () ->
      if same window t.window
      then (
        t.window <- None;
        retire_observer t;
        t.form <- None))
    |> Or_error.ok_exn
  in
  ()
;;

let refresh_catalog t host =
  run
    t
    ~f:(fun () -> Local_host.sessions host)
    ~deliver:(fun result ->
      Effect.of_thunk (fun () ->
        if same host t.host
        then (
          t.catalog
          <- Some
               (Result.map_error result ~f:(fun _ ->
                  runtime_failure "Could not read the session catalog.")
                |> Result.join);
          publish t)))
;;

type selection =
  | Selected of P.Session_ref.t
  | Pending_creation of Controller.Pending.t

let rec selected lookup =
  match Controller.Binding.read lookup with
  | None -> Error (runtime_failure "The session view closed during attachment.")
  | Some state ->
    (match Controller.State.view state with
     | Opening ->
       (match Controller.Binding.await_after lookup (Controller.State.revision state) with
        | None -> Error (runtime_failure "The session view closed during attachment.")
        | Some _ -> selected lookup)
     | Failed error | Access_fenced error ->
       (match Controller.State.session state, Controller.State.pending state with
        | None, [ pending ] -> Ok (Pending_creation pending)
        | _ -> Error error)
     | Ready _ | Unattached _ | Created_unattached _ | Recovering _ | Detached ->
       Result.of_option
         (Option.map (Controller.State.session state) ~f:(fun reference ->
            Selected reference))
         ~error:(runtime_failure "The host did not return a session identity."))
;;

let mount t host local ~reference ~agent ~workspace =
  let draft =
    match Hashtbl.find t.drafts reference with
    | Some draft ->
      Reading.restore draft.reading;
      draft
    | None ->
      let draft =
        { text = ""
        ; snapshot = None
        ; reading = Reading.create ~on_change:(fun () -> publish t) ()
        }
      in
      Hashtbl.set t.drafts ~key:reference ~data:draft;
      draft
  in
  let mounted =
    { local
    ; reference
    ; agent
    ; workspace
    ; draft
    ; submitting = None
    ; uncertain_submission = None
    ; cancelling = false
    ; history_page = None
    ; history_pending = false
    }
  in
  t.active <- Some mounted;
  t.notice <- None;
  Option.iter t.window ~f:(fun window ->
    observe ~scope:(App.Window.scope window) t mounted);
  refresh_catalog t host;
  publish t
;;

let choose t host ~selection ~agent ~workspace ~finish =
  if t.busy_selecting || Option.is_some t.pending_creation
  then Effect.Ignore
  else (
    match t.active with
    | Some current
      when Local_session.may_own_work current.local
           || is_submitting current
           || is_cancelling current ->
      finish
        (Error
           (P.Error.invalid_request
              "Wait for the current work to finish before opening another session."))
    | previous ->
      t.busy_selecting <- true;
      t.active <- None;
      retire_observer t;
      publish t;
      run
        t
        ~f:(fun () ->
          let open Result.Let_syntax in
          Option.iter previous ~f:(fun current -> Local_session.close current.local);
          let%bind selection = selection () in
          let%bind local =
            Local_session.open_ ~clock:(Eio.Stdenv.clock t.env) host ~selection
          in
          match selected (Local_session.binding local) with
          | Ok selection -> Ok (local, selection)
          | Error error ->
            Local_session.close local;
            Error error)
        ~deliver:(fun result ->
          t.busy_selecting <- false;
          let result =
            Result.map_error result ~f:(fun _ ->
              runtime_failure "The local session could not be opened.")
            |> Result.join
          in
          match result with
          | Error error ->
            publish t;
            finish (Error error)
          | Ok (local, Pending_creation pending) ->
            t.pending_creation
            <- Some
                 { session = local
                 ; receipt = pending
                 ; agent_name = agent
                 ; workspace_name = workspace
                 };
            finish
              (Error
                 (runtime_failure
                    "Creation outcome unknown. Check the original receipt before trying \
                     again."))
          | Ok (local, Selected reference) ->
            mount t host local ~reference ~agent ~workspace;
            finish (Ok reference));
      Effect.Ignore)
;;

let complete_creation t form = function
  | Error error ->
    if current_form t form
    then (
      form.error <- Some (format_error error);
      form.busy <- false);
    publish t;
    Effect.Ignore
  | Ok reference ->
    let navigate = current_form t form in
    t.form <- None;
    let route = Workbench.Route.Conversation reference in
    t.route <- route;
    publish t;
    if navigate then form.navigate route else Effect.Ignore
;;

let create_with_host t form ~name host =
  let source = Local_host.source host in
  choose
    t
    host
    ~selection:(fun () ->
      Result.map (Local_host.new_session host ~name) ~f:(fun spec ->
        Controller.Selection.Create spec))
    ~agent:(Local_host.Source.agent_name source)
    ~workspace:(Local_host.Source.workspace_name source)
    ~finish:(complete_creation t form)
;;

let check_creation t form host pending =
  let finish = complete_creation t form in
  let binding = Local_session.binding pending.session in
  let controller = Local_session.controller pending.session in
  match Controller.reconcile controller ~binding pending.receipt with
  | Error error -> finish (Error error)
  | Ok request ->
    form.busy <- true;
    publish t;
    run
      t
      ~f:(fun () ->
        match Controller.Request.await request ~for_binding:binding with
        | Some (Ok (P.Command_receipt.Failed _) as failure) ->
          Local_session.close pending.session;
          failure
        | Some result -> result
        | None -> Error (runtime_failure "The original outcome is still unknown."))
      ~deliver:(fun result ->
        if not (same pending t.pending_creation)
        then Effect.Ignore
        else (
          match
            Result.join
              (Result.map_error result ~f:(fun _ ->
                 runtime_failure "The original outcome is still unknown."))
          with
          | Error error -> finish (Error error)
          | Ok (Failed error) ->
            t.pending_creation <- None;
            finish (Error error)
          | Ok (Committed (Created_session id))
            when Controller.Request.is_current request ~for_binding:binding ->
            (match Controller.Binding.read binding with
             | Some state ->
               (match Controller.State.session state with
                | Some reference
                  when P.Id.Session.equal (P.Session_ref.session_id reference) id ->
                  t.pending_creation <- None;
                  mount
                    t
                    host
                    pending.session
                    ~reference
                    ~agent:pending.agent_name
                    ~workspace:pending.workspace_name;
                  finish (Ok reference)
                | _ ->
                  finish
                    (Error
                       (runtime_failure "Could not match the original creation receipt.")))
             | None ->
               finish (Error (runtime_failure "The original outcome is still unknown.")))
          | Ok (Missing | Unavailable | Pending _ | Committed _) ->
            finish
              (Error
                 (runtime_failure
                    "The original creation outcome is still unknown. Check again before \
                     retrying."))));
    Effect.Ignore
;;

let connect_and_create t form ~name ~workspace ~agent =
  match Local_host.Source.create ~env:t.env ~workspace ~prompt_file:agent with
  | Error message ->
    form.error <- Some message;
    publish t;
    Effect.Ignore
  | Ok source ->
    if t.host_opening
    then Effect.Ignore
    else (
      t.host_opening <- true;
      form.busy <- true;
      publish t;
      run
        t
        ~f:(fun () ->
          Local_host.with_open ~env:t.env source ~f:(fun host ->
            Scope.Expert.enqueue (App.scope t.app) (fun () ->
              t.host <- Some host;
              t.host_opening <- false;
              refresh_catalog t host;
              if current_form t form
              then (
                match name with
                | Some name -> Effect.Expert.handle (create_with_host t form ~name host)
                | None ->
                  t.form <- None;
                  publish t)
              else publish t);
            Eio.Fiber.await_cancel ()))
        ~deliver:(fun result ->
          t.host_opening <- false;
          t.host <- None;
          (match
             Result.join
               (Result.map_error result ~f:(fun _ ->
                  runtime_failure "The local runtime could not be opened."))
           with
           | Ok () -> ()
           | Error error ->
             if current_form t form
             then (
               form.error <- Some (format_error error);
               form.busy <- false);
             t.notice
             <- Some
                  { title = "Local runtime unavailable"
                  ; detail = format_error error
                  ; tone = Danger
                  });
          publish t;
          Effect.Ignore);
      Effect.Ignore)
;;

let submit_form t raw_name =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match t.form with
       | Some form when (not form.busy) && not t.busy_selecting ->
         let proceed name =
           match t.host, form.workspace, form.agent with
           | Some host, _, _ ->
             (match name with
              | Some name -> create_with_host t form ~name host
              | None -> dismiss_form t form)
           | None, Some workspace, Some agent ->
             connect_and_create t form ~name ~workspace ~agent
           | None, _, _ -> Effect.Ignore
         in
         (match form.intent, t.host, t.pending_creation with
          | Connect, _, _ -> proceed None
          | Create, Some host, Some pending -> check_creation t form host pending
          | Create, _, Some _ -> Effect.Ignore
          | Create, _, None ->
            let name = String.strip raw_name in
            if
              String.is_empty name
              || String.Utf8.length_in_uchars (String.Utf8.of_string name) > 100
            then (
              form.error <- Some "Enter a session name of up to 100 characters.";
              publish t;
              Effect.Ignore)
            else proceed (Some name))
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let select_retained t reference =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match t.host, active t reference with
       | _, Some _ | None, _ -> Effect.Ignore
       | Some host, None ->
         choose
           t
           host
           ~selection:(fun () ->
             Result.map (Local_host.retained host reference) ~f:(fun retained ->
               Controller.Selection.Select_retained retained.expected))
           ~agent:"Retained definition"
           ~workspace:"Retained workspace"
           ~finish:(function
             | Ok _ -> Effect.Ignore
             | Error error ->
               Effect.of_thunk (fun () -> failed t ~title:"Session unavailable" error))))
    ~f:Fn.id
;;

let visit t route =
  let open Effect.Let_syntax in
  let%bind changed =
    Effect.of_thunk (fun () ->
      let changed = not (Workbench.Route.equal t.route route) in
      t.route <- route;
      changed)
  in
  match route with
  | Workbench.Route.Conversation reference ->
    (match active t reference with
     | Some mounted when changed ->
       Effect.of_thunk (fun () -> Reading.restore mounted.draft.reading)
     | Some _ -> Effect.Ignore
     | None -> select_retained t reference)
  | Library -> Effect.of_thunk (fun () -> Option.iter t.host ~f:(refresh_catalog t))
  | Runtime_hosts | Studio _ -> Effect.Ignore
;;

let active_operation mounted =
  Option.bind (state mounted) ~f:(fun state ->
    match Controller.State.view state with
    | Ready { projection; mode = Owner_read_write | Read_write } ->
      let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
      Option.map fields.session.active_operation ~f:(fun (operation : P.Operation.t) ->
        operation.generation, operation.id)
    | _ -> None)
;;

let can_cancel mounted =
  (not mounted.cancelling) && Option.is_some (active_operation mounted)
;;

let can_reattach mounted =
  Option.exists (state mounted) ~f:(fun state ->
    match Controller.State.view state with
    | Created_unattached _ | Unattached _ -> true
    | _ -> false)
;;

let can_reconcile mounted =
  Option.exists (state mounted) ~f:(fun state ->
    not (List.is_empty (Controller.State.pending state)))
;;

let can_read_older mounted =
  (not mounted.history_pending)
  && Option.is_some (Local_session.older_position mounted.local mounted.history_page)
;;

let same_edit first second =
  Gpuio_protocol.Window_id.equal (Input.Expert.window first) (Input.Expert.window second)
  && Gpuio_protocol.Node_id.equal (Input.Expert.node first) (Input.Expert.node second)
  && Input.Revision.equal (Input.Snapshot.revision first) (Input.Snapshot.revision second)
;;

let cache_snapshot mounted snapshot =
  mounted.draft.text <- Input.Snapshot.text snapshot;
  mounted.draft.snapshot <- Some snapshot
;;

let observe_draft t mounted ~window event =
  Effect.of_thunk (fun () ->
    if current_session t mounted && same window t.window
    then (
      match event with
      | Input.Event.Changed snapshot ->
        cache_snapshot mounted snapshot;
        publish t
      | Submitted _ | Search_changed _ -> ()))
;;

let clear_submission t mounted submission clear =
  let original = Input.Expert.submission_snapshot submission in
  if Option.exists mounted.draft.snapshot ~f:(same_edit original)
  then mounted.draft.text <- "";
  let open Effect.Let_syntax in
  let%map result = clear submission in
  if current_session t mounted
  then (
    (match result with
     | Ok snapshot when Option.exists mounted.draft.snapshot ~f:(same_edit original) ->
       cache_snapshot mounted snapshot
     | Ok _ | Error _ -> ());
    publish t)
;;

let submit t mounted submission ~window ~clear =
  Effect.of_thunk (fun () ->
    if current_session t mounted && same window t.window && can_send mounted
    then (
      let text = Input.Submission.text submission in
      if not (String.is_empty (String.strip text))
      then (
        mounted.submitting <- Some submission;
        cache_snapshot mounted (Input.Expert.submission_snapshot submission);
        t.notice <- None;
        publish t;
        run
          t
          ~f:(fun () -> Local_session.submit mounted.local text)
          ~deliver:(fun result ->
            mounted.submitting <- None;
            if not (current_session t mounted)
            then Effect.Ignore
            else (
              publish t;
              match result with
              | Ok (Submitted (Accepted _, is_current)) when is_current () ->
                clear_submission t mounted submission clear
              | Ok (Submitted (Uncertain pending, is_current)) when is_current () ->
                mounted.uncertain_submission <- Some (pending, submission);
                set_notice
                  t
                  ~title:"Message outcome unknown"
                  ~tone:Attention
                  "Check the original receipt before sending again.";
                Effect.Ignore
              | Ok (Start_uncertain _) ->
                set_notice
                  t
                  ~title:"Start outcome unknown"
                  ~tone:Attention
                  "The draft remains. Check the original start receipt.";
                Effect.Ignore
              | Ok (Submitted (Rejected error, _) | Start_failed error) ->
                failed t ~title:"Message was not sent" error;
                Effect.Ignore
              | Ok (Retired | Submitted _) | Error _ ->
                set_notice
                  t
                  ~title:"Message outcome unavailable"
                  ~tone:Attention
                  "The draft remains. Reopen this session to check the latest history.";
                Effect.Ignore)))))
;;

let offer t mounted ~request ~deliver =
  let binding = Local_session.binding mounted.local in
  match request (Local_session.controller mounted.local) ~binding with
  | Error error -> deliver (Error error)
  | Ok request ->
    run
      t
      ~f:(fun () -> Controller.Request.await request ~for_binding:binding)
      ~deliver:(function
        | Ok (Some value)
          when current_session t mounted
               && Controller.Request.is_current request ~for_binding:binding ->
          deliver (Ok value)
        | Ok None | Ok (Some _) | Error _ -> Effect.Ignore);
    Effect.Ignore
;;

let handle_outcome t ~title = function
  | Ok (Controller.Outcome.Accepted _) ->
    publish t;
    Effect.Ignore
  | Ok (Uncertain _) ->
    set_notice t ~title ~tone:Attention "Check the original request receipt.";
    Effect.Ignore
  | Ok (Rejected error) | Error error ->
    failed t ~title error;
    Effect.Ignore
;;

let start t mounted =
  Effect.bind
    (Effect.of_thunk (fun () ->
       if current_session t mounted && can_start mounted
       then
         offer
           t
           mounted
           ~request:(Controller.start ~queue_if_limited:false)
           ~deliver:(handle_outcome t ~title:"Session start")
       else Effect.Ignore))
    ~f:Fn.id
;;

let cancel t mounted =
  let exact = active_operation mounted in
  Effect.bind
    (Effect.of_thunk (fun () ->
       match exact with
       | Some (generation, operation_id)
         when current_session t mounted && not mounted.cancelling ->
         mounted.cancelling <- true;
         publish t;
         offer
           t
           mounted
           ~request:(Controller.cancel ~generation ~operation_id)
           ~deliver:(fun result ->
             mounted.cancelling <- false;
             handle_outcome t ~title:"Cancellation outcome" result)
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let reattach t mounted =
  Effect.bind
    (Effect.of_thunk (fun () ->
       if current_session t mounted && can_reattach mounted
       then
         offer
           t
           mounted
           ~request:Controller.retry_attachment
           ~deliver:(handle_outcome t ~title:"Session attachment")
       else Effect.Ignore))
    ~f:Fn.id
;;

let reconcile ~clear t mounted =
  Effect.bind
    (Effect.of_thunk (fun () ->
       let pending =
         match mounted.uncertain_submission with
         | Some (pending, _) -> Some pending
         | None ->
           Option.bind (state mounted) ~f:(fun state ->
             List.hd (Controller.State.pending state))
       in
       match pending with
       | Some pending when current_session t mounted ->
         offer
           t
           mounted
           ~request:(fun controller ~binding ->
             Controller.reconcile controller ~binding pending)
           ~deliver:(fun result ->
             match Result.join result with
             | Error error ->
               failed t ~title:"Receipt unavailable" error;
               Effect.Ignore
             | Ok (Committed (Sent_message { session_id; _ }))
               when P.Id.Session.equal
                      session_id
                      (P.Session_ref.session_id mounted.reference) ->
               let unresolved = mounted.uncertain_submission in
               mounted.uncertain_submission <- None;
               set_notice
                 t
                 ~title:"Message accepted"
                 ~tone:Success
                 "The host confirmed the original message.";
               (match unresolved with
                | Some (_, original) -> clear_submission t mounted original clear
                | None -> Effect.Ignore)
             | Ok (Committed _) ->
               set_notice
                 t
                 ~title:"Request accepted"
                 ~tone:Success
                 "The host confirmed the original request.";
               Effect.Ignore
             | Ok (Failed error) ->
               mounted.uncertain_submission <- None;
               failed t ~title:"Original request failed" error;
               Effect.Ignore
             | Ok (Pending _) ->
               set_notice
                 t
                 ~title:"Request still pending"
                 ~tone:Attention
                 "Check this receipt again after the host settles.";
               Effect.Ignore
             | Ok Missing ->
               set_notice
                 t
                 ~title:"No receipt found"
                 ~tone:Attention
                 "The original outcome remains unknown.";
               Effect.Ignore
             | Ok Unavailable ->
               set_notice
                 t
                 ~title:"Receipt unavailable"
                 ~tone:Attention
                 "The original outcome remains unknown.";
               Effect.Ignore)
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let read_older t mounted =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match Local_session.older_position mounted.local mounted.history_page with
       | Some position when current_session t mounted && not mounted.history_pending ->
         mounted.history_pending <- true;
         publish t;
         offer
           t
           mounted
           ~request:(Controller.history_page ~position)
           ~deliver:(fun result ->
             mounted.history_pending <- false;
             (match Result.join result with
              | Ok page ->
                mounted.history_page <- Some page;
                publish t
              | Error error -> failed t ~title:"Earlier history unavailable" error);
             Effect.Ignore)
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let latest t mounted =
  Effect.of_thunk (fun () ->
    if current_session t mounted && not mounted.history_pending
    then (
      mounted.history_page <- None;
      Reading.latest mounted.draft.reading))
;;

let quit_confirmation t =
  if Option.is_some t.quit
  then
    Some
      ( "Quit OChat?"
      , "This Mac is running local session work. Quitting stops the embedded runtime and \
         interrupts work that is still running." )
  else None
;;

let settle_quit t decision =
  Option.iter t.quit ~f:(fun complete ->
    t.quit <- None;
    publish t;
    complete decision)
;;

let keep_open t =
  Effect.of_thunk (fun () -> settle_quit t Gpuio.Window.Close_decision.Keep_open)
;;

let confirm_quit t =
  Effect.of_thunk (fun () -> settle_quit t Gpuio.Window.Close_decision.Allow)
;;

let request_quit t ~reveal =
  Effect.Expert.of_fun ~f:(fun ~callback ->
    if
      t.busy_selecting
      || t.host_opening
      || Option.is_some t.pending_creation
      || Option.exists t.active ~f:(fun mounted ->
        is_submitting mounted || Local_session.may_own_work mounted.local)
    then (
      t.quit <- Some callback;
      reveal ();
      publish t)
    else callback Gpuio.Window.Close_decision.Allow)
;;

let close_window t reason =
  let open Effect.Let_syntax in
  let%map () =
    match reason with
    | Gpuio.Window.Close_reason.Application_quit -> Effect.Ignore
    | _ -> keep_open t
  in
  Gpuio.Window.Close_decision.Allow
;;
