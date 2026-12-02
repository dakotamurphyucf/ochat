open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Cont = Bonsai.Cont
module Controller = Local_session.Controller
module Setup = Desktop_setup
module Creation = Desktop_setup.Creation
module Windows = Desktop_windows
module Catalog = Desktop_catalog
module Conversation = Desktop_conversation
module Drafts = Desktop_drafts

type notice =
  { title : string
  ; detail : string
  ; tone : Desktop_theme.tone
  }

type t =
  { env : Eio_unix.Stdenv.base
  ; app : App.t
  ; changes : int Cont.Expert.Var.t
  ; mutable revision : int
  ; mutable host : Local_host.t option
  ; mutable host_opening : bool
  ; catalog : Catalog.t
  ; mutable notice : notice option
  ; mutable form : Setup.t option
  ; mutable selecting : bool
  ; mutable pending_creation : Creation.t option
  ; mutable active : Conversation.t option
  ; drafts : Drafts.t
  ; windows : Windows.t
  ; mutable route : Workbench.Route.t
  }

let create ~env ~app =
  { env
  ; app
  ; changes = Cont.Expert.Var.create 0
  ; revision = 0
  ; host = None
  ; host_opening = false
  ; catalog = Catalog.create ()
  ; notice = None
  ; form = None
  ; selecting = false
  ; pending_creation = None
  ; active = None
  ; drafts = Drafts.create ()
  ; windows = Windows.create ()
  ; route = Library
  }
;;

let changes t = Cont.Expert.Var.value t.changes

let publish t =
  t.revision <- t.revision + 1;
  Cont.Expert.Var.set t.changes t.revision
;;

let active t reference =
  Option.filter t.active ~f:(fun mounted ->
    Conversation.current mounted
    && P.Session_ref.equal (Conversation.reference mounted) reference)
;;

let mounted t = Option.filter t.active ~f:Conversation.current
let local_host t = t.host
let form t = t.form
let notice t = t.notice
let last_route t = t.route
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

let catalog t ~open_session =
  Catalog.view
    t.catalog
    ~connected:(Option.is_some t.host)
    ~opening:t.host_opening
    ~describe_error:format_error
    ~open_session
;;

let refresh_catalog t host =
  Catalog.refresh
    t.catalog
    host
    ~scope:(App.scope t.app)
    ~is_current:(fun () -> same host t.host)
    ~changed:(fun () -> publish t)
;;

let form_fields t form =
  Setup.fields
    form
    ~selected:(endpoint t)
    ~selecting:t.selecting
    ~checking_creation:(Option.is_some t.pending_creation)
;;

let show_form t ~intent ~navigate =
  Effect.of_thunk (fun () ->
    if Option.is_none t.form
    then (
      t.notice <- None;
      t.form <- Some (Setup.create ~intent ~navigate);
      publish t))
;;

let new_session t ~navigate = show_form t ~intent:Create ~navigate
let configure t ~navigate = show_form t ~intent:Connect ~navigate

let dismiss_form t form =
  Effect.of_thunk (fun () ->
    if current_form t form && not t.selecting
    then (
      t.form <- None;
      publish t))
;;

let can_apply_picker t form window () =
  current_form t form && Windows.is_current t.windows window && Option.is_none t.host
;;

let pick_workspace t form window =
  Setup.pick_workspace
    form
    window
    ~can_apply:(can_apply_picker t form window)
    ~changed:(fun () -> publish t)
;;

let pick_definition t form window =
  Setup.pick_definition
    form
    window
    ~can_apply:(can_apply_picker t form window)
    ~changed:(fun () -> publish t)
;;

let run t ~f ~deliver =
  match Scope.start (App.scope t.app) ~f ~on_result:deliver with
  | Ok _ -> ()
  | Error _ ->
    set_notice t ~title:"Operation unavailable" ~tone:Danger "The application is closing."
;;

let observe t window mounted =
  Windows.observe
    t.windows
    ~window
    ~session:(Conversation.local mounted)
    ~is_current:(fun () -> current_session t mounted)
    ~changed:(fun () ->
      Conversation.retire_stale_history mounted;
      publish t)
    ~failed:(failed t ~title:"Session view unavailable")
;;

let bind_window t window =
  Windows.bind t.windows window ~on_close:(fun () -> t.form <- None);
  Option.iter t.active ~f:(fun mounted ->
    Conversation.restore_reading mounted;
    observe t window mounted)
;;

let draft_pressure =
  P.Error.invalid_request
    "Draft storage is full. Open a conversation with an unsent draft and send or clear \
     it before opening another session."
;;

let mount t host session ~reference ~agent ~workspace =
  let open Result.Let_syntax in
  let%map draft =
    Drafts.open_entry
      t.drafts
      ~principal:(Local_host.principal host)
      ~reference
      ~on_change:(fun () -> publish t)
    |> Result.of_option ~error:draft_pressure
  in
  let callbacks =
    Conversation.
      { changed = (fun () -> publish t)
      ; is_current = (fun mounted -> same host t.host && current_session t mounted)
      ; owns_window = Windows.is_current t.windows
      ; notice = set_notice t
      ; clear_notice = (fun () -> t.notice <- None)
      ; describe_error = format_error
      }
  in
  let mounted =
    Conversation.create
      ~scope:(App.scope t.app)
      ~session
      ~reference
      ~agent
      ~workspace
      ~draft
      ~callbacks
  in
  t.active <- Some mounted;
  t.notice <- None;
  Option.iter (Windows.current t.windows) ~f:(fun window -> observe t window mounted);
  refresh_catalog t host;
  publish t;
  reference
;;

type choice =
  { selection : Controller.Selection.t
  ; agent : string
  ; workspace : string
  }

let choose t host ~reference ~choose_session ~finish =
  if t.selecting
  then Effect.Ignore
  else if Option.is_some t.pending_creation
  then
    finish
      (Error
         (runtime_failure
            "Check the original creation receipt before opening another session."))
  else if not (Drafts.can_open t.drafts ~principal:(Local_host.principal host) ~reference)
  then finish (Error draft_pressure)
  else (
    match t.active with
    | Some current
      when Conversation.may_own_work current || Conversation.is_cancelling current ->
      finish
        (Error
           (P.Error.invalid_request
              "Wait for the current work to finish before opening another session."))
    | previous ->
      t.selecting <- true;
      t.active <- None;
      Windows.retire_observer t.windows;
      publish t;
      run
        t
        ~f:(fun () ->
          let open Result.Let_syntax in
          Option.iter previous ~f:(fun current ->
            Local_session.close (Conversation.local current));
          let%bind choice = choose_session () in
          let%map outcome =
            Creation.select
              host
              ~clock:(Eio.Stdenv.clock t.env)
              ~selection:choice.selection
          in
          choice, outcome)
        ~deliver:(fun result ->
          t.selecting <- false;
          match
            Result.join
              (Result.map_error result ~f:(fun _ ->
                 runtime_failure "The local session could not be opened."))
          with
          | Error error ->
            publish t;
            finish (Error error)
          | Ok ({ agent; workspace; _ }, Pending (session, pending)) ->
            t.pending_creation
            <- Some (Creation.original session pending ~agent ~workspace);
            finish
              (Error
                 (runtime_failure
                    "Creation outcome unknown. Check the original receipt before trying \
                     again."))
          | Ok ({ agent; workspace; _ }, Selected (session, reference)) ->
            finish (mount t host session ~reference ~agent ~workspace));
      Effect.Ignore)
;;

let complete_creation t form = function
  | Error error ->
    if current_form t form
    then (
      let detail =
        match error.P.Error.code, t.host with
        | (Prompt_unavailable | Prompt_not_found), Some _ ->
          "This runtime could not admit the selected agent definition. Close this form \
           to open a saved session, or quit and connect with an available definition."
        | _ -> format_error error
      in
      Setup.set_error form detail;
      Setup.set_busy form false);
    publish t;
    Effect.Ignore
  | Ok reference ->
    let navigate = current_form t form in
    t.form <- None;
    let route = Workbench.Route.Conversation reference in
    t.route <- route;
    publish t;
    if navigate then Setup.navigate form route else Effect.Ignore
;;

let create_with_host t form ~name host =
  let source = Local_host.source host in
  choose
    t
    host
    ~reference:None
    ~choose_session:(fun () ->
      Result.map (Local_host.new_session host ~name) ~f:(fun spec ->
        { selection = Controller.Selection.Create spec
        ; agent = Local_host.Source.agent_name source
        ; workspace = Local_host.Source.workspace_name source
        }))
    ~finish:(complete_creation t form)
;;

let check_creation t form host pending =
  let finish = complete_creation t form in
  Setup.set_busy form true;
  publish t;
  run
    t
    ~f:(fun () -> Creation.check pending)
    ~deliver:(fun result ->
      if not (same pending t.pending_creation)
      then Effect.Ignore
      else (
        match result with
        | Ok (Creation.Created recovered, fresh) when fresh () ->
          t.pending_creation <- None;
          finish
            (mount
               t
               host
               recovered.session
               ~reference:recovered.reference
               ~agent:recovered.agent
               ~workspace:recovered.workspace)
        | Ok (Failed error, _) ->
          t.pending_creation <- None;
          finish (Error error)
        | Ok (Unknown error, fresh) when fresh () -> finish (Error error)
        | Ok _ | Error _ ->
          finish (Error (runtime_failure "The original outcome is still unknown."))));
  Effect.Ignore
;;

let connect_and_create t form ~name source =
  if t.host_opening
  then Effect.Ignore
  else (
    t.host_opening <- true;
    Setup.set_busy form true;
    publish t;
    run
      t
      ~f:(fun () ->
        Local_host.run_scoped
          ~scope:(App.scope t.app)
          ~env:t.env
          source
          ~on_open:(fun host ->
            t.host <- Some host;
            Catalog.clear t.catalog;
            t.host_opening <- false;
            refresh_catalog t host;
            if current_form t form
            then (
              match name with
              | Some name -> Effect.Expert.handle (create_with_host t form ~name host)
              | None ->
                t.form <- None;
                publish t)
            else publish t))
      ~deliver:(fun result ->
        t.host_opening <- false;
        t.host <- None;
        Catalog.clear t.catalog;
        (match
           Result.join
             (Result.map_error result ~f:(fun _ ->
                runtime_failure "The local runtime could not be opened."))
         with
         | Ok () -> ()
         | Error error ->
           if current_form t form
           then (
             Setup.set_error form (format_error error);
             Setup.set_busy form false);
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
       | Some form when not (Setup.busy form || t.selecting) ->
         let proceed name =
           match t.host with
           | Some host ->
             (match name with
              | Some name -> create_with_host t form ~name host
              | None -> dismiss_form t form)
           | None ->
             (match Setup.source form ~env:t.env with
              | Some (Ok source) -> connect_and_create t form ~name source
              | Some (Error message) ->
                Setup.set_error form message;
                publish t;
                Effect.Ignore
              | None -> Effect.Ignore)
         in
         (match Setup.intent form, t.host, t.pending_creation with
          | Connect, _, _ -> proceed None
          | Create, Some host, Some pending -> check_creation t form host pending
          | Create, _, Some _ -> Effect.Ignore
          | Create, _, None ->
            let name = String.strip raw_name in
            if
              String.is_empty name
              || String.Utf8.length_in_uchars (String.Utf8.of_string name) > 100
            then (
              Setup.set_error form "Enter a session name of up to 100 characters.";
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
           ~reference:(Some reference)
           ~choose_session:(fun () ->
             Result.map (Local_host.retained host reference) ~f:(fun retained ->
               { selection = Controller.Selection.Select_retained retained.expected
               ; agent = retained.agent
               ; workspace = retained.workspace
               }))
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
       Effect.of_thunk (fun () -> Conversation.restore_reading mounted)
     | Some _ -> Effect.Ignore
     | None -> select_retained t reference)
  | Library -> Effect.of_thunk (fun () -> Option.iter t.host ~f:(refresh_catalog t))
  | Runtime_hosts | Studio _ -> Effect.Ignore
;;

let has_owned_work t =
  t.selecting
  || t.host_opening
  || Option.is_some t.pending_creation
  || Option.exists t.active ~f:Conversation.may_own_work
;;

let quit_confirmation t =
  if Windows.confirming_quit t.windows
  then (
    let detail =
      match has_owned_work t, Drafts.has_unsent t.drafts with
      | true, true ->
        "Quitting interrupts local work that is still running and discards unsent drafts."
      | true, false ->
        "Quitting stops the embedded runtime and interrupts work that is still running."
      | false, true ->
        "Quitting discards unsent drafts. Keep OChat open to return to them."
      | false, false -> "Your local session work has finished."
    in
    Some ("Quit OChat?", detail))
  else None
;;

let keep_open t = Windows.keep_open t.windows
let confirm_quit t = Windows.confirm_quit t.windows
let close_window t = Windows.close_window t.windows

let request_quit t ~reveal =
  let needs_confirmation = has_owned_work t || Drafts.has_unsent t.drafts in
  Windows.request_quit t.windows ~needs_confirmation ~reveal ~changed:(fun () ->
    publish t)
;;
