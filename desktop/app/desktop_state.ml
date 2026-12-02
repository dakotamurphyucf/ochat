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
module Conversation = Desktop_conversation
module Drafts = Desktop_drafts
module Pool = Desktop_session_pool

type notice = Conversation.notice =
  { title : string
  ; detail : string
  ; tone : Desktop_theme.tone
  }

type t =
  { env : Eio_unix.Stdenv.base
  ; app : App.t
  ; local_catalog_path : string option
  ; changes : int Cont.Expert.Var.t
  ; mutable revision : int
  ; mutable host : Local_host.t option
  ; mutable host_opening : bool
  ; library : Library_browser.t
  ; library_hosts : Library_hosts.t
  ; organizer : Library_organizer.t Lazy.t
  ; mutable search_target : (P.Session_ref.t * P.History.Window_request.anchor) option
  ; mutable notice : notice option
  ; mutable form : Setup.t option
  ; mutable selecting : bool
  ; mutable pending_creation : Creation.t option
  ; owned : Conversation.owned Pool.t
  ; mutable active : Conversation.t option
  ; drafts : Drafts.t
  ; windows : Windows.t
  ; mutable route : Workbench.Route.t
  ; route_epoch : Pool.Selection.t
  }

let publish t =
  t.revision <- t.revision + 1;
  Cont.Expert.Var.set t.changes t.revision
;;

let create ~env ~app ~local_catalog_path =
  let library = Library_browser.create () in
  let rec t =
    { env
    ; app
    ; local_catalog_path
    ; changes = Cont.Expert.Var.create 0
    ; revision = 0
    ; host = None
    ; host_opening = false
    ; library
    ; library_hosts = Library_hosts.create ~env
    ; organizer =
        lazy
          (Library_organizer.create
             ~browser:library
             ~scope:(App.scope app)
             ~clock:env
             ~current:(fun () -> Workbench.Route.equal t.route Library)
             ~changed:(fun () -> publish t))
    ; search_target = None
    ; notice = None
    ; form = None
    ; selecting = false
    ; pending_creation = None
    ; owned = Pool.create ~capacity:Drafts.capacity
    ; active = None
    ; drafts = Drafts.create ()
    ; windows = Windows.create ()
    ; route = Library
    ; route_epoch = Pool.Selection.create ()
    }
  in
  t
;;

let changes t = Cont.Expert.Var.value t.changes

let active t reference =
  Option.filter t.active ~f:(fun mounted ->
    Conversation.current mounted
    && P.Session_ref.equal (Conversation.reference mounted) reference)
;;

let mounted t = Option.filter t.active ~f:Conversation.current
let local_host t = t.host
let library t = t.library
let organizer t = Lazy.force t.organizer
let library_hosts t = t.library_hosts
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

let catalog t =
  if t.host_opening
  then Session_library.Loading
  else
    Unavailable "Choose a local workspace and a ChatMD agent definition to open This Mac."
;;

let show_local_library t host =
  Library_browser.select_host
    t.library
    ~app_scope:(App.scope t.app)
    ~label:"This Mac"
    ~local:true
    ~authority:(fun ~current ->
      Local_host.catalog_authority host ~current:(fun () ->
        current () && same host t.host))
    ~changed:(fun () -> publish t)
;;

let refresh_library_hosts t =
  Library_hosts.refresh
    t.library_hosts
    ~scope:(App.scope t.app)
    ~current:(fun () ->
      Workbench.Route.equal t.route Library && Option.is_some (Windows.current t.windows))
    ~changed:(fun () -> publish t)
    ~retired:(fun () ->
      Library_browser.deny
        t.library
        (P.Error.create
           Permission_denied
           ~message:"The runtime pairing changed. Select a current approved host."
           ~retryable:false
           ()))
;;

let select_library_host t target =
  Effect.of_thunk (fun () ->
    if Workbench.Route.equal t.route Library
    then (
      Library_organizer.hide (organizer t);
      Library_hosts.use t.library_hosts target;
      (match target with
       | Library_hosts.This_mac ->
         Library_browser.clear t.library;
         Option.iter t.host ~f:(show_local_library t)
       | Named profile ->
         Library_browser.select_host
           t.library
           ~app_scope:(App.scope t.app)
           ~label:(Library_hosts.Profile.name profile)
           ~local:false
           ~authority:(Library_hosts.authority t.library_hosts profile)
           ~changed:(fun () -> publish t));
      publish t))
;;

let open_search_result t ~navigate reference anchor =
  let open Effect.Let_syntax in
  let%bind () = Effect.of_thunk (fun () -> t.search_target <- Some (reference, anchor)) in
  navigate (Workbench.Route.Conversation reference)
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
      let form = Setup.create ~intent ~navigate in
      t.form <- Some form;
      (match intent, t.host with
       | New_session.Create, Some host ->
         let current () = current_form t form && same host t.host in
         let scope = Local_host.catalog_authority host ~current in
         Setup.use_catalog
           form
           (Library_chooser.create
              ~scope
              ~app_scope:(App.scope t.app)
              ~current
              ~changed:(fun () -> publish t)
              ~prefer_legacy:true)
       | _ -> ());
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

let reveal_search_target t mounted =
  match t.search_target, Conversation.state mounted with
  | Some (reference, anchor), Some state
    when current_session t mounted
         && P.Session_ref.equal reference (Conversation.reference mounted) ->
    (match Controller.State.view state with
     | Ready _ ->
       t.search_target <- None;
       Effect.Expert.handle (Conversation.read_at mounted anchor)
     | Opening | Recovering _ | Created_unattached _ | Unattached _ -> ()
     | Detached | Failed _ | Access_fenced _ -> t.search_target <- None)
  | _ -> ()
;;

let observe t window mounted =
  Windows.observe
    t.windows
    ~window
    ~session:(Conversation.local mounted)
    ~is_current:(fun () -> current_session t mounted)
    ~changed:(fun () ->
      Conversation.retire_stale_history mounted;
      reveal_search_target t mounted;
      publish t)
    ~failed:(failed t ~title:"Session view unavailable")
;;

let retire_view t =
  Option.iter t.active ~f:Conversation.retire;
  t.active <- None;
  Windows.retire_observer t.windows
;;

let draft_pressure =
  P.Error.invalid_request
    "Draft storage is full. Open a conversation with an unsent draft and send or clear \
     it before opening another session."
;;

let owner_pressure =
  P.Error.invalid_request
    "Local work is still running or awaiting confirmation in your open sessions. Return \
     to one of those conversations to check its progress or its original receipt."
;;

let retain t host session ~reference ~agent ~workspace =
  let owned =
    Conversation.own
      ~scope:(App.scope t.app)
      ~session
      ~reference
      ~agent
      ~workspace
      ~changed:(fun () -> publish t)
      ~describe_error:format_error
  in
  Pool.add t.owned ~principal:(Local_host.principal host) reference owned;
  Library_browser.refresh t.library;
  owned
;;

let mount t host reference owned =
  Option.iter (Windows.current t.windows) ~f:(fun window ->
    let draft =
      Drafts.open_entry
        t.drafts
        ~principal:(Local_host.principal host)
        ~reference
        ~on_change:(fun () -> publish t)
    in
    retire_view t;
    match Conversation.mount owned ~window ~draft with
    | Error error -> failed t ~title:"Session view unavailable" error
    | Ok mounted ->
      t.active <- Some mounted;
      t.notice <- None;
      observe t window mounted;
      reveal_search_target t mounted;
      publish t)
;;

type choice =
  { selection : Controller.Selection.t
  ; agent : string
  ; workspace : string
  }

let rec choose t host ~reference ~choose_session ~finish ~superseded =
  let principal = Local_host.principal host in
  let existing =
    Option.bind reference ~f:(fun reference ->
      Option.map (Pool.find t.owned ~principal reference) ~f:(fun owned ->
        reference, owned))
  in
  match existing with
  | Some (reference, owned) when (not t.selecting) && Conversation.needs_reopen owned ->
    reopen_owned t host reference owned ~finish
  | Some (reference, owned) ->
    Pool.add t.owned ~principal reference owned;
    mount t host reference owned;
    finish (Ok reference)
  | None when t.selecting -> Effect.Ignore
  | None when Option.is_some t.pending_creation ->
    finish
      (Error
         (runtime_failure
            "Check the original creation receipt before opening another session."))
  | None when not (Drafts.can_open t.drafts ~principal ~reference) ->
    finish (Error draft_pressure)
  | None ->
    (match Pool.reserve t.owned ~is_busy:Conversation.may_own_work with
     | Full -> finish (Error owner_pressure)
     | Place reclaim ->
       let route_epoch = Pool.Selection.capture t.route_epoch in
       let current_route () = Pool.Selection.is_current t.route_epoch route_epoch in
       t.selecting <- true;
       let original =
         Option.bind t.active ~f:(fun view ->
           if Option.exists reclaim ~f:(phys_equal (Conversation.owner view))
           then (
             let pinned = Conversation.reference view, Conversation.generation view in
             retire_view t;
             Some pinned)
           else None)
       in
       let restore_original () =
         match original, Windows.current t.windows with
         | Some (reference, generation), Some window when current_route () ->
           select_retained t ~window ?expected_generation:generation reference
         | _ -> Effect.Ignore
       in
       let rejected error =
         let open Effect.Let_syntax in
         let%bind () = finish (Error error) in
         restore_original ()
       in
       publish t;
       run
         t
         ~f:(fun () ->
           let open Result.Let_syntax in
           Option.iter reclaim ~f:Conversation.close;
           if not (current_route ())
           then Ok None
           else (
             let%bind choice = choose_session () in
             if not (current_route ())
             then Ok None
             else (
               let%map outcome =
                 Creation.select
                   host
                   ~clock:(Eio.Stdenv.clock t.env)
                   ~selection:choice.selection
               in
               Some (choice, outcome))))
         ~deliver:(fun result ->
           t.selecting <- false;
           publish t;
           if not (same host t.host)
           then Effect.Ignore
           else (
             match
               Result.join
                 (Result.map_error result ~f:(fun _ ->
                    runtime_failure "The local session could not be opened."))
             with
             | Error error -> if current_route () then rejected error else superseded ()
             | Ok None -> superseded ()
             | Ok (Some ({ agent; workspace; _ }, Pending (session, pending))) ->
               t.pending_creation
               <- Some (Creation.original session pending ~agent ~workspace);
               finish
                 (Error
                    (runtime_failure
                       "Creation outcome unknown. Check the original receipt before \
                        trying again."))
             | Ok (Some ({ agent; workspace; _ }, Selected (session, selected))) ->
               let owned = retain t host session ~reference:selected ~agent ~workspace in
               (match reference with
                | None -> finish (Ok selected)
                | Some reference
                  when current_route () && P.Session_ref.equal selected reference ->
                  mount t host reference owned;
                  finish (Ok reference)
                | Some _ -> superseded ())));
       Effect.Ignore)

and reopen_owned t host reference owned ~finish =
  let still_selected () =
    same host t.host && Workbench.Route.equal t.route (Conversation reference)
  in
  let route_epoch = Pool.Selection.capture t.route_epoch in
  t.selecting <- true;
  publish t;
  run
    t
    ~f:(fun () ->
      let open Result.Let_syntax in
      let%bind retained = Local_host.retained host reference in
      match
        Creation.select
          host
          ~clock:(Eio.Stdenv.clock t.env)
          ~selection:(Select_retained retained.expected)
      with
      | Ok (Selected (session, selected))
        when P.Session_ref.equal reference selected
             && Option.is_some (Local_session.current session) ->
        (match Conversation.take_receipts owned session with
         | Ok () -> Ok session
         | Error error ->
           Local_session.close session;
           Error error)
      | Ok (Selected (session, _) | Pending (session, _)) ->
        Local_session.close session;
        Error (runtime_failure "Could not verify a fresh attachment for this session.")
      | Error error -> Error error)
    ~deliver:(fun result ->
      t.selecting <- false;
      publish t;
      let finish_route result =
        let superseded () = resume_selection t in
        if still_selected ()
        then
          Pool.Selection.finish
            t.route_epoch
            route_epoch
            ~current:(fun () -> finish result)
            ~superseded
        else superseded ()
      in
      match
        Result.join
          (Result.map_error result ~f:(fun _ ->
             runtime_failure "Could not recheck this session on the original runtime."))
      with
      | Error error -> finish_route (Error error)
      | Ok session when same host t.host ->
        Option.iter (active t reference) ~f:(fun _ -> retire_view t);
        let previous = Conversation.renew owned session in
        Pool.add t.owned ~principal:(Local_host.principal host) reference owned;
        if still_selected () then mount t host reference owned;
        run
          t
          ~f:(fun () -> Local_session.close previous)
          ~deliver:(fun _ -> Effect.Ignore);
        finish_route (Ok reference)
      | Ok session ->
        run t ~f:(fun () -> Local_session.close session) ~deliver:(fun _ -> Effect.Ignore);
        resume_selection t);
  Effect.Ignore

and resume_selection t =
  match Windows.current t.windows, t.route with
  | Some window, Conversation reference -> select_retained t ~window reference
  | _ -> Effect.Ignore

and select_retained t ~window ?expected_generation reference =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match t.host, t.route, active t reference with
       | Some host, Conversation target, None
         when Windows.is_current t.windows window && P.Session_ref.equal target reference
         ->
         choose
           t
           host
           ~reference:(Some reference)
           ~choose_session:(fun () ->
             let open Result.Let_syntax in
             let%bind retained = Local_host.retained host reference in
             if
               Option.exists expected_generation ~f:(fun generation ->
                 not
                   (Int.equal
                      generation
                      (P.Session_lifecycle.Expected.generation retained.expected)))
             then
               Error
                 (P.Error.invalid_request
                    "This conversation changed while the previous view was closed. \
                     Review its current state before acting.")
             else
               Ok
                 { selection = Controller.Selection.Select_retained retained.expected
                 ; agent = retained.agent
                 ; workspace = retained.workspace
                 })
           ~finish:(function
             | Ok _ -> Effect.Ignore
             | Error error ->
               Effect.of_thunk (fun () -> failed t ~title:"Session unavailable" error))
           ~superseded:(fun () -> resume_selection t)
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let reconnect t mounted =
  Effect.bind
    (Effect.of_thunk (fun () ->
       let owned = Conversation.owner mounted in
       match t.host with
       | Some host
         when Conversation.current mounted
              && (not t.selecting)
              && Conversation.needs_reopen owned ->
         reopen_owned t host (Conversation.reference mounted) owned ~finish:(function
           | Ok _ -> Effect.Ignore
           | Error error ->
             Effect.of_thunk (fun () ->
               failed t ~title:"Session access unavailable" error))
       | _ -> Conversation.reattach mounted))
    ~f:Fn.id
;;

let bind_window t window =
  Windows.bind t.windows window ~on_close:(fun () ->
    retire_view t;
    Library_organizer.hide (organizer t);
    Library_browser.hide t.library;
    t.form <- None;
    t.search_target <- None;
    Pool.Selection.invalidate t.route_epoch);
  match t.route with
  | Conversation reference -> Effect.Expert.handle (select_retained t ~window reference)
  | Library ->
    Library_browser.show t.library;
    refresh_library_hosts t
  | _ -> ()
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
    if current_form t form
    then (
      t.form <- None;
      publish t;
      Setup.navigate form (Workbench.Route.Conversation reference))
    else Effect.Ignore
;;

let create_with_host t form ~name host =
  let source = Local_host.source host in
  choose
    t
    host
    ~reference:None
    ~choose_session:(fun () ->
      let open Result.Let_syntax in
      let%bind defaults = Local_host.new_session host ~name in
      let legacy_agent = Local_host.Source.agent_name source in
      let legacy_workspace = Local_host.Source.workspace_name source in
      match Setup.catalog form with
      | None ->
        Ok
          { selection = Controller.Selection.Create defaults
          ; agent = legacy_agent
          ; workspace = legacy_workspace
          }
      | Some chooser ->
        let%bind selection = Library_chooser.selection chooser in
        let%bind spec = Library_service.Selection.create_spec selection ~defaults ~name in
        (match Library_service.Selection.subject selection with
         | Ok (New_session { prompt; workspace }) ->
           Ok
             { selection = Controller.Selection.Create spec
             ; agent =
                 (if String.equal prompt.name "embedded.prompt"
                  then legacy_agent
                  else prompt.name)
             ; workspace =
                 (if String.equal workspace.name "embedded.workspace"
                  then legacy_workspace
                  else workspace.name)
             }
         | Ok (Retained _) ->
           Error (P.Error.invalid_request "Choose a catalog definition.")
         | Error _ as error -> error))
    ~finish:(complete_creation t form)
    ~superseded:(fun () -> Effect.Ignore)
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
          ignore
            (retain
               t
               host
               recovered.session
               ~reference:recovered.reference
               ~agent:recovered.agent
               ~workspace:recovered.workspace
             : Conversation.owned);
          finish (Ok recovered.reference)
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
          ~catalog_path:t.local_catalog_path
          source
          ~on_open:(fun host ->
            t.host <- Some host;
            t.host_opening <- false;
            (match Library_hosts.selection t.library_hosts with
             | This_mac -> show_local_library t host
             | Named _ -> ());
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
        retire_view t;
        Pool.clear t.owned;
        t.pending_creation <- None;
        Library_browser.clear t.library;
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

let visit t ~window route =
  let open Effect.Let_syntax in
  let%bind current =
    Effect.of_thunk (fun () ->
      let current = Windows.is_current t.windows window in
      if current && not (Workbench.Route.equal t.route route)
      then (
        if Workbench.Route.equal t.route Library
        then (
          Library_organizer.hide (organizer t);
          Library_browser.hide t.library);
        t.search_target
        <- Option.filter t.search_target ~f:(fun (reference, _) ->
             Workbench.Route.equal route (Conversation reference));
        retire_view t;
        t.route <- route;
        Pool.Selection.invalidate t.route_epoch;
        t.notice <- None;
        publish t);
      current)
  in
  if not current
  then Effect.Ignore
  else (
    match route with
    | Workbench.Route.Conversation reference -> select_retained t ~window reference
    | Library ->
      Effect.of_thunk (fun () ->
        Library_browser.show t.library;
        refresh_library_hosts t)
    | Runtime_hosts | Studio _ -> Effect.Ignore)
;;

let has_owned_work t =
  t.selecting
  || t.host_opening
  || Option.is_some t.pending_creation
  || Pool.exists t.owned ~f:Conversation.may_own_work
;;

let quit_confirmation t =
  if Windows.confirming_quit t.windows
  then (
    let title, detail =
      match has_owned_work t, Drafts.has_unsent t.drafts with
      | true, true ->
        ( "Quit with local work and unsent drafts?"
        , "Quitting ends the runtime owned by this Mac app. Local work can be \
           interrupted, and unsent drafts will be discarded." )
      | true, false ->
        let title =
          if Pool.exists t.owned ~f:Conversation.has_active_turn
          then "Quit while a local turn is running?"
          else "Quit while local work is unresolved?"
        in
        ( title
        , "Quitting ends the runtime owned by this Mac app. Local work can be \
           interrupted." )
      | false, true ->
        ( "Quit with unsent drafts?"
        , "Quitting discards unsent drafts. Keep OChat open to return to them." )
      | false, false when Library_organizer.in_flight (organizer t) ->
        ( "Quit with an unresolved Library change?"
        , "After quitting, this window cannot check the original change receipt." )
      | false, false -> "Quit OChat?", "Your local session work has finished."
    in
    Some (title, detail))
  else None
;;

let keep_open t = Windows.keep_open t.windows
let confirm_quit t = Windows.confirm_quit t.windows
let close_window t = Windows.close_window t.windows

let request_quit t ~reveal =
  let needs_confirmation =
    has_owned_work t
    || Drafts.has_unsent t.drafts
    || Library_organizer.in_flight (organizer t)
  in
  Windows.request_quit t.windows ~needs_confirmation ~reveal ~changed:(fun () ->
    publish t)
;;
