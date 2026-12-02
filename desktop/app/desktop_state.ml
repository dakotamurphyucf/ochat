open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Cont = Bonsai.Cont
module Controller = Desktop_session.Controller
module Setup = Desktop_setup
module Creation = Desktop_setup.Creation
module Windows = Desktop_windows
module Catalog = Desktop_catalog
module Conversation = Desktop_conversation
module Drafts = Desktop_drafts
module Pool = Desktop_session_pool

let local_origin = Pool.Origin.embedded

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
  ; catalog : Catalog.t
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

let create ~env ~app ~local_catalog_path =
  { env
  ; app
  ; local_catalog_path
  ; changes = Cont.Expert.Var.create 0
  ; revision = 0
  ; host = None
  ; host_opening = false
  ; catalog = Catalog.create ()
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

let retain_owner t ~origin ~principal ~host_name session ~reference ~agent ~workspace =
  let owned =
    Conversation.own
      ~scope:(App.scope t.app)
      ~session
      ~reference
      ~agent
      ~workspace
      ~host_name
      ~changed:(fun () -> publish t)
      ~describe_error:format_error
  in
  Pool.add t.owned ~origin ~principal reference owned;
  owned
;;

let retain t host session ~reference ~agent ~workspace =
  let owned =
    retain_owner
      t
      ~origin:local_origin
      ~principal:(Local_host.principal host)
      ~host_name:"This Mac"
      session
      ~reference
      ~agent
      ~workspace
  in
  refresh_catalog t host;
  owned
;;

let mount_owner t ~origin ~principal ~editable reference owned =
  Option.iter (Windows.current t.windows) ~f:(fun window ->
    let draft =
      if editable
      then
        Drafts.open_entry
          t.drafts
          ~origin
          ~principal
          ~reference
          ~on_change:(fun () -> publish t)
      else None
    in
    retire_view t;
    match Conversation.mount owned ~window ~draft with
    | Error error -> failed t ~title:"Session view unavailable" error
    | Ok mounted ->
      t.active <- Some mounted;
      t.notice <- None;
      observe t window mounted;
      publish t)
;;

let mount t host reference owned =
  mount_owner t ~origin:local_origin ~principal:(Local_host.principal host) ~editable:true reference owned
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
      Option.map (Pool.find t.owned ~origin:local_origin ~principal reference) ~f:(fun owned ->
        reference, owned))
  in
  match existing with
  | Some (reference, owned) when (not t.selecting) && Conversation.needs_reopen owned ->
    reopen_owned t host reference owned ~finish
  | Some (reference, owned) ->
    Pool.add t.owned ~origin:local_origin ~principal reference owned;
    mount t host reference owned;
    finish (Ok reference)
  | None when t.selecting -> Effect.Ignore
  | None when Option.is_some t.pending_creation ->
    finish
      (Error
         (runtime_failure
            "Check the original creation receipt before opening another session."))
  | None when not (Drafts.can_open t.drafts ~origin:local_origin ~principal ~reference) ->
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
           if Option.is_some reference && not (current_route ())
           then Ok None
           else (
             let%bind choice = choose_session () in
             let%map outcome =
               Creation.select
                 (Local_host.runtime host)
                 ~clock:(Eio.Stdenv.clock t.env)
                 ~selection:choice.selection
                 ~mode:Owner_read_write
             in
             Some (choice, outcome)))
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
          (Local_host.runtime host)
          ~clock:(Eio.Stdenv.clock t.env)
          ~selection:(Select_retained retained.expected)
          ~mode:Owner_read_write
      with
      | Ok (Selected (session, selected))
        when P.Session_ref.equal reference selected
             && Option.is_some (Desktop_session.current session) ->
        (match Conversation.take_receipts owned session with
         | Ok () -> Ok session
         | Error error ->
           Desktop_session.close session;
           Error error)
      | Ok (Selected (session, _) | Pending (session, _)) ->
        Desktop_session.close session;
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
        Pool.add t.owned ~origin:local_origin ~principal:(Local_host.principal host) reference owned;
        if still_selected () then mount t host reference owned;
        run
          t
          ~f:(fun () -> Desktop_session.close previous)
          ~deliver:(fun _ -> Effect.Ignore);
        finish_route (Ok reference)
      | Ok session ->
        run t ~f:(fun () -> Desktop_session.close session) ~deliver:(fun _ -> Effect.Ignore);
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
    t.form <- None;
    Pool.Selection.invalidate t.route_epoch);
  match t.route with
  | Conversation reference -> Effect.Expert.handle (select_retained t ~window reference)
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
      Result.map (Local_host.new_session host ~name) ~f:(fun spec ->
        { selection = Controller.Selection.Create spec
        ; agent = Local_host.Source.agent_name source
        ; workspace = Local_host.Source.workspace_name source
        }))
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
        retire_view t;
        Pool.clear t.owned;
        t.pending_creation <- None;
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

let visit t ~window route =
  let open Effect.Let_syntax in
  let%bind current =
    Effect.of_thunk (fun () ->
      let current = Windows.is_current t.windows window in
      if current && not (Workbench.Route.equal t.route route)
      then (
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
    | Library -> Effect.of_thunk (fun () -> Option.iter t.host ~f:(refresh_catalog t))
    | Runtime_hosts | Studio _ -> Effect.Ignore)
;;

let has_owned_work t =
  t.selecting
  || t.host_opening
  || Option.is_some t.pending_creation
  || Pool.exists t.owned ~origin:local_origin ~f:Conversation.may_own_work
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
          if Pool.exists t.owned ~origin:local_origin ~f:Conversation.has_active_turn
          then "Quit while a local turn is running?"
          else "Quit while local work is unresolved?"
        in
        ( title
        , "Quitting ends the runtime owned by this Mac app. Local work can be \
           interrupted." )
      | false, true ->
        ( "Quit with unsent drafts?"
        , "Quitting discards unsent drafts. Keep OChat open to return to them." )
      | false, false -> "Quit OChat?", "Your local session work has finished."
    in
    Some (title, detail))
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
