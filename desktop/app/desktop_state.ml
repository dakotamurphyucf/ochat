open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Cont = Bonsai.Cont
module Controller = Desktop_session.Controller
module Setup = Desktop_setup
module Route = Workbench.Route
module Creation = Desktop_setup.Creation
module Windows = Desktop_windows
module Quit = Desktop_quit
module Conversation = Desktop_conversation
module Drafts = Desktop_drafts
module Pool = Desktop_session_pool
module Borrowed = Borrowed_conversations
module Checkpoint = Desktop_route_checkpoint
module Route_store = Desktop_route_store
module Recovery = Desktop_route_recovery
module Library_history = Desktop_library_history
module Rollup = Desktop_library_rollup
module Aggregate = Library_aggregate
module Creation_hosts = Desktop_creation_hosts
module Workspace_switch = Desktop_workspace_switch
module Embedded_launch = Desktop_embedded_launch

let local_origin = Pool.Origin.embedded

type notice = Conversation.notice =
  { title : string
  ; detail : string
  ; tone : Desktop_theme.tone
  }

type session_recovery =
  | Retry_selection
  | Reselect_in_library

type library_snapshot =
  | Single of Library_browser.snapshot * bool
  | Rollup of Rollup.view * Rollup.snapshot

type catalog_request =
  { window : App.Window.t
  ; target : Library_hosts.selection
  ; search : Library_browser.search_handoff option
  ; workspace : P.Id.Workspace_definition.t option
  ; still_current : unit -> bool
  }

type creation_outcome =
  | Checking of Creation.t
  | Committed of Creation.recovered

type pending_creation =
  { slot : Pool.slot
  ; mutable outcome : creation_outcome
  }

type t =
  { env : Eio_unix.Stdenv.base
  ; app : App.t
  ; local_startup : Local_host.startup
  ; changes : int Cont.Expert.Var.t
  ; mutable revision : int
  ; mutable host : Local_host.t option
  ; mutable embedded_launch : Embedded_launch.t option
  ; sidebar : Desktop_sidebar.t
  ; library : Library_browser.t
  ; library_hosts : Library_hosts.t
  ; library_history : library_snapshot Library_history.t
  ; rollup : Rollup.t Lazy.t
  ; mutable rollup_view : Rollup.view option
  ; mutable embedded_catalog : (Local_host.t * Library_service.Scope.t) option
  ; mutable requested_attention : App.Window.t option
  ; library_read_peers : Library_read_peers.t Lazy.t
  ; mutable requested_catalog : catalog_request option
  ; workspace_switch : Workspace_switch.t
  ; mutable stop_library_observer : (unit -> unit) option
  ; organizer : Library_organizer.t Lazy.t
  ; mutable search_target : (Route.t * P.History.Window_request.anchor) option
  ; mutable attention_target : (Route.t * P.Id.Permission.t * bool) option
  ; mutable run_target : (Route.t * P.Id.Run.t) option
  ; mutable notice : (notice * session_recovery) option
  ; mutable form : Setup.t option
  ; mutable selecting : bool
  ; mutable pending_creation : pending_creation option
  ; borrowed : Borrowed.t
  ; mutable borrowing : bool
  ; mutable watching_approvals : bool
  ; mutable borrowed_approval_readable : bool
  ; owned : Conversation.owned Pool.t
  ; mutable active : Conversation.t option
  ; provider_receipts : Provider_receipts.t
  ; drafts : Drafts.t
  ; draft_checkpoint : Desktop_draft_checkpoint.t
  ; studio : Desktop_studio.t
  ; windows : Windows.t
  ; mutable route : Workbench.Route.t
  ; route_epoch : Pool.Selection.t
  ; route_writer : Route_store.Writer.t
  ; recovery : Recovery.t
  }

let publish t =
  t.revision <- t.revision + 1;
  Cont.Expert.Var.set t.changes t.revision
;;

let create ~env ~app ~local_startup =
  let home = Sys.getenv "HOME" in
  let checkpoint = Route_store.load ~env ~home in
  let recovery, route = Recovery.create (Route_store.restore checkpoint ~env ~home) in
  let library = Library_browser.create () in
  let owned = Pool.create ~capacity:Drafts.capacity in
  let drafts = Drafts.create () in
  let draft_checkpoint = Desktop_draft_checkpoint.create ~env ~home in
  let library_hosts = Library_hosts.create ~env () in
  let borrowed = Borrowed.create ~env ~scope:(App.scope app) ~pool:owned ~drafts in
  let rec t =
    { env
    ; app
    ; local_startup
    ; changes = Cont.Expert.Var.create 0
    ; revision = 0
    ; host = None
    ; embedded_launch = None
    ; sidebar = Desktop_sidebar.create ()
    ; library
    ; library_history = Library_history.create ()
    ; rollup = lazy (Rollup.create ~scope:(App.scope app) ~changed:(fun () -> publish t))
    ; rollup_view = Some Catalog
    ; embedded_catalog = None
    ; requested_attention = None
    ; library_hosts
    ; library_read_peers =
        lazy
          (Library_read_peers.create
             ~env
             ~scope:(App.scope app)
             ~authority:(Library_hosts.authority library_hosts)
             ~observe:(fun profile -> Borrowed.observe_approval borrowed ~profile)
             ~changed:(fun () -> publish t))
    ; requested_catalog = None
    ; workspace_switch = Workspace_switch.create ()
    ; stop_library_observer = None
    ; organizer =
        lazy
          (let owners =
             Desktop_manage_owners.create
               ~scope:(App.scope app)
               ~clock:env
               ~local:(fun () -> t.host)
               ~borrowed:t.borrowed
               ~pool:owned
               ~drafts
               ~before_renew:(fun owner ->
                 if
                   Option.exists t.active ~f:(fun view ->
                     phys_equal (Conversation.owner view) owner)
                 then (
                   Option.iter t.active ~f:Conversation.retire;
                   t.active <- None;
                   Windows.retire_observer t.windows))
               ~changed:(fun () -> publish t)
           in
           Library_organizer.create
             ~browser:library
             ~owners
             ~scope:(App.scope app)
             ~clock:env
             ~current:(fun () -> Workbench.Route.equal t.route Library)
             ~changed:(fun () -> publish t)
             ~on_removed:(fun ~authority expected ->
               Library_browser.session_removed
                 (Desktop_sidebar.browser t.sidebar)
                 ~authority
                 expected))
    ; search_target = None
    ; attention_target = None
    ; run_target = None
    ; notice = None
    ; form = None
    ; selecting = false
    ; pending_creation = None
    ; borrowed
    ; borrowing = false
    ; watching_approvals = false
    ; borrowed_approval_readable = true
    ; owned
    ; active = None
    ; provider_receipts = Provider_receipts.create ()
    ; drafts
    ; draft_checkpoint
    ; studio = Desktop_studio.create app ~draft_checkpoint ~env
    ; windows = Windows.create ()
    ; route
    ; route_epoch = Pool.Selection.create ()
    ; route_writer = Route_store.Writer.create ~env ~home checkpoint
    ; recovery
    }
  in
  t
;;

let changes t = Cont.Expert.Var.value t.changes
let studio t = t.studio
let library_read_peers t = Lazy.force t.library_read_peers

let active t reference =
  Option.filter t.active ~f:(fun mounted ->
    Conversation.current mounted
    && P.Session_ref.equal (Conversation.reference mounted) reference)
;;

let mounted t = Option.filter t.active ~f:Conversation.current
let local_host t = t.host
let provider_receipts t = t.provider_receipts
let library t = t.library
let rollup t = Lazy.force t.rollup

let has_named_catalog t =
  (not (List.is_empty (Library_hosts.profiles t.library_hosts)))
  || not (List.is_empty (Library_read_peers.profiles (library_read_peers t)))
;;

let rollup_view t =
  match t.rollup_view with
  | Some Catalog when not (has_named_catalog t || Rollup.selected (rollup t) Catalog) ->
    None
  | view -> view
;;

let library_visit_current t id = Library_history.is_current t.library_history id
let library_visit t = Library_history.current t.library_history
let sidebar t = t.sidebar

let toggle_sidebar_section t section =
  Effect.of_thunk (fun () ->
    Desktop_sidebar.toggle t.sidebar section;
    publish t)
;;

let organizer t = Lazy.force t.organizer
let library_hosts t = t.library_hosts

let sync_rollup t =
  let peers = library_read_peers t in
  let module Profile = Library_hosts.Profile in
  let saved = Library_hosts.profiles t.library_hosts in
  let just_connected =
    List.filter (Library_read_peers.profiles peers) ~f:(fun profile ->
      not
        (List.exists saved ~f:(fun saved ->
           String.equal (Profile.name profile) (Profile.name saved))))
  in
  let named =
    List.map (saved @ just_connected) ~f:(fun profile ->
      let still_current () =
        Library_hosts.profiles t.library_hosts
        |> List.find ~f:(fun current ->
          String.equal (Profile.name profile) (Profile.name current))
        |> Option.for_all ~f:(fun current ->
          Result.equal
            Bool.equal
            (fun _ _ -> false)
            (Profile.same_approval profile current)
            (Ok true))
      in
      Aggregate.source
        ~still_current
        (Named profile)
        (Library_read_peers.authority peers profile))
  in
  let local =
    Option.map t.host ~f:(fun host ->
      let authority =
        match t.embedded_catalog with
        | Some (existing, authority) when phys_equal existing host -> authority
        | _ ->
          let authority =
            Library_service.Scope.embedded (Local_host.runtime host) ~current:(fun () ->
              Option.exists t.host ~f:(phys_equal host))
          in
          t.embedded_catalog <- Some (host, authority);
          authority
      in
      let source = Local_host.source host in
      let legacy_labels =
        { Library_browser.workspace_name = Local_host.Source.workspace_name source
        ; agent_name = Local_host.Source.agent_name source
        }
      in
      Aggregate.source ~legacy_labels This_mac (Some authority))
  in
  if Option.is_none local then t.embedded_catalog <- None;
  Rollup.sources (rollup t) (Option.to_list local @ named)
;;

let host_run_access t =
  { Desktop_host_run_recovery.authority = Library_hosts.authority t.library_hosts
  ; pending = Borrowed.pending_host_runs t.borrowed
  ; owns = Borrowed.owns_host_run t.borrowed
  }
;;

let named_creation_pending t ~profile = Borrowed.has_pending_creation t.borrowed ~profile
let form t = t.form
let notice t = Option.map t.notice ~f:fst
let session_unavailable t = t.notice
let last_route t = t.route
let saved_view t reference = Recovery.saved t.recovery ~route:t.route reference

let remember_checkpoint t =
  Route_store.Writer.update t.route_writer ~scope:(App.scope t.app)
;;

let checkpoint_selection t ({ Route.reference; generation; approval } : Route.selection) =
  match approval with
  | None ->
    Option.bind t.host ~f:(fun host ->
      Checkpoint.Session.embedded
        reference
        ~generation
        ~principal:(Local_host.principal host))
  | Some approval ->
    let open Option.Let_syntax in
    let%bind destination = Borrowed.find t.borrowed ~approval ~reference ~generation in
    Checkpoint.Session.named
      reference
      ~generation
      ~profile:(Borrowed_host.profile destination.host)
;;

let same x = Option.exists ~f:(phys_equal x)
let host_opening t = Option.is_some t.embedded_launch && Option.is_none t.host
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

let set_notice t ?(recovery = Retry_selection) ~title ~tone detail =
  t.notice <- Some ({ title; detail; tone }, recovery);
  publish t
;;

let failed t ~title error = set_notice t ~title ~tone:Danger (format_error error)

let runtime_failure title =
  P.Error.create Internal_error ~message:title ~retryable:true ()
;;

let local_status t =
  if host_opening t
  then "Opening local runtime"
  else if Option.is_some t.host
  then "This Mac"
  else "No runtime connected"
;;

let catalog t =
  match Library_browser.restore_error t.library with
  | Some error -> Session_library.Unavailable error.message
  | None when host_opening t -> Loading
  | None ->
    Unavailable "Choose a local workspace and a ChatMD agent definition to open This Mac."
;;

let mount_sidebar t selection authority =
  Desktop_sidebar.mount
    t.sidebar
    ~app_scope:(App.scope t.app)
    ~selection
    ~authority
    ~changed:(fun () -> publish t)
;;

let library_sidebar t =
  match Library_browser.authority t.library, Windows.current t.windows with
  | Some authority, Some window when Route.equal t.route Library ->
    let current () = Route.equal t.route Library && Windows.is_current t.windows window in
    mount_sidebar
      t
      (Library_hosts.selection t.library_hosts)
      (Library_service.Scope.restrict authority ~current)
  | _ -> Desktop_sidebar.clear t.sidebar
;;

let rollup_sidebar t =
  match t.embedded_catalog, Windows.current t.windows with
  | Some (_, authority), Some window ->
    let current () =
      Route.equal t.route Library
      && Windows.is_current t.windows window
      && Option.is_some (rollup_view t)
    in
    mount_sidebar t This_mac (Library_service.Scope.restrict authority ~current)
  | _ -> Desktop_sidebar.clear t.sidebar
;;

let show_local_library ?search ?restore ?workspace t host =
  let source = Local_host.source host in
  Library_browser.select_host
    ?search
    ?restore
    ?workspace
    t.library
    ~app_scope:(App.scope t.app)
    ~label:"This Mac"
    ~local:true
    ~legacy_labels:
      (Some
         { workspace_name = Local_host.Source.workspace_name source
         ; agent_name = Local_host.Source.agent_name source
         })
    ~authority:(fun ~current ->
      Library_service.Scope.embedded (Local_host.runtime host) ~current:(fun () ->
        current () && same host t.host))
    ~changed:(fun () -> publish t);
  if Route.equal t.route Library then library_sidebar t
;;

let retire_chooser t =
  t.form
  <- Option.filter t.form ~f:(fun form ->
       match Setup.intent form with
       | Connect -> true
       | Create -> false)
;;

let stop_library_observation t =
  Option.iter t.stop_library_observer ~f:(fun stop -> stop ());
  t.stop_library_observer <- None
;;

let fence_library t error =
  Desktop_sidebar.clear t.sidebar;
  Library_organizer.fence (organizer t);
  Library_browser.deny t.library error;
  publish t
;;

let pairing_changed () =
  P.Error.create
    Permission_denied
    ~message:"This saved approval changed. Select the current pairing in Library."
    ~retryable:false
    ()
;;

let require_current_pairing t =
  set_notice
    t
    ~recovery:Reselect_in_library
    ~title:"Named runtime access unavailable"
    ~tone:Attention
    (pairing_changed ()).message
;;

let refresh_library_hosts t =
  let window = Windows.current t.windows in
  Library_hosts.refresh
    t.library_hosts
    ~scope:(App.scope t.app)
    ~current:(fun () ->
      Route.equal t.route Library
      && Option.exists window ~f:(Windows.is_current t.windows))
    ~changed:(fun () -> publish t)
    ~retired:(fun () -> fence_library t (pairing_changed ()))
    ~unavailable:(fence_library t)
;;

let show_named_library ?search ?restore ?workspace t profile =
  let peer = Library_read_peers.authority (library_read_peers t) profile in
  let authority ~current =
    match peer with
    | Some peer -> Library_service.Scope.restrict peer ~current
    | None -> Library_hosts.authority t.library_hosts profile ~current:(fun () -> false)
  in
  Library_browser.select_host
    ?search
    ?restore
    ?workspace
    t.library
    ~app_scope:(App.scope t.app)
    ~label:(Library_hosts.Profile.name profile)
    ~local:false
    ~legacy_labels:None
    ~authority
    ~changed:(fun () -> publish t);
  if Option.is_none peer
  then
    Library_browser.deny
      t.library
      (P.Error.create
         Interrupted
         ~message:"Reconnect to refresh this catalog."
         ~retryable:true
         ());
  library_sidebar t
;;

let observe_library_approval t profile =
  if Option.is_none t.stop_library_observer
  then
    Option.iter (Windows.current t.windows) ~f:(fun window ->
      let watching = ref true in
      let still_visible () =
        !watching
        && Windows.is_current t.windows window
        && Route.equal t.route Library
        && Library_hosts.selected_approval t.library_hosts profile
        && not (Library_hosts.needs_reselection t.library_hosts)
      in
      let notify = function
        | Borrowed.Current ->
          if
            still_visible ()
            && not
                 (Option.exists
                    (Library_browser.authority t.library)
                    ~f:Library_service.Scope.is_current)
          then
            ignore
              (Scope.Expert.try_enqueue (App.scope t.app) (fun () ->
                 if still_visible ()
                 then (
                   show_named_library
                     ?restore:(Library_browser.snapshot t.library)
                     t
                     profile;
                   refresh_library_hosts t)))
        | Changed replacement ->
          Library_hosts.retire t.library_hosts profile ~replacement;
          fence_library t (pairing_changed ());
          refresh_library_hosts t
        | Unavailable error | Monitoring_failed error -> fence_library t error
      in
      let release =
        Borrowed.observe_approval t.borrowed ~profile ~still_visible ~notify
      in
      t.stop_library_observer
      <- Some
           (fun () ->
             watching := false;
             release ()))
;;

let show_single_library t =
  Library_browser.show t.library;
  (match Library_hosts.selection t.library_hosts with
   | This_mac -> ()
   | Named profile ->
     if not (Library_hosts.needs_reselection t.library_hosts)
     then observe_library_approval t profile);
  library_sidebar t;
  refresh_library_hosts t
;;

let show_rollup ?restore t view =
  stop_library_observation t;
  Library_hosts.use_overview t.library_hosts;
  t.rollup_view <- Some view;
  sync_rollup t;
  let active_view = if Option.is_some restore then Some view else rollup_view t in
  match active_view with
  | Some view ->
    Library_browser.hide t.library;
    (match restore with
     | Some position -> Rollup.restore (rollup t) view position
     | None -> Rollup.enter (rollup t) view);
    rollup_sidebar t;
    refresh_library_hosts t
  | None ->
    Rollup.leave (rollup t);
    Option.iter t.host ~f:(show_local_library t);
    show_single_library t
;;

let show_library t =
  match t.rollup_view with
  | Some (Catalog | Attention) -> show_rollup t Catalog
  | None when Option.is_none (Library_browser.authority t.library) ->
    show_rollup t Catalog
  | None -> show_single_library t
;;

let catalog_sources_changed t =
  sync_rollup t;
  if Route.equal t.route Library
  then (
    match rollup_view t with
    | Some view ->
      if not (Rollup.selected (rollup t) view)
      then (
        Library_browser.hide t.library;
        rollup_sidebar t;
        Rollup.enter (rollup t) view)
    | None ->
      (match Library_hosts.selection t.library_hosts with
       | This_mac -> ()
       | Named profile when not (Library_hosts.needs_reselection t.library_hosts) ->
         let current =
           Option.exists
             (Library_browser.authority t.library)
             ~f:Library_service.Scope.is_current
         in
         if not current
         then (
           match Library_read_peers.authority (library_read_peers t) profile with
           | Some _ ->
             show_named_library ?restore:(Library_browser.snapshot t.library) t profile
           | None -> Library_browser.fence_retired_authority t.library)
       | Named _ -> ()))
;;

let select_catalog ?search ?workspace ?(still_current = fun () -> true) t target =
  Effect.of_thunk (fun () ->
    if
      still_current ()
      && Route.equal t.route Library
      && Option.is_some (Windows.current t.windows)
    then (
      t.rollup_view <- None;
      Rollup.leave (rollup t);
      stop_library_observation t;
      retire_chooser t;
      Library_organizer.hide (organizer t);
      Desktop_sidebar.clear t.sidebar;
      Library_hosts.use t.library_hosts target;
      (match target with
       | Library_hosts.This_mac ->
         Library_browser.clear t.library;
         Option.iter t.host ~f:(show_local_library ?search ?workspace t)
       | Named profile ->
         show_named_library ?search ?workspace t profile;
         observe_library_approval t profile);
      publish t))
;;

let select_library_host t (target : Library_hosts.selection) =
  Effect.of_thunk (fun () ->
    let already_selected =
      match target, Library_hosts.selection t.library_hosts with
      | This_mac, This_mac -> Library_hosts.has_explicit_selection t.library_hosts
      | Named selected, Named _ ->
        Library_hosts.selected_approval t.library_hosts selected
      | This_mac, Named _ | Named _, This_mac -> false
    in
    let admitted =
      Option.exists
        (Library_browser.authority t.library)
        ~f:Library_service.Scope.is_verified
    in
    let workspace =
      match rollup_view t with
      | Some Catalog ->
        (match Rollup.workspace (rollup t) with
         | Configured id -> Some id
         | Authorized_catalog | Embedded_workspace -> None)
      | Some Attention | None ->
        Option.bind (Library_browser.view t.library) ~f:(fun view ->
          Option.map view.workspace ~f:fst)
    in
    if
      Route.equal t.route Library
      && (Option.is_some t.rollup_view || not (already_selected && admitted))
    then
      Library_browser.navigate_scope t.library (fun () ->
        Effect.Expert.handle (select_catalog ?workspace t target)))
;;

let select_rollup t ~window (context : Workbench.context) view =
  Effect.bind
    (Effect.of_thunk (fun () ->
       if Windows.is_current t.windows window && library_visit_current t context.visit_id
       then
         if Route.equal context.route Library
         then (
           if not (Option.exists t.rollup_view ~f:(Rollup.equal_view view))
           then
             Library_browser.navigate_scope t.library (fun () ->
               (match view, rollup_view t with
                | Catalog, None ->
                  Option.iter (Library_browser.view t.library) ~f:(fun previous ->
                    Rollup.select_workspace
                      (rollup t)
                      (Option.value_map
                         previous.workspace
                         ~default:Aggregate.Authorized_catalog
                         ~f:(fun (id, _) -> Configured id))
                      ~source:(Library_browser.authority t.library))
                | _ -> ());
               show_rollup t view);
           false)
         else (
           match view with
           | Attention ->
             t.requested_attention <- Some window;
             true
           | Catalog -> false)
       else false))
    ~f:(fun navigate -> if navigate then context.navigate Library else Effect.Ignore)
;;

let restore_library t previous =
  stop_library_observation t;
  Desktop_sidebar.clear t.sidebar;
  (match previous with
   | None ->
     Library_browser.clear t.library;
     show_rollup t Catalog
   | Some (Rollup (view, state)) -> show_rollup ~restore:state t view
   | Some (Single (snapshot, explicit_host)) ->
     t.rollup_view <- None;
     Rollup.leave (rollup t);
     (match Library_browser.snapshot_approval snapshot with
      | Embedded ->
        if explicit_host
        then Library_hosts.use t.library_hosts This_mac
        else Library_hosts.use_overview t.library_hosts;
        (match t.host with
         | Some host -> show_local_library ~restore:snapshot t host
         | None ->
           Library_browser.unavailable_restore
             t.library
             snapshot
             (P.Error.invalid_request
                "The original This Mac runtime is unavailable. Open it or choose another \
                 runtime."))
      | Named profile ->
        Library_hosts.use t.library_hosts (Named profile);
        show_named_library ~restore:snapshot t profile;
        observe_library_approval t profile));
  if Option.is_none t.rollup_view then refresh_library_hosts t
;;

let browse_catalog_from_hosts t ~window ~navigate selection =
  Effect.bind
    (Effect.of_thunk (fun () ->
       if Windows.is_current t.windows window && Route.equal t.route Runtime_hosts
       then (
         t.requested_catalog
         <- Some
              { window
              ; target = selection
              ; search = None
              ; workspace = None
              ; still_current = (fun () -> true)
              };
         (* Do not present the previous catalog while the new route mounts. *)
         Library_browser.clear t.library;
         true)
       else false))
    ~f:(fun admitted ->
      if admitted then navigate Workbench.Route.Library else Effect.Ignore)
;;

let form_fields t form =
  let checking_creation =
    match Setup.named_catalog form with
    | None -> Option.is_some t.pending_creation
    | Some named -> named_creation_pending t ~profile:named.profile
  in
  Setup.fields form ~selected:(endpoint t) ~selecting:t.selecting ~checking_creation
;;

let use_form_catalog t form (catalog : Creation_hosts.catalog) ~initial_workspace =
  let submission = Setup.change_catalog form in
  let current () =
    current_form t form
    && Setup.current_submission form submission
    && catalog.current ()
    && Library_service.Scope.is_current catalog.scope
  in
  let scope = Library_service.Scope.restrict catalog.scope ~current in
  let named =
    Option.map catalog.profile ~f:(fun profile ->
      { Setup.profile; still_selected = current })
  in
  Setup.use_catalog
    form
    ?named
    (Library_chooser.create
       ~scope
       ~app_scope:(App.scope t.app)
       ~current
       ~changed:(fun () -> publish t)
       ~initial_workspace)
;;

let show_form
      ?receipt
      t
      ~intent
      ~(catalog : Creation_hosts.catalog option)
      ~runtimes
      ~navigate
  =
  Effect.of_thunk (fun () ->
    if
      Option.is_none t.form
      && Option.for_all catalog ~f:(fun catalog -> catalog.current ())
      && Option.for_all receipt ~f:(fun named -> named.Setup.still_selected ())
    then (
      t.notice <- None;
      let form = Setup.create ~intent ~navigate ~runtimes in
      t.form <- Some form;
      Option.iter receipt ~f:(Setup.use_named_receipt form);
      Option.iter catalog ~f:(fun catalog ->
        use_form_catalog t form catalog ~initial_workspace:catalog.initial_workspace);
      publish t))
;;

let creation_runtime host =
  let module Runtime = Ochat_desktop_session.Session_runtime in
  let runtime = Local_host.runtime host in
  let principal = Runtime.Authority.principal (Runtime.authority runtime) in
  Option.some_if (Creation_hosts.eligible_principal principal) runtime
;;

let can_create_library t ~authority =
  match Library_hosts.selection t.library_hosts with
  | This_mac ->
    Option.exists t.host ~f:(fun host -> Option.is_some (creation_runtime host))
  | Named profile ->
    Option.exists authority ~f:(fun scope ->
      Creation_hosts.eligible scope
      || (Library_service.Scope.is_verified scope && named_creation_pending t ~profile))
;;

let creation_runtimes t ~current ~workspace ~initial =
  let embedded =
    Option.bind t.host ~f:(fun host ->
      Option.map (creation_runtime host) ~f:(fun runtime ->
        Library_service.Scope.embedded runtime ~current:(fun () -> same host t.host)))
  in
  Creation_hosts.create
    ~revision:t.revision
    ~current
    ~workspace
    ~embedded
    ~peers:(library_read_peers t)
    ~initial
;;

let new_session t ~window (context : Workbench.context) ~authority =
  Effect.bind
    (Effect.of_thunk (fun () ->
       let visit_current () =
         Windows.is_current t.windows window
         && Route.equal t.route Library
         && library_visit_current t context.visit_id
       in
       let open_form ~catalog ~runtimes =
         show_form t ~intent:Create ~catalog ~runtimes ~navigate:context.navigate
       in
       if
         visit_current ()
         && Option.equal phys_equal authority (Library_browser.authority t.library)
         && Option.for_all authority ~f:Library_service.Scope.is_current
       then (
         let workspace =
           Option.bind (Library_browser.view t.library) ~f:(fun view ->
             Option.map view.workspace ~f:fst)
         in
         let scope_current scope () =
           visit_current ()
           && Option.exists (Library_browser.authority t.library) ~f:(phys_equal scope)
           && Library_service.Scope.is_current scope
         in
         let open_catalog scope profile default =
           let current () =
             scope_current scope ()
             && (Option.is_none profile || Creation_hosts.eligible scope)
           in
           let initial_workspace =
             Option.value_map workspace ~default ~f:(fun id ->
               Library_chooser.Original (Some id))
           in
           let catalog = { Creation_hosts.scope; profile; current; initial_workspace } in
           let runtimes =
             creation_runtimes t ~current:visit_current ~workspace ~initial:(Some catalog)
           in
           open_form ~catalog:(Some catalog) ~runtimes:(Some runtimes)
         in
         match Library_hosts.selection t.library_hosts, authority with
         | This_mac, None when Option.is_none t.host ->
           open_form ~catalog:None ~runtimes:None
         | This_mac, Some scope when can_create_library t ~authority ->
           open_catalog scope None Embedded_default
         | Named profile, Some scope when Creation_hosts.eligible scope ->
           open_catalog scope (Some profile) No_preference
         | Named profile, Some scope when can_create_library t ~authority ->
           let receipt = { Setup.profile; still_selected = scope_current scope } in
           show_form
             ~receipt
             t
             ~intent:Create
             ~catalog:None
             ~runtimes:None
             ~navigate:context.navigate
         | (This_mac | Named _), _ -> Effect.Ignore)
       else Effect.Ignore))
    ~f:Fn.id
;;

let new_rollup_session t ~window (context : Workbench.context) view =
  let current () =
    Windows.is_current t.windows window
    && Route.equal t.route Library
    && library_visit_current t context.visit_id
    && Rollup.selected (rollup t) view
  in
  Some
    (fun () ->
      Effect.bind
        (Effect.of_thunk (fun () ->
           if current () && Option.is_none t.form
           then (
             let workspace =
               match view, Rollup.workspace (rollup t) with
               | Catalog, Configured id -> Some id
               | _ -> None
             in
             let runtimes = creation_runtimes t ~current ~workspace ~initial:None in
             show_form
               t
               ~intent:Create
               ~catalog:(Creation_hosts.selected runtimes)
               ~runtimes:(Some runtimes)
               ~navigate:context.navigate)
           else Effect.Ignore))
        ~f:Fn.id)
;;

let choose_runtime t form ~window ~submission id =
  Effect.of_thunk (fun () ->
    if
      Windows.is_current t.windows window
      && current_form t form
      && Setup.current_submission form submission
      && not (Setup.busy form || t.selecting)
    then
      Option.iter (Setup.runtimes form) ~f:(fun runtimes ->
        let previous =
          Option.bind (Setup.catalog form) ~f:Library_chooser.configured_workspace
        in
        Option.iter (Creation_hosts.select runtimes id) ~f:(fun catalog ->
          let initial_workspace =
            match previous with
            | Some id -> Library_chooser.Original (Some id)
            | None ->
              (match catalog.initial_workspace with
               | Original _ as original -> original
               | Embedded_default | No_preference -> No_preference)
          in
          use_form_catalog t form catalog ~initial_workspace;
          publish t)))
;;

let configure t ~navigate =
  show_form t ~intent:Connect ~catalog:None ~runtimes:None ~navigate
;;

let dismiss_form t form =
  Effect.of_thunk (fun () ->
    if current_form t form && not t.selecting
    then (
      t.form <- None;
      publish t))
;;

let can_apply_picker t form window () =
  current_form t form
  && Windows.is_current t.windows window
  && Option.is_none (Setup.runtimes form)
  && Option.is_none (Setup.catalog form)
  && Option.is_none t.host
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

let run ?(on_unavailable = ignore) t ~f ~deliver =
  match Scope.start (App.scope t.app) ~f ~on_result:deliver with
  | Ok _ -> ()
  | Error _ ->
    on_unavailable ();
    set_notice t ~title:"Operation unavailable" ~tone:Danger "The application is closing."
;;

let reveal_search_target t mounted =
  match t.search_target, Conversation.state mounted with
  | Some (route, anchor), Some state
    when current_session t mounted && Route.equal t.route route ->
    (match Controller.State.view state with
     | Ready _ ->
       t.search_target <- None;
       if
         Option.exists (Conversation.generation mounted) ~f:(fun generation ->
           Int.equal generation anchor.generation)
       then Effect.Expert.handle (Conversation.read_at mounted anchor)
       else
         set_notice
           t
           ~title:"Search result changed"
           ~tone:Secondary
           "Search again to find this excerpt in the current conversation."
     | Opening | Recovering _ | Created_unattached _ | Unattached _ -> ()
     | Detached | Failed _ | Access_fenced _ -> t.search_target <- None)
  | _ -> ()
;;

let reveal_attention_target t mounted =
  match t.attention_target, Conversation.state mounted with
  | Some (route, permission, compact), Some state
    when current_session t mounted && Route.equal t.route route ->
    (match Controller.State.view state with
     | Ready _ ->
       t.attention_target <- None;
       Conversation.reveal_pending_approval mounted permission ~compact
     | Detached | Failed _ | Access_fenced _ -> t.attention_target <- None
     | Opening | Recovering _ | Created_unattached _ | Unattached _ -> ())
  | _ -> ()
;;

let retire_view t =
  Desktop_sidebar.clear t.sidebar;
  Option.iter t.active ~f:Conversation.retire;
  t.active <- None;
  Windows.retire_observer t.windows
;;

let session_changed () =
  P.Error.create
    Conflict
    ~message:"This conversation has changed. Select its current row in Library."
    ~retryable:false
    ()
;;

let conversation_sidebar t window mounted borrowed =
  let current () =
    Windows.is_current t.windows window
    && current_session t mounted
    && Option.exists (Conversation.state mounted) ~f:(fun state ->
      match Controller.State.view state with
      | Ready _ -> true
      | _ -> false)
  in
  if not (current ())
  then Desktop_sidebar.clear t.sidebar
  else if Option.is_none (Library_browser.id (Desktop_sidebar.browser t.sidebar))
  then (
    match borrowed, t.host with
    | Some borrowed, _ ->
      let profile = Borrowed_host.profile borrowed in
      mount_sidebar
        t
        (Named profile)
        (Library_hosts.authority t.library_hosts profile ~current)
    | None, Some host ->
      mount_sidebar
        t
        This_mac
        (Library_service.Scope.embedded (Local_host.runtime host) ~current:(fun () ->
           same host t.host && current ()))
    | None, None -> ())
;;

let observe_conversation_draft t mounted ~borrowed =
  let reference = Conversation.reference mounted in
  let target, authority_current, check_authority =
    match borrowed with
    | Some host ->
      let target generation =
        Checkpoint.Session.named
          reference
          ~generation
          ~profile:(Borrowed_host.profile host)
      in
      let current () = Borrowed_host.current host in
      target, current, fun () -> Result.is_ok (Borrowed_host.check_approval host)
    | None ->
      let local = t.host in
      let target generation =
        Option.bind local ~f:(fun host ->
          Checkpoint.Session.embedded
            reference
            ~generation
            ~principal:(Local_host.principal host))
      in
      let current () = Option.is_some local && Option.equal phys_equal local t.host in
      target, current, current
  in
  Conversation.observe_draft_checkpoint
    mounted
    t.draft_checkpoint
    ~target
    ~authority_current
    ~check_authority
;;

let observe ?borrowed t window mounted =
  let still_selected () =
    current_session t mounted && Windows.is_current t.windows window
  in
  let changed () =
    if Conversation.current mounted
    then (
      Conversation.refresh_observation mounted;
      observe_conversation_draft t mounted ~borrowed;
      Conversation.retire_stale_history mounted;
      Conversation.observe_input mounted;
      Conversation.observe_configuration mounted;
      Conversation.observe_prompt_upgrade mounted;
      Conversation.observe_instructions mounted;
      Conversation.observe_runs mounted;
      Conversation.observe_goals mounted;
      Conversation.observe_schedules mounted;
      Conversation.observe_recovery_notes mounted;
      Conversation.observe_context_windows mounted;
      conversation_sidebar t window mounted borrowed;
      reveal_search_target t mounted;
      reveal_attention_target t mounted;
      publish t)
    else (
      retire_view t;
      t.search_target <- None;
      failed t ~title:"Session unavailable" (session_changed ()))
  in
  let checking = ref false in
  let dirty = ref false in
  let rec check host =
    if (not !checking) && still_selected ()
    then (
      checking := true;
      dirty := false;
      run
        t
        ~f:(fun () ->
          Borrowed_host.publish_current
            host
            ~still_selecting:still_selected
            ~apply:(function
            | Ok () -> changed ()
            | Error error ->
              Desktop_sidebar.clear t.sidebar;
              Conversation.suspend_observation mounted;
              failed t ~title:"Named runtime access unavailable" error))
        ~deliver:(fun _ ->
          checking := false;
          if !dirty then check host;
          Effect.Ignore))
  in
  Windows.observe
    t.windows
    ~window
    ~session:(Conversation.local mounted)
    ~is_current:still_selected
    ~changed:(fun () ->
      match borrowed with
      | None -> changed ()
      | Some host ->
        dirty := true;
        check host)
    ~failed:(failed t ~title:"Session view unavailable")
;;

let draft_pressure =
  P.Error.invalid_request
    "Draft storage is full. Open a conversation with an unsent draft and send or clear \
     it before opening another session."
;;

let owner_pressure =
  P.Error.invalid_request
    "OChat has reached its limit for open or retained conversations."
;;

let close_session t session =
  run t ~f:(fun () -> Desktop_session.close session) ~deliver:(fun _ -> Effect.Ignore)
;;

let retain t host slot session ~reference ~agent ~workspace =
  let principal = Local_host.principal host in
  let result =
    let same_incarnation other =
      let observed session =
        Controller.observed_incarnation (Desktop_session.controller session)
      in
      let module Expected = P.Session_lifecycle.Expected in
      match observed session, observed other with
      | Some left, Some right ->
        P.Session_ref.equal (Expected.reference left) (Expected.reference right)
        && Int.equal (Expected.generation left) (Expected.generation right)
        && P.Session_lifecycle.Revision.equal
             (Expected.lifecycle_revision left)
             (Expected.lifecycle_revision right)
      | _ -> false
    in
    match Pool.find t.owned ~origin:local_origin ~principal reference with
    | Some owned when same_incarnation (Conversation.session owned) ->
      Pool.release t.owned slot;
      close_session t session;
      Ok owned
    | Some _ -> Error (session_changed ())
    | None ->
      let owned =
        Conversation.own
          ~scope:(App.scope t.app)
          ~session
          ~reference
          ~principal
          ~agent
          ~workspace
          ~host_name:"This Mac"
          ~changed:(fun () -> publish t)
          ~describe_error:format_error
      in
      Result.map_error (Pool.commit t.owned slot reference owned) ~f:(fun _ ->
        session_changed ())
      |> Result.map ~f:(fun () -> owned)
  in
  (match result, Library_hosts.selection t.library_hosts with
   | Ok _, This_mac -> Library_browser.refresh t.library
   | Error _, _ | Ok _, Named _ -> ());
  result
;;

let mount_owner ?borrowed t ~origin ~principal ~editable reference owned =
  Option.iter (Windows.current t.windows) ~f:(fun window ->
    let draft =
      if editable
      then
        Drafts.open_entry t.drafts ~origin ~principal ~reference ~on_change:(fun () ->
          publish t)
      else None
    in
    let verify_read =
      Option.map borrowed ~f:(fun host ~still_selected ~apply ->
        let current () = Windows.is_current t.windows window && still_selected () in
        let unavailable () =
          if current ()
          then
            apply
              (Error
                 (P.Error.create
                    Interrupted
                    ~message:"The selected runtime could not be verified."
                    ~retryable:true
                    ()))
        in
        match
          Scope.start
            (App.scope t.app)
            ~f:(fun () ->
              Borrowed_host.publish_current host ~still_selecting:current ~apply)
            ~on_result:(function
              | Ok () -> Effect.Ignore
              | Error _ -> Effect.of_thunk unavailable)
        with
        | Ok _ -> ()
        | Error _ -> unavailable ())
    in
    let expected_generation =
      match t.route with
      | Selected_conversation { reference = selected; generation; _ }
        when P.Session_ref.equal selected reference -> Some generation
      | _ -> None
    in
    retire_view t;
    let sleep = Eio.Time.sleep (Eio.Stdenv.clock t.env) in
    let note_clock = Eio.Stdenv.mono_clock t.env in
    match
      Conversation.mount
        owned
        ~window
        ~sleep
        ~note_clock
        ~verify_read
        ~draft
        ~expected_generation
    with
    | Error error -> failed t ~title:"Session view unavailable" error
    | Ok mounted ->
      t.active <- Some mounted;
      Recovery.mounted t.recovery;
      observe_conversation_draft t mounted ~borrowed;
      Option.iter (Conversation.generation mounted) ~f:(fun generation ->
        let target =
          match borrowed with
          | None -> Checkpoint.Session.embedded reference ~generation ~principal
          | Some host ->
            Checkpoint.Session.named
              reference
              ~generation
              ~profile:(Borrowed_host.profile host)
        in
        Option.iter target ~f:(fun target -> remember_checkpoint t (Conversation target)));
      t.notice <- None;
      conversation_sidebar t window mounted borrowed;
      observe ?borrowed t window mounted;
      Conversation.observe_input mounted;
      (* A quiet read-only mount can open wide Details with no user action or
         later controller event. Start its observation with the existing mount. *)
      Conversation.observe_initial_read_only_configuration mounted;
      Conversation.observe_instructions mounted;
      (match t.run_target with
       | Some (route, run_id) when Route.equal t.route route ->
         t.run_target <- None;
         Conversation.reveal_fresh_run mounted run_id
       | Some _ | None -> Conversation.observe_runs mounted);
      Conversation.observe_goals mounted;
      Conversation.observe_schedules mounted;
      Conversation.observe_context_windows mounted;
      (* A verified named attachment can already be Ready without another
         controller revision to wake the observer. *)
      reveal_search_target t mounted;
      if Option.is_none borrowed then reveal_attention_target t mounted;
      publish t)
;;

let mount t host reference owned =
  mount_owner
    t
    ~origin:local_origin
    ~principal:(Local_host.principal host)
    ~editable:true
    reference
    owned
;;

let borrowed_profile_changed t = Borrowed.profiles_changed t.borrowed

let named_destination t =
  match t.route with
  | Selected_conversation { approval = Some approval; reference; generation } ->
    Borrowed.find t.borrowed ~approval ~reference ~generation
  | Library | Runtime_hosts | Studio _ | Conversation _ | Selected_conversation _ -> None
;;

let named_profile t mounted =
  Option.filter (named_destination t) ~f:(fun target ->
    current_session t mounted && Borrowed.is_current t.borrowed target)
  |> Option.map ~f:(fun target -> Borrowed_host.profile target.host)
;;

let attention_badge t (route : Route.t) =
  let rollup = rollup t in
  let count = Rollup.attention rollup in
  let has_more = Rollup.attention_has_more rollup in
  let requests = Rollup.attention_rows rollup in
  let same_request a b =
    String.equal (Aggregate.row_key a) (Aggregate.row_key b)
    && Aggregate.same_source a.source b.source
    && Option.equal
         P.Id.Permission.equal
         (Aggregate.permission a)
         (Aggregate.permission b)
  in
  let includes_all rows =
    match count with
    | (Aggregate.Complete total | At_least total)
      when (not has_more) && List.length requests = total ->
      List.for_all requests ~f:(fun request -> List.exists rows ~f:(same_request request))
    | Complete _ | At_least _ -> false
  in
  let already_presented =
    match route, t.rollup_view with
    | Library, Some Attention -> true
    | Library, Some Catalog ->
      let view = Rollup.presentation rollup Catalog in
      Option.exists view.page ~f:(fun page ->
        let waiting =
          List.filter page.rows ~f:(fun row -> Option.is_some (Aggregate.permission row))
        in
        match view.filter with
        | _ when not (String.is_empty view.term) -> false
        | All -> includes_all (Option.to_list (List.hd waiting))
        | Needs_input -> includes_all waiting
        | Archived | Running -> false)
    | (Conversation _ | Selected_conversation _), _ ->
      (match count, requests, mounted t with
       | (Complete 1 | At_least 1), [ row ], Some conversation when not has_more ->
         let same_host =
           match Aggregate.selection row.source, named_profile t conversation with
           | This_mac, None -> true
           | Named expected, Some actual ->
             Result.equal
               Bool.equal
               (fun _ _ -> false)
               (Library_hosts.Profile.same_approval expected actual)
               (Ok true)
           | _ -> false
         in
         same_host
         && P.Session_ref.equal row.reference (Conversation.reference conversation)
         && Option.equal
              Int.equal
              (Some row.summary.session.generation)
              (Conversation.generation conversation)
         && Option.exists
              (Aggregate.permission row)
              ~f:(Conversation.pending_approval conversation)
       | _ -> false)
    | _ -> false
  in
  match count with
  | Complete 0 -> None
  | At_least 0 -> Option.some_if (has_more && not already_presented) count
  | Complete _ | At_least _ -> Option.some_if (not already_presented) count
;;

let studio_origin t mounted =
  let open Option.Let_syntax in
  let%bind generation = Conversation.generation mounted in
  if not (current_session t mounted && Conversation.current mounted)
  then None
  else (
    let reference = Conversation.reference mounted in
    match t.route with
    | Selected_conversation selected
      when P.Session_ref.equal selected.reference reference
           && Int.equal selected.generation generation -> Some selected
    | Conversation expected when P.Session_ref.equal expected reference ->
      Some { Route.reference; generation; approval = None }
    | Library | Runtime_hosts | Studio _ | Conversation _ | Selected_conversation _ ->
      None)
;;

let studio_origin_session t (origin : Route.selection) =
  let open Option.Let_syntax in
  let { Route.reference; generation; approval } = origin in
  let%bind owned =
    match approval with
    | None ->
      let%bind host = t.host in
      Pool.find
        t.owned
        ~origin:local_origin
        ~principal:(Local_host.principal host)
        reference
    | Some approval ->
      let%bind () = Option.some_if t.borrowed_approval_readable () in
      let%bind destination = Borrowed.find t.borrowed ~approval ~reference ~generation in
      let host = destination.host in
      if Borrowed_host.current host
      then Borrowed.find_owner t.borrowed host reference
      else None
  in
  let%bind session, _ = Desktop_session.current (Conversation.session owned) in
  if
    Int.equal session.generation generation
    && P.Id.Session.equal session.id (P.Session_ref.session_id reference)
  then Some session
  else None
;;

let studio_origin_name t origin =
  Option.bind (studio_origin_session t origin) ~f:(fun s -> s.spec.display_name)
;;

let visit_studio t route =
  let local =
    Option.map t.host ~f:(fun host ->
      Desktop_studio.Endpoint.create
        ~name:"This Mac"
        (Local_host.runtime host)
        ~current:(fun () -> Option.exists t.host ~f:(phys_equal host)))
  in
  let preferred =
    match route with
    | Route.Studio { origin = Some { approval = Some approval; reference; generation } }
      ->
      Borrowed.find t.borrowed ~approval ~reference ~generation
      |> Option.map ~f:(fun destination ->
        let host = destination.Borrowed.host in
        Desktop_studio.Endpoint.create
          ~borrowed:true
          ~draft_profile:(Borrowed_host.profile host)
          ~name:(Borrowed_host.Profile.name (Borrowed_host.profile host))
          (Borrowed_host.runtime host)
          ~current:(fun () ->
            Borrowed_host.current host && Borrowed.is_current t.borrowed destination))
    | Studio { origin = Some { approval = None; _ } } -> local
    | Library | Runtime_hosts
    | Studio { origin = None }
    | Conversation _ | Selected_conversation _ -> None
  in
  let endpoints =
    match local, preferred with
    | Some local, Some other when not (Desktop_studio.Endpoint.equal local other) ->
      [ local; other ]
    | _ -> Option.to_list (Option.first_some local preferred)
  in
  Desktop_studio.visit t.studio route ~endpoints ~preferred
;;

let shown_named t =
  Option.bind (named_destination t) ~f:(fun target ->
    Option.map (active t target.reference) ~f:(fun mounted -> target.host, mounted))
;;

let status t =
  match t.route with
  | Library ->
    (match Library_hosts.selection t.library_hosts with
     | This_mac -> local_status t
     | Named _ ->
       Option.value
         (Library_browser.verified_host t.library)
         ~default:"Runtime unavailable")
  | Selected_conversation { approval = Some _; _ } ->
    (match shown_named t with
     | Some (_, mounted) ->
       (match Option.map (Conversation.state mounted) ~f:Controller.State.view with
        | Some (Ready _) -> Conversation.host_name mounted
        | Some (Opening | Recovering _) -> "Checking runtime"
        | _ -> "Runtime unavailable")
     | None -> "Runtime unavailable")
  | Studio _ -> Desktop_studio.runtime_status t.studio
  | _ -> local_status t
;;

let borrowed_confirmed t host =
  if not t.borrowed_approval_readable
  then (
    t.borrowed_approval_readable <- true;
    publish t);
  Desktop_studio.confirm_borrowed t.studio (Borrowed_host.runtime host);
  match shown_named t with
  | Some (current, mounted)
    when phys_equal current host && Option.is_none (Conversation.state mounted) ->
    Conversation.refresh_observation mounted;
    Option.iter (Windows.current t.windows) ~f:(fun window ->
      conversation_sidebar t window mounted (Some host));
    t.notice <- None;
    publish t
  | _ -> ()
;;

let borrowed_unavailable t error =
  if t.borrowed_approval_readable
  then (
    t.borrowed_approval_readable <- false;
    publish t);
  Desktop_studio.suspend_borrowed t.studio;
  Option.iter (shown_named t) ~f:(fun (_, mounted) ->
    if Option.is_some (Conversation.state mounted)
    then (
      Desktop_sidebar.clear t.sidebar;
      Conversation.suspend_observation mounted;
      failed t ~title:"Named runtime access unavailable" error))
;;

let borrowed_watch_failed t host error =
  Desktop_studio.refresh_authority t.studio;
  match shown_named t with
  | Some (current, _) when phys_equal current host ->
    retire_view t;
    failed t ~title:"Named runtime access unavailable" error
  | _ -> publish t
;;

let borrowed_revoked t host =
  Desktop_studio.revoke_borrowed t.studio (Borrowed_host.runtime host);
  match named_destination t with
  | Some selected when phys_equal host selected.host ->
    retire_view t;
    require_current_pairing t
  | Some _ | None -> publish t
;;

let verify_generation expected session =
  match expected with
  | None -> Ok ()
  | Some expected ->
    if
      Option.exists (Desktop_session.current session) ~f:(fun (session, _) ->
        Int.equal session.P.Session.generation expected)
    then Ok ()
    else Error (session_changed ())
;;

let named_generation_matches session generation =
  Result.is_ok (verify_generation (Some generation) session)
  || (Option.exists
        (Desktop_session.state session)
        ~f:Controller.State.can_reconnect_verified
      && Option.exists
           (Controller.observed_incarnation (Desktop_session.controller session))
           ~f:(fun observed ->
             Int.equal generation (P.Session_lifecycle.Expected.generation observed)))
;;

let mount_named t ~window (destination : Borrowed.destination) =
  let { Borrowed.host; reference; generation } = destination in
  let still_selecting () =
    Windows.is_current t.windows window
    && Route.equal t.route (Borrowed.route destination)
    && Borrowed.is_current t.borrowed destination
    && Option.is_none (active t reference)
  in
  Effect.of_thunk (fun () ->
    if still_selecting ()
    then
      run
        t
        ~f:(fun () ->
          Borrowed_host.reconcile_approval host ~still_selecting ~apply:(function
            | Approval_changed -> require_current_pairing t
            | Unavailable error ->
              failed t ~title:"Named runtime access unavailable" error
            | Confirmed ->
              (match Borrowed.find_owner t.borrowed host reference with
               | None ->
                 failed
                   t
                   ~title:"Named session unavailable"
                   (P.Error.invalid_request "Select this session again in Library.")
               | Some owned
                 when named_generation_matches (Conversation.session owned) generation ->
                 mount_owner
                   ~borrowed:host
                   t
                   ~origin:(Borrowed_host.origin host)
                   ~principal:(Borrowed.principal host)
                   ~editable:(Borrowed.editable owned)
                   reference
                   owned
               | Some _ ->
                 failed t ~title:"Named session unavailable" (session_changed ()))))
        ~deliver:(fun _ -> Effect.Ignore))
;;

type choice =
  { selection : Controller.Selection.t
  ; agent : string
  ; workspace : string
  }

let local_selection = function
  | Route.Conversation reference -> Some (reference, None)
  | Selected_conversation { approval = None; reference; generation } ->
    Some (reference, Some generation)
  | Library | Runtime_hosts | Studio _ | Selected_conversation _ -> None
;;

let recovery_new_session t ~window mounted ~navigate =
  let module Runtime = Ochat_desktop_session.Session_runtime in
  let open Option.Let_syntax in
  let%bind session = Conversation.recovery_session mounted in
  let reference = Conversation.reference mounted in
  let route = t.route in
  let current () =
    Windows.is_current t.windows window
    && Route.equal t.route route
    && current_session t mounted
    && Option.exists (Conversation.recovery_session mounted) ~f:(fun fresh ->
      Int.equal fresh.generation session.generation
      && P.Id.Session.equal fresh.id (P.Session_ref.session_id reference))
  in
  let initial_workspace =
    Library_chooser.Original (Library_service.original_workspace_id session)
  in
  let%bind catalog =
    match named_destination t, local_selection route, t.host with
    | Some target, None, _ ->
      let host = target.host in
      let profile = Borrowed_host.profile host in
      let current () =
        current ()
        && t.borrowed_approval_readable
        && Borrowed_host.current host
        && Borrowed.is_current t.borrowed target
      in
      let principal =
        Runtime.Authority.principal (Runtime.authority (Borrowed_host.runtime host))
      in
      if
        current ()
        && P.Session_ref.equal target.reference reference
        && Creation_hosts.eligible_principal principal
      then (
        let scope = Library_hosts.authority t.library_hosts profile ~current in
        Some { Creation_hosts.scope; profile = Some profile; current; initial_workspace })
      else None
    | None, Some (expected, _), Some host when P.Session_ref.equal expected reference ->
      let current () = current () && same host t.host in
      let scope = Library_service.Scope.embedded (Local_host.runtime host) ~current in
      Some { Creation_hosts.scope; profile = None; current; initial_workspace }
    | _ -> None
  in
  Some
    (fun () ->
      show_form t ~intent:Create ~catalog:(Some catalog) ~runtimes:None ~navigate)
;;

let check_retained_generation expected observed =
  if
    Option.exists expected ~f:(fun generation ->
      not (Int.equal generation (P.Session_lifecycle.Expected.generation observed)))
  then Error (session_changed ())
  else Ok ()
;;

let rec choose
          ?can_dispatch
          t
          host
          ~reference
          ~expected_generation
          ~choose_session
          ~finish
          ~superseded
  =
  let principal = Local_host.principal host in
  let existing =
    Option.bind reference ~f:(fun reference ->
      Option.map
        (Pool.find t.owned ~origin:local_origin ~principal reference)
        ~f:(fun owned -> reference, owned))
  in
  match existing with
  | Some (reference, owned) when (not t.selecting) && Conversation.needs_reopen owned ->
    reopen_owned t host reference owned ~expected_generation ~finish
  | Some (reference, owned) ->
    (match verify_generation expected_generation (Conversation.session owned) with
     | Error error -> finish (Error error)
     | Ok () ->
       ignore (Pool.touch t.owned ~origin:local_origin ~principal reference owned : bool);
       mount t host reference owned;
       finish (Ok reference))
  | None when t.selecting -> Effect.Ignore
  | None when Option.is_some t.pending_creation ->
    finish
      (Error
         (runtime_failure
            "Check the original creation receipt before opening another session."))
  | None when not (Drafts.can_open t.drafts ~origin:local_origin ~principal ~reference) ->
    finish (Error draft_pressure)
  | None ->
    let preserve_mount = Option.is_none reference in
    let is_busy owned = Conversation.blocks_reclaim owned ~preserve_mount in
    (match Pool.reserve t.owned ~origin:local_origin ~principal ~reference ~is_busy with
     | Full -> finish (Error owner_pressure)
     | Place { slot; reclaim } ->
       let release () = Pool.release t.owned slot in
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
         ~on_unavailable:(fun () ->
           release ();
           t.selecting <- false)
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
               let%bind outcome =
                 Creation.select
                   (Local_host.runtime host)
                   ~clock:(Eio.Stdenv.clock t.env)
                   ~selection:choice.selection
                   ~mode:Owner_read_write
                   ?can_dispatch
                   ()
               in
               match outcome with
               | Selected (session, _) ->
                 (match verify_generation expected_generation session with
                  | Ok () -> Ok (Some (choice, outcome))
                  | Error _ as error ->
                    Desktop_session.close session;
                    error)
               | Pending _ -> Ok (Some (choice, outcome)))))
         ~deliver:(fun result ->
           t.selecting <- false;
           publish t;
           if not (same host t.host)
           then (
             release ();
             (match result with
              | Ok
                  (Ok (Some (_, (Creation.Selected (session, _) | Pending (session, _)))))
                -> close_session t session
              | Ok (Ok None | Error _) | Error _ -> ());
             Effect.Ignore)
           else (
             match
               Result.join
                 (Result.map_error result ~f:(fun _ ->
                    runtime_failure "The local session could not be opened."))
             with
             | Error error ->
               release ();
               if current_route () then rejected error else superseded ()
             | Ok None ->
               release ();
               superseded ()
             | Ok (Some ({ agent; workspace; _ }, Pending (session, pending))) ->
               let original = Creation.original session pending ~agent ~workspace in
               t.pending_creation <- Some { slot; outcome = Checking original };
               finish
                 (Error
                    (runtime_failure
                       "Creation outcome unknown. Check the original receipt before \
                        trying again."))
             | Ok (Some ({ agent; workspace; _ }, Selected (session, selected))) ->
               (match
                  retain t host slot session ~reference:selected ~agent ~workspace
                with
                | Error error ->
                  (match reference with
                   | None ->
                     let recovered : Creation.recovered =
                       { session; reference = selected; agent; workspace }
                     in
                     t.pending_creation <- Some { slot; outcome = Committed recovered };
                     finish (Error error)
                   | Some _ ->
                     release ();
                     close_session t session;
                     if current_route () then rejected error else superseded ())
                | Ok owned ->
                  (match reference with
                   | None -> finish (Ok selected)
                   | Some reference
                     when current_route () && P.Session_ref.equal selected reference ->
                     mount t host reference owned;
                     finish (Ok reference)
                   | Some _ -> superseded ()))));
       Effect.Ignore)

and reopen_owned t host reference owned ~expected_generation ~finish =
  let route = t.route in
  let still_selected () = same host t.host && Route.equal t.route route in
  let route_epoch = Pool.Selection.capture t.route_epoch in
  t.selecting <- true;
  publish t;
  run
    t
    ~f:(fun () ->
      let open Result.Let_syntax in
      let%bind retained = Local_host.retained host reference in
      let%bind () = check_retained_generation expected_generation retained.expected in
      match
        Creation.select
          (Local_host.runtime host)
          ~clock:(Eio.Stdenv.clock t.env)
          ~selection:(Select_retained retained.expected)
          ~mode:Owner_read_write
          ()
      with
      | Ok (Selected (session, selected))
        when P.Session_ref.equal reference selected
             && Option.is_some (Desktop_session.current session) ->
        (match
           Result.bind (verify_generation expected_generation session) ~f:(fun () ->
             Conversation.take_receipts owned session)
         with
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
      | Ok session
        when same host t.host
             && Pool.touch
                  t.owned
                  ~origin:local_origin
                  ~principal:(Local_host.principal host)
                  reference
                  owned ->
        Option.iter (active t reference) ~f:(fun _ -> retire_view t);
        let previous = Conversation.renew owned session in
        if still_selected () then mount t host reference owned;
        run
          t
          ~f:(fun () -> Desktop_session.close previous)
          ~deliver:(fun _ -> Effect.Ignore);
        finish_route (Ok reference)
      | Ok session ->
        run
          t
          ~f:(fun () -> Desktop_session.close session)
          ~deliver:(fun _ -> Effect.Ignore);
        resume_selection t);
  Effect.Ignore

and resume_selection t =
  Option.value_map (Windows.current t.windows) ~default:Effect.Ignore ~f:(fun window ->
    select_current t ~window)

and select_retained t ~window ?expected_generation reference =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match t.host, local_selection t.route, active t reference with
       | Some host, Some (target, route_generation), None
         when Windows.is_current t.windows window && P.Session_ref.equal target reference
         ->
         let expected_generation =
           Option.first_some route_generation expected_generation
         in
         choose
           t
           host
           ~reference:(Some reference)
           ~expected_generation
           ~choose_session:(fun () ->
             let open Result.Let_syntax in
             let%bind retained = Local_host.retained host reference in
             let%map () =
               check_retained_generation expected_generation retained.expected
             in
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

and select_current t ~window =
  match local_selection t.route, named_destination t, Route.reference t.route with
  | Some (reference, expected_generation), _, _ ->
    select_retained t ~window ?expected_generation reference
  | None, Some destination, _ -> mount_named t ~window destination
  | None, None, Some _ ->
    Effect.of_thunk (fun () ->
      if Windows.is_current t.windows window
      then
        set_notice
          t
          ~recovery:Reselect_in_library
          ~title:"Named session unavailable"
          ~tone:Attention
          "Select this session again under a current pairing in Library.")
  | None, None, None -> Effect.Ignore
;;

let install_named t host opened =
  Borrowed.install
    t.borrowed
    host
    opened
    ~changed:(fun () -> publish t)
    ~describe_error:format_error
    ~before_renew:(fun owned ->
      if
        Option.exists t.active ~f:(fun view -> phys_equal (Conversation.owner view) owned)
      then retire_view t)
;;

let open_named t ~window ~still_selected ~navigate ~failed opening =
  let still_selected () = Windows.is_current t.windows window && still_selected () in
  Effect.bind
    (Effect.of_thunk (fun () ->
       if not (still_selected ())
       then Effect.Ignore
       else if t.selecting
       then
         failed (P.Error.invalid_request "A session selection is already being checked.")
       else (
         t.selecting <- true;
         t.borrowing <- true;
         publish t;
         let finish result =
           t.selecting <- false;
           t.borrowing <- false;
           publish t;
           if not (still_selected ())
           then Effect.Ignore
           else (
             match result with
             | Ok destination -> navigate (Borrowed.route destination)
             | Error error -> failed error)
         in
         let unavailable () = runtime_failure "Could not open the named session." in
         run
           t
           ~f:(fun () ->
             let%bind.Result host, (opened : Borrowed.opened) = opening ~still_selected in
             match Borrowed.destination host opened with
             | Error _ as error ->
               Borrowed.close_uninstalled t.borrowed opened;
               error
             | Ok destination ->
               let%map.Result _ = install_named t host opened in
               destination)
           ~deliver:(function
             | Error _ -> finish (Error (unavailable ()))
             | Ok (Error error) -> finish (Error error)
             | Ok (Ok destination) ->
               let result = ref None in
               run
                 t
                 ~f:(fun () ->
                   Borrowed_host.publish_current
                     destination.host
                     ~still_selecting:still_selected
                     ~apply:(fun verified ->
                       Result.iter verified ~f:(fun () ->
                         Borrowed.remember t.borrowed destination);
                       result := Some (Result.map verified ~f:(fun () -> destination))))
                 ~deliver:(fun _ ->
                   let settled = Option.value !result ~default:(Error (unavailable ())) in
                   finish settled);
               Effect.Ignore);
         Effect.Ignore)))
    ~f:Fn.id
;;

let select_named
      ?on_creation_changed
      t
      ~profile
      ~server_id
      ~principal_id
      ~authentication_kind
      ~subject
      ~still_selected
  =
  let%bind.Result target =
    Borrowed_target.create ~profile ~server_id ~principal_id ~authentication_kind ~subject
  in
  Borrowed.with_selection t.borrowed target ~still_selected ~f:(fun host ->
    let%bind.Result () =
      match subject with
      | Borrowed_target.New_session _ ->
        let module Runtime = Ochat_desktop_session.Session_runtime in
        let principal =
          Runtime.Authority.principal (Runtime.authority (Borrowed_host.runtime host))
        in
        if Creation_hosts.eligible_principal principal
        then Ok ()
        else
          Error
            (P.Error.create
               Permission_denied
               ~message:"This account cannot create sessions on the selected runtime."
               ~retryable:false
               ())
      | Retained _ -> Ok ()
    in
    let%bind.Result () =
      Borrowed.preflight t.borrowed host ~reference:(Borrowed_target.reference target)
    in
    Borrowed.select ?on_creation_changed t.borrowed host target ~still_selected)
;;

let activate_named_observing_creation
      ?on_creation_changed
      t
      ~window
      ~profile
      ~server_id
      ~principal_id
      ~authentication_kind
      ~subject
      ~still_selected
      ~navigate
      ~failed
  =
  open_named
    t
    ~window
    ~still_selected
    ~navigate
    ~failed
    (select_named
       ?on_creation_changed
       t
       ~profile
       ~server_id
       ~principal_id
       ~authentication_kind
       ~subject)
;;

let activate_named = activate_named_observing_creation ?on_creation_changed:None

let open_previous_named t ~window target profile ~navigate =
  let route_epoch = Pool.Selection.capture t.route_epoch in
  let still_selected () =
    Windows.is_current t.windows window
    && Pool.Selection.is_current t.route_epoch route_epoch
    && Route.equal t.route Library
    && Recovery.is_previous t.recovery target
    && Checkpoint.Session.matches_profile target profile
  in
  let failed _error =
    Effect.of_thunk (fun () ->
      if still_selected ()
      then (
        Recovery.fail t.recovery;
        publish t))
  in
  open_named t ~window ~still_selected ~navigate ~failed (fun ~still_selected ->
    let open Result.Let_syntax in
    let authority =
      Library_hosts.authority t.library_hosts profile ~current:still_selected
    in
    let%bind admission = Recovery.admit target authority in
    match admission.subject with
    | Retained { expected; session } ->
      select_named
        t
        ~profile
        ~server_id:admission.server_id
        ~principal_id:admission.principal_id
        ~authentication_kind:admission.authentication_kind
        ~subject:(Retained { expected; session })
        ~still_selected
    | New_session _ ->
      Error (P.Error.invalid_request "The previous conversation has changed."))
;;

let restore_local t host target ~navigate =
  let runtime = Local_host.runtime host in
  let authority = Ochat_desktop_session.Session_runtime.authority runtime in
  let server_id = Ochat_desktop_session.Session_runtime.Authority.server_id authority in
  let principal = Local_host.principal host in
  let route = t.route in
  let window = Windows.current t.windows in
  let route_epoch = Pool.Selection.capture t.route_epoch in
  let current () =
    Route.equal route t.route
    && Pool.Selection.is_current t.route_epoch route_epoch
    && Option.exists window ~f:(Windows.is_current t.windows)
    && same host t.host
    && Recovery.matches_local_target t.recovery ~route target
  in
  let reject () =
    Recovery.fail t.recovery;
    publish t
  in
  if Recovery.busy t.recovery || not (current ())
  then Effect.Ignore
  else if not (Checkpoint.Session.matches_embedded target ~server_id ~principal)
  then Effect.of_thunk reject
  else (
    let scope = Library_service.Scope.embedded runtime ~current in
    Recovery.start_local t.recovery;
    publish t;
    run
      t
      ~f:(fun () -> Recovery.admit target scope)
      ~deliver:(fun result ->
        if not (current ())
        then Effect.Ignore
        else (
          Recovery.finish_local t.recovery;
          match result with
          | Ok (Ok _) ->
            let route = Recovery.local_route target in
            if Route.equal t.route route
            then
              Option.value_map window ~default:Effect.Ignore ~f:(fun window ->
                select_current t ~window)
            else navigate route
          | _ -> Effect.of_thunk reject));
    Effect.Ignore)
;;

let previous_session t ~window ~navigate =
  Option.map (Recovery.previous t.recovery) ~f:(fun target ->
    let route_epoch = Pool.Selection.capture t.route_epoch in
    let current () =
      Windows.is_current t.windows window
      && Pool.Selection.is_current t.route_epoch route_epoch
      && Route.equal t.route Library
      && Recovery.is_previous t.recovery target
    in
    let when_current f () =
      Effect.bind
        (Effect.of_thunk (fun () -> if current () then f () else Effect.Ignore))
        ~f:Fn.id
    in
    let profile =
      List.find
        (Library_hosts.profiles t.library_hosts)
        ~f:(Checkpoint.Session.matches_profile target)
    in
    let action =
      if Recovery.busy t.recovery || t.selecting
      then None
      else (
        match Checkpoint.Session.embedded_principal target, t.host, profile with
        | Some _, None, _ ->
          Some ("Connect This Mac", when_current (fun () -> configure t ~navigate))
        | Some _, Some host, _ ->
          Some
            ( "Open previous conversation"
            , when_current (fun () -> restore_local t host target ~navigate) )
        | None, _, Some profile ->
          Some
            ( "Reconnect"
            , when_current (fun () ->
                open_previous_named t ~window target profile ~navigate) )
        | None, _, None -> None)
    in
    let dismiss () =
      Effect.of_thunk (fun () ->
        if current () && Recovery.dismiss t.recovery target
        then (
          remember_checkpoint t Sessions;
          publish t))
    in
    let detail =
      Recovery.detail
        t.recovery
        ~checking:(t.selecting || Recovery.busy t.recovery)
        ~has_action:(Option.is_some action)
    in
    detail, action, dismiss)
;;

let cold_studio_origin t ~navigate =
  match t.route, Recovery.studio_origin t.recovery with
  | Studio { origin = None }, Some target ->
    Some
      (fun () ->
        let open Effect.Let_syntax in
        let%bind current =
          Effect.of_thunk (fun () ->
            Route.equal t.route (Studio { origin = None })
            && Recovery.return_to_origin t.recovery target)
        in
        if current then navigate Route.Library else Effect.Ignore)
  | _ -> None
;;

let check_named_creation_observing_conflict
      t
      ~window
      ~profile
      ~still_selected
      ~navigate
      ~failed
      ~on_creation_changed
  =
  open_named
    t
    ~window
    ~still_selected
    ~navigate
    ~failed
    (Borrowed.check_current_creation t.borrowed profile ~on_creation_changed)
;;

let check_named_creation t =
  check_named_creation_observing_conflict t ~on_creation_changed:ignore
;;

let current_embedded_route
      t
      (admission : Library_service.Selection.admission)
      ~reference
      ~generation
  =
  let module Runtime = Ochat_desktop_session.Session_runtime in
  let open Option.Let_syntax in
  let%bind route_ref, _ = local_selection t.route in
  let%bind host = t.host in
  let%bind mounted = active t reference in
  let authority = Runtime.authority (Local_host.runtime host) in
  let principal = Runtime.Authority.principal authority in
  let%bind owner =
    Pool.find t.owned ~origin:local_origin ~principal:principal.id reference
  in
  Option.some_if
    (P.Session_ref.equal route_ref reference
     && P.Id.Server.equal admission.server_id (Runtime.Authority.server_id authority)
     && P.Id.Principal.equal admission.principal_id principal.id
     && String.equal admission.authentication_kind principal.authentication_kind
     && phys_equal owner (Conversation.owner mounted)
     && Option.exists (Conversation.generation mounted) ~f:(Int.equal generation))
    t.route
;;

let open_admitted_selection
      t
      ~window
      (admission : Library_service.Selection.admission)
      anchor
      ~still_selected
      ~failed
      ~navigate
  =
  match admission.subject with
  | New_session _ ->
    failed (P.Error.invalid_request "Select a retained conversation to open it.")
  | Retained { expected; session } ->
    let navigate route =
      let open Effect.Let_syntax in
      let%bind allowed =
        Effect.of_thunk (fun () ->
          let allowed = Windows.is_current t.windows window && still_selected () in
          if allowed
          then (
            t.search_target <- Option.map anchor ~f:(fun anchor -> route, anchor);
            if Route.equal t.route route
            then Option.iter (mounted t) ~f:(reveal_search_target t));
          allowed)
      in
      if allowed then navigate route else Effect.Ignore
    in
    (match admission.approval with
     | Embedded ->
       let reference = P.Session_lifecycle.Expected.reference expected in
       let generation = P.Session_lifecycle.Expected.generation expected in
       navigate
         (Option.value
            (current_embedded_route t admission ~reference ~generation)
            ~default:(Selected_conversation { reference; generation; approval = None }))
     | Named profile ->
       activate_named
         t
         ~window
         ~profile
         ~server_id:admission.server_id
         ~principal_id:admission.principal_id
         ~authentication_kind:admission.authentication_kind
         ~subject:(Retained { expected; session })
         ~still_selected
         ~navigate
         ~failed)
;;

let open_library_selection
      t
      ~window
      (activation : Library_browser.activation)
      anchor
      ~navigate
  =
  let still_selected () = Route.equal t.route Library && activation.still_selected () in
  open_admitted_selection
    t
    ~window
    activation.admission
    anchor
    ~still_selected
    ~failed:activation.failed
    ~navigate
;;

let open_rollup t ~window (context : Workbench.context) ~select ~admit ~permission =
  Effect.of_thunk (fun () ->
    let here () =
      Windows.is_current t.windows window
      && Route.equal t.route Library
      && library_visit_current t context.visit_id
    in
    if here ()
    then
      Option.iter (select ()) ~f:(fun selected ->
        let still_selected () = here () && selected () in
        let failed error =
          Effect.of_thunk (fun () ->
            if still_selected () then failed t ~title:"Session unavailable" error)
        in
        let navigate route =
          let open Effect.Let_syntax in
          let%bind () =
            Effect.of_thunk (fun () ->
              if still_selected ()
              then
                t.attention_target
                <- Option.map permission ~f:(fun permission ->
                     route, permission, Workbench.Layout.compact context.layout))
          in
          if still_selected () then context.navigate route else Effect.Ignore
        in
        run
          t
          ~f:(fun () -> admit ~still_selected)
          ~deliver:(function
            | Ok (Ok (admission, anchor)) when still_selected () ->
              open_admitted_selection
                t
                ~window
                admission
                anchor
                ~still_selected
                ~failed
                ~navigate
            | Ok (Error error) -> failed error
            | _ -> Effect.Ignore)))
;;

let open_rollup_selection t ~window context view row ~review =
  open_rollup
    t
    ~window
    context
    ~select:(fun () -> Rollup.select (rollup t) view row)
    ~admit:(fun ~still_selected ->
      Result.map (Aggregate.admit row ~still_selected) ~f:(fun admission ->
        admission, None))
    ~permission:(if review then Aggregate.permission row else None)
;;

let open_rollup_match t ~window context view item =
  open_rollup
    t
    ~window
    context
    ~select:(fun () -> Rollup.select_match (rollup t) view item)
    ~admit:(Aggregate.Search.admit item)
    ~permission:None
;;

let search_rollup t ~window ~visit ~editor view term =
  Effect.of_thunk (fun () ->
    if
      Windows.is_current t.windows window
      && library_visit_current t visit
      && Route.equal t.route Library
      && Rollup.Search_editor_id.equal editor (Rollup.search_editor_id (rollup t) view)
    then Rollup.submit (rollup t) view term)
;;

let catalog_route_current t ~window route =
  let epoch = Pool.Selection.capture t.route_epoch in
  fun () ->
    Windows.is_current t.windows window
    && Route.equal t.route route
    && Pool.Selection.is_current t.route_epoch epoch
;;

let open_recent_session t ~window ~(context : Workbench.context) ~authority row =
  let current = catalog_route_current t ~window context.route in
  let activate (activation : Library_browser.activation) anchor =
    open_admitted_selection
      t
      ~window
      activation.admission
      anchor
      ~still_selected:(fun () -> current () && activation.still_selected ())
      ~failed:activation.failed
      ~navigate:context.navigate
  in
  let open Effect.Let_syntax in
  let%bind allowed = Effect.of_thunk current in
  if allowed
  then
    Library_browser.open_session
      (Desktop_sidebar.browser t.sidebar)
      ~authority
      row
      ~activate
  else Effect.Ignore
;;

let single_catalog t ~hosts ~current (route : Route.t) =
  let module Authority = Library_service.Scope in
  let open Option.Let_syntax in
  let local () =
    let%map host = t.host in
    let current () = current () && same host t.host in
    ( Library_hosts.This_mac
    , Library_service.Scope.embedded (Local_host.runtime host) ~current )
  in
  let named profile ~selected =
    ( Library_hosts.Named profile
    , Library_hosts.authority t.library_hosts profile ~current:(fun () ->
        current () && selected ()) )
  in
  let ordinary ?workspace (selection, authority) =
    ( selection
    , authority
    , Library_service.catalog_query
        ~organization:P.Session_organization.Query.default
        ~workspace_id:workspace
        ~archive:Active )
  in
  match route with
  | Library ->
    let%map authority, query = Library_browser.launcher_catalog t.library in
    Library_hosts.selection t.library_hosts, Authority.restrict authority ~current, query
  | Conversation reference | Selected_conversation { reference; _ } ->
    let%bind mounted = active t reference in
    let%bind session, _ = Desktop_session.current (Conversation.local mounted) in
    let%bind selection = Desktop_sidebar.selection t.sidebar in
    let%map sidebar = Library_browser.authority (Desktop_sidebar.browser t.sidebar) in
    let current () =
      current ()
      && current_session t mounted
      && Conversation.current mounted
      && Option.exists (Conversation.generation mounted) ~f:(Int.equal session.generation)
    in
    ordinary
      ?workspace:(Library_service.original_workspace_id session)
      (selection, Authority.restrict sidebar ~current)
  | Runtime_hosts ->
    (match Desktop_hosts.selection hosts with
     | This_mac ->
       let%map selection, scope = local () in
       ordinary
         ( selection
         , Authority.restrict scope ~current:(fun () ->
             match Desktop_hosts.selection hosts with
             | This_mac -> true
             | Named _ -> false) )
     | Named _ ->
       let%map verified = Desktop_hosts.verified hosts in
       ordinary
         (named (Desktop_hosts.verified_profile verified) ~selected:(fun () ->
            Desktop_hosts.verified_current verified)))
  | Studio { origin } ->
    let%map selection, authority, workspace =
      Desktop_launcher_origin.studio
        t.studio
        ~origin
        ~local
        ~named
        ~host:(fun () -> t.host)
        ~borrowed:t.borrowed
        ~approval_readable:(fun () -> t.borrowed_approval_readable)
        ~session:(studio_origin_session t)
    in
    ordinary ?workspace (selection, authority)
;;

let launcher_catalog t ~window ~hosts route =
  let module Authority = Library_service.Scope in
  let open Option.Let_syntax in
  let current = catalog_route_current t ~window route in
  let%bind () = Option.some_if (current ()) () in
  let embedded_workspace = workspace t in
  match route, rollup_view t with
  | Library, Some view ->
    let origin = Rollup.capture (rollup t) view ~current in
    let more term ~still_selected (context : Workbench.context) =
      Effect.of_thunk (fun () ->
        if
          still_selected ()
          && library_visit_current t context.visit_id
          && Aggregate.Search.is_current origin
        then Rollup.submit ~origin (rollup t) view (P.Search_term.text term))
    in
    Some { Desktop_launcher_origin.catalog = All_hosts origin; embedded_workspace; more }
  | _ ->
    let%map selection, authority, query = single_catalog t ~hosts ~current route in
    let more term ~still_selected (context : Workbench.context) =
      let current () = current () && still_selected () in
      Effect.of_thunk (fun () ->
        if current () && Authority.is_current authority
        then
          run
            t
            ~f:(fun () -> Authority.check authority)
            ~deliver:(function
              | Ok (Ok ()) when current () && Authority.is_current authority ->
                (match route with
                 | Library ->
                   Option.value_map
                     (Library_browser.id t.library)
                     ~default:Effect.Ignore
                     ~f:(fun id ->
                       Library_browser.search t.library ~id (P.Search_term.text term))
                 | _ ->
                   t.requested_catalog
                   <- Some
                        { window
                        ; target = selection
                        ; search =
                            Some
                              { Library_browser.from = authority
                              ; workspace = query.workspace_id
                              ; term
                              }
                        ; workspace = None
                        ; still_current = (fun () -> true)
                        };
                   Library_browser.clear t.library;
                   context.navigate Library)
              | _ -> Effect.Ignore))
    in
    { Desktop_launcher_origin.catalog = Single { authority; query; selection }
    ; embedded_workspace
    ; more
    }
;;

let workspace_source t ~window ~hosts (context : Workbench.context) =
  let module Authority = Library_service.Scope in
  let open Option.Let_syntax in
  let route_current = catalog_route_current t ~window context.route in
  let current () = route_current () && library_visit_current t context.visit_id in
  let local_legacy host =
    let source = Local_host.source host in
    { Library_browser.workspace_name = Local_host.Source.workspace_name source
    ; agent_name = Local_host.Source.agent_name source
    }
  in
  let%bind target, original, selected, name, authority_for_reset =
    match context.route, rollup_view t with
    | Library, Some view ->
      let%map host, scope = t.embedded_catalog in
      let selected, known =
        match view, Rollup.workspace (rollup t) with
        | Catalog, Embedded_workspace ->
          None, Some (Local_host.Source.workspace_name (Local_host.source host))
        | Catalog, Configured _ -> Rollup.workspace_on (rollup t) scope, None
        | (Catalog | Attention), _ -> None, None
      in
      Library_hosts.This_mac, scope, selected, known, None
    | Library, None ->
      let%bind scope = Library_browser.authority t.library in
      let%map view = Library_browser.view t.library in
      ( Library_hosts.selection t.library_hosts
      , scope
      , Option.map view.workspace ~f:fst
      , Option.map view.workspace ~f:snd
      , Some scope )
    | _, _ ->
      let%map target, scope, (query : P.Session.List_request.t) =
        single_catalog t ~hosts ~current context.route
      in
      target, scope, query.workspace_id, None, None
  in
  let%bind peer, host, legacy, same_runtime =
    match target with
    | This_mac ->
      let%bind local = t.host in
      let module Runtime = Ochat_desktop_session.Session_runtime in
      let principal =
        Runtime.Authority.principal (Runtime.authority (Local_host.runtime local))
      in
      let%map () =
        Option.some_if (P.Principal.has_scope principal P.Scope.List_workspaces) ()
      in
      original, "This Mac", Some (local_legacy local), fun () -> same local t.host
    | Named profile ->
      let peers = library_read_peers t in
      let%bind peer = Library_read_peers.authority peers profile in
      let%map () =
        Option.some_if
          (Authority.same_approval original peer
           && Authority.has_scope peer P.Scope.List_workspaces)
          ()
      in
      ( peer
      , Library_hosts.Profile.name profile
      , None
      , fun () ->
          Option.exists (Library_read_peers.authority peers profile) ~f:(phys_equal peer)
      )
  in
  let scope =
    Authority.restrict peer ~current:(fun () ->
      current () && Authority.is_current original && same_runtime ())
  in
  let%map () = Option.some_if (Authority.is_current scope) () in
  let select id label =
    Effect.bind
      (Effect.of_thunk (fun () ->
         if not (Authority.is_current scope)
         then false
         else if Route.equal context.route Library
         then (
           (match authority_for_reset with
            | Some authority ->
              Effect.Expert.handle
                (Library_browser.workspace t.library ~authority (Some (id, label)))
            | None ->
              Library_browser.navigate_scope t.library (fun () ->
                Effect.Expert.handle
                  (select_catalog ~workspace:id ~still_current:same_runtime t target)));
           false)
         else (
           t.requested_catalog
           <- Some
                { window
                ; target
                ; search = None
                ; workspace = Some id
                ; still_current = same_runtime
                };
           true)))
      ~f:(fun admitted -> if admitted then context.navigate Library else Effect.Ignore)
  in
  { Workspace_switch.scope; host; selected; known_name = name; legacy; select }
;;

let workspace_picker t ~window ~hosts ~resources (context : Workbench.context) =
  Workspace_switch.render
    t.workspace_switch
    ~app_scope:(App.Window.scope window)
    ~resources
    ~layout:context.layout
    ~source:(workspace_source t ~window ~hosts context)
    ~changed:(fun () -> publish t)
;;

let open_fresh_run t ~window parent (receipt : P.Fresh_run.Receipt.t) ~navigate =
  match receipt.phase with
  | Reserved | Child_created -> Effect.Ignore
  | Run_admitted { admission; _ } ->
    let route = t.route in
    let still_selected () =
      Windows.is_current t.windows window
      && Route.equal route t.route
      && current_session t parent
      &&
      let runs, access = Conversation.runs parent in
      Desktop_runs.can_open_fresh_receipt runs access receipt
    in
    let unavailable () =
      P.Error.invalid_request "The fresh Run’s original child could not be verified."
    in
    let failed error =
      Effect.of_thunk (fun () -> failed t ~title:"Could not open fresh Run" error)
    in
    let navigate ~still_selected child_route =
      let open Effect.Let_syntax in
      let%bind allowed =
        Effect.of_thunk (fun () ->
          if still_selected ()
          then (
            t.run_target <- Some (child_route, admission.run_id);
            true)
          else false)
      in
      if allowed then navigate child_route else Effect.Ignore
    in
    let verify_original ~still_selected =
      let open Result.Let_syntax in
      let%bind checked =
        Conversation.verify_fresh_run parent receipt.original ~still_selected
      in
      match checked with
      | Some { phase = Run_admitted { admission = current; _ }; child; _ }
        when P.Session_ref.equal child receipt.child
             && P.Run_receipt.equal admission current -> Ok ()
      | _ -> Error (unavailable ())
    in
    let generation = admission.source.generation in
    let verify_generation expected =
      if Int.equal generation (P.Session_lifecycle.Expected.generation expected)
      then Ok ()
      else Error (unavailable ())
    in
    (match shown_named t, local_selection route, t.host with
     | Some (host, mounted), _, _ when phys_equal parent mounted ->
       let still_selected () =
         still_selected () && t.borrowed_approval_readable && Borrowed_host.current host
       in
       let profile = Borrowed_host.profile host in
       let authority =
         Library_hosts.authority t.library_hosts profile ~current:still_selected
       in
       open_named
         t
         ~window
         ~still_selected
         ~navigate:(navigate ~still_selected)
         ~failed
         (fun ~still_selected ->
            let open Result.Let_syntax in
            let%bind () = verify_original ~still_selected in
            let%bind selected =
              Library_service.Selection.for_retained authority receipt.child
            in
            let%bind selected = Library_service.Selection.admission selected in
            let%bind subject =
              match selected.subject with
              | Retained { expected; session } ->
                let%map () = verify_generation expected in
                Borrowed_target.Retained { expected; session }
              | _ -> Error (unavailable ())
            in
            let%bind target =
              Borrowed_target.create
                ~profile
                ~server_id:selected.server_id
                ~principal_id:selected.principal_id
                ~authentication_kind:selected.authentication_kind
                ~subject
            in
            Borrowed.with_selection
              t.borrowed
              target
              ~still_selected
              ~f:(fun child_host ->
                let%bind () =
                  Borrowed.preflight t.borrowed child_host ~reference:(Some receipt.child)
                in
                Borrowed.select t.borrowed child_host target ~still_selected))
     | None, Some (reference, _), Some host
       when P.Session_ref.equal reference (Conversation.reference parent) ->
       let still_selected () = still_selected () && same host t.host in
       if still_selected ()
       then
         run
           t
           ~f:(fun () ->
             let open Result.Let_syntax in
             let%bind () = verify_original ~still_selected in
             let%bind child = Local_host.retained host receipt.child in
             verify_generation child.expected)
           ~deliver:(fun result ->
             if not (still_selected ())
             then Effect.Ignore
             else (
               match result with
               | Ok (Ok ()) ->
                 navigate
                   ~still_selected
                   (Selected_conversation
                      { reference = receipt.child; generation; approval = None })
               | Ok (Error error) -> failed error
               | Error _ -> failed (unavailable ())));
       Effect.Ignore
     | _ -> Effect.Ignore)
;;

let reconnect_named t mounted (destination : Borrowed.destination) =
  let { Borrowed.host; reference; _ } = destination in
  let owned = Conversation.owner mounted in
  let window = Windows.current t.windows in
  let still_selected () =
    current_session t mounted && Borrowed.is_current t.borrowed destination
  in
  match
    Controller.observed_incarnation
      (Desktop_session.controller (Conversation.local mounted))
  with
  | None -> Conversation.reattach mounted
  | Some expected
    when still_selected () && Conversation.needs_reopen owned && not t.selecting ->
    t.selecting <- true;
    t.borrowing <- true;
    run
      t
      ~f:(fun () ->
        let%bind.Result opened =
          Borrowed.reopen
            t.borrowed
            destination
            ~previous:(Conversation.local mounted)
            ~expected
            ~agent:(Conversation.agent mounted)
            ~workspace:(Conversation.workspace mounted)
            ~still_selected
        in
        if not (still_selected ())
        then (
          Borrowed.close_uninstalled t.borrowed opened;
          Ok ())
        else (
          let%map.Result replacement = install_named t host opened in
          let still_selecting () =
            Option.exists window ~f:(Windows.is_current t.windows)
            && Route.equal t.route (Borrowed.route destination)
            && Borrowed.is_current t.borrowed destination
          in
          Borrowed_host.publish_current host ~still_selecting ~apply:(function
            | Error error -> failed t ~title:"Named runtime access unavailable" error
            | Ok () ->
              mount_owner
                ~borrowed:host
                t
                ~origin:(Borrowed_host.origin host)
                ~principal:(Borrowed.principal host)
                ~editable:(Borrowed.editable replacement)
                reference
                replacement)))
      ~deliver:(fun result ->
        t.selecting <- false;
        t.borrowing <- false;
        if still_selected ()
        then
          Result.iter_error
            (Result.map_error result ~f:(fun _ ->
               runtime_failure "Could not reconnect to the selected runtime.")
             |> Result.join)
            ~f:(failed t ~title:"Named runtime access unavailable");
        publish t;
        Effect.Ignore);
    Effect.Ignore
  | Some _ -> Conversation.reattach mounted
;;

let reconnect t mounted =
  Effect.bind
    (Effect.of_thunk (fun () ->
       let owned = Conversation.owner mounted in
       match named_destination t, local_selection t.route, t.host with
       | Some destination, _, _ -> reconnect_named t mounted destination
       | None, Some (_, expected_generation), Some host
         when Conversation.current mounted
              && (not t.selecting)
              && Conversation.needs_reopen owned ->
         reopen_owned
           t
           host
           (Conversation.reference mounted)
           owned
           ~expected_generation
           ~finish:(function
           | Ok _ -> Effect.Ignore
           | Error error ->
             Effect.of_thunk (fun () ->
               failed t ~title:"Session access unavailable" error))
       | None, _, _ -> Conversation.reattach mounted))
    ~f:Fn.id
;;

let bind_window t window =
  if not t.watching_approvals
  then (
    t.watching_approvals <- true;
    Borrowed.watch
      t.borrowed
      ~revoked:(borrowed_revoked t)
      ~confirmed:(borrowed_confirmed t)
      ~unavailable:(borrowed_unavailable t)
      ~failed:(borrowed_watch_failed t));
  Windows.bind t.windows window ~on_close:(fun () ->
    Workspace_switch.retire t.workspace_switch;
    Desktop_sidebar.cancel_collection t.sidebar;
    retire_view t;
    stop_library_observation t;
    Library_organizer.hide (organizer t);
    t.requested_catalog <- None;
    t.requested_attention <- None;
    t.attention_target <- None;
    Rollup.leave (rollup t);
    Library_history.clear t.library_history;
    Library_browser.set_scope_navigation t.library (fun _ -> ());
    Library_browser.clear t.library;
    Library_hosts.use_overview t.library_hosts;
    Desktop_sidebar.clear t.sidebar;
    t.form <- None;
    t.search_target <- None;
    t.run_target <- None;
    Recovery.close_window t.recovery;
    Pool.Selection.invalidate t.route_epoch);
  let scope = App.Window.scope window in
  let rec monitor () =
    Eio.Time.sleep (Eio.Stdenv.clock t.env) 12.;
    Scope.Expert.enqueue scope (fun () ->
      if Windows.is_current t.windows window then Rollup.refresh_attention (rollup t));
    monitor ()
  in
  Scope.start scope ~f:monitor ~on_result:(fun _ -> Effect.Ignore) |> ignore;
  match t.route with
  | Conversation _ | Selected_conversation _ ->
    Effect.Expert.handle (select_current t ~window)
  | Library ->
    restore_library t None;
    publish t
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

let create_with_host t form reviewed ~name host =
  let source = Local_host.source host in
  let catalog = Setup.reviewed_catalog reviewed in
  let can_dispatch () =
    if
      current_form t form
      && Setup.current_review form reviewed
      && same host t.host
      && Option.is_some (creation_runtime host)
    then
      Option.value_map catalog ~default:(Ok ()) ~f:(fun (chooser, _) ->
        Library_chooser.check chooser)
    else Error (P.Error.invalid_request "The session form is no longer current.")
  in
  choose
    ~can_dispatch
    t
    host
    ~reference:None
    ~expected_generation:None
    ~choose_session:(fun () ->
      let open Result.Let_syntax in
      let%bind defaults = Local_host.new_session host ~name in
      let legacy_agent = Local_host.Source.agent_name source in
      let legacy_workspace = Local_host.Source.workspace_name source in
      match catalog with
      | None ->
        Ok
          { selection = Controller.Selection.Create defaults
          ; agent = legacy_agent
          ; workspace = legacy_workspace
          }
      | Some (chooser, review) ->
        let%bind selection = Library_chooser.selection chooser review in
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
    ~f:(fun () ->
      match pending.outcome with
      | Checking original -> Creation.check original
      | Committed recovered -> Creation.Created recovered, fun () -> true)
    ~deliver:(fun result ->
      if not (same pending t.pending_creation && same host t.host)
      then Effect.Ignore
      else (
        match result with
        | Ok (Creation.Created recovered, fresh) when fresh () ->
          pending.outcome <- Committed recovered;
          (match
             retain
               t
               host
               pending.slot
               recovered.session
               ~reference:recovered.reference
               ~agent:recovered.agent
               ~workspace:recovered.workspace
           with
           | Ok _ ->
             t.pending_creation <- None;
             finish (Ok recovered.reference)
           | Error error -> finish (Error error))
        | Ok (Failed error, _) ->
          Pool.release t.owned pending.slot;
          t.pending_creation <- None;
          finish (Error error)
        | Ok (Unknown error, fresh) when fresh () -> finish (Error error)
        | Ok _ | Error _ ->
          finish (Error (runtime_failure "The original outcome is still unknown."))));
  Effect.Ignore
;;

let retire_embedded_host t host =
  t.host <- None;
  let runtime = Local_host.runtime host in
  let uses_runtime owner =
    Controller.uses_runtime
      (Desktop_session.controller (Conversation.session owner))
      runtime
  in
  if
    Embedded_launch.retire_owners
      t.owned
      ~uses_runtime
      ~mounted:(Option.map t.active ~f:Conversation.owner)
  then retire_view t;
  (* The runtime has already joined its clients. These are local references;
     named creation and receipt custody stay with Borrowed. *)
  t.pending_creation <- None;
  Embedded_launch.retire_catalog t.library;
  Embedded_launch.retire_catalog (Desktop_sidebar.browser t.sidebar);
  sync_rollup t;
  Desktop_studio.refresh_authority t.studio
;;

let connect_and_create t form reviewed ~name source =
  if Option.is_some t.embedded_launch
  then Effect.Ignore
  else (
    let launch = Embedded_launch.create () in
    let current () = Embedded_launch.is_current launch t.embedded_launch in
    let review_current () = current_form t form && Setup.current_review form reviewed in
    t.embedded_launch <- Some launch;
    Setup.set_busy form true;
    publish t;
    let finish result =
      let settle joined =
        t.embedded_launch <- None;
        Option.iter joined ~f:(retire_embedded_host t);
        (match result with
         | Ok () -> ()
         | Error error ->
           let detail = format_error error in
           if review_current ()
           then (
             Setup.set_error form detail;
             Setup.set_busy form false);
           if
             Option.is_some (local_selection t.route)
             || (Route.equal t.route Library
                 && Option.is_none (rollup_view t)
                 &&
                 match Library_hosts.selection t.library_hosts with
                 | This_mac -> true
                 | Named _ -> false)
           then
             t.notice
             <- Some
                  ( { title = "Local runtime unavailable"; detail; tone = Danger }
                  , Retry_selection ));
        publish t
      in
      match Embedded_launch.complete launch ~current:t.embedded_launch ~host:t.host with
      | Superseded -> ()
      | Startup_failed -> settle None
      | Runtime_joined host -> settle (Some host)
    in
    let refused () = runtime_failure "The local runtime could not be opened." in
    (match
       Scope.start
         (App.scope t.app)
         ~f:(fun () ->
           Local_host.run_scoped
             ~scope:(App.scope t.app)
             ~env:t.env
             t.local_startup
             source
             ~on_open:(fun host ->
               if current ()
               then (
                 t.host <- Some host;
                 (match Library_hosts.selection t.library_hosts with
                  | This_mac when Option.is_some (rollup_view t) ->
                    sync_rollup t;
                    if Route.equal t.route Library then rollup_sidebar t
                  | This_mac ->
                    let restore =
                      Option.bind (Library_browser.restore_error t.library) ~f:(fun _ ->
                        Library_browser.snapshot t.library)
                    in
                    show_local_library ?restore t host
                  | Named _ -> ());
                 if review_current ()
                 then (
                   match name with
                   | Some name ->
                     Effect.Expert.handle (create_with_host t form reviewed ~name host)
                   | None ->
                     t.form <- None;
                     publish t;
                     let target = Recovery.local_target t.recovery ~route:t.route in
                     Option.iter target ~f:(fun target ->
                       Effect.Expert.handle
                         (restore_local t host target ~navigate:(Setup.navigate form))))
                 else publish t)))
         ~on_result:(fun result ->
           finish (Result.join (Result.map_error result ~f:(fun _ -> refused ())));
           Effect.Ignore)
     with
     | Ok _ -> ()
     | Error _ -> finish (Error (refused ())));
    Effect.Ignore)
;;

let navigate_from_form t form route =
  let open Effect.Let_syntax in
  let%bind () =
    Effect.of_thunk (fun () ->
      if current_form t form then t.form <- None;
      publish t)
  in
  Setup.navigate form route
;;

let refuse_form ?(creation_changed = fun () -> false) t form error =
  Effect.of_thunk (fun () ->
    if current_form t form
    then (
      Setup.set_busy form false;
      if creation_changed ()
      then Setup.finish_creation form
      else Setup.set_error form (format_error error);
      publish t))
;;

let create_named t form reviewed ~window (named : Setup.named_catalog) ~name =
  let still_selected () = named.still_selected () && Setup.current_review form reviewed in
  Option.iter (Setup.reviewed_catalog reviewed) ~f:(fun (chooser, review) ->
    Setup.set_busy form true;
    publish t;
    run
      t
      ~f:(fun () ->
        let open Result.Let_syntax in
        let%bind selection = Library_chooser.selection chooser review in
        Library_service.Selection.admission selection)
      ~deliver:(fun result ->
        if not (still_selected ())
        then (
          if current_form t form
          then (
            Setup.set_busy form false;
            publish t);
          Effect.Ignore)
        else (
          Setup.set_busy form false;
          match result with
          | Ok
              (Ok
                 { approval = Named profile
                 ; server_id
                 ; principal_id
                 ; authentication_kind
                 ; subject = New_session { prompt; workspace }
                 }) ->
            let creation_changed = ref false in
            activate_named_observing_creation
              ~on_creation_changed:(fun () -> creation_changed := true)
              t
              ~window
              ~profile
              ~server_id
              ~principal_id
              ~authentication_kind
              ~subject:(New_session { prompt; workspace; name = Some name })
              ~still_selected
              ~navigate:(navigate_from_form t form)
              ~failed:(refuse_form ~creation_changed:(fun () -> !creation_changed) t form)
          | Ok (Error error) -> refuse_form t form error
          | Ok (Ok _) | Error _ ->
            refuse_form
              t
              form
              (runtime_failure "Could not verify the chosen agent and workspace."))));
  Effect.Ignore
;;

let submit_form t ~window reviewed raw_name =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match t.form with
       | Some form
         when Windows.is_current t.windows window
              && Setup.current_review form reviewed
              && Setup.selection_available form
              && not (Setup.busy form || t.selecting) ->
         let proceed_local name =
           match t.host with
           | Some host ->
             (match name with
              | Some name -> create_with_host t form reviewed ~name host
              | None -> dismiss_form t form)
           | None ->
             (match Setup.source form ~env:t.env with
              | Some (Ok source) -> connect_and_create t form reviewed ~name source
              | Some (Error message) ->
                Setup.set_error form message;
                publish t;
                Effect.Ignore
              | None -> Effect.Ignore)
         in
         let with_name use =
           let name = String.strip raw_name in
           if
             String.is_empty name
             || String.Utf8.length_in_uchars (String.Utf8.of_string name) > 100
           then (
             Setup.set_error form "Enter a session name of up to 100 characters.";
             publish t;
             Effect.Ignore)
           else use name
         in
         (match Setup.intent form, Setup.named_catalog form with
          | Connect, _ -> proceed_local None
          | Create, Some named when named.still_selected () ->
            if named_creation_pending t ~profile:named.profile
            then (
              let creation_changed = ref false in
              check_named_creation_observing_conflict
                t
                ~window
                ~profile:named.profile
                ~still_selected:named.still_selected
                ~navigate:(navigate_from_form t form)
                ~failed:
                  (refuse_form ~creation_changed:(fun () -> !creation_changed) t form)
                ~on_creation_changed:(fun () -> creation_changed := true))
            else with_name (fun name -> create_named t form reviewed ~window named ~name)
          | Create, Some _ -> Effect.Ignore
          | Create, None ->
            (match t.host, t.pending_creation with
             | Some host, Some pending -> check_creation t form host pending
             | _, Some _ -> Effect.Ignore
             | _, None -> with_name (fun name -> proceed_local (Some name))))
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let visit t ~window (arrival : Workbench.Visit.t) ~open_library_scope =
  let open Effect.Let_syntax in
  let route = arrival.route in
  let%bind transition =
    Effect.of_thunk (fun () ->
      if not (Windows.is_current t.windows window)
      then None
      else (
        let transition =
          Library_history.visit t.library_history arrival ~capture:(fun () ->
            match rollup_view t with
            | Some view -> Some (Rollup (view, Rollup.snapshot (rollup t) view))
            | None ->
              Option.map (Library_browser.snapshot t.library) ~f:(fun snapshot ->
                Single (snapshot, Library_hosts.has_explicit_selection t.library_hosts)))
        in
        Library_browser.set_scope_navigation t.library (fun apply ->
          if Windows.is_current t.windows window
          then
            Library_history.change_scope t.library_history ~enter:open_library_scope apply);
        let scope_change =
          match transition with
          | Change_scope _ -> true
          | Open | Restore _ -> false
        in
        let changes_view =
          match transition with
          | Open -> not (Route.equal t.route route)
          | Restore _ | Change_scope _ -> true
        in
        if changes_view
        then (
          Workspace_switch.retire t.workspace_switch;
          if Route.equal t.route Library
          then (
            Library_organizer.hide (organizer t);
            if not scope_change
            then (
              stop_library_observation t;
              Library_browser.hide t.library;
              Rollup.leave (rollup t)));
          retire_chooser t;
          t.search_target
          <- Option.filter t.search_target ~f:(fun (target, _) ->
               Route.equal route target);
          t.attention_target
          <- Option.filter t.attention_target ~f:(fun (target, _, _) ->
               Route.equal route target);
          t.run_target
          <- Option.filter t.run_target ~f:(fun (target, _) -> Route.equal route target);
          if not scope_change then retire_view t;
          t.route <- route;
          Option.iter
            (Recovery.visit t.recovery route ~selection:(checkpoint_selection t))
            ~f:(remember_checkpoint t);
          if not (Route.equal route Library)
          then (
            t.requested_attention <- None;
            t.requested_catalog <- None;
            Desktop_sidebar.cancel_collection t.sidebar);
          Pool.Selection.invalidate t.route_epoch;
          t.notice <- None);
        (match transition with
         | Open -> ()
         | Restore previous ->
           t.requested_catalog <- None;
           Desktop_sidebar.cancel_collection t.sidebar;
           restore_library t previous
         | Change_scope apply -> apply ());
        publish t;
        Some transition))
  in
  match transition with
  | None -> Effect.Ignore
  | Some transition ->
    let%bind () = visit_studio t route in
    (match route, transition with
     | (Workbench.Route.Conversation _ | Selected_conversation _), _ ->
       select_current t ~window
     | Library, (Change_scope _ | Restore _) -> Effect.Ignore
     | Library, Open ->
       let attention =
         Option.exists t.requested_attention ~f:(Windows.is_current t.windows)
       in
       t.requested_attention <- None;
       let requested =
         Option.filter t.requested_catalog ~f:(fun request ->
           Windows.is_current t.windows request.window && request.still_current ())
       in
       t.requested_catalog <- None;
       (match requested, Desktop_sidebar.take_collection t.sidebar with
        | Some request, _ ->
          let%bind () =
            select_catalog
              ?search:request.search
              ?workspace:request.workspace
              ~still_current:request.still_current
              t
              request.target
          in
          Effect.of_thunk (fun () -> refresh_library_hosts t)
        | None, None ->
          Effect.of_thunk (fun () ->
            if attention then show_rollup t Attention else show_library t)
        | None, Some (selection, from, id) ->
          let%bind () = select_catalog t selection in
          Effect.of_thunk (fun () ->
            if Windows.is_current t.windows window && Route.equal t.route Library
            then Library_browser.open_collection t.library ~from id))
     | (Runtime_hosts | Studio _), _ -> Effect.Ignore)
;;

let has_owned_work t =
  (t.selecting && not t.borrowing)
  || host_opening t
  || Option.is_some t.pending_creation
  || Pool.exists t.owned ~origin:local_origin ~f:Conversation.may_own_work
;;

let has_unresolved_operator_request t =
  Borrowed.has_creation_custody t.borrowed
  || Pool.exists_any t.owned ~f:Conversation.has_unresolved_operator_request
;;

let quit_consequences t =
  { Quit.Consequences.local_work = has_owned_work t
  ; local_turn = Pool.exists t.owned ~origin:local_origin ~f:Conversation.has_active_turn
  ; session_request = has_unresolved_operator_request t
  ; library_change = Library_organizer.in_flight (organizer t)
  }
;;

module Studio_drafts = Desktop_studio.Documents.Draft_review

let inspect_quit t =
  let open Effect.Let_syntax in
  let%bind conversation = Quit.prepare_conversation (mounted t) in
  match conversation with
  | Error message -> Effect.return (Error message)
  | Ok () -> Studio_drafts.prepare (Desktop_studio.documents t.studio) ~keep:false
;;

let has_quit_drafts t documents =
  Drafts.requires_quit_review t.drafts
  || Studio_draft_quit.requires_review
       documents
       ~edits:(Desktop_studio.file_edits t.studio)
;;

let quit_requires_review t =
  let open Effect.Let_syntax in
  let%map inspected = inspect_quit t in
  match inspected with
  | Error _ -> true
  | Ok documents ->
    has_quit_drafts t documents || not (Quit.Consequences.empty (quit_consequences t))
;;

let prepare_quit t =
  let open Effect.Let_syntax in
  let route = Pool.Selection.capture t.route_epoch in
  let%bind inspected = inspect_quit t in
  let%map drafts =
    match inspected with
    | Error message -> Effect.return (Quit.Unavailable message)
    | Ok documents when has_quit_drafts t documents ->
      let mount = mounted t in
      Quit.review_drafts
        t.draft_checkpoint
        ~scope:(App.scope t.app)
        ~documents
        ~drafts:t.drafts
        ~studio:t.studio
        ~still_current:(fun () ->
          Pool.Selection.is_current t.route_epoch route
          && Option.equal phys_equal mount (mounted t))
    | Ok _ -> Effect.return Quit.No_drafts
  in
  { Quit.consequences = quit_consequences t; drafts }
;;

let confirm_quit t review details choice =
  Windows.confirm_quit
    t.windows
    review
    ~refresh:(fun () -> prepare_quit t)
    ~commit:(fun ~still_current ->
      let still_current () =
        still_current ()
        && Quit.Consequences.covers
             details.Quit.consequences
             ~current:(quit_consequences t)
      in
      let open Effect.Let_syntax in
      let%bind () = Quit.flush_route t.route_writer ~scope:(App.scope t.app) in
      if not (still_current ())
      then Effect.return (Error Quit.draft_changed)
      else (
        match choice with
        | Some (store_review, choice) ->
          Quit.commit_drafts
            t.draft_checkpoint
            ~review:store_review
            ~scope:(App.scope t.app)
            ~drafts:t.drafts
            ~studio:t.studio
            ~mounted:(fun () -> mounted t)
            choice
            ~still_current
        | None ->
          let%map inspected = inspect_quit t in
          Result.bind inspected ~f:(fun documents ->
            let current () =
              still_current ()
              && Studio_drafts.still_current documents
              && not (has_quit_drafts t documents)
            in
            if current () then Ok current else Error Quit.draft_changed)))
;;

type quit_actions =
  | Stop_review
  | Confirm_quit of Workbench.action
  | Choose_drafts of
      { keep : Workbench.action
      ; discard : Workbench.action
      }

type quit_confirmation =
  { key : Gpuio.Key.t
  ; title : string
  ; description : string
  ; error : string option
  ; working : bool
  ; keep_open : Workbench.action
  ; actions : quit_actions
  }

let quit_confirmation t =
  Option.map (Windows.review t.windows) ~f:(fun (review, details, status) ->
    let title, description = Quit.describe details in
    let error, working =
      match status with
      | Ready error ->
        let unavailable =
          match details.drafts with
          | Unavailable message -> Some message
          | No_drafts | Drafts _ -> None
        in
        Option.first_some unavailable error, false
      | Working -> None, true
    in
    let confirm choice = confirm_quit t review details choice in
    let actions =
      match details.drafts with
      | Unavailable _ -> Stop_review
      | Drafts store_review ->
        Choose_drafts
          { keep = confirm (Some (store_review, Keep))
          ; discard = confirm (Some (store_review, Discard))
          }
      | No_drafts -> Confirm_quit (confirm None)
    in
    { key = Windows.review_key review
    ; title
    ; description
    ; error
    ; working
    ; keep_open = Windows.keep_open t.windows review
    ; actions
    })
;;

let close_window t = Windows.close_window t.windows

let request_quit t ~reveal =
  Windows.request_quit
    t.windows
    ~reveal
    ~prepare:(fun () -> quit_requires_review t)
    ~review:(fun () -> prepare_quit t)
    ~finish:(fun () ->
      let open Effect.Let_syntax in
      let%bind () = Quit.flush_route t.route_writer ~scope:(App.scope t.app) in
      quit_requires_review t)
    ~changed:(fun () -> publish t)
;;
