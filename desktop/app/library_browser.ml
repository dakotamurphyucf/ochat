open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module Service = Library_service
module Pages = Library_pages
module Effect = Bonsai.Effect
module Scope = Gpuio_eio.Scope
module View_id = Unique_id.Int ()

type filter = Library_history_view.filter =
  | All
  | Running
  | Needs_input
  | Archived
[@@deriving equal]

type group = Library_history_view.group =
  | Sessions
  | Project of P.Id.Project.t
  | Collection of P.Id.Collection.t
[@@deriving equal]

type hit =
  { hit : P.Search_hit.t
  ; context : P.Search_navigation.Entry.t list
  ; anchor : P.History.Window_request.anchor
  }

type activation =
  { admission : Service.Selection.admission
  ; still_selected : unit -> bool
  ; failed : P.Error.t -> Workbench.action
  }

type results =
  | Sessions_page
  | Search_page

type group_list =
  | Projects
  | Collections
  | Workspaces

type search_handoff =
  { from : Library_service.Scope.t
  ; workspace : P.Id.Workspace_definition.t option
  ; term : P.Search_term.t
  }

type legacy_labels =
  { workspace_name : string
  ; agent_name : string
  }

type presentation =
  { filter : filter
  ; group : group
  ; group_title : string
  ; term : string
  ; results : results
  ; sessions : P.Session_catalog.t Pages.state
  ; hits : P.Search_hit.t Pages.state
  ; name_restart : bool
  ; name_previous : bool
  ; name_next : bool
  ; context : hit option
  ; notice : P.Error.t option
  ; page_number : int
  ; restart : bool
  ; previous : bool
  ; next : bool
  ; projects : P.Organization_group.Project.t Pages.state
  ; collections : P.Organization_group.Collection.t Pages.state
  ; workspaces : P.Workspace.t Service.Offered.t Pages.state
  ; prompts : P.Prompt.t Service.Offered.t Pages.state
  ; workspace : (P.Id.Workspace_definition.t * string) option
  ; legacy_labels : legacy_labels option
  }

type snapshot = Library_history_view.t

let snapshot_approval (snapshot : snapshot) = snapshot.authority.approval

type view_scope =
  { mutable id : View_id.t
  ; authority : Service.Scope.t
  ; live : bool ref
  ; app_scope : Scope.t
  ; label : string
  ; local : bool
  ; legacy_labels : legacy_labels option
  ; changed : unit -> unit
  ; mutable filter : filter
  ; mutable group : group
  ; mutable group_title : string
  ; mutable term : string
  ; mutable search : Service.Search.t option
  ; mutable sessions : P.Session_catalog.t Pages.t
  ; mutable hits : P.Search_hit.t Pages.t
  ; projects : P.Organization_group.Project.t Pages.t
  ; collections : P.Organization_group.Collection.t Pages.t
  ; workspaces : P.Workspace.t Service.Offered.t Pages.t
  ; prompts : P.Prompt.t Service.Offered.t Pages.t
  ; mutable workspace : (P.Id.Workspace_definition.t * string) option
  ; mutable context : hit option
  ; mutable context_request : unit ref
  ; mutable view_request : unit ref
  ; mutable visible : bool
  ; mutable presented : bool
  ; mutable notice : P.Error.t option
  ; mutable restoration : snapshot option
  }

type purpose =
  | Library
  | Sidebar

type t =
  { purpose : purpose
  ; mutable scope : view_scope option
  ; mutable change_scope : (unit -> unit) -> unit
  ; mutable restore_error : (snapshot * P.Error.t) option
  }

let create_for purpose =
  { purpose; scope = None; change_scope = (fun apply -> apply ()); restore_error = None }
;;

let create () = create_for Library
let create_sidebar () = create_for Sidebar
let set_scope_navigation t change_scope = t.change_scope <- change_scope
let navigate_scope t apply = t.change_scope apply

let snapshot_scope (s : view_scope) =
  Library_history_view.create
    ~authority:(Service.Scope.identity s.authority)
    ~filter:s.filter
    ~group:s.group
    ~workspace:(Option.map s.workspace ~f:fst)
    ~term:s.term
    ~sessions:(Pages.position s.sessions)
    ~hits:(Pages.position s.hits)
;;

let workspace_label ~legacy (workspace : P.Workspace.t) =
  if String.equal workspace.name "embedded.workspace"
  then
    Option.value_map legacy ~default:workspace.name ~f:(fun labels ->
      labels.workspace_name)
  else workspace.name
;;

let snapshot t =
  match t.scope with
  | None -> Option.map t.restore_error ~f:fst
  | Some scope ->
    Some
      (Option.value_or_thunk scope.restoration ~default:(fun () -> snapshot_scope scope))
;;

let clear t =
  Option.iter t.scope ~f:(fun s -> s.live := false);
  t.scope <- None;
  t.restore_error <- None
;;

let unavailable_restore t snapshot error =
  clear t;
  t.restore_error <- Some (snapshot, error)
;;

let restore_error t = Option.map t.restore_error ~f:snd

let retire_context s =
  s.context_request <- ref ();
  s.context <- None
;;

let fence s error =
  if s.presented && Option.is_none s.restoration
  then s.restoration <- Some (snapshot_scope s);
  Pages.fence s.sessions error;
  Pages.fence s.hits error;
  Pages.fence s.projects error;
  Pages.fence s.collections error;
  Pages.fence s.workspaces error;
  Pages.fence s.prompts error;
  s.workspace <- None;
  s.group <- Sessions;
  s.group_title <- "Sessions";
  s.presented <- true;
  retire_context s;
  s.notice <- Some error;
  s.changed ()
;;

let deny t error =
  Option.iter t.scope ~f:(fun s ->
    s.live := false;
    fence s error)
;;

let fence_retired_authority t =
  Option.iter t.scope ~f:(fun s ->
    if !(s.live) && not (Service.Scope.is_current s.authority)
    then
      deny
        t
        (P.Error.create
           Interrupted
           ~message:"Reconnect to refresh this catalog."
           ~retryable:true
           ()))
;;

let run s ~f ~deliver =
  let admission = s.view_request in
  let current () = s.visible && phys_equal admission s.view_request in
  let on_result result =
    Effect.of_thunk (fun () ->
      if current ()
      then (
        let apply () =
          if current ()
          then (
            match
              Service.Scope.publish s.authority (fun () ->
                if current ()
                then (
                  let result =
                    Result.join
                      (Result.map_error result ~f:(fun _ ->
                         P.Error.create
                           Internal_error
                           ~message:"The runtime request could not finish."
                           ~retryable:true
                           ()))
                  in
                  deliver result))
            with
            | Ok () -> ()
            | Error error when current () && Service.Scope.is_current s.authority ->
              fence s error
            | Error _ -> ())
        in
        match Scope.start s.app_scope ~f:apply ~on_result:(fun _ -> Effect.Ignore) with
        | Ok _ -> ()
        | Error _ ->
          fence
            s
            (P.Error.create
               Interrupted
               ~message:"The app is closing."
               ~retryable:false
               ())))
  in
  match Scope.start s.app_scope ~f ~on_result with
  | Ok _ -> ()
  | Error _ ->
    fence
      s
      (P.Error.create Interrupted ~message:"The app is closing." ~retryable:false ())
;;

let load s pages direction ~read =
  if s.visible
  then
    Option.iter (Pages.open_page pages direction) ~f:(fun request ->
      s.changed ();
      run
        s
        ~f:(fun () -> read (Pages.cursor request))
        ~deliver:(fun result -> if Pages.finish pages request result then s.changed ()))
;;

let base_query s =
  let project, collection_all_of =
    match s.group with
    | Sessions -> P.Session_organization.Query.Project.Any, []
    | Project id -> Project id, []
    | Collection id -> Any, [ id ]
  in
  let organization =
    match P.Session_organization.Query.create ~project ~collection_all_of with
    | Ok organization -> organization
    | Error _ -> assert false
  in
  let archive =
    match s.filter with
    | All | Running | Needs_input -> P.Session_catalog_query.Archive_filter.Active
    | Archived -> Archived
  in
  Service.catalog_query
    ~organization
    ~workspace_id:(Option.map s.workspace ~f:fst)
    ~archive
;;

let require_filter_grant filter authority =
  match filter with
  | Needs_input -> Service.Catalog_activity.require_security authority
  | All | Running | Archived -> Ok ()
;;

let matching filter authority admission session =
  let activity = Service.Catalog_activity.for_scope authority session in
  match filter with
  | All | Archived -> true
  | Running -> Service.Catalog_activity.is_running activity
  | Needs_input ->
    P.Session_lifecycle.Result.Admission.equal admission Automatic
    && Option.is_some (Service.Catalog_activity.pending activity)
;;

let load_sessions s direction =
  let base = base_query s in
  let filter = s.filter in
  let term = s.term in
  load s s.sessions direction ~read:(fun cursor ->
    let open Result.Let_syntax in
    let query = { base with page = { base.page with cursor } } in
    let%bind () = require_filter_grant filter s.authority in
    let%map page = Service.sessions s.authority query in
    { page with
      items =
        List.filter page.items ~f:(fun row ->
          matching filter s.authority row.admission row.session
          && Service.matches_name_or_tag row ~term)
    })
;;

let load_results s direction =
  s.context_request <- ref ();
  s.context <- None;
  s.notice <- None;
  match s.search with
  | Some search ->
    let filter = s.filter in
    load s s.hits direction ~read:(fun cursor ->
      let open Result.Let_syntax in
      let%bind () = require_filter_grant filter s.authority in
      let%bind page = Service.Search.page search cursor in
      let hits = P.Search_page.hits page in
      let%map items =
        match filter with
        | All | Archived -> Ok hits
        | Running | Needs_input ->
          let module Lifecycle = P.Session_lifecycle in
          List.map hits ~f:(fun hit ->
            let%map session, lifecycle =
              Service.session_status s.authority (P.Search_hit.session hit)
            in
            Option.some_if
              (Int.equal session.generation (P.Search_hit.generation hit)
               && Lifecycle.Result.Status.equal
                    (Lifecycle.Observation.status lifecycle)
                    Active
               && matching
                    filter
                    s.authority
                    (Lifecycle.Observation.admission lifecycle)
                    session)
              hit)
          |> Result.all
          |> Result.map ~f:List.filter_opt
      in
      { P.Page.items; next_cursor = P.Search_page.next_cursor page })
  | None -> load_sessions s direction
;;

let group_page cursor = { P.Page.Request.limit = 12; cursor }

let load_projects s direction =
  load s s.projects direction ~read:(fun cursor ->
    Service.projects s.authority (group_page cursor))
;;

let load_collections s direction =
  load s s.collections direction ~read:(fun cursor ->
    Service.collections s.authority (group_page cursor))
;;

let load_workspaces s direction =
  load s s.workspaces direction ~read:(fun cursor ->
    Service.workspaces s.authority (group_page cursor))
;;

let load_prompt_names s direction =
  load s s.prompts direction ~read:(fun cursor ->
    Service.prompts s.authority { P.Page.Request.limit = 24; cursor })
;;

let load_initial t s direction =
  load_results s direction;
  if Option.is_some s.search then load_sessions s direction;
  load_collections s First;
  match t.purpose with
  | Sidebar -> ()
  | Library ->
    load_projects s First;
    load_workspaces s First;
    load_prompt_names s First
;;

let configure_search s =
  if String.is_empty s.term
  then Ok None
  else
    let open Result.Let_syntax in
    let%bind term = P.Search_term.create s.term in
    let%map search = Service.Search.create s.authority (base_query s) ~term in
    Some search
;;

let restore t (s : view_scope) (snapshot : snapshot) =
  s.presented <- false;
  s.restoration <- Some snapshot;
  s.changed ();
  run
    s
    ~f:(fun () -> Library_history_view.recheck snapshot ~authority:s.authority)
    ~deliver:(function
      | Error error ->
        s.live := false;
        fence
          s
          { error with message = "Could not restore this Library view. " ^ error.message }
      | Ok (workspace, title) ->
        s.workspace
        <- Option.map workspace ~f:(fun row ->
             row.id, workspace_label ~legacy:s.legacy_labels row);
        s.group <- snapshot.group;
        s.group_title <- title;
        s.filter <- snapshot.filter;
        s.term <- snapshot.term;
        s.sessions <- Pages.create ~position:snapshot.sessions ();
        s.hits <- Pages.create ~position:snapshot.hits ();
        (match configure_search s with
         | Error error -> fence s error
         | Ok search ->
           s.search <- search;
           s.presented <- true;
           s.restoration <- None;
           load_initial t s Refresh))
;;

let select_host
      ?search
      ?restore:previous
      ?workspace
      t
      ~app_scope
      ~label
      ~local
      ~legacy_labels
      ~authority
      ~changed
  =
  clear t;
  let live = ref true in
  let authority = authority ~current:(fun () -> !live) in
  let scope =
    { id = View_id.create ()
    ; authority
    ; live
    ; app_scope
    ; label
    ; local
    ; legacy_labels
    ; changed
    ; filter = All
    ; group = Sessions
    ; group_title = "Sessions"
    ; term = ""
    ; search = None
    ; sessions = Pages.create ()
    ; hits = Pages.create ()
    ; projects = Pages.create ()
    ; collections = Pages.create ()
    ; workspaces = Pages.create ()
    ; prompts = Pages.create ()
    ; workspace = None
    ; context = None
    ; context_request = ref ()
    ; view_request = ref ()
    ; visible = true
    ; presented = true
    ; notice = None
    ; restoration = None
    }
  in
  t.scope <- Some scope;
  match previous with
  | Some previous -> restore t scope previous
  | None when Option.is_none search && Option.is_some workspace ->
    scope.presented <- false;
    let id = Option.value_exn workspace in
    run
      scope
      ~f:(fun () -> Service.workspace authority id)
      ~deliver:(function
        | Error error -> fence scope error
        | Ok workspace ->
          (match Service.Offered.row workspace with
           | Some workspace when P.Id.Workspace_definition.equal id workspace.id ->
             scope.workspace <- Some (id, workspace_label ~legacy:legacy_labels workspace);
             scope.presented <- true;
             load_initial t scope First
           | _ -> fence scope (P.Error.invalid_request "The workspace selection changed.")))
  | None ->
    let initial_search =
      match search with
      | None -> Ok None
      | Some handoff when not (Service.Scope.same_approval handoff.from authority) ->
        Error (P.Error.invalid_request "The original search runtime changed.")
      | Some handoff ->
        scope.workspace
        <- Option.map handoff.workspace ~f:(fun id ->
             id, P.Id.Workspace_definition.to_string id);
        scope.term <- P.Search_term.text handoff.term;
        configure_search scope
    in
    (match initial_search with
     | Error error -> deny t error
     | Ok initial ->
       scope.search <- initial;
       load_initial t scope First)
;;

let refresh t =
  Option.iter t.scope ~f:(fun s ->
    if Option.is_none s.search then load_results s Refresh;
    load_collections s Refresh;
    match t.purpose with
    | Sidebar -> ()
    | Library ->
      load_projects s Refresh;
      load_workspaces s Refresh;
      load_prompt_names s Refresh)
;;

let hide t =
  Option.iter t.scope ~f:(fun s ->
    s.visible <- false;
    s.view_request <- ref ();
    retire_context s;
    Pages.retire s.sessions;
    Pages.retire s.hits;
    Pages.retire s.projects;
    Pages.retire s.collections;
    Pages.retire s.workspaces;
    Pages.retire s.prompts)
;;

let show t =
  Option.iter t.scope ~f:(fun s ->
    s.visible <- true;
    if not !(s.live)
    then s.changed ()
    else if s.local
    then refresh t
    else (
      (* Keep hidden route state for Back, but restore its contents only when
         the actual named account and the saved approval are both current. *)
      s.presented <- false;
      s.changed ();
      run
        s
        ~f:(fun () -> Service.Scope.read s.authority (fun _ -> Ok ()))
        ~deliver:(function
          | Ok () ->
            s.presented <- true;
            s.changed ();
            refresh t
          | Error error -> fence s error)))
;;

let host t =
  Option.map t.scope ~f:(fun s ->
    let label = if s.local || !(s.live) then s.label else "Runtime unavailable" in
    label, s.local, Service.Scope.server_id s.authority)
;;

let verified_host t =
  Option.bind t.scope ~f:(fun s ->
    Option.some_if
      (s.visible && s.presented && Service.Scope.is_verified s.authority)
      s.label)
;;

let authority t = Option.map t.scope ~f:(fun s -> s.authority)

let id t =
  Option.bind t.scope ~f:(fun s ->
    Option.some_if (s.visible && s.presented && !(s.live)) s.id)
;;

let launcher_catalog t =
  Option.bind t.scope ~f:(fun s ->
    let filter, group, workspace = s.filter, s.group, Option.map s.workspace ~f:fst in
    let current () =
      !(s.live)
      && s.visible
      && s.presented
      && equal_filter filter s.filter
      && equal_group group s.group
      && Option.equal
           P.Id.Workspace_definition.equal
           workspace
           (Option.map s.workspace ~f:fst)
    in
    Option.some_if
      (current ()
       && Service.Scope.is_verified s.authority
       && Result.is_ok (require_filter_grant filter s.authority))
      (Service.Scope.restrict s.authority ~current, base_query s))
;;

let view t =
  Option.map t.scope ~f:(fun s ->
    let exposed value fallback = if s.presented then value else fallback in
    let page pages = exposed (Pages.state pages) Pages.Unloaded in
    let project pages =
      ( exposed (Pages.number pages) 1
      , exposed (Pages.can_restart pages) false
      , exposed (Pages.can_previous pages) false
      , exposed (Pages.can_next pages) false )
    in
    let results, (page_number, restart, previous, next) =
      if Option.is_some s.search
      then Search_page, project s.hits
      else Sessions_page, project s.sessions
    in
    let group_title =
      match s.group with
      | Sessions -> s.group_title
      | Project id ->
        (match Pages.state s.projects with
         | Ready page ->
           List.find_map page.items ~f:(fun row ->
             Option.some_if
               (P.Id.Project.equal row.P.Organization_group.Project.id id)
               (P.Organization_group.Name.to_string row.name))
           |> Option.value ~default:s.group_title
         | _ -> s.group_title)
      | Collection id ->
        (match Pages.state s.collections with
         | Ready page ->
           List.find_map page.items ~f:(fun row ->
             Option.some_if
               (P.Id.Collection.equal row.P.Organization_group.Collection.id id)
               (P.Organization_group.Name.to_string row.name))
           |> Option.value ~default:s.group_title
         | _ -> s.group_title)
    in
    { filter = exposed s.filter All
    ; group = exposed s.group Sessions
    ; group_title = exposed group_title "Sessions"
    ; term = exposed s.term ""
    ; results
    ; sessions = page s.sessions
    ; hits = page s.hits
    ; name_restart = exposed (Pages.can_restart s.sessions) false
    ; name_previous = exposed (Pages.can_previous s.sessions) false
    ; name_next = exposed (Pages.can_next s.sessions) false
    ; context = exposed s.context None
    ; notice = exposed s.notice None
    ; page_number
    ; restart
    ; previous
    ; next
    ; projects = page s.projects
    ; collections = page s.collections
    ; workspaces = page s.workspaces
    ; prompts = page s.prompts
    ; workspace = exposed s.workspace None
    ; legacy_labels = exposed s.legacy_labels None
    })
;;

let change t action =
  Effect.of_thunk (fun () ->
    Option.iter t.scope ~f:(fun s ->
      if !(s.live) && s.visible && s.presented then action s))
;;

let restart s =
  retire_context s;
  s.notice <- None;
  s.sessions <- Pages.create ();
  s.hits <- Pages.create ();
  s.search <- configure_search s |> Result.ok |> Option.join;
  load_results s First;
  if Option.is_some s.search then load_sessions s First
;;

let organizer_committed t ~authority ~deleted =
  Option.iter t.scope ~f:(fun s ->
    if Service.Scope.same_approval authority s.authority
    then (
      if Option.exists deleted ~f:(equal_group s.group)
      then (
        s.group <- Sessions;
        s.group_title <- "Sessions";
        restart s);
      refresh t))
;;

let session_removed t ~authority expected =
  let module E = P.Session_lifecycle.Expected in
  let reference = E.reference expected in
  let id = P.Session_ref.session_id reference in
  Option.iter t.scope ~f:(fun s ->
    if
      Service.Scope.same_approval authority s.authority
      && P.Id.Server.equal
           (Service.Scope.server_id s.authority)
           (P.Session_ref.server_id reference)
    then (
      Pages.remove_committed s.sessions ~matches:(fun (row : P.Session_catalog.t) ->
        P.Id.Session.equal id row.session.id
        && Int.equal row.session.generation (E.generation expected));
      Pages.remove_committed s.hits ~matches:(fun hit ->
        P.Session_ref.equal reference (P.Search_hit.session hit));
      load_results s Refresh;
      if Option.is_some s.search then load_sessions s Refresh))
;;

let filter t filter =
  change t (fun s ->
    if not (equal_filter s.filter filter)
    then (
      s.filter <- filter;
      restart s))
;;

let group t ~authority group ~title =
  change t (fun s ->
    if phys_equal authority s.authority && not (equal_group s.group group)
    then
      t.change_scope (fun () ->
        if Option.exists t.scope ~f:(phys_equal s) && !(s.live) && s.visible
        then (
          s.group <- group;
          s.group_title <- title;
          restart s)))
;;

let open_collection t ~from id =
  Option.iter t.scope ~f:(fun s ->
    if !(s.live) && s.visible && Service.Scope.same_approval from s.authority
    then (
      retire_context s;
      let request = s.context_request in
      run
        s
        ~f:(fun () ->
          Service.Scope.read s.authority (fun connection ->
            Agent_client.Admin.get_collection
              connection
              { host_id = Service.Scope.server_id s.authority; id }))
        ~deliver:(fun result ->
          if phys_equal request s.context_request
          then (
            match result with
            | Ok row when P.Id.Collection.equal id row.id ->
              s.group <- Collection id;
              s.group_title <- P.Organization_group.Name.to_string row.name;
              s.workspace <- None;
              s.term <- "";
              s.filter <- All;
              restart s
            | Error error ->
              s.notice <- Some error;
              s.changed ()
            | Ok _ -> fence s (P.Error.invalid_request "The selected collection changed.")))))
;;

let search t ~id raw =
  change t (fun s ->
    if View_id.equal id s.id
    then (
      let raw = String.strip raw in
      let result =
        if String.is_empty raw
        then Ok ()
        else Result.map (P.Search_term.create raw) ~f:ignore
      in
      match result with
      | Error error ->
        s.notice <- Some error;
        s.changed ()
      | Ok () ->
        s.term <- raw;
        restart s))
;;

let move t direction = change t (fun s -> load_results s direction)
let move_names t direction = change t (fun s -> load_sessions s direction)
let move_projects t direction = change t (fun s -> load_projects s direction)
let move_collections t direction = change t (fun s -> load_collections s direction)
let move_workspaces t direction = change t (fun s -> load_workspaces s direction)

let workspace t ~authority workspace =
  change t (fun s ->
    let same_workspace =
      Option.equal
        P.Id.Workspace_definition.equal
        (Option.map s.workspace ~f:fst)
        (Option.map workspace ~f:fst)
    in
    let at_start =
      equal_group s.group Sessions
      && equal_filter s.filter All
      && String.is_empty s.term
      && Int.equal (Pages.number s.sessions) 1
    in
    if phys_equal authority s.authority && not (same_workspace && at_start)
    then
      t.change_scope (fun () ->
        if Option.exists t.scope ~f:(phys_equal s) && !(s.live) && s.visible
        then (
          s.workspace <- workspace;
          s.group <- Sessions;
          s.group_title <- "Sessions";
          s.filter <- All;
          s.term <- "";
          s.id <- View_id.create ();
          restart s)))
;;

let group_paging t kind =
  Option.value_map t.scope ~default:(false, false, false) ~f:(fun s ->
    let state pages =
      Pages.can_restart pages, Pages.can_previous pages, Pages.can_next pages
    in
    match kind with
    | Projects -> state s.projects
    | Collections -> state s.collections
    | Workspaces -> state s.workspaces)
;;

let with_hit t hit ~receive =
  change t (fun s ->
    Option.iter s.search ~f:(fun query ->
      let admission = ref () in
      s.context_request <- admission;
      s.context <- None;
      s.notice <- None;
      s.changed ();
      run
        s
        ~f:(fun () -> Service.Search.open_hit query hit)
        ~deliver:(fun result ->
          if phys_equal admission s.context_request
          then (
            (match result with
             | Ok (Current { hit; context }) ->
               receive s { hit; context; anchor = Service.Search.anchor hit }
             | Ok (Changed _ | Unavailable) ->
               s.notice
               <- Some
                    (P.Error.invalid_request
                       "The result changed. Search again to find it.")
             | Error error -> s.notice <- Some error);
            s.changed ()))))
;;

let preview t hit = with_hit t hit ~receive:(fun s hit -> s.context <- Some hit)

let close_context t =
  change t (fun s ->
    retire_context s;
    s.changed ())
;;

let admit s ~read ~activate =
  retire_context s;
  s.notice <- None;
  s.changed ();
  let request = s.context_request in
  let still_selected () =
    !(s.live)
    && s.visible
    && s.presented
    && phys_equal request s.context_request
    && Service.Scope.is_current s.authority
  in
  let fail error =
    if still_selected ()
    then (
      s.notice <- Some error;
      s.changed ())
  in
  let authority = Service.Scope.restrict s.authority ~current:still_selected in
  run
    s
    ~f:(fun () -> read authority)
    ~deliver:(fun result ->
      if still_selected ()
      then (
        match result with
        | Error error -> fail error
        | Ok (admission, anchor) ->
          let failed error = Effect.of_thunk (fun () -> fail error) in
          (* The authority lease only installs the delivery. Opening a
             runtime can suspend and must happen after the lease is released. *)
          if
            not
              (Scope.Expert.try_enqueue s.app_scope (fun () ->
                 if still_selected ()
                 then
                   Effect.Expert.handle
                     (activate { admission; still_selected; failed } anchor)))
          then fail (P.Error.invalid_request "Could not open the selected session.")))
;;

let open_hit t hit ~activate =
  change t (fun s ->
    Option.iter s.search ~f:(fun query ->
      let read authority =
        let%map.Result admission, anchor =
          Service.Search.admit_hit query ~authority hit
        in
        admission, Some anchor
      in
      admit s ~read ~activate))
;;

let open_session t ~authority row ~activate =
  change t (fun s ->
    if phys_equal s.authority authority
    then
      admit
        s
        ~read:(fun authority ->
          let open Result.Let_syntax in
          let%bind selection = Service.Selection.for_catalog_row authority row in
          let%map admitted = Service.Selection.admission selection in
          admitted, None)
        ~activate)
;;
