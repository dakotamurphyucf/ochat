open! Core
module Sources = Studio_workspace_sources.Workspace_sources
module Documents = Studio_workspace_native.Workspace_documents
module Runtime = Ochat_desktop_session.Session_runtime
module Route = Ochat_desktop_ui.Workbench.Route
module Read = Sources.Read
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Cont = Bonsai.Cont
module Var = Cont.Expert.Var
module Effect = Bonsai.Effect
module P = Agent_protocol
module Testing = Studio_testing.Testing_service
module Repl = Studio_repl.Repl_service
module Services = Studio_host_services
module Console = Studio_repl_access
module Testing_access = Studio_testing_dock.Access
module Testing_open = Studio_testing_dock.Open_request
module Run = Studio_testing.Run_capture
module Copy = Studio_remote_working_copy.Remote_working_copy
module Publication = Studio_publication_owner
module Trace = Studio_trace.Trace_service
module Trace_receipt = Studio_trace.Trace_receipt
module Draft_quit_plan = Studio_draft_quit
module Profile = Ochat_desktop_hosts.Runtime_profile

module Endpoint = struct
  type t =
    { name : string
    ; runtime : Runtime.t
    ; borrowed : bool
    ; draft_profile : Profile.t option
    ; current : unit -> bool
    }

  let create ?(borrowed = false) ?draft_profile ~name runtime ~current =
    { name; runtime; borrowed; draft_profile; current }
  ;;

  let name t = t.name
  let is_borrowed t = t.borrowed
  let admits t runtime = t.current () && phys_equal t.runtime runtime
  let equal a b = phys_equal a.runtime b.runtime
end

type project =
  { declaration : Sources.Project.t
  ; entry : string option
  ; environment : string option
  ; capture : Sources.Capture.t option
  }

let project_target project =
  match project.entry with
  | None -> Sources.A.Context.Selection.Library
  | Some entry -> Entry entry
;;

let selected_capture project =
  Option.filter project.capture ~f:(fun capture ->
    Sources.Capture.matches_selection
      capture
      ~target:(project_target project)
      ~environment:project.environment)
;;

type prepared =
  { saved_id : int
  ; saved : Studio_local_workspace.Saved.t
  ; run : Run.t
  ; approval_epoch : int
  }

type copy =
  { id : int
  ; root : Read.Root.t
  ; mutable directory : string option
  ; mutable members : string list
  ; mutable project : project option
  ; mutable prepared : prepared option
  }

type connection =
  | Connecting
  | Ready of Agent_client.Connection.t * Sources.t * Read.Root.t list * Services.t
  | Unavailable of string

type host =
  { endpoint : Endpoint.t
  ; scope : Scope.t
  ; mutable connection : connection
  ; mutable services : Services.t option
  ; mutable services_epoch : int option
  ; mutable retire_connection : Services.t option
  ; mutable reconnect_requested : bool
  ; mutable copies : copy list
  ; mutable copy : copy option
  ; mutable busy : bool
  ; mutable message : string option
  ; mutable suspended : bool
  ; mutable approval_epoch : int
  }

module Local = Studio_local_workspace
module Saved = Local.Saved

type local_project = Local.project =
  { declaration : Saved.project
  ; entry : string option
  ; environment : string option
  }

type testing_source =
  | Saved_copy
  | Published_bundle
[@@deriving equal]

type imported =
  { host : host
  ; publication : Publication.t
  ; mutable testing_source : testing_source
  }

type t =
  { app : App.t
  ; clock : float Eio.Time.clock_ty Eio.Time.clock
  ; documents : Documents.t
  ; analysis : Studio_analysis.t
  ; local : Local.t
  ; changes : int Var.t
  ; testing_requests : Testing_open.t
  ; repl_requests : Testing_open.t
  ; mutable route : Route.t
  ; mutable visit_generation : int
  ; imports : (int, imported) Hashtbl.t
  ; mutable available : Endpoint.t list
  ; mutable hosts : host list
  ; mutable active : host option
  ; console : Console.t
  ; next_id : unit -> int
  }

let create ?draft_checkpoint app ~env =
  let documents = Documents.create app ~clock:env#mono_clock ~domain_mgr:env#domain_mgr in
  let changes = Var.create 0 in
  let changed () = Var.set changes (Var.get changes + 1) in
  let serial = ref 0 in
  let next_id () =
    Int.incr serial;
    !serial
  in
  let local = Local.create ?draft_checkpoint app ~env ~documents ~next_id ~changed in
  { app
  ; clock = env#clock
  ; documents
  ; analysis = Studio_analysis.create app ~clock:env#mono_clock
  ; local
  ; changes
  ; testing_requests = Testing_open.create ()
  ; repl_requests = Testing_open.create ()
  ; route = Library
  ; visit_generation = 0
  ; imports = Int.Table.create ()
  ; available = []
  ; hosts = []
  ; active = None
  ; console = Console.create ()
  ; next_id
  }
;;

let documents t = t.documents
let visit_generation t = t.visit_generation
let file_edits t = Local.file_edits t.local
let has_retained_backup t = Local.has_retained_backup t.local
let review_retained_backup t = Local.review_retained_backup t.local
let file_target t = Local.file_target t.local
let select_local t = Local.select_local t.local
let can_rename t = Local.can_rename t.local
let create_chatmd t = Local.create_chatmd t.local
let rename_chatmd t = Local.rename_chatmd t.local
let can_capture t = Local.can_capture t.local
let capture_saved t = Local.capture_saved t.local
let changes t = Var.value t.changes
let publish t = Var.set t.changes (Var.get t.changes + 1)
let testing_requests t = Testing_open.changes t.testing_requests
let open_testing t = Effect.of_thunk (fun () -> Testing_open.issue t.testing_requests)
let take_testing_request t = Testing_open.take t.testing_requests
let repl_requests t = Testing_open.changes t.repl_requests
let open_repl t = Effect.of_thunk (fun () -> Testing_open.issue t.repl_requests)
let take_repl_request t = Testing_open.take t.repl_requests

let route_active = function
  | Route.Studio _ -> true
  | Library | Runtime_hosts | Conversation _ | Selected_conversation _ -> false
;;

let visible (t : t) = route_active t.route

let testing_host t =
  if route_active t.route
  then
    Option.filter t.active ~f:(fun host ->
      (not host.suspended) && host.endpoint.current ())
  else None
;;

let readmit_draft t original =
  let module Named = Studio_named_draft_origin in
  let missing = "Connect to the original Studio runtime, then reopen the working copy." in
  let approved, _ =
    List.partition_tf t.hosts ~f:(fun host ->
      Option.exists host.endpoint.draft_profile ~f:(fun profile ->
        Named.profile_matches profile original))
  in
  match approved with
  | [ host ] when host.endpoint.current () && not host.suspended ->
    (match host.connection with
     | Ready (connection, client, _, services) when Services.is_current services ->
       let epoch = host.approval_epoch in
       let current () =
         host.endpoint.current ()
         && (not host.suspended)
         && Int.equal epoch host.approval_epoch
         &&
         match host.connection with
         | Ready (active, _, _, service) ->
           phys_equal active connection
           && phys_equal service services
           && Services.is_current services
         | Connecting | Unavailable _ -> false
       in
       let recheck members =
         Named.recheck original client ~members ~current ~authorize:(fun () ->
           Runtime.verify host.endpoint.runtime)
         |> Result.map_error ~f:(fun _ ->
           "The original runtime no longer verifies this Project or its source access.")
       in
       Ok ({ current; recheck } : Local.draft_authority)
     | Ready _ | Connecting | Unavailable _ -> Error missing)
  | _ -> Error missing
;;

let pick_local t window = Local.pick_local t.local window ~readmit:(readmit_draft t)

let draft_review_current t =
  let local = Local.draft_review_current t.local in
  let hosts = t.hosts in
  let host_fences =
    List.map hosts ~f:(fun host ->
      let active = host.endpoint.current () in
      let epoch = host.approval_epoch in
      let connection = host.connection in
      fun () ->
        Bool.equal active (host.endpoint.current ())
        && Int.equal epoch host.approval_epoch
        && phys_equal connection host.connection)
  in
  fun () ->
    local ()
    && phys_equal hosts t.hosts
    && List.for_all host_fences ~f:(fun check -> check ())
;;

let draft_quit_plan t store action =
  let open Effect.Let_syntax in
  let%bind current = Effect.of_thunk (fun () -> draft_review_current t) in
  let%bind reviewed =
    Documents.Draft_review.prepare
      t.documents
      ~keep:
        (match action with
         | `Keep -> true
         | `Discard -> false)
  in
  match reviewed with
  | Error message -> Effect.return (Error message)
  | Ok native ->
    Effect.Expert.of_fun ~f:(fun ~callback ->
      let backups = Studio_file_edit.draft_backups (Local.file_edits t.local) in
      let failed = Error "Studio draft review was interrupted." in
      let copies = Local.draft_copies t.local ~readmit:(readmit_draft t) in
      let launched =
        Scope.start
          (App.scope t.app)
          ~f:(fun () ->
            Draft_quit_plan.prepare store ~native ~copies ~backups ~current action)
          ~on_result:(fun result ->
            Effect.of_thunk (fun () ->
              callback (Result.ok result |> Option.value ~default:failed)))
      in
      if Result.is_error launched then callback failed)
;;

let selected t = if Local.active t.local then None else testing_host t
let current t host = Option.exists (selected t) ~f:(phys_equal host)
let analysis t = t.analysis

let analysis_scope t =
  let open Option.Let_syntax in
  let module Analysis = Studio_analysis_scope in
  let%bind () = Option.some_if (route_active t.route) () in
  if Local.active t.local
  then (
    let%bind endpoint =
      List.find t.available ~f:(fun endpoint ->
        Runtime.is_local endpoint.runtime && endpoint.current ())
    in
    let selected_root =
      List.find t.hosts ~f:(fun host -> Endpoint.equal host.endpoint endpoint)
      |> Option.bind ~f:(fun host -> host.copy)
    in
    match (Local.view t.local).project, selected_root with
    | Some project, Some copy when Option.is_some project.entry ->
      Some
        (Analysis.Local_project
           { runtime = endpoint.runtime
           ; root = copy.root
           ; project
           ; saved = (fun () -> Local.analysis_capture t.local project)
           })
    | _ -> Some (Local_document endpoint.runtime))
  else (
    let%bind host = selected t in
    let%bind copy = host.copy in
    match host.connection with
    | Connecting | Unavailable _ -> None
    | Ready (_, sources, _, _) ->
      let project =
        Option.map copy.project ~f:(fun project ->
          project.declaration, project_target project, project.environment)
      in
      Some
        (Analysis.Host
           { runtime = host.endpoint.runtime; sources; root = copy.root; project }))
;;

let analysis_requester t =
  Option.map (analysis_scope t) ~f:(fun scope ->
    let route = t.route in
    let approval = Option.map (selected t) ~f:(fun host -> host, host.approval_epoch) in
    let authority_current () =
      Route.equal route t.route
      && Option.for_all approval ~f:(fun (host, epoch) ->
        current t host && host.approval_epoch = epoch)
      && Option.exists (analysis_scope t) ~f:(Studio_analysis_scope.equal scope)
    in
    let authority_epoch = Option.value_map approval ~default:0 ~f:snd in
    fun () ->
      Studio_analysis.request t.documents ~scope ~authority_epoch ~authority_current)
;;

let analysis_request t = Option.bind (analysis_requester t) ~f:(fun request -> request ())
let studio_unavailable message = P.Error.create Interrupted ~message ~retryable:true ()

let read_failed (error : P.Error.t) =
  match Sources.A.Failure.classify error with
  | Unauthorized -> "This account cannot read the selected source."
  | Source_unavailable -> "The host cannot open this source. Select another member."
  | Stale_context | Stale_source | Context_lease_stale ->
    "The selected source changed. Review its current authoring context."
  | Work_limit -> "The host could not complete the request within its source limits."
  | Environment_unavailable -> "This project environment is unavailable on the host."
  | Cancelled -> "The source request was interrupted."
  | Invalid_position _ | Other ->
    (match error.code with
     | P.Error.Invalid_request | Resource_limit -> error.message
     | Conflict -> "The selected source or Project changed. Select it again in Explorer."
     | Permission_denied | Unauthenticated ->
       "This account cannot read the selected source."
     | Incompatible_protocol -> "This runtime has no authorized Studio source service."
     | _ -> "The host could not read the selected source.")
;;

let member_read_failed error =
  match Sources.A.Failure.classify error with
  | Work_limit -> "The selected source exceeds the host's read byte limit."
  | _ -> read_failed error
;;

let rec connect_host t host =
  let module Connection = Agent_client.Connection in
  let { endpoint; scope; _ } = host in
  let approval_epoch = host.approval_epoch in
  host.connection <- Connecting;
  let outcome =
    Scope.start
      scope
      ~f:(fun () ->
        let open Result.Let_syntax in
        let%bind () = Runtime.verify endpoint.runtime in
        let%bind connection, _ =
          Runtime.connect_studio endpoint.runtime
          |> Result.map_error ~f:(function
              | Unavailable error | Authority_changed error -> error)
        in
        Exn.protect
          ~finally:(fun () -> Eio.Cancel.protect (fun () -> Connection.close connection))
          ~f:(fun () ->
            let%bind client = Sources.create connection in
            let%bind roots = Sources.roots client in
            let%bind () = Runtime.verify endpoint.runtime in
            Services.with_connection
              ?previous:host.services
              connection
              ~f:(fun services ->
                let published =
                  Scope.Expert.try_enqueue scope (fun () ->
                    if
                      endpoint.current ()
                      && (not host.suspended)
                      && Int.equal host.approval_epoch approval_epoch
                      && Services.is_current services
                    then (
                      host.services <- Some services;
                      host.services_epoch <- Some approval_epoch;
                      host.retire_connection <- Some services;
                      host.connection <- Ready (connection, client, roots, services);
                      publish t)
                    else Services.retire services)
                in
                if published
                then
                  Services.observe services ~clock:t.clock ~changed:(fun () ->
                    Scope.Expert.enqueue scope (fun () -> publish t))
                else Ok ())))
      ~on_result:(fun outcome ->
        Effect.of_thunk (fun () ->
          let issue =
            match outcome with
            | Ok (Error error) -> read_failed error
            | _ -> "The runtime's Studio connection is unavailable."
          in
          host.retire_connection <- None;
          if host.reconnect_requested && endpoint.current () && not host.suspended
          then (
            host.reconnect_requested <- false;
            connect_host t host)
          else host.connection <- Unavailable issue;
          publish t))
  in
  if Result.is_error outcome
  then host.connection <- Unavailable "The Studio connection could not be started."
;;

let start_host t endpoint =
  let scope = Scope.child (App.scope t.app) ~name:"Studio authoring host" in
  Option.map (Result.ok scope) ~f:(fun scope ->
    let host =
      { endpoint
      ; scope
      ; connection = Connecting
      ; services = None
      ; services_epoch = None
      ; retire_connection = None
      ; reconnect_requested = false
      ; copies = []
      ; copy = None
      ; busy = false
      ; message = None
      ; suspended = false
      ; approval_epoch = 0
      }
    in
    t.hosts <- host :: t.hosts;
    connect_host t host;
    host)
;;

let refresh_authority t =
  let retired, retained =
    List.partition_tf t.hosts ~f:(fun host -> not (host.endpoint.current ()))
  in
  List.iter retired ~f:(fun host -> Scope.cancel host.scope);
  t.hosts <- retained;
  t.available <- List.filter t.available ~f:(fun endpoint -> endpoint.Endpoint.current ());
  if Option.exists t.active ~f:(fun host -> not (host.endpoint.current ()))
  then (
    t.active <- None;
    if not (Local.active t.local) then Documents.select_copy t.documents None);
  if not (List.is_empty retired) then publish t
;;

let revoke_borrowed (t : t) runtime =
  Console.revoke t.console runtime;
  refresh_authority t;
  publish t
;;

let suspend_borrowed t =
  List.iter t.hosts ~f:(fun host ->
    if host.endpoint.borrowed && not host.suspended
    then (
      host.suspended <- true;
      host.approval_epoch <- host.approval_epoch + 1;
      Option.iter host.retire_connection ~f:Services.retire;
      Hashtbl.iter t.imports ~f:(fun source ->
        if phys_equal source.host host then Publication.retire_services source.publication)));
  if
    (not (Local.active t.local)) && Option.exists t.active ~f:(fun host -> host.suspended)
  then Documents.select_copy t.documents None;
  publish t
;;

let confirm_borrowed t runtime =
  List.find t.hosts ~f:(fun host ->
    host.suspended && phys_equal host.endpoint.runtime runtime && host.endpoint.current ())
  |> Option.iter ~f:(fun host ->
    host.suspended <- false;
    if current t host
    then Documents.select_copy t.documents (Option.map host.copy ~f:(fun copy -> copy.id));
    publish t)
;;

let extend_current_host t endpoint =
  Local.deactivate t.local;
  match endpoint with
  | None ->
    t.active <- None;
    Documents.select_copy t.documents None
  | Some endpoint ->
    let host =
      match List.find t.hosts ~f:(fun host -> Endpoint.equal endpoint host.endpoint) with
      | Some host -> Some host
      | None when List.length t.hosts < 4 -> start_host t endpoint
      | None -> None
    in
    t.active <- host;
    Documents.select_copy
      t.documents
      (Option.bind (selected t) ~f:(fun host ->
         Option.map host.copy ~f:(fun copy -> copy.id)))
;;

let visit t route ~endpoints ~preferred =
  Effect.of_thunk (fun () ->
    refresh_authority t;
    let endpoints =
      List.filter endpoints ~f:(fun endpoint -> endpoint.Endpoint.current ())
    in
    let still_available endpoint = List.exists endpoints ~f:(Endpoint.equal endpoint) in
    let route_changed = not (Route.equal t.route route) in
    if route_changed then t.visit_generation <- t.visit_generation + 1;
    t.route <- route;
    t.available <- endpoints;
    Local.set_visible t.local ~visible:(route_active route) ~changed_route:route_changed;
    if route_active route
    then
      if Local.active t.local && not (route_changed && Option.is_some preferred)
      then Local.restore_selection t.local
      else (
        let existing =
          Option.map t.active ~f:(fun host -> host.endpoint)
          |> Option.filter ~f:still_available
        in
        let preferred = Option.filter preferred ~f:still_available in
        let next =
          match route with
          | Studio { origin = Some _ } when route_changed -> preferred
          | Studio { origin = Some _ } -> Option.first_some existing preferred
          | Studio { origin = None } -> Option.first_some existing (List.hd endpoints)
          | Library | Runtime_hosts | Conversation _ | Selected_conversation _ -> None
        in
        extend_current_host t next)
    else Documents.select_copy t.documents None;
    publish t)
;;

type explorer_entry =
  { member : string
  ; kind : Documents.Files.Entry.kind
  }

type view =
  { revision : int
  ; endpoints : Endpoint.t list
  ; endpoint : Endpoint.t option
  ; local_copies : (string * int) list
  ; local : (string * int) option
  ; local_project : local_project option
  ; saved : Saved.t option
  ; saved_projects : (string * int) list
  ; prepared : Run.Summary.t option
  ; roots : Read.Root.t list
  ; root : Read.Root.t option
  ; directory : string option
  ; members : explorer_entry list
  ; project : project option
  ; busy : bool
  ; message : string option
  }

let view t =
  let host = selected t in
  let copy = Option.bind host ~f:(fun host -> host.copy) in
  let local = Local.view t.local in
  let roots, busy, message =
    if Option.is_some local.active
    then [], local.busy, local.message
    else (
      match host with
      | None when Option.exists t.active ~f:(fun host -> host.suspended) ->
        ( []
        , false
        , Some
            "Saved runtime approval is being checked. Select another runtime to browse." )
      | None when List.length t.hosts >= 4 ->
        ( []
        , false
        , Some
            "Studio has reached its retained runtime limit. Choose an already open \
             runtime." )
      | None -> [], false, Some "Connect a runtime with Studio source access."
      | Some { connection = Connecting; _ } -> [], true, Some "Checking source access…"
      | Some { connection = Unavailable message; _ } -> [], false, Some message
      | Some { connection = Ready (_, _, roots, _); busy; message; _ } ->
        roots, busy, message)
  in
  { revision = Var.get t.changes
  ; endpoints = t.available
  ; endpoint = Option.map host ~f:(fun host -> host.endpoint)
  ; local_copies = local.copies
  ; local = local.active
  ; local_project = local.project
  ; saved = local.saved
  ; saved_projects =
      (match host, copy with
       | Some { connection = Ready (_, _, _, services); _ }, Some _
         when Option.exists
                (Services.testing services)
                ~f:Studio_saved_project.can_prepare -> Local.saved_projects t.local
       | _ -> [])
  ; prepared =
      Option.bind (Option.both host copy) ~f:(fun (host, copy) ->
        Option.bind copy.prepared ~f:(fun prepared ->
          Option.some_if
            (Int.equal host.approval_epoch prepared.approval_epoch
             && Option.exists
                  (Local.saved_project t.local prepared.saved_id)
                  ~f:(phys_equal prepared.saved))
            (Run.summary prepared.run)))
  ; roots
  ; root = Option.map copy ~f:(fun copy -> copy.root)
  ; directory =
      (if Option.is_some local.active
       then local.directory
       else Option.bind copy ~f:(fun copy -> copy.directory))
  ; members =
      (if Option.is_some local.active
       then
         List.map local.members ~f:(fun (entry : Documents.Files.Entry.t) ->
           { member = Source.Portable_path.to_string entry.member; kind = entry.kind })
       else
         Option.value_map copy ~default:[] ~f:(fun copy ->
           List.map copy.members ~f:(fun member -> { member; kind = Unknown })))
  ; project =
      Option.bind copy ~f:(fun copy -> copy.project)
      |> Option.map ~f:(fun project ->
        { project with capture = selected_capture project })
  ; busy
  ; message = Option.first_some local.message message
  }
;;

let act t view action =
  Effect.bind
    (Effect.of_thunk (fun () ->
       Int.equal (Var.get t.changes) view.revision && route_active t.route))
    ~f:(function
      | true -> action ()
      | false -> Effect.Ignore)
;;

let select_endpoint t endpoint =
  Effect.of_thunk (fun () ->
    if
      route_active t.route
      && endpoint.Endpoint.current ()
      && List.exists t.available ~f:(Endpoint.equal endpoint)
    then (
      Local.cancel_picker t.local;
      extend_current_host t (Some endpoint);
      publish t))
;;

let reconnect_host (t : t) host =
  (* Root IDs and authoring captures belong to the retired physical lease. *)
  host.copies <- [];
  host.copy <- None;
  if not (Local.active t.local) then Documents.select_copy t.documents None;
  (match host.retire_connection with
   | Some services ->
     host.reconnect_requested <- true;
     host.connection <- Connecting;
     Services.retire services
   | None -> connect_host t host);
  publish t
;;

let retry t =
  Effect.of_thunk (fun () ->
    match selected t with
    | Some ({ connection = Unavailable _; _ } as host) -> reconnect_host t host
    | Some _ | None -> ())
;;

let with_selected t f =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match selected t with
       | Some ({ busy = false; connection = Ready (_, client, roots, _); _ } as host) ->
         Some (host, client, roots)
       | Some _ | None -> None))
    ~f:(function
      | Some (host, client, roots) -> f host client roots
      | None -> Effect.Ignore)
;;

let with_copy t f =
  with_selected t (fun host client _ ->
    match host.copy with
    | Some copy -> f host client copy
    | None -> Effect.Ignore)
;;

let is_copy t host copy = current t host && Option.exists host.copy ~f:(phys_equal copy)
let testing_selected t host = Option.exists (testing_host t) ~f:(phys_equal host)

let with_testing_host (t : t) f =
  Effect.bind
    (Effect.of_thunk (fun () ->
       Option.bind (testing_host t) ~f:(fun host ->
         match host.connection with
         | Ready (_, client, roots, _) when not host.busy -> Some (host, client, roots)
         | Ready _ | Connecting | Unavailable _ -> None)))
    ~f:(function
      | Some (host, client, roots) -> f host client roots
      | None -> Effect.Ignore)
;;

let may_mount host copy () =
  (not host.suspended)
  && host.endpoint.current ()
  && List.exists host.copies ~f:(phys_equal copy)
;;

let retire_later host retire =
  Scope.start host.scope ~f:retire ~on_result:(fun _ -> Effect.Ignore) |> ignore
;;

let run
      ?(describe_error = read_failed)
      ?discard
      ?(selected = current)
      t
      (host : host)
      ~f
      ~on_ok
  =
  Effect.of_thunk (fun () ->
    let approval_epoch = host.approval_epoch in
    let authorized () =
      (not host.suspended)
      && Int.equal host.approval_epoch approval_epoch
      && host.endpoint.current ()
    in
    host.busy <- true;
    host.message <- None;
    Documents.clear_error t.documents;
    publish t;
    let launched =
      Scope.start
        host.scope
        ~f:(fun () ->
          let open Result.Let_syntax in
          let%bind () = Runtime.verify host.endpoint.runtime in
          if not (selected t host)
          then Error (studio_unavailable "The selected runtime changed.")
          else (
            let%bind result = f () in
            match Runtime.verify host.endpoint.runtime with
            | Ok () -> Ok result
            | Error error ->
              Option.iter discard ~f:(fun discard -> discard result);
              Error error))
        ~on_result:(fun result ->
          Effect.bind
            (Effect.of_thunk (fun () ->
               host.busy <- false;
               publish t;
               match result with
               | Ok (Ok value) when authorized () -> Some value
               | Ok (Ok value) ->
                 Option.iter discard ~f:(fun discard ->
                   retire_later host (fun () -> discard value));
                 None
               | Ok (Error error) when authorized () ->
                 host.message <- Some (describe_error error);
                 None
               | Error _ when authorized () ->
                 host.message <- Some "The source request was interrupted.";
                 None
               | Ok (Error _) | Error _ -> None))
            ~f:(function
              | Some value -> on_ok value
              | None -> Effect.Ignore))
    in
    if Result.is_error launched
    then (
      host.busy <- false;
      host.message <- Some "The source request could not start.";
      publish t))
;;

let root_equal (a : Read.Root.t) (b : Read.Root.t) = P.Id.Authoring_root.equal a.id b.id

let choose_root t root ~with_host ~selected =
  with_host t (fun host client roots ->
    if not (List.exists roots ~f:(root_equal root))
    then Effect.Ignore
    else (
      match List.find host.copies ~f:(fun copy -> root_equal copy.root root) with
      | Some copy ->
        Effect.of_thunk (fun () ->
          if selected t host
          then (
            host.copy <- Some copy;
            if current t host then Documents.select_copy t.documents (Some copy.id);
            publish t))
      | None when List.length host.copies >= 8 ->
        Effect.of_thunk (fun () ->
          host.message <- Some "Studio has reached its retained source-root limit.";
          publish t)
      | None ->
        run
          ~selected
          t
          host
          ~f:(fun () -> Sources.list_members client ~root ~directory:None)
          ~on_ok:(fun members ->
            Effect.of_thunk (fun () ->
              let copy =
                { id = t.next_id ()
                ; root
                ; directory = None
                ; members
                ; project = None
                ; prepared = None
                }
              in
              host.copies <- copy :: host.copies;
              host.copy <- Some copy;
              if current t host then Documents.select_copy t.documents (Some copy.id);
              publish t))))
;;

let open_root t root = choose_root t root ~with_host:with_selected ~selected:current

let choose_testing_root t root =
  choose_root t root ~with_host:with_testing_host ~selected:testing_selected
;;

let browse_host t directory =
  with_copy t (fun host client copy ->
    run
      t
      host
      ~f:(fun () -> Sources.list_members client ~root:copy.root ~directory)
      ~on_ok:(fun members ->
        Effect.of_thunk (fun () ->
          copy.directory <- directory;
          copy.members <- members;
          publish t)))
;;

let open_host_member t member ~on_selected =
  with_copy t (fun host client copy ->
    let directory = copy.directory in
    if List.mem copy.members member ~equal:String.equal
    then
      run
        ~describe_error:member_read_failed
        t
        host
        ~f:(fun () -> Sources.read_member client ~root:copy.root ~member)
        ~on_ok:(fun source ->
          Documents.open_source
            t.documents
            ~copy:copy.id
            ~origin:Working_copy
            ~label:member
            source
            ~authorized:(may_mount host copy)
            ~on_selected
            ~still_current:(fun () ->
              is_copy t host copy && Option.equal String.equal directory copy.directory))
    else Effect.Ignore)
;;

let close_capture client capture =
  ignore (Sources.close_capture client capture : (unit, P.Error.t) result)
;;

let retire_project host client project =
  Option.iter
    (Option.bind project ~f:(fun project -> project.capture))
    ~f:(fun capture -> retire_later host (fun () -> close_capture client capture))
;;

let read_host_project t member =
  with_copy t (fun host client copy ->
    if List.mem copy.members member ~equal:String.equal
    then
      run
        t
        host
        ~f:(fun () -> Sources.read_project client ~root:copy.root ~member)
        ~on_ok:(fun declaration ->
          Effect.of_thunk (fun () ->
            retire_project host client copy.project;
            copy.project
            <- Some { declaration; entry = None; environment = None; capture = None };
            publish t))
    else Effect.Ignore)
;;

let select_project t f =
  with_copy t (fun host _ copy ->
    Effect.of_thunk (fun () ->
      if is_copy t host copy
      then (
        copy.project <- Option.map copy.project ~f;
        publish t)))
;;

let select_host_entry t entry =
  select_project t (fun project ->
    if
      Option.for_all entry ~f:(fun entry ->
        List.mem (Sources.Project.entries project.declaration) entry ~equal:String.equal)
    then { project with entry }
    else project)
;;

let select_host_environment t environment =
  select_project t (fun project ->
    if
      Option.for_all environment ~f:(fun environment ->
        List.mem
          (Sources.Project.environments project.declaration)
          environment
          ~equal:String.equal)
    then { project with environment }
    else project)
;;

let browse (t : t) directory =
  if Local.active t.local then Local.browse t.local directory else browse_host t directory
;;

let open_member (t : t) member ~on_selected =
  if Local.active t.local
  then Local.open_member t.local member ~on_selected
  else open_host_member t member ~on_selected
;;

let open_navigation_member
      (t : t)
      (target : Studio_analysis_backend.Analysis_service.Assistance.reveal)
      ~current:operation_current
      ~on_selected
      ~on_changed
  =
  let module Authored = P.Authoring.Source in
  if Local.active t.local
  then
    Local.open_navigation_member
      t.local
      target
      ~current:operation_current
      ~on_selected
      ~on_changed
  else
    with_copy t (fun host client copy ->
      let member = target.member in
      let source = target.location.source in
      let current () = is_copy t host copy && operation_current () in
      if current ()
      then
        run
          ~describe_error:member_read_failed
          t
          host
          ~f:(fun () -> Sources.read_member client ~root:copy.root ~member)
          ~on_ok:(fun read ->
            let observed = Sources.Source.metadata read in
            if
              current ()
              && Chatml_source.Digest.equal
                   (Authored.digest source)
                   (Authored.digest observed)
              && Int.equal (Authored.byte_length source) (Authored.byte_length observed)
            then
              Documents.open_source
                t.documents
                ~copy:copy.id
                ~origin:Working_copy
                ~label:member
                read
                ~authorized:(may_mount host copy)
                ~on_selected
                ~still_current:current
            else on_changed ())
      else on_changed ())
;;

let read_project (t : t) member =
  if Local.active t.local
  then Local.read_project t.local member
  else read_host_project t member
;;

let select_entry (t : t) entry =
  if Local.active t.local
  then Local.select_entry t.local entry
  else select_host_entry t entry
;;

let select_environment (t : t) environment =
  if Local.active t.local
  then Local.select_environment t.local environment
  else select_host_environment t environment
;;

let open_project t =
  with_copy t (fun host client copy ->
    match copy.project with
    | None -> Effect.Ignore
    | Some project ->
      let target = project_target project in
      run
        ~discard:(close_capture client)
        t
        host
        ~f:(fun () ->
          Sources.open_project
            client
            project.declaration
            ~dependency_roots:[]
            ~target
            ~environment:project.environment)
        ~on_ok:(fun capture ->
          Effect.of_thunk (fun () ->
            retire_project host client (Some project);
            copy.project <- Some { project with capture = Some capture };
            publish t)))
;;

module Remote_copy = struct
  type t =
    { host : host
    ; connection : Agent_client.Connection.t
    ; project_name : string
    ; plan : Copy.plan
    ; draft_origin : Studio_draft_recovery.named option
    ; still_selected : unit -> bool
    }

  let current t = t.still_selected ()
  let members t = Copy.members t.plan
  let entry t = Copy.Provenance.entry (Copy.provenance t.plan)
  let host_name t = Endpoint.name t.host.endpoint
  let project_name t = t.project_name
end

let can_review_copy (t : t) =
  Local.can_install t.local
  && Option.exists (selected t) ~f:(fun host ->
    host.endpoint.borrowed
    && (not host.busy)
    && Option.exists host.copy ~f:(fun copy ->
      Option.is_some (Option.bind copy.project ~f:selected_capture)))
;;

let review_copy t ~visible ~on_result =
  let launch () =
    let unavailable () =
      studio_unavailable
        "Select an authorized remote Project capture to create a local working copy."
    in
    let source () =
      let open Option.Let_syntax in
      let%bind host = selected t in
      let%bind copy = host.copy in
      let%bind project = copy.project in
      let%bind capture = selected_capture project in
      match host.connection with
      | Ready (connection, client, _, _) when host.endpoint.borrowed && not host.busy ->
        Some (host, copy, connection, client, project, capture)
      | _ -> None
    in
    match source () with
    | None -> on_result (Error (unavailable ()))
    | Some (host, copy, connection, client, project, capture) ->
      let approval_epoch = host.approval_epoch in
      let still_selected () =
        visible ()
        && is_copy t host copy
        && Int.equal host.approval_epoch approval_epoch
        && Option.exists
             (Option.bind copy.project ~f:selected_capture)
             ~f:(phys_equal capture)
      in
      let launched =
        Scope.start
          host.scope
          ~f:(fun () ->
            let open Result.Let_syntax in
            let%map plan =
              Copy.prepare client capture ~still_selected ~authorize:(fun () ->
                Runtime.verify host.endpoint.runtime)
            in
            let draft_origin =
              Option.bind host.endpoint.draft_profile ~f:(fun profile ->
                Studio_named_draft_origin.capture profile client capture plan |> Result.ok)
            in
            { Remote_copy.host
            ; connection
            ; project_name = Sources.Project.name project.declaration
            ; plan
            ; draft_origin
            ; still_selected
            })
          ~on_result:(function
            | Ok result when still_selected () -> on_result result
            | Ok _ | Error _ -> on_result (Error (unavailable ())))
      in
      if Result.is_ok launched then Effect.Ignore else on_result (Error (unavailable ()))
  in
  Effect.bind (Effect.of_thunk launch) ~f:Fn.id
;;

let install_copy
      (t : t)
      (review : Remote_copy.t)
      path
      ~name
      ~initial
      ~visible
      ~on_committed
      ~on_error
  =
  let still_reviewed () = visible () && review.still_selected () in
  Local.install_copy
    t.local
    path
    review.plan
    ~name
    ~initial
    ~draft_origin:review.draft_origin
    ~still_reviewed
    ~on_admitted:(fun id ->
      let host = review.host in
      let publication =
        Publication.create
          ~runtime:host.endpoint.runtime
          ~scope:host.scope
          ~clock:t.clock
          ~original:review.connection
          ~parent:(Copy.Provenance.capture (Copy.provenance review.plan))
          ~changed:(fun () -> publish t)
      in
      Hashtbl.set
        t.imports
        ~key:id
        ~data:{ host; publication; testing_source = Saved_copy };
      on_committed ())
    ~on_selected:(fun () -> Effect.Ignore)
    ~on_error
;;

module Publication_review = struct
  type t =
    { id : int
    ; visit : int
    ; source : imported
    ; saved : Saved.t
    ; approved_epoch : int
    ; review : Publication.Review.t
    }

  let destination t = Endpoint.name t.source.host.endpoint
  let revision t = Saved.fingerprint t.saved
  let member_count t = List.length (Saved.members t.saved)
  let original_key t = Publication.Review.original_key t.review
end

let current_import (t : t) =
  if route_active t.route
  then
    Option.bind (Local.view t.local).active ~f:(fun (_, id) ->
      Hashtbl.find t.imports id |> Option.map ~f:(fun source -> id, source))
  else None
;;

let has_imported_project t = Option.is_some (current_import t)

let selected_publication t =
  Option.filter (current_import t) ~f:(fun (_, source) ->
    equal_testing_source source.testing_source Published_bundle)
;;

let source_available t source =
  let host = source.host in
  (not host.suspended)
  && host.endpoint.current ()
  && List.exists t.available ~f:(Endpoint.equal host.endpoint)
;;

let runtime_status t =
  let host_status host =
    if
      host.suspended
      || (not (host.endpoint.current ()))
      || not (List.exists t.available ~f:(Endpoint.equal host.endpoint))
    then "Runtime unavailable"
    else (
      match host.connection with
      | Connecting -> "Checking runtime"
      | Ready (connection, _, _, _)
        when Option.is_some (Agent_client.Connection.initialization connection) ->
        Endpoint.name host.endpoint
      | Ready _ | Unavailable _ -> "Runtime unavailable")
  in
  match current_import t with
  | Some (_, source) ->
    if source_available t source && Publication.connection_available source.publication
    then Endpoint.name source.host.endpoint
    else "Runtime unavailable"
  | None -> Option.value_map t.active ~default:"No runtime connected" ~f:host_status
;;

let same_import t ~id ~source ~visit =
  Int.equal visit t.visit_generation
  && Option.exists (current_import t) ~f:(fun (current_id, current) ->
    Int.equal current_id id && phys_equal current source && source_available t current)
;;

let review_publication t ~independent =
  let open Option.Let_syntax in
  let%bind id, source = current_import t in
  let%bind () = Option.some_if (source_available t source) () in
  let approved_epoch = source.host.approval_epoch in
  let%bind review =
    Publication.review source.publication ~approval_epoch:approved_epoch ~independent
  in
  let%bind saved = Local.saved_project t.local id in
  let%map _ = Saved.portable_lock saved in
  { Publication_review.id
  ; source
  ; saved
  ; approved_epoch
  ; review
  ; visit = t.visit_generation
  }
;;

let publication_review_source_current t (review : Publication_review.t) =
  same_import t ~id:review.id ~source:review.source ~visit:review.visit
  && Int.equal review.approved_epoch review.source.host.approval_epoch
  && Option.exists (Local.saved_project t.local review.id) ~f:(phys_equal review.saved)
;;

let publication_review_current t (review : Publication_review.t) =
  publication_review_source_current t review
  && Publication.review_current
       review.source.publication
       review.review
       ~approval_epoch:review.source.host.approval_epoch
;;

let publish_review t (review : Publication_review.t) =
  Publication.publish
    review.source.publication
    review.saved
    ~review:review.review
    ~current:(fun () -> publication_review_source_current t review)
    ~verify_saved:(fun () ->
      Local.verify_saved t.local ~id:review.id ~expected:review.saved)
;;

let publication_view t =
  Option.bind (current_import t) ~f:(fun (_, source) ->
    if source_available t source
    then
      Option.map
        (Publication.view source.publication ~approval_epoch:source.host.approval_epoch)
        ~f:(fun view -> Endpoint.name source.host.endpoint, view)
    else None)
;;

let retained_publication_view t =
  Option.bind (current_import t) ~f:(fun (_, source) ->
    if source_available t source
    then
      Publication.retained_view
        source.publication
        ~approval_epoch:source.host.approval_epoch
    else None)
;;

let publication_unavailable t =
  Option.exists (current_import t) ~f:(fun (_, source) -> not (source_available t source))
;;

let publication_action t run =
  match current_import t with
  | None -> Effect.Ignore
  | Some (id, source) ->
    let visit = t.visit_generation in
    let approval_epoch = source.host.approval_epoch in
    let current () =
      same_import t ~id ~source ~visit
      && Int.equal approval_epoch source.host.approval_epoch
    in
    if current () then run source.publication ~approval_epoch ~current else Effect.Ignore
;;

let check_publication t = publication_action t Publication.check

let check_retained_publication t key =
  publication_action t (fun owner ~approval_epoch:_ ->
    Publication.check_retained owner ~key)
;;

let resume_publication t =
  publication_action t (fun owner ~approval_epoch:_ -> Publication.resume owner)
;;

let open_published t =
  match current_import t with
  | None -> Effect.Ignore
  | Some (_, source) ->
    publication_action t (fun owner ~approval_epoch ~current ->
      Effect.bind
        (Effect.of_thunk (fun () ->
           if current () && Publication.can_open_published owner ~approval_epoch
           then (
             source.testing_source <- Published_bundle;
             publish t;
             true)
           else false))
        ~f:(function
          | true -> Publication.open_published owner ~approval_epoch ~current
          | false -> Effect.Ignore))
;;

let dismiss_publication t =
  publication_action t (fun owner ~approval_epoch:_ ~current:_ ->
    Publication.dismiss owner)
;;

let verified_bundle t =
  Option.bind (current_import t) ~f:(fun (_, source) ->
    if source_available t source
    then
      Publication.verified source.publication ~approval_epoch:source.host.approval_epoch
    else None)
;;

let check_verified_bundle t = publication_action t Publication.check_verified

let saved_prepared (t : t) (host : host) (copy : copy) =
  Option.filter copy.prepared ~f:(fun prepared ->
    Int.equal host.approval_epoch prepared.approval_epoch
    && Option.exists
         (Local.saved_project t.local prepared.saved_id)
         ~f:(phys_equal prepared.saved)
    && Option.for_all (Local.view t.local).active ~f:(fun (_, id) ->
      Int.equal id prepared.saved_id))
;;

let prepare_saved (t : t) id =
  with_testing_host t (fun host _ _ ->
    match host.connection, host.copy, Local.saved_project t.local id with
    | Ready (_, _, _, services), Some copy, Some saved
      when Studio_saved_project.has_entry saved
           && Services.can_prepare services
           && Option.equal Int.equal host.services_epoch (Some host.approval_epoch) ->
      let retire capture = ignore (Run.close capture : (unit, P.Error.t) result) in
      let approval_epoch = host.approval_epoch in
      let still_selected () =
        testing_selected t host
        && (match host.connection with
            | Ready (_, _, _, current) -> phys_equal services current
            | Connecting | Unavailable _ -> false)
        && Option.exists host.copy ~f:(phys_equal copy)
        && Option.for_all (Local.view t.local).active ~f:(fun (_, selected) ->
          Int.equal id selected)
        && Int.equal host.approval_epoch approval_epoch
        && Option.exists (Local.saved_project t.local id) ~f:(phys_equal saved)
      in
      run
        ~selected:testing_selected
        ~describe_error:(fun error ->
          match error.P.Error.code with
          | Conflict ->
            "The host capture differs from the saved working copy. Review both versions."
          | _ -> read_failed error)
        ~discard:retire
        t
        host
        ~f:(fun () ->
          if still_selected ()
          then Services.prepare_saved services ~root:copy.root saved
          else Error (studio_unavailable "The selected saved capture changed."))
        ~on_ok:(fun capture ->
          Effect.of_thunk (fun () ->
            if still_selected ()
            then (
              Option.iter copy.prepared ~f:(fun previous ->
                retire_later host (fun () -> Services.retire_saved services previous.run));
              copy.prepared
              <- Some { saved_id = id; saved; run = capture; approval_epoch };
              publish t)
            else retire_later host (fun () -> retire capture)))
    | _ -> Effect.Ignore)
;;

type testing_source_action =
  | Use_saved_capture
  | Use_published_capture
  | Open_published_capture
[@@deriving equal]

let testing_source_actions t =
  Option.value_map (current_import t) ~default:[] ~f:(fun (_, source) ->
    let available = source_available t source in
    let approval_epoch = source.host.approval_epoch in
    let published = Publication.execution_capture source.publication ~approval_epoch in
    match source.testing_source with
    | Saved_copy when available && Option.is_some published -> [ Use_published_capture ]
    | Saved_copy | Published_bundle ->
      let open_published =
        available && Publication.can_open_published source.publication ~approval_epoch
      in
      (match source.testing_source with
       | Saved_copy -> []
       | Published_bundle -> [ Use_saved_capture ])
      @ if open_published then [ Open_published_capture ] else [])
;;

let select_testing_source t action =
  let switch kind =
    let selected = current_import t in
    Effect.of_thunk (fun () ->
      match selected, current_import t with
      | Some (_, source), Some (_, current)
        when phys_equal source current
             && List.mem
                  (testing_source_actions t)
                  action
                  ~equal:equal_testing_source_action ->
        source.testing_source <- kind;
        publish t
      | _ -> ())
  in
  match action with
  | Use_saved_capture -> switch Saved_copy
  | Use_published_capture -> switch Published_bundle
  | Open_published_capture -> open_published t
;;

type testing_setup =
  { roots : Read.Root.t list
  ; selected_root : Read.Root.t option
  ; saved_copy : int option
  ; can_prepare : bool
  ; can_reconnect : bool
  ; source_actions : testing_source_action list
  ; notice : string option
  }

let capture_setup (t : t) ~eligible ~can_prepare ~can_retry =
  let source_actions = testing_source_actions t in
  let saved_copy =
    Option.bind (Local.view t.local).active ~f:(fun (_, id) ->
      Option.bind (Local.saved_project t.local id) ~f:(fun saved ->
        Option.some_if (Studio_saved_project.has_entry saved) id))
  in
  match testing_host t, selected_publication t with
  | Some host, None ->
    let roots, can_prepare, can_reconnect =
      match host.connection with
      | Ready (_, _, roots, services)
        when Services.is_current services
             && Option.equal Int.equal host.services_epoch (Some host.approval_epoch) ->
        if eligible services
        then roots, can_prepare services && not host.busy, false
        else [], false, can_retry services
      | Unavailable _ | Ready _ -> [], false, true
      | Connecting -> [], false, false
    in
    { roots
    ; selected_root = Option.map host.copy ~f:(fun copy -> copy.root)
    ; saved_copy
    ; can_prepare
    ; can_reconnect
    ; source_actions
    ; notice = host.message
    }
  | _, Some _ | None, None ->
    { roots = []
    ; selected_root = None
    ; saved_copy = None
    ; can_prepare = false
    ; can_reconnect = false
    ; source_actions
    ; notice = None
    }
;;

let online_testing services =
  Option.filter (Services.testing services) ~f:(fun service ->
    Testing.Snapshot.online (Testing.snapshot service))
;;

let online_repl services =
  Option.filter (Services.repl services) ~f:(fun service ->
    Repl.Snapshot.online (Repl.snapshot service))
;;

let testing_setup t =
  capture_setup
    t
    ~eligible:(fun services -> Option.is_some (online_testing services))
    ~can_prepare:(fun services ->
      Option.exists (online_testing services) ~f:Studio_saved_project.can_prepare)
    ~can_retry:Services.can_retry_testing
;;

let selected_repl_setup t =
  capture_setup
    t
    ~eligible:(fun services -> Option.is_some (online_repl services))
    ~can_prepare:(fun services -> Option.exists (online_repl services) ~f:Repl.authorized)
    ~can_retry:Services.can_retry_repl
;;

let recover_host_services (t : t) host =
  match host.connection with
  | Ready (_, _, _, services) when Services.can_retry_admission services ->
    let current () =
      host.endpoint.current ()
      && (not host.suspended)
      &&
      match host.connection with
      | Ready (_, _, _, next) -> phys_equal next services
      | Connecting | Unavailable _ -> false
    in
    if current ()
    then
      ignore
        (Scope.start
           host.scope
           ~f:(fun () ->
             let open Result.Let_syntax in
             let%bind () = Runtime.verify host.endpoint.runtime in
             if current ()
             then Services.retry_admission services
             else Error (studio_unavailable "The Studio connection changed."))
           ~on_result:(fun result ->
             Effect.of_thunk (fun () ->
               if current ()
               then (
                 host.message
                 <- (match result with
                     | Ok (Ok ()) -> None
                     | Ok (Error error) -> Some (read_failed error)
                     | Error _ -> Some "Studio service recovery was interrupted.");
                 publish t)))
         : (_, _) result)
  | Connecting -> ()
  | Ready _ | Unavailable _ -> reconnect_host t host
;;

let reconnect_testing (t : t) =
  Effect.of_thunk (fun () ->
    if (testing_setup t).can_reconnect
    then Option.iter (testing_host t) ~f:(recover_host_services t))
;;

type capture_access =
  { scope : Scope.t
  ; host : host
  ; publication : imported option
  ; services : Services.t
  ; host_name : string
  ; capture : Run.t option
  ; capture_reason : string
  ; current : unit -> bool
  ; verify : unit -> (unit, P.Error.t) result
  ; verify_capture : unit -> (unit, P.Error.t) result
  }

let capture_access (t : t) ~open_published ~reconnect =
  let private_error = "The selected runtime has no current Studio authorization." in
  let visit = t.visit_generation in
  let build host ?publication services capture ~capture_reason ~current ~verify_capture =
    let epoch = host.approval_epoch in
    let current () =
      Int.equal visit t.visit_generation
      && Int.equal epoch host.approval_epoch
      && (not host.suspended)
      && host.endpoint.current ()
      && Services.is_current services
      && current ()
    in
    Ok
      { scope = host.scope
      ; host
      ; publication
      ; services
      ; host_name = Endpoint.name host.endpoint
      ; capture
      ; capture_reason
      ; current
      ; verify = (fun () -> Runtime.verify host.endpoint.runtime)
      ; verify_capture
      }
  in
  match selected_publication t with
  | Some (id, source) ->
    if not (source_available t source)
    then Error private_error
    else (
      let approval_epoch = source.host.approval_epoch in
      match Publication.execution_capture source.publication ~approval_epoch with
      | None -> Error open_published
      | Some (services, run) ->
        let current () =
          same_import t ~id ~source ~visit
          && equal_testing_source source.testing_source Published_bundle
          && Option.exists
               (Publication.execution_capture source.publication ~approval_epoch)
               ~f:(fun (next, selected) ->
                 phys_equal services next && Run.equal run selected)
        in
        build
          source.host
          ~publication:source
          services
          (Some run)
          ~capture_reason:"Open a verified published capture."
          ~current
          ~verify_capture:(fun () -> Ok ()))
  | None ->
    (match testing_host t with
     | None -> Error private_error
     | Some ({ connection = Ready (_, _, _, services); _ } as host)
       when Option.equal Int.equal host.services_epoch (Some host.approval_epoch)
            && Services.is_current services ->
       let copy = host.copy in
       let prepared = Option.bind copy ~f:(saved_prepared t host) in
       let current () =
         testing_selected t host
         && Option.is_none (selected_publication t)
         && (match host.connection with
             | Ready (_, _, _, next) -> phys_equal services next
             | Connecting | Unavailable _ -> false)
         && Option.equal phys_equal copy host.copy
         && Option.equal
              phys_equal
              prepared
              (Option.bind host.copy ~f:(saved_prepared t host))
       in
       let verify_capture () =
         match prepared with
         | Some prepared ->
           Local.verify_testing_capture
             t.local
             ~id:prepared.saved_id
             ~expected:prepared.saved
           |> Result.map_error ~f:(fun message ->
             P.Error.create Conflict ~message ~retryable:false ())
         | None -> Error (studio_unavailable "Select a verified saved capture.")
       in
       build
         host
         services
         (Option.map prepared ~f:(fun prepared -> prepared.run))
         ~capture_reason:
           "Capture a saved Project, then verify it against the selected host root."
         ~current
         ~verify_capture
     | Some { connection = Connecting; _ } -> Error "Connecting to the selected runtime…"
     | Some { connection = Unavailable _ | Ready _; _ } -> Error reconnect)
;;

let trace_capture_of_access t (access : capture_access) =
  Option.map access.capture ~f:(fun trace_run ->
    let open Option.Let_syntax in
    let working_copy =
      match access.publication with
      | Some source ->
        let%bind id, selected = current_import t in
        let%bind () = Option.some_if (phys_equal source selected) () in
        let%map saved =
          Publication.execution_saved
            source.publication
            ~approval_epoch:source.host.approval_epoch
            trace_run
        in
        id, saved
      | None ->
        let%bind copy = access.host.copy in
        let%map prepared =
          Option.filter copy.prepared ~f:(fun prepared ->
            Run.equal trace_run prepared.run)
        in
        prepared.saved_id, prepared.saved
    in
    { Console.trace_run; working_copy })
;;

let repl_trace_source t (access : capture_access) =
  let original = trace_capture_of_access t access in
  fun connection ->
    let open Option.Let_syntax in
    let%bind original = original in
    match access.publication with
    | None -> Some original
    | Some source ->
      let%bind services, trace_run =
        Publication.execution_capture
          source.publication
          ~approval_epoch:source.host.approval_epoch
      in
      Option.some_if
        (phys_equal (Services.connection services) connection
         && Run.Summary.equal (Run.summary trace_run) (Run.summary original.trace_run))
        { original with trace_run }
;;

let testing_access (t : t) =
  let open Result.Let_syntax in
  let%bind access =
    capture_access
      t
      ~open_published:"Open a verified published capture to test on its host."
      ~reconnect:"Reconnect the selected runtime to renew Testing."
  in
  let%map service =
    online_testing access.services
    |> Result.of_option ~error:"The selected runtime has no authorized Testing service."
  in
  let draft_edits_excluded =
    List.exists (Documents.tabs t.documents) ~f:(fun tab ->
      not (Gpuio.Editor_document.Status.equal (Documents.Tab.status tab) Clean))
  in
  { Testing_access.scope = access.scope
  ; connection = Services.connection access.services
  ; service
  ; host_name = access.host_name
  ; capture = access.capture
  ; capture_reason = access.capture_reason
  ; draft_edits_excluded
  ; current = access.current
  ; verify = access.verify
  ; verify_capture = access.verify_capture
  }
;;

module Repl_access = Console.Access

let repl_origin (t : t) host (publication : imported option) =
  let admitted_epoch = host.approval_epoch in
  let host_name = Endpoint.name host.endpoint in
  let available () =
    route_active t.route
    && (not host.suspended)
    && host.endpoint.current ()
    && List.exists t.available ~f:(Endpoint.equal host.endpoint)
  in
  let services ~approval_epoch =
    match publication with
    | Some source -> Publication.services source.publication ~approval_epoch
    | None ->
      if Option.equal Int.equal host.services_epoch (Some approval_epoch)
      then host.services
      else None
  in
  let resolve () =
    let approval_epoch = host.approval_epoch in
    let visit = t.visit_generation in
    Option.map (services ~approval_epoch) ~f:(fun services ->
      { Console.scope = host.scope
      ; host_name
      ; services
      ; current =
          (fun () ->
            available ()
            && Int.equal visit t.visit_generation
            && Int.equal approval_epoch host.approval_epoch
            && Services.is_current services)
      ; verify = (fun () -> Runtime.verify host.endpoint.runtime)
      })
  in
  let can_reconnect () =
    available ()
    && Option.for_all (services ~approval_epoch:host.approval_epoch) ~f:(fun services ->
      (not (Services.is_current services)) || Services.can_retry_repl services)
  in
  let reconnect () =
    if not (can_reconnect ())
    then Effect.Ignore
    else (
      match publication with
      | None ->
        Effect.of_thunk (fun () -> if can_reconnect () then recover_host_services t host)
      | Some source ->
        let approval_epoch = host.approval_epoch in
        let current () = available () && Int.equal approval_epoch host.approval_epoch in
        (match services ~approval_epoch with
         | Some services when Services.is_current services ->
           Publication.retry_services source.publication ~approval_epoch ~current
         | Some _ | None ->
           Publication.open_published source.publication ~approval_epoch ~current))
  in
  { Console.runtime = host.endpoint.runtime
  ; resolve
  ; permits_offline_view =
      (fun () -> available () && Int.equal admitted_epoch host.approval_epoch)
  ; host_name
  ; can_reconnect
  ; reconnect
  }
;;

let repl_setup t =
  let selected = selected_repl_setup t in
  let can_reconnect =
    match Console.can_reconnect t.console with
    | Some available -> available
    | None ->
      (match selected_publication t with
       | Some (_, source) ->
         source_available t source
         && Publication.can_open_published
              source.publication
              ~approval_epoch:source.host.approval_epoch
       | None -> selected.can_reconnect)
  in
  { selected with can_reconnect }
;;

let reconnect_repl t =
  match Console.reconnect t.console with
  | Some response -> response
  | None ->
    (match selected_publication t with
     | Some _ -> open_published t
     | None ->
       Effect.of_thunk (fun () ->
         if (repl_setup t).can_reconnect
         then Option.iter (testing_host t) ~f:(recover_host_services t)))
;;

let repl_offline t = Console.offline_view t.console

type repl_retirement = Console.retirement

let repl_retirement t = Console.retirement t.console
let can_release_repl t retirement = Console.can_release t.console retirement

let release_repl t retirement =
  let released = Console.release t.console retirement in
  if released then publish t;
  released
;;

let repl_access t =
  let selected =
    capture_access
      t
      ~open_published:"Open a verified published capture on its host."
      ~reconnect:"Reconnect the selected runtime to renew Studio access."
    |> Result.map ~f:(fun access ->
      { Console.binding =
          { scope = access.scope
          ; host_name = Endpoint.name access.host.endpoint
          ; services = access.services
          ; current = access.current
          ; verify = access.verify
          }
      ; origin = repl_origin t access.host access.publication
      ; capture = access.capture
      ; capture_reason = access.capture_reason
      ; verify_capture = access.verify_capture
      ; trace_source = repl_trace_source t access
      })
  in
  Console.access t.console ~selected
;;

module Trace_destination = struct
  type t =
    { copy : int
    ; member : Source.Portable_path.t
    ; source : Chatml_source.t
    }
end

type trace_producer =
  { connection : Agent_client.Connection.t
  ; receipts : unit -> Trace_receipt.t list
  ; current : unit -> bool
  ; verify : unit -> (unit, P.Error.t) result
  ; capture : unit -> Console.trace_capture option
  }

let trace_producers t =
  let current_access =
    capture_access
      t
      ~open_published:"Open the published capture."
      ~reconnect:"Reconnect Studio."
    |> Result.ok
  in
  let testing =
    let open Option.Let_syntax in
    let%bind access = current_access in
    let%map service = online_testing access.services in
    { connection = Services.connection access.services
    ; receipts = (fun () -> Trace_receipt.testing service)
    ; current =
        (fun () ->
          access.current ()
          && Option.exists (online_testing access.services) ~f:(phys_equal service))
    ; verify = access.verify
    ; capture = (fun () -> trace_capture_of_access t access)
    }
  in
  let repl =
    let open Option.Let_syntax in
    let%map access = repl_access t |> Result.ok in
    { connection = access.connection
    ; receipts = (fun () -> Trace_receipt.repl access.service)
    ; current = access.current
    ; verify = access.verify
    ; capture = (fun () -> Console.original_trace t.console access)
    }
  in
  List.filter_opt [ testing; repl ]
;;

let producer_allows (producer : trace_producer) receipt =
  producer.current ()
  && Option.exists
       (Agent_client.Connection.initialization producer.connection)
       ~f:(Trace_receipt.allows receipt)
;;

let trace_receipts t =
  List.concat_map (trace_producers t) ~f:(fun producer ->
    List.filter (producer.receipts ()) ~f:(producer_allows producer))
;;

let producer_has_receipt producer receipt =
  producer_allows producer receipt
  && List.exists (producer.receipts ()) ~f:(Trace_receipt.equal receipt)
;;

let trace_producer t receipt =
  List.find (trace_producers t) ~f:(fun producer -> producer_has_receipt producer receipt)
;;

let trace_capture (producer : trace_producer) receipt =
  Option.filter (producer.capture ()) ~f:(fun capture ->
    Run.Summary.equal (Run.summary capture.trace_run) (Trace_receipt.capture receipt))
;;

let trace_route t receipt =
  Option.map (trace_producer t receipt) ~f:(fun producer ->
    let current () = producer_has_receipt producer receipt in
    let resolve_capture () =
      let open Result.Let_syntax in
      let%map capture =
        Option.filter (trace_capture producer receipt) ~f:(fun _ -> current ())
        |> Result.of_option
             ~error:
               (P.Error.create
                  Operation_not_found
                  ~message:"The original trace source capture is no longer available."
                  ~retryable:false
                  ())
      in
      capture.trace_run
    in
    Trace.Route.create
      producer.connection
      ~current
      ~verify:producer.verify
      ~resolve_capture)
;;

let trace_destination t receipt location =
  let open Option.Let_syntax in
  let%bind producer = trace_producer t receipt in
  let%bind capture = trace_capture producer receipt in
  let%bind copy, saved = capture.working_copy in
  let%bind () =
    Option.some_if
      (Option.exists (Local.view t.local).active ~f:(fun (_, active) ->
         Int.equal copy active))
      ()
  in
  let%map member, source =
    Saved.member
      saved
      (Trace.Wire.Location.source location)
      ~digest:(Trace.Wire.Location.digest location)
  in
  { Trace_destination.copy; member; source }
;;

let observe_trace_member (t : t) (destination : Trace_destination.t) =
  Local.observe_trace_member t.local ~copy:destination.copy destination.member
;;

let owns_local_copy (t : t) = Local.owns_copy t.local

let open_captured t source_id ~on_selected =
  with_copy t (fun host client copy ->
    match Option.bind copy.project ~f:selected_capture with
    | Some capture
      when List.exists (Sources.Capture.sources capture) ~f:(fun source ->
             Chatml_source.Id.equal source_id (Sources.A.Source.id source)) ->
      run
        t
        host
        ~f:(fun () -> Sources.read_source client capture source_id)
        ~on_ok:(fun source ->
          Documents.open_source
            t.documents
            ~copy:copy.id
            ~origin:
              (Captured
                 (Sources.A.Context.Expected.of_view (Sources.Capture.context capture)))
            ~label:(Chatml_source.Id.relative_path source_id)
            source
            ~authorized:(may_mount host copy)
            ~on_selected
            ~still_current:(fun () ->
              is_copy t host copy
              && Option.exists
                   (Option.bind copy.project ~f:selected_capture)
                   ~f:(phys_equal capture)))
    | Some _ | None -> Effect.Ignore)
;;
