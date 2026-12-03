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
module Run = Studio_testing.Run_capture

module Endpoint = struct
  type t =
    { name : string
    ; runtime : Runtime.t
    ; borrowed : bool
    ; current : unit -> bool
    }

  let create ?(borrowed = false) ~name runtime ~current =
    { name; runtime; borrowed; current }
  ;;

  let name t = t.name
  let is_borrowed t = t.borrowed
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
  | Ready of Sources.t * Read.Root.t list * Testing.t option
  | Unavailable of string

type host =
  { endpoint : Endpoint.t
  ; scope : Scope.t
  ; mutable connection : connection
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

type t =
  { app : App.t
  ; documents : Documents.t
  ; analysis : Studio_analysis.t
  ; local : Local.t
  ; changes : int Var.t
  ; mutable route : Route.t
  ; mutable available : Endpoint.t list
  ; mutable hosts : host list
  ; mutable active : host option
  ; next_id : unit -> int
  }

let create app ~env =
  let documents = Documents.create app ~clock:env#mono_clock in
  let changes = Var.create 0 in
  let changed () = Var.set changes (Var.get changes + 1) in
  let serial = ref 0 in
  let next_id () =
    Int.incr serial;
    !serial
  in
  let local = Local.create app ~env ~documents ~next_id ~changed in
  { app
  ; documents
  ; analysis = Studio_analysis.create app ~clock:env#mono_clock
  ; local
  ; changes
  ; route = Library
  ; available = []
  ; hosts = []
  ; active = None
  ; next_id
  }
;;

let documents t = t.documents
let file_edits t = Local.file_edits t.local
let file_target t = Local.file_target t.local
let pick_local t = Local.pick_local t.local
let select_local t = Local.select_local t.local
let can_rename t = Local.can_rename t.local
let create_chatmd t = Local.create_chatmd t.local
let rename_chatmd t = Local.rename_chatmd t.local
let can_capture t = Local.can_capture t.local
let capture_saved t = Local.capture_saved t.local
let changes t = Var.value t.changes
let publish t = Var.set t.changes (Var.get t.changes + 1)

let route_active = function
  | Route.Studio _ -> true
  | Library | Runtime_hosts | Conversation _ | Selected_conversation _ -> false
;;

let selected t =
  if route_active t.route && not (Local.active t.local)
  then
    Option.filter t.active ~f:(fun host ->
      (not host.suspended) && host.endpoint.current ())
  else None
;;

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
    | Ready (sources, _, _) ->
      let project =
        Option.map copy.project ~f:(fun project ->
          project.declaration, project_target project, project.environment)
      in
      Some
        (Analysis.Host
           { runtime = host.endpoint.runtime; sources; root = copy.root; project }))
;;

let analysis_request t =
  Option.bind (analysis_scope t) ~f:(fun scope ->
    let route = t.route in
    let approval = Option.map (selected t) ~f:(fun host -> host, host.approval_epoch) in
    let authority_current () =
      Route.equal route t.route
      && Option.for_all approval ~f:(fun (host, epoch) ->
        current t host && host.approval_epoch = epoch)
      && Option.exists (analysis_scope t) ~f:(Studio_analysis_scope.equal scope)
    in
    let authority_epoch = Option.value_map approval ~default:0 ~f:snd in
    Studio_analysis.request t.documents ~scope ~authority_epoch ~authority_current)
;;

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

let start_host t endpoint =
  let scope = Scope.child (App.scope t.app) ~name:"Studio authoring host" in
  Option.map (Result.ok scope) ~f:(fun scope ->
    let host =
      { endpoint
      ; scope
      ; connection = Connecting
      ; copies = []
      ; copy = None
      ; busy = false
      ; message = None
      ; suspended = false
      ; approval_epoch = 0
      }
    in
    t.hosts <- host :: t.hosts;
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
            ~finally:(fun () ->
              Eio.Cancel.protect (fun () -> Agent_client.Connection.close connection))
            ~f:(fun () ->
              let%bind client = Sources.create connection in
              let%bind roots = Sources.roots client in
              let testing = Testing.create connection |> Result.ok in
              let%bind () = Runtime.verify endpoint.runtime in
              Scope.Expert.enqueue scope (fun () ->
                if endpoint.current ()
                then (
                  host.connection <- Ready (client, roots, testing);
                  publish t));
              let stop, _ = Eio.Promise.create () in
              Eio.Promise.await stop))
        ~on_result:(fun outcome ->
          Effect.of_thunk (fun () ->
            let issue =
              match outcome with
              | Ok (Error error) -> read_failed error
              | _ -> "The runtime's Studio connection is unavailable."
            in
            host.connection <- Unavailable issue;
            publish t))
    in
    if Result.is_error outcome
    then host.connection <- Unavailable "The Studio connection could not be started.";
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

let suspend_borrowed t =
  List.iter t.hosts ~f:(fun host ->
    if host.endpoint.borrowed && not host.suspended
    then (
      host.suspended <- true;
      host.approval_epoch <- host.approval_epoch + 1));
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
  ; members : string list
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
      | Some { connection = Ready (_, roots, _); busy; message; _ } ->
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
       | Some { connection = Ready (_, _, Some testing); _ }, Some _
         when Studio_saved_project.can_prepare testing -> Local.saved_projects t.local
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
       then local.members
       else Option.value_map copy ~default:[] ~f:(fun copy -> copy.members))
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

let retry t =
  Effect.of_thunk (fun () ->
    match selected t with
    | Some ({ connection = Unavailable _; _ } as host) ->
      Scope.cancel host.scope;
      t.hosts <- List.filter t.hosts ~f:(fun other -> not (phys_equal host other));
      extend_current_host t (Some host.endpoint);
      publish t
    | Some _ | None -> ())
;;

let with_selected t f =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match selected t with
       | Some ({ busy = false; connection = Ready (client, roots, _); _ } as host) ->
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

let may_mount host copy () =
  (not host.suspended)
  && host.endpoint.current ()
  && List.exists host.copies ~f:(phys_equal copy)
;;

let retire_later host retire =
  Scope.start host.scope ~f:retire ~on_result:(fun _ -> Effect.Ignore) |> ignore
;;

let run ?(describe_error = read_failed) ?discard t (host : host) ~f ~on_ok =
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
          if not (current t host)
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

let open_root t root =
  with_selected t (fun host client roots ->
    if not (List.exists roots ~f:(root_equal root))
    then Effect.Ignore
    else (
      match List.find host.copies ~f:(fun copy -> root_equal copy.root root) with
      | Some copy ->
        Effect.of_thunk (fun () ->
          if current t host
          then (
            host.copy <- Some copy;
            Documents.select_copy t.documents (Some copy.id);
            publish t))
      | None when List.length host.copies >= 8 ->
        Effect.of_thunk (fun () ->
          host.message <- Some "Studio has reached its retained source-root limit.";
          publish t)
      | None ->
        run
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

let prepare_saved t id =
  with_copy t (fun host _ copy ->
    match host.connection, Local.saved_project t.local id with
    | Ready (_, _, Some testing), Some saved when Studio_saved_project.has_entry saved ->
      let retire capture = ignore (Run.close capture : (unit, P.Error.t) result) in
      let approval_epoch = host.approval_epoch in
      let still_selected () =
        is_copy t host copy
        && Int.equal host.approval_epoch approval_epoch
        && Option.exists (Local.saved_project t.local id) ~f:(phys_equal saved)
      in
      run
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
          then Studio_saved_project.prepare testing ~root:copy.root saved
          else Error (studio_unavailable "The selected saved capture changed."))
        ~on_ok:(fun capture ->
          Effect.of_thunk (fun () ->
            if still_selected ()
            then (
              Option.iter copy.prepared ~f:(fun previous ->
                retire_later host (fun () -> retire previous.run));
              copy.prepared
              <- Some { saved_id = id; saved; run = capture; approval_epoch };
              publish t)
            else retire_later host (fun () -> retire capture)))
    | _ -> Effect.Ignore)
;;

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
