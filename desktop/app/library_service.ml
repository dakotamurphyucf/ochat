open! Core
module P = Agent_protocol
module C = Agent_client

let denied message = P.Error.create Permission_denied ~message ~retryable:false ()

let features =
  [ P.History_budget.feature
  ; P.Session_lifecycle.Observed_attach.feature
  ; P.Session_lifecycle.Retained_delete.feature
  ]
;;

module Scope = struct
  type approval =
    | Embedded
    | Named of Ochat_desktop_hosts.Runtime_profile.t

  type admission =
    | Unverified
    | Verified of P.Initialize.Response.t
    | Fenced

  type read_peer =
    { connection : C.Connection.t
    ; initialized : P.Initialize.Response.t
    ; lock : Eio.Mutex.t
    ; clock : float Eio.Time.clock_ty Eio.Time.clock
    }

  type t =
    { server_id : P.Id.Server.t
    ; principal_id : P.Id.Principal.t
    ; authentication_kind : string
    ; approval : approval
    ; current : unit -> bool
    ; with_approval : (unit -> unit) -> (unit, P.Error.t) Result.t
    ; connect : sw:Eio.Switch.t -> (C.Connection.t, P.Error.t) Result.t
    ; admission : admission ref
    ; read_peer : read_peer option
    }

  let create
        ~server_id
        ~principal_id
        ~authentication_kind
        ~approval
        ~current
        ~with_approval
        ~connect
    =
    { server_id
    ; principal_id
    ; authentication_kind
    ; approval
    ; current
    ; with_approval
    ; connect
    ; admission = ref Unverified
    ; read_peer = None
    }
  ;;

  let embedded runtime ~current =
    let module Runtime = Ochat_desktop_session.Session_runtime in
    let authority = Runtime.authority runtime in
    let principal = Runtime.Authority.principal authority in
    create
      ~server_id:(Runtime.Authority.server_id authority)
      ~principal_id:principal.id
      ~authentication_kind:principal.authentication_kind
      ~approval:Embedded
      ~current
      ~with_approval:(fun run ->
        run ();
        Ok ())
      ~connect:(fun ~sw:_ ->
        Runtime.connect_with_features runtime ~features ~max_inbound_event_bytes:None
        |> Result.map ~f:fst
        |> Result.map_error ~f:(function Unavailable error | Authority_changed error ->
            error))
  ;;

  type identity =
    { approval : approval
    ; server_id : P.Id.Server.t
    ; principal_id : P.Id.Principal.t
    ; authentication_kind : string
    }

  let identity (t : t) =
    { approval = t.approval
    ; server_id = t.server_id
    ; principal_id = t.principal_id
    ; authentication_kind = t.authentication_kind
    }
  ;;

  let server_id (t : t) = t.server_id

  let is_current t =
    t.current ()
    &&
    match !(t.admission) with
    | Fenced -> false
    | Unverified | Verified _ -> true
  ;;

  let restrict t ~current = { t with current = (fun () -> t.current () && current ()) }

  let verified t f =
    is_current t
    &&
    match !(t.admission) with
    | Verified initialized -> f initialized
    | Unverified | Fenced -> false
  ;;

  let has_scope t scope =
    verified t (fun response -> P.Principal.has_scope response.principal scope)
  ;;

  let has_feature t feature =
    verified t (fun response ->
      List.mem response.enabled_features feature ~equal:String.equal)
  ;;

  let is_verified t = verified t (fun _ -> true)

  let matches_identity (left : t) (right : identity) =
    P.Id.Server.equal left.server_id right.server_id
    && P.Id.Principal.equal left.principal_id right.principal_id
    && String.equal left.authentication_kind right.authentication_kind
    &&
    match left.approval, right.approval with
    | Embedded, Embedded -> true
    | Named a, Named b ->
      (match Ochat_desktop_hosts.Runtime_profile.same_approval a b with
       | Ok same -> same
       | Error _ -> false)
    | Embedded, Named _ | Named _, Embedded -> false
  ;;

  let same_approval left right = matches_identity left (identity right)

  let publish t f =
    let retired () = denied "This library selection is no longer authorized." in
    if not (is_current t)
    then Error (retired ())
    else (
      let applied = ref false in
      match
        t.with_approval (fun () ->
          if is_current t
          then (
            f ();
            applied := true))
      with
      | Ok () when !applied -> Ok ()
      | Ok () -> Error (retired ())
      | Error _ ->
        Error (denied "This account's current runtime approval could not be verified."))
  ;;

  let check t = publish t Fn.ignore

  let matches (t : t) (initialized : P.Initialize.Response.t) =
    P.Id.Server.equal t.server_id initialized.server_id
    && P.Id.Principal.equal t.principal_id initialized.principal.id
    && String.equal t.authentication_kind initialized.principal.authentication_kind
    &&
    match !(t.admission) with
    | Unverified -> true
    | Verified previous ->
      P.Scope.Set.equal previous.principal.scopes initialized.principal.scopes
    | Fenced -> false
  ;;

  let with_connection t f =
    Eio.Switch.run
    @@ fun sw ->
    let open Result.Let_syntax in
    let%bind () = check t in
    let%bind connection =
      match t.connect ~sw with
      | Error ({ P.Error.code = Permission_denied | Unauthenticated; _ } as error) ->
        t.admission := Fenced;
        Error error
      | result -> result
    in
    Exn.protect
      ~finally:(fun () -> Eio.Cancel.protect (fun () -> C.Connection.close connection))
      ~f:(fun () ->
        let%bind () = check t in
        match C.Connection.initialization connection with
        | Some initialized when matches t initialized ->
          t.admission := Verified initialized;
          f connection
        | _ ->
          t.admission := Fenced;
          Error (denied "This connection no longer represents the selected account."))
  ;;

  let with_read_peer t ~clock connection =
    match C.Connection.initialization connection with
    | Some initialized when matches t initialized && is_current t ->
      let peer = { connection; initialized; lock = Eio.Mutex.create (); clock } in
      Ok { t with admission = ref (Verified initialized); read_peer = Some peer }
    | _ -> Error (denied "The catalog connection no longer represents this account.")
  ;;

  let borrow_connection t f =
    match t.read_peer with
    | None -> with_connection t f
    | Some peer ->
      Eio.Mutex.use_ro peer.lock (fun () ->
        let open Result.Let_syntax in
        let%bind () = check t in
        if
          Option.exists
            (C.Connection.initialization peer.connection)
            ~f:(phys_equal peer.initialized)
        then
          (* Retiring a query cancels its delivery, not the shared HTTP/SSE
             connection. Its admitted read is still bounded independently. *)
          Eio.Cancel.protect (fun () ->
            Eio.Time.with_timeout peer.clock 10. (fun () -> Ok (f peer.connection))
            |> Result.map_error ~f:(fun `Timeout ->
              P.Error.create
                Interrupted
                ~message:"The catalog read timed out."
                ~retryable:true
                ())
            |> Result.join)
        else Error (denied "The catalog connection is no longer current."))
  ;;

  let read t f =
    let open Result.Let_syntax in
    let result = borrow_connection t f in
    let%bind () = check t in
    result
  ;;

  type pending =
    { origin : t
    ; command : C.Connection.pending_command
    }

  type 'a outcome =
    | Settled of ('a, P.Error.t) Result.t
    | Uncertain of pending

  let write t ~method_name send =
    match
      with_connection t (fun connection ->
        let result = send connection in
        let pending =
          List.filter (C.Connection.pending_commands connection) ~f:(fun command ->
            String.equal method_name (C.Connection.pending_identity command).method_name)
        in
        Ok (result, pending))
    with
    | Error _ as error -> Settled error
    | Ok (result, []) -> Settled result
    | Ok (_, command :: _) -> Uncertain { origin = t; command }
  ;;

  let reconcile t pending =
    if not (same_approval t pending.origin)
    then Error (denied "The original request belongs to a retired host selection.")
    else
      read t (fun connection ->
        let open Result.Let_syntax in
        let%bind () = C.Connection.adopt_pending connection [ pending.command ] in
        C.Connection.reconcile connection pending.command)
  ;;
end

module Catalog_activity = struct
  type t =
    | Active
    | Observed of P.Session.observed_state

  let project ~view_security_state (session : P.Session.t) =
    match session.observed_state with
    | (Running_turn _ | Waiting_for_permission _) when not view_security_state -> Active
    | state -> Observed state
  ;;

  let for_scope scope =
    project ~view_security_state:(Scope.has_scope scope View_security_state)
  ;;

  let require_security scope =
    let check () =
      if Scope.has_scope scope View_security_state
      then Ok ()
      else Error (denied "This account cannot view pending requests.")
    in
    if Scope.is_verified scope then check () else Scope.read scope (fun _ -> check ())
  ;;

  let is_running = function
    | Active | Observed (Running_turn _) -> true
    | Observed _ -> false
  ;;

  let pending = function
    | Observed (Waiting_for_permission id) -> Some id
    | Active | Observed _ -> None
  ;;
end

let session_status scope reference =
  let module Lifecycle = P.Session_lifecycle in
  let open Result.Let_syntax in
  if not (P.Id.Server.equal (Scope.server_id scope) (P.Session_ref.server_id reference))
  then Error (denied "This session belongs to another runtime.")
  else
    Scope.read scope (fun connection ->
      let session_id = P.Session_ref.session_id reference in
      let history =
        P.History.Window_request.{ position = Tail 1; limit = 1; effective = false }
      in
      match
        C.Connection.request
          connection
          (Session_get { session_id; history = Some history })
      with
      | Error _ as error -> error
      | Ok (Session_get snapshot) ->
        let fields = P.Public.Snapshot.fields snapshot in
        (match fields.lifecycle with
         | Some lifecycle
           when Lifecycle.Observation.matches_session lifecycle fields.session
                && P.Session_ref.equal
                     reference
                     (Lifecycle.Expected.reference
                        (Lifecycle.Observation.expected lifecycle)) ->
           Ok (fields.session, lifecycle)
         | Some _ | None ->
           Error (denied "The host did not verify this session lifecycle."))
      | Ok _ -> Error (P.Error.invalid_request "Unexpected session observation."))
;;

module Offered = struct
  type 'a t =
    { scope : Scope.t
    ; data : 'a
    }

  let row t = if Scope.is_current t.scope then Some t.data else None

  let page scope (page : 'a P.Page.t) =
    let items = List.map page.items ~f:(fun data -> { scope; data }) in
    { page with items }
  ;;
end

module Selection = struct
  type subject =
    | New_session of
        { prompt : P.Prompt.t
        ; workspace : P.Workspace.t
        }
    | Retained of
        { expected : P.Session_lifecycle.Expected.t
        ; session : P.Session.t
        }

  type t =
    { scope : Scope.t
    ; subject : subject
    }

  let subject t =
    if Scope.is_current t.scope
    then Ok t.subject
    else Error (denied "This library selection has been retired.")
  ;;

  type admission =
    { approval : Scope.approval
    ; server_id : P.Id.Server.t
    ; principal_id : P.Id.Principal.t
    ; authentication_kind : string
    ; subject : subject
    }

  let admission t =
    Result.map (Scope.check t.scope) ~f:(fun () ->
      { approval = t.scope.approval
      ; server_id = t.scope.server_id
      ; principal_id = t.scope.principal_id
      ; authentication_kind = t.scope.authentication_kind
      ; subject = t.subject
      })
  ;;

  let can_read_transcript scope = Scope.has_scope scope View_session_transcript

  let available_for_open (row : P.Session_catalog.t) =
    (not row.archived)
    && P.Session_lifecycle.Result.Admission.equal row.admission Automatic
  ;;

  let can_open_catalog_row scope row = can_read_transcript scope && available_for_open row

  let for_catalog_row scope (row : P.Session_catalog.t) =
    let open Result.Let_syntax in
    let%bind () = Scope.check scope in
    if not (can_read_transcript scope)
    then Error (denied "This account cannot open session transcripts.")
    else if not (available_for_open row)
    then
      Error
        (P.Error.invalid_request "Restore or allow resume before opening this session.")
    else (
      let%map expected =
        P.Session_catalog.lifecycle_expected row ~server_id:(Scope.server_id scope)
      in
      { scope; subject = Retained { expected; session = row.session } })
  ;;

  let for_create scope ~prompt ~workspace =
    let open Result.Let_syntax in
    let { Offered.scope = offered_prompt; data = (prompt : P.Prompt.t) } = prompt in
    let { Offered.scope = offered_workspace; data = (workspace : P.Workspace.t) } =
      workspace
    in
    let%bind () =
      if phys_equal scope offered_prompt && phys_equal scope offered_workspace
      then Ok ()
      else Error (denied "Choose an agent and workspace from the current host catalog.")
    in
    Scope.read scope (fun connection ->
      let%bind current_prompt = C.Catalog.get_prompt connection prompt.id in
      let%bind () = Scope.check scope in
      let%bind current_workspace = C.Catalog.get_workspace connection workspace.id in
      if
        not
          (P.Id.Prompt_definition.equal current_prompt.id prompt.id
           && P.Id.Workspace_definition.equal current_workspace.id workspace.id)
      then Error (denied "The host returned a different catalog selection.")
      else if
        not (P.Workspace.equal_availability current_workspace.availability Available)
      then
        Error
          (P.Error.create
             Workspace_unavailable
             ~message:"This workspace is unavailable on the selected runtime."
             ~retryable:false
             ())
      else if
        not
          (current_prompt.enabled
           && P.Prompt.equal_availability current_prompt.availability Available
           && Option.is_some current_prompt.current_revision
           && List.mem
                current_prompt.allowed_workspaces
                current_workspace.id
                ~equal:P.Id.Workspace_definition.equal)
      then
        Error
          (P.Error.create
             Prompt_unavailable
             ~message:"This agent definition is unavailable for the selected workspace."
             ~retryable:false
             ())
      else if
        not
          (Option.equal
             P.Id.Prompt_revision.equal
             prompt.current_revision
             current_prompt.current_revision)
      then
        Error
          (P.Error.create
             Conflict
             ~message:"The agent definition changed. Review the current revision first."
             ~retryable:true
             ())
      else
        Ok
          { scope
          ; subject =
              New_session { prompt = current_prompt; workspace = current_workspace }
          })
  ;;

  let for_retained scope reference =
    let module Lifecycle = P.Session_lifecycle in
    let open Result.Let_syntax in
    let%bind session, lifecycle = session_status scope reference in
    if
      Lifecycle.Result.Status.equal (Lifecycle.Observation.status lifecycle) Active
      && Lifecycle.Result.Admission.equal
           (Lifecycle.Observation.admission lifecycle)
           Automatic
    then
      Ok
        { scope
        ; subject =
            Retained { expected = Lifecycle.Observation.expected lifecycle; session }
        }
    else Error (P.Error.invalid_request "The session lifecycle could not be verified.")
  ;;

  let create_spec t ~(defaults : P.Session.Spec.t) ~name =
    let open Result.Let_syntax in
    let%bind () = Scope.check t.scope in
    let%bind subject = subject t in
    let name = String.strip name in
    if String.is_empty name
    then Error (P.Error.invalid_request "Enter a session name.")
    else (
      match subject with
      | Retained _ ->
        Error (P.Error.invalid_request "A saved session cannot create another session.")
      | New_session { prompt; workspace } ->
        P.Session.Spec.create
          ~execution_host:defaults.execution_host
          ~prompt:(Catalog prompt.id)
          ~workspace:(Configured workspace.id)
          ~liveness:defaults.liveness
          ~persistence:defaults.persistence
          ~start_immediately:false
          ~display_name:name
          ~labels:defaults.labels
          ())
  ;;
end

let page ~limit : P.Page.Request.t = { limit; cursor = None }

let catalog_query ~organization ~workspace_id ~archive =
  P.Session.List_request.
    { page = page ~limit:10
    ; desired_state = None
    ; prompt_id = None
    ; workspace_id
    ; owner_principal_id = None
    ; organization
    ; labels = []
    ; sort = { field = Updated_at; direction = Descending }
    ; archive
    ; creator_principal_id = None
    ; active_owner_principal_id = None
    }
;;

let matches_name_or_tag (row : P.Session_catalog.t) ~term =
  let substring = String.lowercase term in
  let contains value = String.is_substring (String.lowercase value) ~substring in
  String.is_empty substring
  || Option.exists row.session.spec.display_name ~f:contains
  || List.exists row.session.spec.labels ~f:(fun (key, _) -> contains key)
;;

let sessions scope query =
  Scope.read scope (fun connection -> C.Admin.list_sessions_page connection query)
;;

let prompts scope page =
  Scope.read scope (fun connection ->
    C.Catalog.prompts_page connection { page; enabled = None; available = None }
    |> Result.map ~f:(Offered.page scope))
;;

let workspaces scope page =
  Scope.read scope (fun connection ->
    C.Catalog.workspaces_page
      connection
      { page; kind = None; access = None; available = None }
    |> Result.map ~f:(Offered.page scope))
;;

let original_workspace_id (session : P.Session.t) =
  match session.spec.workspace with
  | Configured id -> Some id
  | Current | Local_path _ -> None
;;

let workspace scope id =
  Scope.read scope (fun connection ->
    let%bind.Result data = C.Catalog.get_workspace connection id in
    if P.Id.Workspace_definition.equal data.id id
    then Ok { Offered.scope; data }
    else Error (denied "The host returned a different workspace."))
;;

let groups scope page list =
  let query =
    P.Organization_request.List.
      { host_id = Scope.server_id scope; creator_principal_id = None; page }
  in
  Scope.read scope (fun connection -> list connection query)
;;

let projects scope page = groups scope page C.Admin.list_projects_page
let collections scope page = groups scope page C.Admin.list_collections_page

module Search = struct
  type t =
    { scope : Scope.t
    ; initial : P.Search_query.t
    }

  let create scope (catalog : P.Session.List_request.t) ~term =
    let catalog =
      { catalog with
        page = page ~limit:24
      ; sort = { field = Created_at; direction = Ascending }
      }
    in
    P.Search_query.create
      ~server_id:(Scope.server_id scope)
      ~term
      ~catalog
      ~scan_limit:128
    |> Result.map ~f:(fun initial -> { scope; initial })
  ;;

  let page t cursor =
    let open Result.Let_syntax in
    let term = P.Search_query.term t.initial in
    let server_id = P.Search_query.server_id t.initial in
    let catalog = P.Search_query.catalog t.initial in
    let catalog = { catalog with page = { catalog.page with cursor } } in
    let%bind query =
      P.Search_query.create
        ~server_id
        ~term
        ~catalog
        ~scan_limit:(P.Search_query.scan_limit t.initial)
    in
    Scope.read t.scope (fun connection ->
      let%bind result =
        C.Conversation_search.page
          (C.Conversation_search.create connection ~server_id)
          query
      in
      if
        List.for_all (P.Search_page.hits result) ~f:(fun hit ->
          P.Id.Server.equal server_id (P.Session_ref.server_id (P.Search_hit.session hit)))
      then Ok result
      else Error (P.Error.invalid_request "Search results belong to a different runtime."))
  ;;

  let anchor hit =
    P.History.Window_request.
      { id = P.Search_hit.history_id hit
      ; content_revision = P.Search_hit.content_revision hit
      ; generation = P.Search_hit.generation hit
      }
  ;;

  let same_hit a b =
    let left = anchor a in
    let right = anchor b in
    P.Session_ref.equal (P.Search_hit.session a) (P.Search_hit.session b)
    && Int.equal left.generation right.generation
    && P.History.Id.equal left.id right.id
    && P.History.Content_revision.equal left.content_revision right.content_revision
    && Int.equal (P.Search_hit.part_index a) (P.Search_hit.part_index b)
  ;;

  let open_hit t hit =
    let open Result.Let_syntax in
    let%bind request = P.Search_navigation.Request.create ~query:t.initial ~hit in
    Scope.read t.scope (fun connection ->
      let server_id = Scope.server_id t.scope in
      let client = C.Conversation_search.create connection ~server_id in
      let%bind response = C.Conversation_search.navigate client request in
      match response with
      | Current { hit = checked; _ } when not (same_hit hit checked) ->
        Error (denied "The saved search result no longer identifies this passage.")
      | Current _ | Changed _ | Unavailable -> Ok response)
  ;;

  let admit_hit t ~authority hit =
    let open Result.Let_syntax in
    let changed () =
      P.Error.invalid_request "The result changed. Search again to find it."
    in
    let%bind () = Scope.check authority in
    if not (Scope.same_approval authority t.scope)
    then Error (changed ())
    else (
      let%bind result = open_hit { t with scope = authority } hit in
      match result with
      | Changed _ | Unavailable -> Error (changed ())
      | Current { hit; context = _ } ->
        let%bind selection =
          Selection.for_retained authority (P.Search_hit.session hit)
        in
        let%bind admission = Selection.admission selection in
        (match admission.subject with
         | Retained { expected; _ }
           when Int.equal
                  (P.Session_lifecycle.Expected.generation expected)
                  (P.Search_hit.generation hit) -> Ok (admission, anchor hit)
         | Retained _ | New_session _ -> Error (changed ())))
  ;;
end
