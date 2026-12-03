open! Core
module P = Agent_protocol
module C = Agent_client
module L = P.Session_lifecycle

let conflict message = P.Error.create Conflict ~message ~retryable:false ()

let inspect connection ~(initialized_as : P.Initialize.Response.t) reference =
  let open Result.Let_syntax in
  let current_link () =
    P.Id.Server.equal initialized_as.server_id (P.Session_ref.server_id reference)
    && Option.exists
         (C.Connection.initialization connection)
         ~f:(phys_equal initialized_as)
  in
  if not (current_link ())
  then Error (conflict "The session belongs to another initialized runtime.")
  else (
    let session_id = P.Session_ref.session_id reference in
    let history =
      P.History.Window_request.{ position = Tail 1; limit = 1; effective = false }
    in
    let%bind snapshot =
      match
        C.Connection.request
          connection
          (Session_get { session_id; history = Some history })
      with
      | Ok (Session_get snapshot) -> Ok snapshot
      | Ok _ -> Error (P.Error.invalid_request "Unexpected retained session observation.")
      | Error _ as failure -> failure
    in
    let fields = P.Public.Snapshot.fields snapshot in
    match fields.lifecycle with
    | Some lifecycle
      when current_link ()
           && L.Observation.matches_session lifecycle fields.session
           && P.Session_ref.equal
                (L.Expected.reference (L.Observation.expected lifecycle))
                reference
           && L.Result.Status.equal (L.Observation.status lifecycle) Active
           && L.Result.Admission.equal (L.Observation.admission lifecycle) Automatic ->
      Ok (L.Observation.expected lifecycle, fields.session)
    | Some _ | None ->
      Error
        (conflict "Review the current session incarnation in Library before opening it."))
;;

type labels =
  { agent : string option
  ; workspace : string option
  }

let describe connection ~(principal : P.Principal.t) (session : P.Session.t) =
  let agent =
    match session.spec.prompt with
    | Catalog id when P.Principal.has_scope principal List_prompts ->
      (match C.Catalog.get_prompt connection id with
       | Ok prompt when P.Id.Prompt_definition.equal prompt.id id -> Some prompt.name
       | Ok _ | Error _ -> None)
    | Catalog _ | Generated _ | Local_path _ -> None
  in
  let workspace =
    match session.spec.workspace with
    | Configured id when P.Principal.has_scope principal List_workspaces ->
      (match C.Catalog.get_workspace connection id with
       | Ok workspace when P.Id.Workspace_definition.equal workspace.id id ->
         Some workspace.name
       | Ok _ | Error _ -> None)
    | Configured _ | Current | Local_path _ -> None
  in
  { agent; workspace }
;;

let compare_observed ~current ~expected =
  if
    P.Session_ref.equal (L.Expected.reference current) (L.Expected.reference expected)
    && Int.equal (L.Expected.generation current) (L.Expected.generation expected)
    && L.Revision.equal
         (L.Expected.lifecycle_revision current)
         (L.Expected.lifecycle_revision expected)
    && Int64.(L.Expected.session_revision current >= L.Expected.session_revision expected)
  then Ok ()
  else Error (conflict "The session changed. Select its current incarnation in Library.")
;;

let check_catalog connection (spec : P.Session.Spec.t) ~prompt_revision =
  let open Result.Let_syntax in
  match spec.prompt, spec.workspace with
  | Catalog prompt_id, Configured workspace_id ->
    let%bind prompt = C.Catalog.get_prompt connection prompt_id in
    let%bind workspace = C.Catalog.get_workspace connection workspace_id in
    if
      P.Id.Prompt_definition.equal prompt.id prompt_id
      && P.Id.Workspace_definition.equal workspace.id workspace_id
      && prompt.enabled
      && P.Prompt.equal_availability prompt.availability Available
      && P.Workspace.equal_availability workspace.availability Available
      && Option.exists
           prompt.current_revision
           ~f:(P.Id.Prompt_revision.equal prompt_revision)
    then Ok ()
    else
      Error
        (conflict
           "The selected agent or workspace changed. Review the current Library \
            selection.")
  | (Local_path _ | Generated _), _ | Catalog _, (Current | Local_path _) ->
    Error (P.Error.invalid_request "Remote creation requires host-issued catalog IDs.")
;;

let check_created ~(expected : P.Session.Spec.t) (session : P.Session.t) =
  match expected.prompt, expected.workspace, session.spec with
  | ( Catalog prompt
    , Configured workspace
    , { prompt = Catalog admitted_prompt
      ; workspace = Configured admitted_workspace
      ; execution_host = Daemon
      ; liveness = Detached
      ; persistence = Durable
      ; _
      } )
    when P.Id.Prompt_definition.equal prompt admitted_prompt
         && P.Id.Workspace_definition.equal workspace admitted_workspace
         && Option.is_some session.prompt_revision -> Ok ()
  | _ ->
    Error (P.Error.invalid_request "The host returned another session configuration.")
;;
