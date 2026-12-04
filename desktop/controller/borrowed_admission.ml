open! Core
module P = Agent_protocol
module C = Agent_client
module L = P.Session_lifecycle

let conflict message = P.Error.create Conflict ~message ~retryable:false ()

let attachment_mode
      (principal : P.Principal.t)
      ~(requested : P.Session.attachment_mode)
      ~require_writer
  =
  let denied = P.Error.create Permission_denied ~retryable:false in
  if not (P.Principal.has_scope principal View_session_transcript)
  then Error (denied ~message:"This account cannot view the selected transcript." ())
  else (
    match requested with
    | Read_only when require_writer ->
      Error (P.Error.invalid_request "An edit request requires a writer attachment.")
    | Read_only -> Ok L.Observed_attach.Mode.Read_only
    | Read_write when P.Principal.has_scope principal Send_messages -> Ok Read_write
    | Read_write when require_writer ->
      Error (denied ~message:"This account cannot attach to edit." ())
    | Read_write -> Ok Read_only
    | Owner_read_write ->
      Error (P.Error.invalid_request "A borrowed runtime requires a nonowner attachment."))
;;

let same_grant (before : P.Initialize.Response.t) (now : P.Initialize.Response.t) =
  let before_account = before.principal in
  let now_account = now.principal in
  let ordered_attributes principal =
    List.sort principal.P.Principal.attributes ~compare:[%compare: string * string]
  in
  P.Id.Server.equal before.server_id now.server_id
  && P.Version.equal before.selected_version now.selected_version
  && P.Id.Principal.equal before_account.id now_account.id
  && String.equal before_account.authentication_kind now_account.authentication_kind
  && Set.equal before_account.scopes now_account.scopes
  && List.equal
       [%equal: string * string]
       (ordered_attributes before_account)
       (ordered_attributes now_account)
  && Set.equal
       (String.Set.of_list before.enabled_features)
       (String.Set.of_list now.enabled_features)
;;

let review_in_library () =
  conflict "Review the current session incarnation in Library before opening it."
;;

let observe connection ~(initialized_as : P.Initialize.Response.t) reference =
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
                reference -> Ok (lifecycle, fields.session)
    | Some _ | None -> Error (review_in_library ()))
;;

let automatic lifecycle =
  L.Result.Status.equal (L.Observation.status lifecycle) Active
  && L.Result.Admission.equal (L.Observation.admission lifecycle) Automatic
;;

let inspect connection ~initialized_as reference =
  let open Result.Let_syntax in
  let%bind lifecycle, session = observe connection ~initialized_as reference in
  if automatic lifecycle
  then Ok (L.Observation.expected lifecycle, session)
  else Error (review_in_library ())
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

let check_created ~(expected : P.Session.Spec.t) ~prompt_revision (session : P.Session.t) =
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
         && Option.equal
              P.Id.Prompt_revision.equal
              session.prompt_revision
              (Some prompt_revision) -> Ok ()
  | _ ->
    Error (P.Error.invalid_request "The host returned another session configuration.")
;;

module Created = struct
  type creation_admission =
    | Awaiting_birth_observation
    | Captured of P.Session_lifecycle.Expected.t
    | Changed of P.Error.t

  type t =
    { spec : P.Session.Spec.t
    ; prompt_revision : P.Id.Prompt_revision.t
    ; mutable admission : creation_admission
    }

  let create ~spec ~prompt_revision =
    { spec; prompt_revision; admission = Awaiting_birth_observation }
  ;;

  let inspect creation connection ~initialized_as reference =
    let open Result.Let_syntax in
    let%bind lifecycle, session = observe connection ~initialized_as reference in
    let observed = L.Observation.expected lifecycle in
    let check () =
      let%bind () =
        if automatic lifecycle
        then Ok ()
        else
          Error
            (P.Error.invalid_request
               "the created session is no longer automatically attachable")
      in
      let%bind () =
        match creation.admission with
        | Changed failure -> Error failure
        | Captured expected -> compare_observed ~current:observed ~expected
        | Awaiting_birth_observation ->
          (* The exact committed Session_create receipt identifies a newly
             allocated ID. The daemon starts that ID at generation and lifecycle
             revision zero, even when this client never saw the Create result. *)
          if
            Int.equal (L.Expected.generation observed) 0
            && L.Revision.equal (L.Expected.lifecycle_revision observed) L.Revision.zero
          then Ok ()
          else Error (P.Error.invalid_request "the original session incarnation changed")
      in
      check_created
        ~expected:creation.spec
        ~prompt_revision:creation.prompt_revision
        session
    in
    match check () with
    | Ok () -> Ok observed
    | Error _ ->
      let failure =
        conflict
          "The session was created, but it changed before opening. Select the current \
           session in Sessions."
      in
      creation.admission <- Changed failure;
      Error failure
  ;;

  (* A physical failure can leave a committed Attach and no reply. Keep the
     admission used for that request, even when the manager never opens. *)
  let record_attach_dispatch creation observed =
    match creation.admission with
    | Awaiting_birth_observation -> creation.admission <- Captured observed
    | Captured _ | Changed _ -> ()
  ;;

  let selection_failure creation =
    match creation.admission with
    | Changed failure -> Some failure
    | Awaiting_birth_observation | Captured _ -> None
  ;;
end
