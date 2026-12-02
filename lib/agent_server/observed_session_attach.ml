open! Core
module P = Agent_protocol
module S = Agent_store.Session_store
module Index = Agent_store.Session_index
module Archive = Agent_store.Session_archive_record
module Expected = P.Session_lifecycle.Expected

type t =
  { store : S.t
  ; principal : P.Principal.t
  ; expected : Expected.t
  }

let fail code message = Error (P.Error.create code ~message ~retryable:false ())
let stored result = Result.map_error result ~f:Agent_store.Store_error.to_protocol_error

let create ~store ~principal (request : P.Session_lifecycle.Observed_attach.t) =
  let reference = P.Session_lifecycle.Observed_attach.reference request in
  if P.Id.Server.equal (P.Session_ref.server_id reference) (S.server_id store)
  then Ok { store; principal; expected = request.expected }
  else fail Invalid_request "observed session belongs to another host"
;;

let session_id t = P.Session_ref.session_id (Expected.reference t.expected)

let check_visible t summary =
  if Authorization.session_visible_to t.principal summary
  then Ok ()
  else fail Permission_denied "session is not visible to this principal"
;;

let check_identity t (summary : P.Session.t) =
  let open Result.Let_syntax in
  let%bind () = check_visible t summary in
  if P.Id.Session.equal summary.id (session_id t)
  then Ok ()
  else fail Conflict "observed session incarnation changed"
;;

let check_session t (summary : P.Session.t) =
  let open Result.Let_syntax in
  let%bind () = check_identity t summary in
  if
    Int.equal summary.generation (Expected.generation t.expected)
    && Int64.(summary.revision >= Expected.session_revision t.expected)
  then Ok ()
  else fail Conflict "observed session incarnation changed"
;;

let authorize_visible t =
  let open Result.Let_syntax in
  let%bind entry =
    Agent_store.Session_index.find_checked (S.session_index t.store) (session_id t)
    |> stored
  in
  let%bind (entry : Index.Entry.t) =
    Result.of_option
      entry
      ~error:
        (P.Error.create
           Session_not_found
           ~message:"session does not exist"
           ~retryable:false
           ())
  in
  (* Visibility is the immutable creating principal, or an administrator. The
     healthy durable index suffices here; incarnation comes from the actor or
     journal at admission. No transcript is needed to authorize a receipt. *)
  check_identity t entry.session
;;

let check_lifecycle t ~revision ~active ~admission =
  if
    active
    && Archive.Admission.equal admission Automatic
    && P.Session_lifecycle.Revision.equal
         revision
         (Expected.lifecycle_revision t.expected)
  then Ok ()
  else fail Conflict "observed session lifecycle changed"
;;

let check_indexed t (entry : Index.Entry.t) =
  let open Result.Let_syntax in
  let%bind () = check_identity t entry.session in
  check_lifecycle
    t
    ~revision:entry.lifecycle_revision
    ~active:(not entry.archived)
    ~admission:entry.admission
;;

let check_handle t handle =
  let open Result.Let_syntax in
  let%bind metadata = S.Handle.metadata_checked handle |> stored in
  let%bind () = check_identity t metadata.session in
  let%bind observation = S.read_lifecycle t.store handle |> stored in
  let lifecycle = S.Lifecycle.Observation.value observation in
  check_lifecycle
    t
    ~revision:(Archive.revision lifecycle)
    ~active:(Archive.Status.equal (Archive.status lifecycle) Active)
    ~admission:(Archive.admission lifecycle)
;;

let before_recovery t handle ~read_state =
  let open Result.Let_syntax in
  let%bind () = check_handle t handle in
  (* Metadata can lag a persisted transition. Check the exact journal under
     this Handle before recovery effects, allowing a refreshed observation. *)
  let%bind state = read_state () in
  check_session t (Agent_session.Session_state.summary state)
;;

let check_loaded t (entry : Session_registry.entry) =
  match entry.store_handle with
  | None -> fail Invalid_state "observed attach requires a durable session"
  | Some handle -> check_handle t handle
;;

let prepare_snapshot t (snapshot : P.Snapshot.t) =
  let open Result.Let_syntax in
  let%bind () = check_session t snapshot.session in
  (* This candidate includes its one Attachment_added revision. That
     prospective mutation cannot satisfy the previously witnessed floor. *)
  let%bind () =
    if Int64.(snapshot.session.revision > Expected.session_revision t.expected)
    then Ok ()
    else fail Conflict "observed session incarnation changed"
  in
  let%bind expected =
    Expected.create
      ~reference:(Expected.reference t.expected)
      ~generation:snapshot.session.generation
      ~session_revision:snapshot.session.revision
      ~lifecycle_revision:(Expected.lifecycle_revision t.expected)
  in
  let%map lifecycle =
    P.Session_lifecycle.Observation.create ~expected ~status:Active ~admission:Automatic
  in
  { snapshot with lifecycle = Some lifecycle }
;;
