open! Core
module P = Agent_protocol
module C = Agent_client.Connection
module Client = Agent_client.Authoring_bundle
module A = P.Authoring
module B = P.Authoring_bundle.Bundle
module Saved = Studio_workspace_files.Workspace_saved_capture
module Run = Studio_testing.Run_capture
module Source = Chatml_source

module Parent = struct
  type t =
    | Independent
    | Original of A.Context.Expected.t
end

module State = struct
  type t =
    | Not_started
    | Outcome_unknown of P.Error.t option
    | Observed of B.Status.state
    | Refused of P.Error.t
end

type t =
  { saved : Saved.t
  ; request : B.Begin.request
  ; commit_key : P.Idempotency_key.t
  ; owner : B.Owner.t
  ; authentication_kind : string
  ; original_parent : (C.t * P.Initialize.Response.t) option
  ; mutable begun : B.Begin.response option
  ; mutable state : State.t
  ; mutable busy : bool
  }

let error code message = P.Error.create code ~message ~retryable:false ()
let changed = error Conflict "The reviewed publication source changed."
let reconnect = error Conflict "Reconnect the original approved runtime."

let lost_parent =
  error
    Lease_stale
    "The original publication context expired. Review a new publication to continue."
;;

let owner (initialized : P.Initialize.Response.t) =
  B.Owner.create ~host:initialized.server_id ~principal:initialized.principal.id
;;

let prepare saved ~connection ~parent ~begin_key ~commit_key =
  let open Result.Let_syntax in
  let%bind manifest = Studio_portable_project.manifest saved in
  let%bind initialized =
    C.initialization connection |> Result.of_option ~error:reconnect
  in
  let owner = owner initialized in
  let%map parent_context, original_parent =
    match parent with
    | Parent.Independent -> Ok (None, None)
    | Original expected when P.Id.Server.equal expected.host owner.host ->
      Ok (Some expected, Some (connection, initialized))
    | Original _ -> Error changed
  in
  let request =
    B.Begin.create_request ?parent_context ~idempotency_key:begin_key ~manifest ()
  in
  { saved
  ; request
  ; commit_key
  ; owner
  ; authentication_kind = initialized.principal.authentication_kind
  ; original_parent
  ; begun = None
  ; state = Not_started
  ; busy = false
  }
;;

let fingerprint t = B.Manifest.fingerprint t.request.manifest
let key t = t.request.idempotency_key
let state t = t.state

let guarded t connection ~authorize f =
  if t.busy
  then Error changed
  else (
    t.busy <- true;
    Exn.protect
      ~finally:(fun () -> t.busy <- false)
      ~f:(fun () ->
        let open Result.Let_syntax in
        let%bind initialized =
          C.initialization connection |> Result.of_option ~error:reconnect
        in
        if
          not
            (B.Owner.equal t.owner (owner initialized)
             && String.equal
                  t.authentication_kind
                  initialized.principal.authentication_kind)
        then Error reconnect
        else (
          let check () =
            let%bind () = authorize () in
            if Option.exists (C.initialization connection) ~f:(phys_equal initialized)
            then Ok ()
            else Error reconnect
          in
          let%bind () = check () in
          let%bind client = Client.create connection in
          let%bind () = check () in
          f client ~check)))
;;

let require_parent t connection =
  match t.original_parent with
  | None -> Ok ()
  | Some (original, initialized)
    when phys_equal original connection
         && Option.exists (C.initialization connection) ~f:(phys_equal initialized) ->
    Ok ()
  | Some _ -> Error lost_parent
;;

let set_status t status = t.state <- Observed status

let status t client begin_ ~check =
  let open Result.Let_syntax in
  let%bind () = check () in
  let%bind status =
    Client.status
      client
      ~expected_manifest:t.request.manifest
      (B.Status.create_request ~upload_id:(B.Begin.upload_id begin_))
  in
  let%map () = check () in
  let state = B.Status.state status in
  set_status t state;
  state
;;

let find_begin t client ~check =
  match t.begun with
  | Some begun -> Ok begun
  | None ->
    let open Result.Let_syntax in
    let%bind () = check () in
    let%bind begun = Client.read_begin client t.request in
    let%map () = check () in
    t.begun <- Some begun;
    begun
;;

let ambiguous (failure : P.Error.t) =
  match failure.code with
  | Interrupted
  | Internal_error
  | Persistence_error
  | Server_shutting_down
  | Incompatible_protocol -> true
  | _ -> false
;;

let dispatch_failure t failure =
  t.state
  <- (if ambiguous failure then State.Outcome_unknown (Some failure) else Refused failure);
  Error failure
;;

let send_members t client begun progress ~check =
  let open Result.Let_syntax in
  let open B.Status.Progress in
  let rec chunks id bytes offset =
    if Int.equal offset (String.length bytes)
    then Ok ()
    else (
      let length =
        Int.min (String.length bytes - offset) (B.Begin.max_chunk_bytes begun)
      in
      let%bind () = check () in
      let%bind request =
        B.Chunk.create_request
          ~upload_id:(B.Begin.upload_id begun)
          ~source:id
          ~byte_offset:offset
          ~bytes:(String.sub bytes ~pos:offset ~len:length)
      in
      t.state <- Outcome_unknown None;
      let%bind reply =
        Client.upload_chunk client ~expected_manifest:t.request.manifest request
      in
      let%bind () = check () in
      chunks id bytes (B.Chunk.accepted_until_byte reply))
  in
  List.fold_result (Saved.members t.saved) ~init:() ~f:(fun () member ->
    let id = Source.id member in
    let offset =
      List.find progress ~f:(fun item -> Source.Id.equal id (source item))
      |> Option.value_map ~default:0 ~f:accepted_until_byte
    in
    chunks id (Source.contents member) offset)
;;

let commit t client begun ~check =
  let open Result.Let_syntax in
  let%bind () = check () in
  let request =
    B.Commit.create_request
      ~upload_id:(B.Begin.upload_id begun)
      ~idempotency_key:t.commit_key
  in
  t.state <- Outcome_unknown None;
  let%bind receipt = Client.commit client ~expected_manifest:t.request.manifest request in
  let%map () = check () in
  set_status
    t
    (match B.Commit.outcome receipt with
     | Published receipt -> Published receipt
     | Rejected rejection -> Rejected rejection
     | Accepted_for_validation -> Validating)
;;

let check t ~connection ~authorize =
  guarded t connection ~authorize (fun client ~check ->
    let open Result.Let_syntax in
    let%bind begun = find_begin t client ~check in
    status t client begun ~check |> Result.map ~f:ignore)
;;

let result_of_dispatch t = function
  | Ok () as ok -> ok
  | Error failure -> dispatch_failure t failure
;;

let publish t ~connection ~authorize =
  guarded t connection ~authorize (fun client ~check ->
    let open Result.Let_syntax in
    match t.state with
    | Not_started ->
      let%bind () = require_parent t connection in
      let%bind () = check () in
      t.state <- Outcome_unknown None;
      let%bind begun =
        match Client.begin_upload client t.request with
        | Ok begun -> Ok begun
        | Error error -> dispatch_failure t error
      in
      t.begun <- Some begun;
      let%bind () = check () in
      let%bind () = send_members t client begun [] ~check |> result_of_dispatch t in
      commit t client begun ~check |> result_of_dispatch t
    | _ -> Error changed)
;;

let resume t ~connection ~authorize =
  guarded t connection ~authorize (fun client ~check ->
    let open Result.Let_syntax in
    let%bind begun = find_begin t client ~check in
    let%bind observed = status t client begun ~check in
    match observed with
    | Staging progress ->
      let%bind () = require_parent t connection in
      let%bind () = send_members t client begun progress ~check |> result_of_dispatch t in
      commit t client begun ~check |> result_of_dispatch t
    | Validating ->
      let%bind () = require_parent t connection in
      commit t client begun ~check |> result_of_dispatch t
    | Published _ | Rejected _ | Expired -> Ok ())
;;

let open_published t ~connection ~expected ~authorize =
  guarded t connection ~authorize (fun client ~check ->
    let open Result.Let_syntax in
    let%bind begun = find_begin t client ~check in
    let%bind observed = status t client begun ~check in
    match
      ( observed
      , B.Receipt.basis expected
      , Saved.selection t.saved
      , Saved.portable_lock t.saved )
    with
    | ( Published receipt
      , Project project
      , Project { entry = Some (entrypoint, name); _ }
      , Some lock )
      when B.Receipt.equal receipt expected
           && Source.Id.equal
                (Chatml_project.Lock.root lock)
                (B.Receipt.Project.root_source project)
           && Source.Id.equal
                (Chatml_project.Lock.entry lock)
                (B.Receipt.Project.entry_source project)
           && String.equal
                (Chatml_project.Lock.environment lock)
                (B.Receipt.Project.environment project)
           && Source.Digest.equal
                (Chatml_project.Lock.compiler_contract lock)
                (B.Receipt.Project.compiler_contract project) ->
      let%bind target = P.Developer_common.Target.of_string name in
      let id = B.Receipt.bundle_id receipt in
      let request = A.Context.Open_request.create_uploaded_project id in
      let verify _ context =
        let%bind () = check () in
        match A.Context.origin context, A.Context.basis context with
        | Uploaded_project actual, Project { selection; _ }
          when P.Id.Authoring_bundle.equal id actual
               && String.equal
                    selection.environment
                    (B.Receipt.Project.environment project)
               && Source.Digest.equal
                    selection.compiler_contract
                    (B.Receipt.Project.compiler_contract project) -> Ok ()
        | _ -> Error changed
      in
      let%bind authoring = Agent_client.Authoring.create connection in
      let%bind run =
        Run.open_checked
          authoring
          ~request
          ~selection:Run.Selection.Project
          ~target
          ~entrypoint
          ~verify
      in
      (match check () with
       | Ok () -> Ok run
       | Error error ->
         ignore (Run.close run : (unit, P.Error.t) result);
         Error error)
    | _ -> Error changed)
;;
