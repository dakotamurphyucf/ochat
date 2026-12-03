open! Core
module P = Agent_protocol

module Caller = struct
  type t =
    | Writer of P.Id.Attachment.t
    | Headless_command
    | Native_goal_start of P.Goal_native_start_request.t
  [@@deriving equal, sexp_of]
end

module Headless = struct
  type t =
    { session_id : P.Id.Session.t
    ; generation : int
    ; expected_revision : int64
    ; mode : P.Run.Mode.t
    ; input : P.Run_start.Input.t
    ; key : P.Idempotency_key.t
    ; fresh_child : (P.Session_ref.t * P.Fresh_run.Receipt_query.t) option
    }

  let create ~session_id ~generation ~expected_revision ~mode ~input ~key =
    let open Result.Let_syntax in
    let%bind _ = P.Id.Session.of_json (P.Id.Session.to_json session_id) in
    let%bind _ = P.Idempotency_key.of_string (P.Idempotency_key.to_string key) in
    let%bind _ = P.Run_start.Input.of_json (P.Run_start.Input.to_json input) in
    if generation < 0 || Int64.(expected_revision < 0L)
    then Error (P.Error.invalid_request "invalid headless run generation or revision")
    else
      Ok
        { session_id
        ; generation
        ; expected_revision
        ; mode
        ; input
        ; key
        ; fresh_child = None
        }
  ;;

  let create_fresh_child ~intent ~child ~expected_revision =
    let open Result.Let_syntax in
    let original = P.Fresh_run.Receipt_query.of_intent intent in
    let%bind _ = P.Fresh_run.Receipt.create ~original ~child ~phase:Reserved in
    let%bind key = P.Fresh_run.Receipt_query.child_run_key original in
    let%map request =
      create
        ~session_id:(P.Session_ref.session_id child)
        ~generation:0
        ~expected_revision
        ~mode:intent.offer.mode
        ~input:Authored_start
        ~key
    in
    { request with fresh_child = Some (child, original) }
  ;;
end

type t =
  { session_id : P.Id.Session.t
  ; generation : int
  ; expected_revision : int64
  ; mode : P.Run.Mode.t
  ; input : P.Run_start.Input.t
  ; key : P.Idempotency_key.t
  ; fresh_child : (P.Session_ref.t * P.Fresh_run.Receipt_query.t) option
  ; caller : Caller.t
  }

let of_writer (request : P.Run_start.t) =
  { session_id = request.session_id
  ; generation = request.generation
  ; expected_revision = request.expected_revision
  ; mode = request.mode
  ; input = request.input
  ; key = request.key
  ; fresh_child = None
  ; caller = Writer request.attachment_id
  }
;;

let of_headless (request : Headless.t) =
  { session_id = request.session_id
  ; generation = request.generation
  ; expected_revision = request.expected_revision
  ; mode = request.mode
  ; input = request.input
  ; key = request.key
  ; fresh_child = request.fresh_child
  ; caller = Headless_command
  }
;;

let of_native_goal_start ~session_id ~expected_revision request =
  let open Result.Let_syntax in
  let%bind _ = P.Id.Session.of_json (P.Id.Session.to_json session_id) in
  if Int64.(expected_revision < 0L)
  then Error (P.Error.invalid_request "native Start preparation revision is negative")
  else
    Ok
      { session_id
      ; generation = P.Goal_native_start_request.generation request
      ; expected_revision
      ; mode = Workflow
      ; input = P.Goal_native_start_request.input request
      ; key = P.Goal_native_start_request.key request
      ; fresh_child = None
      ; caller = Native_goal_start request
      }
;;

let request_sha256 t =
  let open Result.Let_syntax in
  let hash_json json =
    let%map encoded = P.Json_codec.canonical_string json in
    Digestif.SHA256.(digest_string encoded |> to_hex)
  in
  match t.caller with
  | Native_goal_start request -> P.Goal_native_start_request.digest request
  | Writer attachment_id ->
    let%bind request =
      P.Run_start.create
        ~session_id:t.session_id
        ~attachment_id
        ~generation:t.generation
        ~expected_revision:t.expected_revision
        ~mode:t.mode
        ~input:t.input
        ~key:t.key
    in
    hash_json (P.Run_start.to_json request)
  | Headless_command ->
    (match t.fresh_child with
     | Some (child, original) ->
       Ok (P.Fresh_run.Receipt_query.child_run_digest original ~child)
     | None ->
       P.Run_start.headless_request_sha256
         ~session_id:t.session_id
         ~generation:t.generation
         ~expected_revision:t.expected_revision
         ~mode:t.mode
         ~input:t.input
         ~key:t.key)
;;
