open! Core
module P = Agent_protocol

let matches ~initialized (request : P.Run_start.t) (receipt : P.Run_receipt.t) =
  P.Run_receipt.Kind.equal receipt.kind Admission
  && P.Idempotency_key.equal receipt.key request.key
  && Int.equal receipt.source.generation request.generation
  && Int64.equal receipt.run_revision 0L
  && Int64.(receipt.session_revision > request.expected_revision)
  && Option.for_all initialized ~f:(fun (identity : P.Initialize.Response.t) ->
    P.Id.Principal.equal receipt.principal_id identity.principal.id)
  &&
  match P.Json_codec.canonical_string (P.Run_start.to_json request) with
  | Error _ -> false
  | Ok request ->
    String.equal receipt.request_sha256 Digestif.SHA256.(digest_string request |> to_hex)
;;

let response_matches ~initialized request = function
  | P.Public.Result.Non_history result ->
    (match P.Public.Result.Non_history.value result with
     | P.Method_result.Session_run_start receipt -> matches ~initialized request receipt
     | _ -> false)
  | _ -> false
;;

let receipt_matches ~initialized (request : P.Run_start.t) = function
  | P.Command_receipt.Accepted_run { session_id; receipt } ->
    P.Id.Session.equal session_id request.session_id
    && matches ~initialized request receipt
  | _ -> false
;;
