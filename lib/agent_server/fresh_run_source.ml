open! Core
module P = Agent_protocol
module A = Agent_session
module F = P.Fresh_run
module D = Agent_store.Delegation_store

let capture resources ~parent ~state ~public ~worker ~mode ~checkpoint =
  let open Result.Let_syntax in
  let%bind target =
    Recurrence_authored_source.capture
      resources
      ~state
      ~public
      ~name:worker
      ~mode
      ~checkpoint
  in
  match A.Recurrence_target.view target with
  | Fresh_child { artifact; source_kind = Authored_tool _; _ } ->
    let%bind capture_sha256 = A.Recurrence_target.digest target in
    let artifact = Agent_store.Captured_prompt_artifact.value artifact in
    let%map offer =
      F.Offer.create
        ~parent
        ~parent_revision:state.spec.prompt_revision_id
        ~worker
        ~capture_revision:artifact.revision_id
        ~capture_sha256
        ~mode
    in
    offer, target
  | Fresh_child { source_kind = Artifact; _ } | Existing_session _ ->
    Error (P.Error.invalid_request "fresh Run capture is not an authored worker")
;;

let delegation_key (original : F.Receipt_query.t) ~principal =
  let open Result.Let_syntax in
  let digest =
    P.Idempotency_key.to_string original.key |> Chatmd_shell_spec.Source_ref.digest
  in
  let%map idempotency_key = P.Idempotency_key.of_string ("fresh-run-child:" ^ digest) in
  { D.Key.parent_session_id = P.Session_ref.session_id original.parent.session
  ; parent_generation = original.parent.generation
  ; principal_id = principal
  ; idempotency_key
  }
;;
