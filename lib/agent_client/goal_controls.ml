open! Core
module P = Agent_protocol
module Q = P.Goal_query
module W = P.Goal_control

type t =
  { initialization : unit -> P.Initialize.Response.t option
  ; request : P.Command.t -> (P.Method_result.t, P.Error.t) result
  ; session : P.Session_ref.t
  ; attachment : (unit -> P.Id.Attachment.t) option
  }

let create connection ~session ?attachment () =
  { initialization = (fun () -> Connection.initialization connection)
  ; request = Connection.request_without_history connection
  ; session
  ; attachment
  }
;;

let create_selected selected ~session ~attachment =
  { initialization = (fun () -> Some (Connection.Selected_session.admitted_as selected))
  ; request = Connection.Selected_session.request selected
  ; session
  ; attachment = Some attachment
  }
;;

let check_host t =
  match t.initialization () with
  | None ->
    Error (P.Error.invalid_request "Goal operations require an initialized connection")
  | Some initialized ->
    if P.Id.Server.equal initialized.server_id (P.Session_ref.server_id t.session)
    then Ok ()
    else Error (P.Error.invalid_request "Goal operation belongs to another host")
;;

let matches_query t result = P.Session_ref.equal t.session (Q.Result.session result)

let query t target =
  let%bind.Result () = check_host t in
  let attachment_id = Option.map t.attachment ~f:(fun attachment -> attachment ()) in
  t.request (P.Command.Goal_query { session = t.session; attachment_id; target })
;;

let list t =
  match query t All with
  | Ok (P.Method_result.Goal_query (List outcome)) when matches_query t outcome ->
    Ok outcome
  | Ok _ -> Error (P.Error.invalid_request "unexpected session.goals response")
  | Error _ as error -> error
;;

let get t id =
  let matches_goal (outcome : Q.Result.outcome) =
    match outcome with
    | Unavailable _ -> true
    | Available view ->
      (match view.goals with
       | [] -> true
       | [ row ] -> P.Id.Goal.equal row.goal.id id
       | _ :: _ :: _ -> false)
  in
  match query t (One id) with
  | Ok (P.Method_result.Goal_query (Get outcome))
    when matches_query t outcome && matches_goal outcome -> Ok outcome
  | Ok _ -> Error (P.Error.invalid_request "unexpected session.goal response")
  | Error _ as error -> error
;;

let control t create intent =
  let%bind.Result () = check_host t in
  let%bind.Result attachment_id =
    match t.attachment with
    | Some attachment -> Ok (attachment ())
    | None -> Error (P.Error.invalid_request "Goal mutation requires a writer attachment")
  in
  let%bind.Result request = create ~session:t.session ~attachment_id intent in
  t.request (P.Command.Goal_control request)
;;

let matches_principal t principal_id =
  Option.exists (t.initialization ()) ~f:(fun initialized ->
    P.Id.Principal.equal initialized.principal.id principal_id)
;;

let matches_receipt t ~goal_id ~key ~digest (receipt : P.Goal_command_receipt.t) =
  P.Id.Goal.equal receipt.goal_id goal_id
  && P.Idempotency_key.equal receipt.key key
  && String.equal receipt.request_sha256 digest
  && matches_principal t receipt.principal_id
;;

let command t (intent : P.Goal_command.t) =
  let%bind.Result digest = P.Goal_command.digest intent in
  let goal_id = P.Goal_command.Mutation.goal_id intent.mutation in
  match control t W.Request.command intent with
  | Ok (P.Method_result.Goal_control (Command receipt))
    when matches_receipt t ~goal_id ~key:intent.key ~digest receipt -> Ok receipt
  | Ok _ -> Error (P.Error.invalid_request "unexpected session.goal.command response")
  | Error _ as error -> error
;;

let start t (intent : W.Start.t) =
  let%bind.Result request_sha256 =
    W.Start.run_request_sha256 intent ~session_id:(P.Session_ref.session_id t.session)
  in
  let association_sha256 =
    W.Start.association_sha256
      ~goal_id:intent.goal_id
      ~expected_goal_revision:intent.expected_goal_revision
      ~expected_catalog_revision:intent.expected_catalog_revision
      ~expected_source:(Some intent.source)
  in
  let matches_admission (admission : W.Start_result.Admission.t) =
    let receipt = admission.receipt in
    P.Idempotency_key.equal receipt.key intent.key
    && P.Run_source.equal receipt.source intent.source
    && String.equal receipt.request_sha256 request_sha256
    && String.equal admission.association_sha256 association_sha256
    && matches_principal t receipt.principal_id
  in
  let matches = function
    | W.Start_result.Activated admission
    | Retained admission
    | Settled { admission; _ }
    | Activation_failed { admission; _ } -> matches_admission admission
    | Controlled { admission; control } ->
      matches_admission admission && P.Id.Goal.equal control.goal_id intent.goal_id
    | Admission_uncertain _ -> true
  in
  match control t W.Request.start intent with
  | Ok (P.Method_result.Goal_control (Start result)) when matches result -> Ok result
  | Ok _ -> Error (P.Error.invalid_request "unexpected session.goal.start response")
  | Error _ as error -> error
;;

let resume t intent =
  let%bind.Result digest = P.Goal_resume_request.digest intent in
  let goal_id = P.Goal_resume_request.goal_id intent in
  let key = P.Goal_resume_request.key intent in
  let run_id = P.Goal_resume_request.run_id intent in
  let matches_continuation = function
    | W.Resume_result.Started { generation; _ } ->
      Int.equal generation (P.Goal_resume_request.generation intent)
    | Waiting -> true
    | Settled { run_id = actual_run; _ } -> P.Id.Run.equal actual_run run_id
    | Controlled control -> P.Id.Goal.equal control.goal_id goal_id
  in
  let matches = function
    | W.Resume_result.Resumed { receipt; continuation } ->
      matches_receipt t ~goal_id ~key ~digest receipt && matches_continuation continuation
    | Retained receipt | Resume_failed { receipt; _ } ->
      matches_receipt t ~goal_id ~key ~digest receipt
    | Rejected _ | Uncertain _ -> true
  in
  match control t W.Request.resume intent with
  | Ok (P.Method_result.Goal_control (Resume result)) when matches result -> Ok result
  | Ok _ -> Error (P.Error.invalid_request "unexpected session.goal.resume response")
  | Error _ as error -> error
;;

let enabled t feature ~scope =
  Option.exists (t.initialization ()) ~f:(fun selected ->
    List.mem selected.enabled_features feature ~equal:String.equal
    && Option.for_all scope ~f:(P.Principal.has_scope selected.principal))
;;

let supports_inspection t =
  enabled t Q.Features.inspect ~scope:(Some View_session_transcript)
;;

let supports_control t =
  Option.is_some t.attachment && enabled t W.Features.control ~scope:(Some Send_messages)
;;

let supports_operator_input t =
  Option.is_some t.attachment && enabled t P.Goal_operator_input.feature ~scope:None
;;

let require_operator_input t =
  if supports_operator_input t
  then Ok ()
  else
    Error
      (P.Error.create
         Incompatible_protocol
         ~message:"Goal operator input is unavailable on this connection"
         ~retryable:false
         ())
;;

let operator_input_offer t goal_id =
  let open Result.Let_syntax in
  let%bind () = require_operator_input t in
  let%bind response = control t W.Request.input_query (Offer goal_id) in
  match response with
  | Goal_control (Input_query (Offer offer))
    when Option.for_all offer ~f:(fun (offer : P.Goal_operator_input.Offer.t) ->
           P.Session_ref.equal t.session offer.selection.session
           && P.Id.Goal.equal goal_id offer.selection.goal_id) -> Ok offer
  | _ -> Error (P.Error.invalid_request "unexpected Goal input offer")
;;

let validate_input_intent t (intent : P.Goal_operator_input.Intent.t) =
  let%bind.Result () = require_operator_input t in
  if P.Session_ref.equal t.session intent.selection.session
  then Ok ()
  else Error (P.Error.invalid_request "Goal input belongs to another session")
;;

let matches_input_receipt t intent (receipt : P.Goal_operator_input.Receipt.t) =
  P.Goal_operator_input.Receipt.matches_intent receipt intent
  && matches_principal t receipt.principal_id
;;

let operator_input_receipt t intent =
  let open Result.Let_syntax in
  let%bind () = validate_input_intent t intent in
  let%bind response =
    control
      t
      W.Request.input_query
      (Receipt (P.Goal_operator_input.Receipt_query.of_intent intent))
  in
  match response with
  | Goal_control (Input_query (Receipt receipt))
    when Option.for_all receipt ~f:(matches_input_receipt t intent) -> Ok receipt
  | _ -> Error (P.Error.invalid_request "unexpected Goal input receipt")
;;

let submit_operator_input t intent =
  let open Result.Let_syntax in
  let%bind () = validate_input_intent t intent in
  let%bind response = control t W.Request.submit_input intent in
  match response with
  | Goal_control (Submit_input ((Admitted receipt | Retained receipt) as outcome))
    when matches_input_receipt t intent receipt -> Ok outcome
  | Goal_control (Submit_input ((Rejected _ | Uncertain _) as outcome)) -> Ok outcome
  | _ -> Error (P.Error.invalid_request "unexpected Goal input acknowledgement")
;;
