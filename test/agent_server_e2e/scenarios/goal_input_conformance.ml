open! Core
module P = Agent_protocol
module C = Agent_client
module H = C.Session_handle
module I = P.Goal_operator_input
module Checkpoint = Goal_checkpoint_conformance
module Provider = Support.Background_provider
module Fixture = Support.Config_fixture
module Await = Support.Background_fixture

let fail message = raise_s [%sexp "Goal operator input", (message : string)]
let check condition message = if not condition then fail message

let checked = function
  | Ok value -> value
  | Error error -> raise_s [%sexp "Goal input protocol error", (error : P.Error.t)]
;;

let intent selection ~key text =
  let input = P.Goal_text.Operator_input.of_string text |> checked in
  let key = P.Idempotency_key.of_string key |> checked in
  I.Intent.create ~selection ~key ~input |> checked
;;

let attach_writer ~sw ~env connection (retained : Checkpoint.retained) =
  H.attach
    ~sw
    ~clock:(Eio.Stdenv.clock env)
    ~connection
    ~session_id:(P.Session_ref.session_id retained.session)
    ~mode:Read_write
    ~subscribe:false
    ()
  |> checked
;;

let attach ~sw ~env connection (retained : Checkpoint.retained) =
  let initialized =
    Checkpoint.initialize ~operator_input:true connection ~checkpoint:true
  in
  check
    (List.mem initialized.enabled_features I.feature ~equal:String.equal)
    "explicit input feature missing";
  attach_writer ~sw ~env connection retained
;;

let controls handle = H.goals handle |> checked
let offer controls goal = C.Goal_controls.operator_input_offer controls goal |> checked

let expect_offer ~env controls (retained : Checkpoint.retained) =
  Await.await env "exact Goal input offer" (fun () ->
    let candidate = offer controls retained.goal_id in
    Option.iter candidate ~f:(fun offer ->
      let selection = offer.I.Offer.selection in
      check
        (P.Session_ref.equal selection.session retained.session
         && P.Id.Goal.equal selection.goal_id retained.goal_id
         && P.Id.Run.equal selection.run_id retained.admission.run_id
         && P.Run_source.equal selection.source retained.admission.source)
        "offer changed its host, session, Goal, Run, or source");
    candidate)
;;

let submit_drop connection =
  let lost = ref None in
  let request command =
    let actual = C.Connection.request connection command in
    match command, actual with
    | P.Command.Goal_control (Submit_input _), Ok (P.Public.Result.Non_history value) ->
      (match P.Public.Result.Non_history.value value with
       | P.Method_result.Goal_control (Submit_input (Admitted receipt)) ->
         check (Option.is_none !lost) "more than one submit reply was lost";
         lost := Some receipt;
         C.Connection.close connection;
         Error
           (P.Error.create Interrupted ~message:"test lost response" ~retryable:true ())
       | _ -> actual)
    | _, _ -> actual
  in
  let wrapped =
    C.Connection.create
      (C.Transport.create
         ~request
         ~next_notification:(fun () -> C.Connection.next_notification connection)
         ~close:(fun () -> C.Connection.close connection))
  in
  wrapped, lost
;;

let provider_input ~env provider ~index text =
  Await.await env "exact Goal provider turn" (fun () ->
    Option.some_if (Provider.request_count provider > index) ());
  let body = Provider.request_body provider ~index in
  let quoted = Jsonaf.to_string (`String text) in
  check
    (String.is_substring body ~substring:quoted)
    "provider lost the exact prepared input"
;;

let read_state connection (retained : Checkpoint.retained) =
  match
    C.Connection.request
      connection
      (P.Command.Session_get
         { session_id = P.Session_ref.session_id retained.session; history = None })
    |> checked
  with
  | Session_get snapshot -> P.Public.Snapshot.fields snapshot
  | _ -> fail "unexpected Session_get response"
;;

let assert_canonical snapshot first second =
  let entries = snapshot.P.Public.Snapshot.Fields.canonical_history.entries in
  let exactly_once receipt =
    List.count entries ~f:(fun entry ->
      P.History.Id.equal entry.P.Public.History.id receipt.I.Receipt.history_id)
    |> Int.equal 1
  in
  check
    (exactly_once first && exactly_once second)
    "canonical input duplicated or missing";
  check
    (not (P.Id.Operation.equal first.I.Receipt.operation_id second.operation_id))
    "distinct eligible submissions reused an operation"
;;

let admitted_turns controls goal_id =
  match C.Goal_controls.get controls goal_id |> checked with
  | Available { goals = [ { accounting = Some accounting; _ } ]; _ } ->
    accounting.admitted.turns
  | Available _ | Unavailable _ -> fail "exact Goal accounting was unavailable"
;;

let assert_settled_operations connection (retained : Checkpoint.retained) first second =
  let views =
    C.Run_views.create connection ~server_id:(P.Session_ref.server_id retained.session)
  in
  match Checkpoint.lookup views retained.admission retained.session with
  | Available { run; _ } ->
    List.iter [ first; second ] ~f:(fun (receipt : I.Receipt.t) ->
      check
        (List.exists run.terminal_work ~f:(fun proof ->
           P.Run_work.Key.equal proof.work.key (Operation receipt.operation_id)
           && P.Run_work.Terminal.equal_outcome proof.outcome Succeeded))
        "the exact input operation has no successful settlement in its original Run")
  | Unavailable _ -> fail "the original Run became unavailable while checking settlement"
;;

let exercise ~sw ~env fixture ~provider (retained : Checkpoint.retained) =
  let first_text = "  release stable — exact input  \n" in
  let first, lost_receipt, initial_turns =
    Checkpoint.with_client ~sw ~env fixture (fun connection ->
      let connection, dropped = submit_drop connection in
      let handle = attach ~sw ~env connection retained in
      Exn.protect
        ~finally:(fun () -> H.close handle)
        ~f:(fun () ->
          let controls = controls handle in
          let offer = expect_offer ~env controls retained in
          let first = intent offer.selection ~key:"goal-input:first" first_text in
          let initial_turns = admitted_turns controls retained.goal_id in
          (match C.Goal_controls.submit_operator_input controls first with
           | Error { code = Interrupted; _ } when Option.is_some !dropped -> ()
           | Error error ->
             raise_s [%sexp "wrong failure at lost admission", (error : P.Error.t)]
           | Ok _ -> fail "commit did not produce the deliberately lost acknowledgement");
          provider_input ~env provider ~index:0 first_text;
          first, Option.value_exn !dropped, initial_turns))
  in
  Checkpoint.with_client ~sw ~env fixture (fun connection ->
    let handle = attach ~sw ~env connection retained in
    Exn.protect
      ~finally:(fun () -> H.close handle)
      ~f:(fun () ->
        let controls = controls handle in
        check
          (Option.is_none (offer controls retained.goal_id))
          "active Goal exposed a second input offer";
        Provider.release provider ~index:0;
        let later = expect_offer ~env controls retained in
        check
          (not
             (P.Id.Moderator_execution.equal
                later.selection.checkpoint
                first.selection.checkpoint))
          "later Turn did not supply a distinct durable checkpoint";
        let stale = intent first.selection ~key:"goal-input:stale" "stale" in
        (match C.Goal_controls.submit_operator_input controls stale |> checked with
         | Rejected { code = Conflict; _ } -> ()
         | _ -> fail "superseded checkpoint accepted a fresh key");
        let mismatch = intent first.selection ~key:"goal-input:first" "different bytes" in
        (match C.Goal_controls.operator_input_receipt controls mismatch with
         | Error { code = Idempotency_conflict; _ } -> ()
         | _ -> fail "same-key receipt matched changed bytes");
        let second_text = "preview release candidate" in
        let second = intent later.selection ~key:"goal-input:second" second_text in
        let second_receipt =
          match C.Goal_controls.submit_operator_input controls second |> checked with
          | Admitted receipt -> receipt
          | Rejected error | Uncertain error ->
            raise_s [%sexp "second Goal input rejected", (error : P.Error.t)]
          | Retained _ -> fail "new later input replayed"
        in
        provider_input ~env provider ~index:1 second_text;
        let before = read_state connection retained in
        let recovered =
          C.Goal_controls.operator_input_receipt controls first
          |> checked
          |> Option.value_exn
        in
        check
          (I.Receipt.equal lost_receipt recovered)
          "lookup changed the discarded acknowledgement";
        let after = read_state connection retained in
        check
          (Int64.equal before.revision after.revision
           && Int64.equal before.latest_event_sequence after.latest_event_sequence
           && Int.equal (Provider.request_count provider) 2)
          "read-only original receipt lookup mutated or launched work";
        (match C.Goal_controls.submit_operator_input controls first |> checked with
         | Retained receipt when I.Receipt.equal recovered receipt -> ()
         | _ -> fail "same-key resubmission failed to return the original operation");
        assert_canonical after recovered second_receipt;
        Provider.release provider ~index:1;
        ignore (expect_offer ~env controls retained : I.Offer.t);
        assert_settled_operations connection retained recovered second_receipt;
        check
          (Int64.equal
             (Int64.( + ) initial_turns 2L)
             (admitted_turns controls retained.goal_id))
          "the Goal was not charged exactly two host Turns";
        (* Verify the original admission also survives a normal Stop before
           restarting the configured daemon without a current attachment. *)
        let stopped = H.stop handle ~mode:Graceful |> checked in
        check
          (P.Session.equal_desired_state stopped.desired_state Stopped)
          "Graceful Stop did not retain the session for receipt reopen"));
  check
    (Int.equal (Provider.request_count provider) 2)
    "recovery duplicated provider work";
  first, lost_receipt
;;

let with_http_client ~sw ~env fixture ~token f =
  let connection =
    Agent_transport_http.Client.connect
      ~sw
      ~env
      ~uri:(Uri.of_string (sprintf "http://127.0.0.1:%d" (Fixture.http_port fixture)))
      ~bearer_token:(Some token)
      ~notification_capacity:64
    |> checked
  in
  Exn.protect
    ~finally:(fun () -> C.Connection.close connection)
    ~f:(fun () -> f connection)
;;

let receipt_request (retained : Checkpoint.retained) original ~attachment_id =
  P.Goal_control.Request.input_query
    ~session:retained.session
    ~attachment_id
    (Receipt (I.Receipt_query.of_intent original))
  |> checked
;;

let check_receipt_authorities
      ~sw
      ~env
      fixture
      (retained : Checkpoint.retained)
      (original, lost_receipt)
  =
  with_http_client
    ~sw
    ~env
    fixture
    ~token:(Fixture.admin_token fixture)
    (fun connection ->
       let initialized =
         Checkpoint.initialize ~operator_input:true connection ~checkpoint:true
       in
       check
         (not
            (P.Id.Principal.equal
               initialized.principal.id
               retained.admission.principal_id))
         "foreign fixture reused the original principal";
       let handle = attach_writer ~sw ~env connection retained in
       Exn.protect
         ~finally:(fun () -> H.close handle)
         ~f:(fun () ->
           check
             (Option.is_none (offer (controls handle) retained.goal_id))
             "another principal's real writer exposed a Goal input offer";
           let request =
             receipt_request retained original ~attachment_id:(H.attachment handle).id
           in
           match
             C.Connection.request_without_history connection (Goal_control request)
           with
           | Error { code = Permission_denied; _ } -> ()
           | _ ->
             fail "another principal's real writer acquired private Goal input receipt"));
  with_http_client
    ~sw
    ~env
    fixture
    ~token:(Fixture.public_token fixture)
    (fun connection ->
       let handle = attach ~sw ~env connection retained in
       let attachment_id = (H.attachment handle).id in
       Exn.protect
         ~finally:(fun () -> H.close handle)
         ~f:(fun () ->
           let receipt =
             C.Goal_controls.operator_input_receipt (controls handle) original
             |> checked
             |> Option.value_exn
           in
           check
             (P.Id.Principal.equal receipt.principal_id retained.admission.principal_id)
             "authorized HTTP receipt changed its original principal");
       let request = receipt_request retained original ~attachment_id in
       (match C.Connection.request_without_history connection (Goal_control request) with
        | Error { code = Permission_denied; _ } -> ()
        | _ -> fail "retired writer could still read the receipt");
       request)
;;

let prepare_http_authority fixture (retained : Checkpoint.retained) ~expires_at =
  Fixture.configure_public_credential
    fixture
    ~principal:retained.admission.principal_id
    ~scopes:(Set.to_list Fixture.all_scopes)
    ~expires_at
;;

let check_expired_receipt ~sw ~env fixture request =
  with_http_client
    ~sw
    ~env
    fixture
    ~token:(Fixture.public_token fixture)
    (fun connection ->
       match C.Connection.request_without_history connection (Goal_control request) with
       | Error { code = Unauthenticated; _ } -> ()
       | _ ->
         fail "expired original HTTP authority was not rejected before receipt lookup")
;;

let check_legacy ~sw ~env fixture (retained : Checkpoint.retained) =
  Checkpoint.with_client ~sw ~env fixture (fun connection ->
    ignore (Checkpoint.initialize connection ~checkpoint:true : P.Initialize.Response.t);
    let handle = attach_writer ~sw ~env connection retained in
    Exn.protect
      ~finally:(fun () -> H.close handle)
      ~f:(fun () ->
        let controls = controls handle in
        check
          (not (C.Goal_controls.supports_operator_input controls))
          "older peer unexpectedly negotiated explicit input";
        (match C.Goal_controls.operator_input_offer controls retained.goal_id with
         | Error { code = Incompatible_protocol; _ } -> ()
         | _ -> fail "typed client offered input without negotiation");
        let request =
          P.Goal_control.Request.input_query
            ~session:retained.session
            ~attachment_id:(H.attachment handle).id
            (Offer retained.goal_id)
          |> checked
        in
        match C.Connection.request_without_history connection (Goal_control request) with
        | Error { code = Incompatible_protocol; _ } -> ()
        | _ -> fail "host exposed input without negotiation"))
;;

let check_reopened_receipt ~sw ~env fixture retained (original, lost_receipt) =
  Checkpoint.with_client ~sw ~env fixture (fun connection ->
    let handle = attach ~sw ~env connection retained in
    Exn.protect
      ~finally:(fun () -> H.close handle)
      ~f:(fun () ->
        let receipt =
          C.Goal_controls.operator_input_receipt (controls handle) original |> checked
        in
        check
          (Option.equal I.Receipt.equal receipt (Some lost_receipt))
          "cold process reopen changed the original committed receipt"))
;;
