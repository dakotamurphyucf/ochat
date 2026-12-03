open! Core
module P = Agent_protocol
module C = Agent_client
module H = C.Session_handle
module Fixture = Support.Config_fixture

type retained =
  { session : P.Session_ref.t
  ; goal_id : P.Id.Goal.t
  ; admission : P.Run_receipt.t
  ; wait : P.Run_wake.t
  }

let reason = "Supply the release channel to inspect."

let prompt_with continuation =
  sprintf
    {|<developer>Offline operator input checkpoint fixture.</developer>
<script id="conformance_goal_input" language="chatml" kind="moderator" api="extensibility-v1">
let initial_state = 0
let on_event ctx state event = match event with
| `Session_start ->
  let rollback = Task.bind(Run.wait_for_input("discard this wait"), fun ignored -> Task.fail("rollback")) in
  let* caught = Task.catch(rollback, fun ignored -> Task.pure(())) in
  Task.map(Run.wait_for_input(%S), fun ignored -> state + 1)
%s| _ -> Task.pure(state)
</script>|}
    reason
    continuation
;;

let prompt = prompt_with ""

let operator_prompt =
  prompt_with
    {| | `Turn_end ->
  Task.map(Run.wait_for_input("Supply the next release channel."), fun ignored -> state + 1)
|}
;;

let fail message = raise_s [%sexp "authored Goal input checkpoint", (message : string)]
let check condition message = if not condition then fail message

let checked = function
  | Ok value -> value
  | Error error ->
    raise_s [%sexp "Goal input checkpoint protocol error", (error : P.Error.t)]
;;

let start_provider ~sw ~env ~port =
  let calls = ref 0 in
  let handler _ =
    incr calls;
    Piaf.Server.Handler.not_found ()
  in
  let config = Piaf.Server.Config.create (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  let server = Piaf.Server.create ~config handler in
  let ready, mark_ready = Eio.Promise.create () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Eio.Switch.run (fun server_scope ->
      ignore
        (Piaf.Server.Command.start ~sw:server_scope env server : Piaf.Server.Command.t);
      Eio.Promise.resolve mark_ready ());
    `Stop_daemon);
  Eio.Promise.await ready;
  fun () -> !calls
;;

let with_client ~sw ~env fixture f =
  let connection =
    Support.Unix_driver.connect ~sw ~env ~socket_path:(Fixture.unix_socket fixture)
  in
  Exn.protect
    ~finally:(fun () -> C.Connection.close connection)
    ~f:(fun () -> f connection)
;;

let initialize ?(operator_input = false) connection ~checkpoint =
  let initialized =
    H.initialize_with_features
      connection
      ~implementation_name:"goal-input-checkpoint-e2e"
      ~implementation_version:"dev"
      ~features:
        ([ P.Goal_query.Features.inspect; P.Goal_control.Features.control ]
         @ Option.to_list (Option.some_if checkpoint P.Run_wake.Operator_input.feature)
         @ Option.to_list (Option.some_if operator_input P.Goal_operator_input.feature))
    |> checked
  in
  check
    (Bool.equal
       checkpoint
       (List.mem
          initialized.enabled_features
          P.Run_wake.Operator_input.feature
          ~equal:String.equal))
    "unexpected checkpoint feature selection";
  initialized
;;

let goal_view = function
  | P.Goal_query.Result.Available view -> view
  | Unavailable _ -> fail "Goal view unavailable"
;;

let lookup view (admission : P.Run_receipt.t) session =
  C.Run_views.lookup
    view
    P.Run_query.Lookup_request.{ session; run_id = admission.run_id }
  |> checked
;;

let page view session =
  let page = P.Page.Request.create ~limit:8 () |> checked in
  C.Run_views.page view (P.Run_query.Request.create ~session ~page |> checked) |> checked
;;

let wait connection session (admission : P.Run_receipt.t) =
  let view = C.Run_views.create connection ~server_id:(P.Session_ref.server_id session) in
  let from_row (row : P.Run_query.View.t) =
    check
      (P.Id.Run.equal row.run.id admission.run_id
       && P.Session_ref.equal row.run.session session
       && P.Run_source.equal row.run.source admission.source
       && Option.exists row.admission_receipt ~f:(P.Run_receipt.equal admission))
      "checkpoint disclosed under a different Run/source/admission";
    match row.run.lifecycle, row.pending_action with
    | Waiting retained, Some (Wait pending) when P.Run_wake.equal retained pending ->
      let checkpoint = P.Run_wake.operator_input retained |> Option.value_exn in
      check
        (String.equal reason (P.Goal_text.Reason.to_string checkpoint.reason))
        "rolled-back or incorrect operator reason was published";
      retained
    | _, _ -> fail "Goal did not retain its real pending operator checkpoint"
  in
  let retained =
    match lookup view admission session with
    | Available row -> from_row row
    | Unavailable _ -> fail "negotiated exact checkpoint was unavailable"
  in
  (match (page view session).items with
   | [ row ] -> check (P.Run_wake.equal retained (from_row row)) "Run list changed wait"
   | _ -> fail "Run list omitted or duplicated the one authored checkpoint");
  retained
;;

let goal_row controls goal_id =
  let basis = C.Goal_controls.get controls goal_id |> checked |> goal_view in
  match basis.goals with
  | [ row ] -> basis, row
  | _ -> fail "exact Goal lookup changed the selected Goal"
;;

let waiting_revision
      connection
      session
      controls
      goal_id
      ~clock
      (admission : P.Run_receipt.t)
  =
  let views =
    C.Run_views.create connection ~server_id:(P.Session_ref.server_id session)
  in
  Eio.Time.with_timeout_exn clock 10. (fun () ->
    let rec await () =
      match (snd (goal_row controls goal_id)).run with
      | Observed { run_id; revision; status = Waiting }
        when P.Id.Run.equal run_id admission.run_id ->
        (match lookup views admission session with
         | Available
             { run =
                 { lifecycle = Waiting _
                 ; owned_work
                 ; terminal_work
                 ; revision = read_revision
                 ; _
                 }
             ; _
             } ->
           check
             (List.for_all terminal_work ~f:(fun proof ->
                P.Run_work.Terminal.equal_outcome proof.outcome Succeeded))
             "owning Turn did not end successfully";
           if
             List.length owned_work = List.length terminal_work
             && Int64.equal revision read_revision
           then revision
           else (
             Eio.Time.sleep clock 0.02;
             await ())
         | Available _ | Unavailable _ ->
           fail "Run observation differs from its waiting Goal")
      | Observed { run_id; status = Admitted | Active; _ }
        when P.Id.Run.equal run_id admission.run_id ->
        Eio.Time.sleep clock 0.02;
        await ()
      | observation ->
        raise_s
          [%sexp
            "Goal did not reach its expected wait"
          , (observation : P.Goal_query.Run_observation.t)]
    in
    await ())
;;

let preserve_administrative_resume
      controls
      goal_id
      (admission : P.Run_receipt.t)
      ~revision
  =
  let key value = P.Idempotency_key.of_string value |> checked in
  let basis, row = goal_row controls goal_id in
  let session_id = P.Session_ref.session_id basis.session in
  let hold =
    P.Goal_command.create
      ~session_id
      ~generation:basis.generation
      ~source:None
      ~expected_catalog_revision:basis.catalog_revision
      ~expected_goal_revision:(Some row.goal.revision)
      ~key:(key "hold:operator-checkpoint")
      ~mutation:(Hold (goal_id, Operator_pause))
    |> checked
  in
  ignore (C.Goal_controls.command controls hold |> checked : P.Goal_command_receipt.t);
  let basis, row = goal_row controls goal_id in
  let resume =
    P.Goal_resume_request.create
      ~session_id
      ~generation:basis.generation
      ~goal_id
      ~run_id:admission.run_id
      ~source:admission.source
      ~expected_goal_revision:row.goal.revision
      ~expected_catalog_revision:basis.catalog_revision
      ~expected_run_revision:revision
      ~key:(key "resume:operator-checkpoint")
    |> checked
  in
  match C.Goal_controls.resume controls resume |> checked with
  | Resumed { continuation = Waiting; _ } -> ()
  | Resumed _ | Retained _ -> fail "administrative Resume consumed the operator wait"
  | Resume_failed { error; _ } | Rejected error | Uncertain error ->
    raise_s [%sexp "administrative Resume failed", (error : P.Error.t)]
;;

let commit ~sw ~env fixture ~spec =
  with_client ~sw ~env fixture (fun connection ->
    let initialized = initialize connection ~checkpoint:true in
    let clock = Eio.Stdenv.clock env in
    let handle =
      H.create ~sw ~clock ~connection ~spec ~mode:Read_write ~subscribe:false ()
      |> checked
    in
    Exn.protect
      ~finally:(fun () -> H.close handle)
      ~f:(fun () ->
        let controls = H.goals handle |> checked in
        let initial = C.Goal_controls.list controls |> checked |> goal_view in
        let session = initial.session in
        let session_id = P.Session_ref.session_id session in
        check
          (P.Id.Server.equal initialized.server_id (P.Session_ref.server_id session))
          "wrong host";
        let goal_id = P.Id.Goal.create () in
        let key operation = P.Idempotency_key.of_string operation |> checked in
        let source = Option.value_exn initial.source in
        let objective = P.Goal.Objective.of_string "Review release notes" |> checked in
        let mutation =
          P.Goal_command.Mutation.Create
            { id = goal_id; objective; budget = P.Goal.Budget.unlimited }
        in
        let create =
          P.Goal_command.create
            ~session_id
            ~generation:initial.generation
            ~source:(Some source)
            ~expected_catalog_revision:initial.catalog_revision
            ~expected_goal_revision:None
            ~key:(key "create:operator-checkpoint")
            ~mutation
          |> checked
        in
        ignore
          (C.Goal_controls.command controls create |> checked : P.Goal_command_receipt.t);
        let created = C.Goal_controls.get controls goal_id |> checked |> goal_view in
        let row = List.hd_exn created.goals in
        let start =
          P.Goal_control.Start.create
            ~generation:created.generation
            ~expected_revision:created.session_revision
            ~source
            ~goal_id
            ~expected_goal_revision:row.goal.revision
            ~expected_catalog_revision:created.catalog_revision
            ~input:Authored_start
            ~key:(key "start:operator-checkpoint")
          |> checked
        in
        let admission =
          match C.Goal_controls.start controls start |> checked with
          | Activated admission -> admission.receipt
          | Activation_failed { error; _ } | Admission_uncertain error ->
            raise_s [%sexp "Goal input checkpoint startup", (error : P.Error.t)]
          | Retained _ -> fail "new checkpoint Start replayed an existing admission"
          | Controlled _ | Settled _ ->
            fail "checkpoint Start did not open its waiting Run"
        in
        let revision =
          waiting_revision connection session controls goal_id ~clock admission
        in
        let witness = wait connection session admission in
        preserve_administrative_resume controls goal_id admission ~revision;
        let wait = wait connection session admission in
        check (P.Run_wake.equal witness wait) "administrative Resume changed the wait";
        check
          (Int64.equal
             revision
             (waiting_revision connection session controls goal_id ~clock admission))
          "administrative Resume changed the waiting Run revision";
        { session; goal_id; admission; wait }))
;;

let inspect_restarted ~sw ~env fixture retained =
  with_client ~sw ~env fixture (fun connection ->
    let initialized = initialize connection ~checkpoint:true in
    let retained_wait = wait connection retained.session retained.admission in
    check (P.Run_wake.equal retained.wait retained_wait) "restart changed the exact wait";
    let controls = C.Goal_controls.create connection ~session:retained.session () in
    let goal = C.Goal_controls.get controls retained.goal_id |> checked |> goal_view in
    (match goal.goals with
     | [ { run = Observed { run_id; status = Waiting; _ }; _ } ] ->
       check
         (P.Id.Run.equal run_id retained.admission.run_id)
         "restart changed the Goal episode"
     | _ -> fail "restart lost the Goal's waiting Run");
    check
      (P.Id.Principal.equal initialized.principal.id retained.admission.principal_id)
      "restart changed the original principal");
  with_client ~sw ~env fixture (fun connection ->
    let initialized = initialize connection ~checkpoint:false in
    let views = C.Run_views.create connection ~server_id:initialized.server_id in
    (match lookup views retained.admission retained.session with
     | Unavailable id ->
       check (P.Id.Run.equal id retained.admission.run_id) "legacy lookup changed Run ID"
     | Available _ -> fail "legacy lookup returned an unsupported checkpoint DTO");
    check
      (List.is_empty (page views retained.session).items)
      "legacy list leaked checkpoint");
  let foreign =
    Agent_transport_http.Client.connect
      ~sw
      ~env
      ~uri:(Uri.of_string (sprintf "http://127.0.0.1:%d" (Fixture.http_port fixture)))
      ~bearer_token:(Some (Fixture.public_token fixture))
      ~notification_capacity:64
    |> checked
  in
  Exn.protect
    ~finally:(fun () -> C.Connection.close foreign)
    ~f:(fun () ->
      let initialized = initialize foreign ~checkpoint:true in
      let views = C.Run_views.create foreign ~server_id:initialized.server_id in
      let request =
        P.Run_query.Lookup_request.
          { session = retained.session; run_id = retained.admission.run_id }
      in
      match C.Run_views.lookup views request with
      | Error { code = Permission_denied; _ } -> ()
      | Error error ->
        raise_s
          [%sexp "foreign checkpoint read rejected unexpectedly", (error : P.Error.t)]
      | Ok _ -> fail "different principal read the original checkpoint's private session");
  with_client ~sw ~env fixture (fun connection ->
    let initialized = initialize connection ~checkpoint:true in
    let session_id = P.Session_ref.session_id retained.session in
    let clock = Eio.Stdenv.clock env in
    let handle =
      H.attach ~sw ~clock ~connection ~session_id ~mode:Read_write ~subscribe:false ()
      |> checked
    in
    Exn.protect
      ~finally:(fun () -> H.close handle)
      ~f:(fun () ->
        let stopped = H.stop handle ~mode:Graceful |> checked in
        check
          (P.Run_wake.equal
             retained.wait
             (wait connection retained.session retained.admission))
          "graceful Stop changed the checkpoint before generation replacement";
        let reset =
          H.reset
            handle
            ~expected_revision:stopped.revision
            ~keep_history:true
            ~keep_tasks:true
            ~keep_cache:true
            ~keep_workspace:true
            ~keep_grants:true
            ~keep_labels:true
          |> checked
        in
        check
          (reset.generation > retained.admission.source.generation)
          "reset did not replace the retained generation";
        let views = C.Run_views.create connection ~server_id:initialized.server_id in
        match lookup views retained.admission retained.session with
        | Available
            { run = { lifecycle = Terminal Interrupted; _ }
            ; pending_action = None
            ; terminal_receipt = Some _
            ; _
            } -> ()
        | Available _ | Unavailable _ ->
          fail "generation replacement did not retire the original wait"))
;;
