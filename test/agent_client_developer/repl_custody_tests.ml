open! Core
module P = Agent_protocol
module C = P.Developer_common
module R = P.Developer_repl_wire
module T = Developer_connection_tests
module RT = Repl_transport_tests
module Client = Agent_client.Developer_repl_connection

let limits = RT.limits

let capabilities =
  R.Capabilities.create ~methods:R.Request.supported_methods ~limits |> T.must
;;

let instance = R.Wire_id.Instance.of_string "ri_custody" |> T.must
let epoch = R.Wire_id.Epoch.of_string "re_custody" |> T.must
let revision = R.Wire_id.Revision.of_string "rv_custody" |> T.must
let run_id = P.Id.Developer_run.create_with T.generator
let key name = P.Idempotency_key.of_string name |> T.must

let view =
  R.View.create
    ~limits
    ~instance
    ~epoch
    ~revision
    ~run_id
    ~capture_fingerprint:(Chatml_source.Digest.of_contents "captured" ~checkpoint:Fn.id)
  |> T.must
;;

let requests () =
  let route =
    C.Route.local_source
      ~limits:(R.Limits.request limits)
      ~root_index:0
      ~member:(Source.Portable_path.create "source.chatmd" |> Or_error.ok_exn)
    |> T.must
  in
  let create =
    R.Create.create
      ~limits
      ~run_id
      ~key:(key "create-custody")
      ~route
      ~target:One_off_v1
      ~prompt:(P.Id.Prompt_definition.create_with T.generator)
      ~workspace:(P.Id.Workspace_definition.create_with T.generator)
      ~requested_execution:None
      ~requested_max_output_bytes:None
    |> T.must
  in
  let submit =
    R.Submit.create
      ~limits
      ~instance
      ~epoch
      ~expected_revision:revision
      ~key:(key "submit-custody")
      ~source:"Task.pure(8)"
    |> T.must
  in
  let task =
    R.Task_submit.create
      ~limits
      ~key:(key "task-custody")
      ~reference:"opaque-reference"
      ~requested_execution:None
      ~requested_max_output_bytes:None
      ~fresh_epoch:(Some (instance, epoch))
    |> T.must
  in
  ( create
  , submit
  , task
  , R.Current_epoch.create ~instance ~epoch ~key:(key "reset-custody")
  , R.Lookup.create ~instance ~key:(key "close-custody") )
;;

let connection ?(authentication_kind = "embedded") ~sends () =
  let initialized = T.initialization ~events:true ~repl:true ~authentication_kind () in
  let connection =
    Agent_client.In_memory.create_with_developer_repl
      ~request:(function
        | P.Command.Protocol_initialize _ -> Ok (RT.public_initialized initialized)
        | _ -> Error (P.Error.invalid_request "unexpected command"))
      ~request_developer:(fun ~bound:_ _ ->
        Error (P.Error.invalid_request "unexpected Developer request"))
      ~request_repl:(fun ~max_request_bytes:_ ~bound:_ request ->
        match request with
        | R.Request.Capabilities -> Ok (R.Capabilities.to_json capabilities)
        | Observe _ | Task_observe _ -> Ok (`Object [ "found", `False ])
        | _ ->
          Int.incr sends;
          Error (P.Error.invalid_request "reply deliberately lost"))
      ~notifications:(Eio.Stream.create 8)
      ~close:Fn.id
  in
  T.initialize ~events:true ~repl:true connection initialized;
  connection
;;

let%expect_test
    "five separate mutation custodians retain uncertainty and adopt atomically"
  =
  Eio_main.run (fun _ ->
    let sends = ref 0 in
    let physical = connection ~sends () in
    let client = Client.create physical |> T.must in
    let create, submit, task, reset, close = requests () in
    let wrong_instance = R.Wire_id.Instance.of_string "ri_other" |> T.must in
    let wrong_epoch = R.Wire_id.Epoch.of_string "re_other" |> T.must in
    List.iter
      [ wrong_instance, epoch; instance, wrong_epoch ]
      ~f:(fun fresh_epoch ->
        let mismatched =
          R.Task_submit.create
            ~limits
            ~key:(key "task-custody")
            ~reference:"opaque-reference"
            ~requested_execution:None
            ~requested_max_output_bytes:None
            ~fresh_epoch:(Some fresh_epoch)
          |> T.must
        in
        assert (Result.is_error (Client.task_submit client ~view mismatched)));
    assert (Int.equal !sends 0);
    assert (List.is_empty (Client.pending client).tasks);
    assert (Result.is_error (Client.create_instance client create));
    assert (Result.is_error (Client.submit client submit));
    assert (Result.is_error (Client.task_submit client ~view task));
    assert (Result.is_error (Client.reset_and_wait client reset));
    assert (Result.is_error (Client.close_and_wait client close));
    let pending = Client.pending client in
    assert (List.length pending.creates = 1);
    assert (List.length pending.submits = 1);
    assert (List.length pending.tasks = 1);
    assert (List.length pending.resets = 1);
    assert (List.length pending.closes = 1);
    assert (Int.equal !sends 5);
    let lease = Agent_client.Connection.claim_notifications physical |> T.must in
    assert (Result.is_error (Agent_client.Connection.claim_notifications physical));
    Agent_client.Connection.release_notifications lease;
    let no_fresh_epoch =
      R.Task_submit.create
        ~limits
        ~key:(key "task-without-epoch")
        ~reference:"opaque-reference"
        ~requested_execution:None
        ~requested_max_output_bytes:None
        ~fresh_epoch:None
      |> T.must
    in
    assert (Result.is_error (Client.task_submit client ~view no_fresh_epoch));
    assert (Int.equal !sends 5);
    assert (Result.is_error (Client.create_instance client create));
    assert (Int.equal !sends 5);
    (match
       Client.observe_pending_submit client (List.hd_exn pending.submits) |> T.must
     with
     | None -> ()
     | Some _ -> failwith "missing Submit was treated as present");
    (match Client.observe_pending_task client (List.hd_exn pending.tasks) |> T.must with
     | None -> ()
     | Some _ -> failwith "missing Task was treated as present");
    assert (List.length (Client.pending client).tasks = 1);
    Agent_client.Connection.close physical;
    let different_auth = connection ~authentication_kind:"token" ~sends () in
    let rejected = Client.create different_auth |> T.must in
    assert (Result.is_error (Client.adopt_pending rejected pending));
    Agent_client.Connection.close different_auth;
    let reconnected_physical = connection ~sends () in
    let reconnected = Client.create reconnected_physical |> T.must in
    let excessive =
      { pending with tasks = List.init 65 ~f:(fun _ -> List.hd_exn pending.tasks) }
    in
    assert (Result.is_error (Client.adopt_pending reconnected excessive));
    assert (List.is_empty (Client.pending reconnected).tasks);
    Client.adopt_pending reconnected pending |> T.must;
    Client.adopt_pending reconnected pending |> T.must;
    assert (List.length (Client.pending reconnected).tasks = 1);
    assert (Result.is_error (Client.retry_task reconnected (List.hd_exn pending.tasks)));
    assert (Int.equal !sends 6);
    assert (List.length (Client.pending reconnected).tasks = 1);
    Client.abandon_task reconnected (List.hd_exn pending.tasks) |> T.must;
    assert (List.is_empty (Client.pending reconnected).tasks);
    assert (Result.is_error (Client.abandon_task reconnected (List.hd_exn pending.tasks)));
    Agent_client.Connection.close reconnected_physical;
    print_endline
      "five exact pending intents retained; Observe None did not retire; auth mismatch \
       denied; identical retry explicit");
  [%expect
    {| five exact pending intents retained; Observe None did not retire; auth mismatch denied; identical retry explicit |}]
;;

let%expect_test "post-handoff malformed result and cancellation retain custody" =
  Eio_main.run (fun _ ->
    let initialized = T.initialization ~events:true ~repl:true () in
    let cancel = ref None in
    let malformed = ref true in
    let marker = Failure "cancel after REPL send" in
    let physical =
      Agent_client.In_memory.create_with_developer_repl
        ~request:(function
          | P.Command.Protocol_initialize _ -> Ok (RT.public_initialized initialized)
          | _ -> Error (P.Error.invalid_request "unexpected command"))
        ~request_developer:(fun ~bound:_ _ ->
          Error (P.Error.invalid_request "unexpected Developer request"))
        ~request_repl:(fun ~max_request_bytes:_ ~bound:_ request ->
          match request with
          | R.Request.Capabilities -> Ok (R.Capabilities.to_json capabilities)
          | Create _ when !malformed ->
            malformed := false;
            Ok (`Object [])
          | Submit _ ->
            Option.iter !cancel ~f:(fun context -> Eio.Cancel.cancel context marker);
            Eio.Fiber.yield ();
            assert false
          | _ -> Error (P.Error.invalid_request "unexpected REPL request"))
        ~notifications:(Eio.Stream.create 8)
        ~close:Fn.id
    in
    T.initialize ~events:true ~repl:true physical initialized;
    let client = Client.create physical |> T.must in
    let create, submit, _, _, _ = requests () in
    assert (Result.is_error (Client.create_instance client create));
    assert (List.length (Client.pending client).creates = 1);
    (match
       Eio.Cancel.sub (fun context ->
         cancel := Some context;
         Client.submit client submit)
     with
     | exception Eio.Cancel.Cancelled reason -> assert (phys_equal reason marker)
     | Ok _ | Error _ -> failwith "expected post-handoff cancellation");
    assert (List.length (Client.pending client).submits = 1);
    assert (List.length (Client.pending client).creates = 1);
    Agent_client.Connection.close physical;
    print_endline "malformed and cancelled post-handoff results retained separate intents");
  [%expect {| malformed and cancelled post-handoff results retained separate intents |}]
;;

let%expect_test "guarded Close retains exact epoch and method after a lost reply" =
  Eio_main.run (fun _ ->
    let close_key = key "close-observed-after-reconnect" in
    let original = R.Current_epoch.create ~instance ~epoch ~key:close_key in
    let next_epoch = R.Wire_id.Epoch.of_string "re_successor" |> T.must in
    let changed = R.Current_epoch.create ~instance ~epoch:next_epoch ~key:close_key in
    let guarded_method = R.Request.method_name (Close_observed_epoch_and_wait original) in
    let sends = ref 0 in
    let connect ~guarded_close ~advertised ~reply =
      let initialized = T.initialization ~repl:true ~guarded_close () in
      let methods =
        List.filter R.Request.supported_methods ~f:(fun method_ ->
          advertised || not (String.equal method_ guarded_method))
      in
      let capabilities = R.Capabilities.create ~methods ~limits |> T.must in
      let physical =
        Agent_client.In_memory.create_with_developer_repl
          ~request:(function
            | Protocol_initialize _ -> Ok (RT.public_initialized initialized)
            | _ -> failwith "unexpected command")
          ~request_developer:(fun ~bound:_ _ -> failwith "unexpected Developer request")
          ~request_repl:(fun ~max_request_bytes:_ ~bound:_ request ->
            match request with
            | R.Request.Capabilities -> Ok (R.Capabilities.to_json capabilities)
            | Close_observed_epoch_and_wait current ->
              assert (R.Wire_id.Instance.equal (R.Current_epoch.instance current) instance);
              assert (R.Wire_id.Epoch.equal (R.Current_epoch.epoch current) epoch);
              assert (P.Idempotency_key.equal (R.Current_epoch.key current) close_key);
              Int.incr sends;
              reply ()
            | _ -> failwith "guarded Close changed method")
          ~notifications:(Eio.Stream.create 8)
          ~close:Fn.id
      in
      T.initialize ~repl:true ~guarded_close physical initialized;
      physical, Client.create physical |> T.must
    in
    let original_physical, first =
      connect ~guarded_close:true ~advertised:true ~reply:(fun () ->
        Error
          (P.Error.create P.Error.Interrupted ~message:"reply lost" ~retryable:true ()))
    in
    let expect_error result code =
      match result with
      | Error (error : P.Error.t) -> assert (P.Error.equal_code error.code code)
      | Ok _ -> failwith "expected a typed Close error"
    in
    assert (Client.supports_close_observed_epoch first);
    expect_error (Client.close_observed_epoch_and_wait first original) Interrupted;
    let pending = Client.pending first in
    let held = List.hd_exn pending.closes in
    assert (
      Option.equal
        R.Wire_id.Epoch.equal
        (Client.Pending_close.expected_epoch held)
        (Some epoch));
    expect_error (Client.close_observed_epoch_and_wait first changed) Interrupted;
    expect_error
      (Client.close_and_wait first (R.Lookup.create ~instance ~key:close_key))
      Interrupted;
    assert (Int.equal !sends 1);
    Agent_client.Connection.close original_physical;
    List.iter
      [ false, true; true, false ]
      ~f:(fun (guarded_close, advertised) ->
        let physical, unsupported =
          connect ~guarded_close ~advertised ~reply:(fun () ->
            failwith "unexpected retry")
        in
        assert (not (Client.supports_close_observed_epoch unsupported));
        Client.adopt_pending unsupported pending |> T.must;
        expect_error (Client.retry_close unsupported held) Incompatible_protocol;
        assert (phys_equal (List.hd_exn (Client.pending unsupported).closes) held);
        assert (Int.equal !sends 1);
        Agent_client.Connection.close physical);
    let resumed_physical, resumed =
      connect ~guarded_close:true ~advertised:true ~reply:(fun () ->
        R.Response.to_json ~limits Close_observed_epoch_and_wait)
    in
    Client.adopt_pending resumed pending |> T.must;
    Client.retry_close resumed held |> T.must;
    assert (List.is_empty (Client.pending resumed).closes);
    assert (Int.equal !sends 2);
    Agent_client.Connection.close resumed_physical;
    print_endline
      "guarded identity retained, incompatible retries sent nothing, exact replay settled");
  [%expect
    {| guarded identity retained, incompatible retries sent nothing, exact replay settled |}]
;;

let%expect_test "same physical REPL control cancels a held Submit before its reply" =
  Eio_main.run (fun _ ->
    Eio.Switch.run (fun sw ->
      let initialized = T.initialization ~events:true ~repl:true () in
      let entered, signal_entered = Eio.Promise.create () in
      let released, release = Eio.Promise.create () in
      let submitted, signal_submitted = Eio.Promise.create () in
      let sends = ref 0 in
      let cancels = ref 0 in
      let terminal =
        R.Submission.create
          ~limits
          ~status:(Stopped None)
          ~details:Available
          ~completed_statements:0
          ~statement_count:0
          ~epoch
          ~revision
          ~summaries:[]
          ~task_reference_count:0
          ~task_references:[]
        |> T.must
      in
      let reply response = R.Response.to_json response ~limits |> T.must in
      let physical =
        Agent_client.In_memory.create_with_developer_repl
          ~request:(function
            | P.Command.Protocol_initialize _ -> Ok (RT.public_initialized initialized)
            | _ -> Error (P.Error.invalid_request "unexpected command"))
          ~request_developer:(fun ~bound:_ _ ->
            Error (P.Error.invalid_request "unexpected Developer request"))
          ~request_repl:(fun ~max_request_bytes:_ ~bound:_ request ->
            match request with
            | R.Request.Capabilities -> Ok (R.Capabilities.to_json capabilities)
            | Submit _ ->
              Int.incr sends;
              Eio.Promise.resolve signal_entered ();
              Eio.Promise.await released;
              Ok (reply (R.Response.Submit terminal))
            | Cancel_submission _ ->
              Int.incr cancels;
              Eio.Promise.resolve release ();
              Ok (reply (R.Response.Cancel_submission terminal))
            | _ -> Error (P.Error.invalid_request "unexpected REPL request"))
          ~notifications:(Eio.Stream.create 8)
          ~close:Fn.id
      in
      T.initialize ~events:true ~repl:true physical initialized;
      let client = Client.create physical |> T.must in
      let _, request, _, _, _ = requests () in
      let lookup = R.Lookup.create ~instance ~key:(R.Submit.key request) in
      Eio.Fiber.fork ~sw (fun () ->
        Eio.Promise.resolve signal_submitted (Client.submit client request));
      Eio.Promise.await entered;
      let cancelled = Client.cancel_submission client lookup |> T.must in
      let original = Eio.Promise.await submitted |> T.must in
      assert (Int.equal !sends 1);
      assert (Int.equal !cancels 1);
      assert (
        R.Wire_id.Revision.equal
          (R.Submission.revision cancelled)
          (R.Submission.revision original));
      assert (List.is_empty (Client.pending client).submits);
      Agent_client.Connection.close physical;
      print_endline
        "same physical control overtook held Submit; matching terminal retired custody"));
  [%expect
    {| same physical control overtook held Submit; matching terminal retired custody |}]
;;

let%expect_test "fixed local custody count rejects before transport handoff" =
  Eio_main.run (fun _ ->
    let sends = ref 0 in
    let physical = connection ~sends () in
    let client = Client.create physical |> T.must in
    for index = 1 to 64 do
      let lookup =
        R.Lookup.create ~instance ~key:(key (sprintf "close-capacity-%d" index))
      in
      assert (Result.is_error (Client.close_and_wait client lookup))
    done;
    assert (Int.equal !sends 64);
    let extra = R.Lookup.create ~instance ~key:(key "close-capacity-extra") in
    assert (Result.is_error (Client.close_and_wait client extra));
    assert (Int.equal !sends 64);
    assert (List.length (Client.pending client).closes = 64);
    Agent_client.Connection.close physical;
    print_endline "64 retained requests; 65th rejected before send");
  [%expect {| 64 retained requests; 65th rejected before send |}]
;;
