open! Core
module A = Agent_session
module P = Agent_protocol
module L = Chatml.Chatml_lang

let get = function
  | Ok value -> value
  | Error (error : P.Error.t) -> failwith error.message
;;

let source =
  P.Run_source.create
    ~observer:{ script_id = "workflow"; source_sha256 = String.make 64 'a' }
    ~generation:0
    ~installation_epoch:1L
  |> get
;;

let now = P.Timestamp.of_string "2026-10-09T00:00:00Z" |> get

let run =
  P.Run.create
    ~id:(P.Id.Run.of_string "run_scope_fixture" |> get)
    ~session:
      (P.Session_ref.create
         ~server_id:(P.Id.Server.of_string "srv_fixture" |> get)
         ~session_id:(P.Id.Session.of_string "ses_fixture" |> get))
    ~principal_id:(P.Id.Principal.of_string "pri_fixture" |> get)
    ~source
    ~mode:Workflow
    ~lifecycle:Active
    ~revision:1L
    ~owned_work:[]
    ~relinquished_work:[]
    ~terminal_work:[]
    ~created_at:now
    ~updated_at:now
  |> get
;;

let service () =
  let scope =
    A.Run_scope.create
      ~run
      ~execution_id:(P.Id.Moderator_execution.of_string "mex_scope_fixture" |> get)
    |> get
  in
  A.Run_action_service.create ~scope
;;

let string_get = Result.ok_or_failwith

let%expect_test "goal finish shares sealed Run staging and Catch rollback ownership" =
  let action : P.Run_action.t = Finish { terminal = Completed None; relinquish = [] } in
  let intent =
    P.Goal_achievement.Intent.create
      ~expected_goal_revision:7L
      ~evidence:(P.Goal.Reason.of_string "Checked evidence" |> get)
      ~action
    |> get
  in
  assert (
    P.Goal_achievement.Intent.equal
      intent
      (P.Goal_achievement.Intent.to_json intent
       |> P.Goal_achievement.Intent.of_json
       |> get));
  let owner = service () in
  let transaction = A.Run_action_service.transaction owner in
  let ordinary = transaction.handlers.stage action |> string_get in
  let goal = transaction.handlers.stage_goal_finish intent |> string_get in
  transaction.handlers.rollback goal;
  ignore (transaction.prepare [ ordinary ] |> string_get : P.Run_action.t option);
  assert (Option.is_none (A.Run_action_service.prepared_goal_finish owner |> string_get));
  let selected = service () in
  let transaction = A.Run_action_service.transaction selected in
  let goal = transaction.handlers.stage_goal_finish intent |> string_get in
  ignore (transaction.prepare [ goal ] |> string_get : P.Run_action.t option);
  assert (
    Option.equal
      P.Goal_achievement.Intent.equal
      (A.Run_action_service.prepared_goal_finish selected |> string_get)
      (Some intent));
  transaction.handlers.rollback goal;
  assert (Result.is_error (A.Run_action_service.prepared_goal_finish selected));
  let duplicate = service () in
  let transaction = A.Run_action_service.transaction duplicate in
  let first = transaction.handlers.stage_goal_finish intent |> string_get in
  let second = transaction.handlers.stage_goal_finish intent |> string_get in
  assert (Result.is_error (transaction.prepare [ first; second ]));
  let ordinary name : L.eff = { op = name; args = [] } in
  let goal_effect : L.eff =
    { op = "Goal.finish"; args = [ VVariant ("Run_receipt", [ VInt 7; VUnit ]); VUnit ] }
  in
  let receipts, effects =
    Chat_response.Run_operations.split_actions
      [ ordinary "before"; goal_effect; ordinary "after" ]
    |> string_get
  in
  [%test_eq: int list] receipts [ 7 ];
  [%test_eq: string list]
    (List.map effects ~f:(fun operation -> operation.L.op))
    [ "before"; "after" ];
  A.Run_action_service.close owner;
  print_endline "one goal intent; same receipt custody; rollback seals nothing durable";
  [%expect {| one goal intent; same receipt custody; rollback seals nothing durable |}]
;;

let%expect_test "run staging rejects foreign rollback stale prepared and closed actions" =
  let first = service () in
  let other = service () in
  let transaction = A.Run_action_service.transaction first in
  let other_transaction = A.Run_action_service.transaction other in
  let ticket = transaction.handlers.stage Continue |> string_get in
  let other_ticket = other_transaction.handlers.stage Continue |> string_get in
  let foreign = Result.is_error (transaction.prepare [ other_ticket ]) in
  let first_invalidated = Result.is_error (A.Run_action_service.prepared first) in
  let rolled = service () in
  let rolled_transaction = A.Run_action_service.transaction rolled in
  let rolled_ticket = rolled_transaction.handlers.stage Continue |> string_get in
  rolled_transaction.handlers.rollback rolled_ticket;
  let rolled_rejected = Result.is_error (rolled_transaction.prepare [ rolled_ticket ]) in
  let sealed = service () in
  let sealed_transaction = A.Run_action_service.transaction sealed in
  let sealed_ticket = sealed_transaction.handlers.stage Continue |> string_get in
  ignore
    (sealed_transaction.prepare [ sealed_ticket ] |> string_get : P.Run_action.t option);
  let late_stage = Result.is_error (sealed_transaction.handlers.stage Continue) in
  let mismatch = Result.is_error (A.Run_action_service.verify sealed None) in
  sealed_transaction.handlers.rollback sealed_ticket;
  let rollback_invalidated = Result.is_error (A.Run_action_service.prepared sealed) in
  A.Run_action_service.close other;
  let closed = Result.is_error (other_transaction.prepare [ other_ticket ]) in
  print_s
    [%sexp
      { unique_tickets = (not (Int.equal ticket other_ticket) : bool)
      ; foreign : bool
      ; first_invalidated : bool
      ; rolled_rejected : bool
      ; late_stage : bool
      ; mismatch : bool
      ; rollback_invalidated : bool
      ; closed : bool
      }];
  [%expect
    {|
    ((unique_tickets true) (foreign true) (first_invalidated true)
     (rolled_rejected true) (late_stage true) (mismatch true)
     (rollback_invalidated true) (closed true))
    |}]
;;

let%expect_test "run receipt splitting rejects duplicates and preserves unrelated order" =
  let action : L.eff =
    { op = "Run.continue"; args = [ VVariant ("Run_receipt", [ VInt 7; VUnit ]) ] }
  in
  let ordinary name : L.eff = { op = name; args = [] } in
  let receipts, ordinary =
    Chat_response.Run_operations.split_actions
      [ ordinary "first"; action; ordinary "second" ]
    |> string_get
  in
  print_s
    [%sexp
      { receipts : int list
      ; ordinary = (List.map ordinary ~f:(fun operation -> operation.L.op) : string list)
      ; duplicate_rejected =
          (Result.is_error (Chat_response.Run_operations.split_actions [ action; action ])
           : bool)
      ; malformed_rejected =
          (Result.is_error
             (Chat_response.Run_operations.split_actions [ { action with args = [] } ])
           : bool)
      }];
  [%expect
    {|
    ((receipts (7)) (ordinary (first second)) (duplicate_rejected true)
     (malformed_rejected true))
    |}]
;;

let%expect_test
    "repreparation invalidates the old selection and foreign wake cannot stage"
  =
  let owner = service () in
  let transaction = A.Run_action_service.transaction owner in
  let ticket = transaction.handlers.stage Continue |> string_get in
  ignore (transaction.prepare [ ticket ] |> string_get : P.Run_action.t option);
  let repeated = Result.is_error (transaction.prepare [ ticket ]) in
  let old_selection_gone = Result.is_error (A.Run_action_service.prepared owner) in
  let fresh = service () in
  let source =
    P.Run_source.create ~observer:source.observer ~generation:0 ~installation_epoch:2L
    |> get
  in
  let wake =
    P.Run_wake.create
      ~run_id:run.id
      ~source
      ~occurrence:
        (Job_completion
           { job_id = P.Id.Job.of_string "job_foreign_wake" |> get; attempt = 0 })
    |> get
  in
  let foreign_wake =
    Result.is_error ((A.Run_action_service.transaction fresh).handlers.stage (Wait wake))
  in
  print_s [%sexp { repeated : bool; old_selection_gone : bool; foreign_wake : bool }];
  [%expect {| ((repeated true) (old_selection_gone true) (foreign_wake true)) |}]
;;

let%expect_test "foreign rollback preserves another callback's prepared selection" =
  let owner = service () in
  let other = service () in
  let transaction = A.Run_action_service.transaction owner in
  let other_transaction = A.Run_action_service.transaction other in
  let ticket = transaction.handlers.stage Continue |> string_get in
  let foreign_ticket = other_transaction.handlers.stage Continue |> string_get in
  ignore (transaction.prepare [ ticket ] |> string_get : P.Run_action.t option);
  transaction.handlers.rollback foreign_ticket;
  transaction.handlers.rollback foreign_ticket;
  let foreign_preserved =
    Result.is_ok (A.Run_action_service.verify owner (Some Continue))
  in
  transaction.handlers.rollback ticket;
  transaction.handlers.rollback ticket;
  print_s
    [%sexp
      { foreign_preserved : bool
      ; own_invalidated = (Result.is_error (A.Run_action_service.prepared owner) : bool)
      }];
  [%expect {| ((foreign_preserved true) (own_invalidated true)) |}]
;;

let%expect_test "sealed run action composes with actual runtime requests" =
  let requests : P.Invocation.follow_up =
    { request_turn = false; request_compaction = true; end_session = None }
  in
  let prepared action =
    let owner = service () in
    let transaction = A.Run_action_service.transaction owner in
    let ticket = transaction.handlers.stage action |> string_get in
    ignore (transaction.prepare [ ticket ] |> string_get : P.Run_action.t option);
    owner
  in
  let continue = prepared Continue in
  let continued =
    A.Run_action_service.compose_requests continue ~action:(Some Continue) ~requests
    |> string_get
  in
  let finish_action : P.Run_action.t =
    Finish { terminal = Completed None; relinquish = [] }
  in
  let finish = prepared finish_action in
  let turn_rejected =
    Result.is_error
      (A.Run_action_service.compose_requests
         finish
         ~action:(Some finish_action)
         ~requests:{ requests with request_turn = true })
  in
  let ending = { requests with end_session = Some "explicit session stop" } in
  let stop_preserved =
    A.Run_action_service.compose_requests
      finish
      ~action:(Some finish_action)
      ~requests:ending
    |> string_get
    |> fun result -> P.Invocation.equal_follow_up result ending
  in
  let continue_stop_rejected =
    Result.is_error
      (A.Run_action_service.compose_requests
         continue
         ~action:(Some Continue)
         ~requests:ending)
  in
  print_s
    [%sexp
      { continued : P.Invocation.follow_up
      ; turn_rejected : bool
      ; stop_preserved : bool
      ; continue_stop_rejected : bool
      }];
  [%expect
    {|
    ((continued ((request_turn true) (request_compaction true) (end_session ())))
     (turn_rejected true) (stop_preserved true) (continue_stop_rejected true))
    |}]
;;

let%expect_test "immediate work basis advances only once after acknowledgement" =
  let owner = service () in
  let scope = A.Run_action_service.scope owner in
  let transaction = A.Run_action_service.transaction owner in
  let receipt = transaction.handlers.stage Continue |> string_get in
  let next =
    P.Run.create
      ~id:run.id
      ~session:run.session
      ~principal_id:run.principal_id
      ~source:run.source
      ~mode:run.mode
      ~lifecycle:run.lifecycle
      ~revision:2L
      ~owned_work:run.owned_work
      ~relinquished_work:run.relinquished_work
      ~terminal_work:run.terminal_work
      ~created_at:run.created_at
      ~updated_at:run.updated_at
    |> get
  in
  let prepare () =
    A.Run_scope.Host.prepare_advance
      scope
      ~previous:run
      ~next
      ~execution_id:(A.Run_scope.execution_id scope)
    |> get
  in
  let discarded_on_failed_save = prepare () in
  ignore discarded_on_failed_save;
  [%test_eq: int64] (A.Run_scope.revision scope) 1L;
  let acknowledged = prepare () in
  A.Run_scope.Host.acknowledge_advance acknowledged |> get;
  [%test_eq: int64] (A.Run_scope.revision scope) 2L;
  assert (Result.is_error (A.Run_scope.Host.acknowledge_advance acknowledged));
  assert (Result.is_error (A.Run_scope.Host.acknowledge_advance discarded_on_failed_save));
  assert (
    Result.is_error
      (A.Run_scope.Host.prepare_advance
         scope
         ~previous:run
         ~next
         ~execution_id:(A.Run_scope.execution_id scope)));
  ignore (transaction.prepare [ receipt ] |> string_get : P.Run_action.t option);
  A.Run_action_service.verify owner (Some Continue) |> string_get;
  let closed = service () |> A.Run_action_service.scope in
  let pending =
    A.Run_scope.Host.prepare_advance
      closed
      ~previous:run
      ~next
      ~execution_id:(A.Run_scope.execution_id closed)
    |> get
  in
  A.Run_scope.close closed;
  assert (Result.is_error (A.Run_scope.Host.acknowledge_advance pending));
  [%test_eq: int64] (A.Run_scope.revision closed) 1L;
  print_endline
    "no speculative advance; one acknowledged step; stale/closed reject; staged \
     selection unchanged";
  [%expect
    {| no speculative advance; one acknowledged step; stale/closed reject; staged selection unchanged |}]
;;

let%test_unit
    "operator input checkpoint is issued only by its actual callback staging owner"
  =
  let reason = P.Goal_text.Reason.of_string "Choose the next release" |> get in
  let no_owner = Chat_response.Run_operations.dynamic_handlers (fun () -> None) in
  assert (Result.is_error (no_owner.stage_operator_input reason));
  let owner = service () in
  Exn.protect
    ~finally:(fun () -> A.Run_action_service.close owner)
    ~f:(fun () ->
      let transaction = A.Run_action_service.transaction owner in
      let ticket = transaction.handlers.stage_operator_input reason |> string_get in
      match transaction.prepare [ ticket ] |> string_get with
      | Some (Wait wake) ->
        let checkpoint = P.Run_wake.operator_input wake |> Option.value_exn in
        assert (P.Goal_text.Reason.equal reason checkpoint.reason);
        assert (
          P.Id.Moderator_execution.equal
            checkpoint.checkpoint
            (A.Run_action_service.scope owner |> A.Run_scope.execution_id));
        assert (P.Id.Run.equal wake.run_id run.id);
        assert (P.Run_source.equal wake.source run.source);
        let other = service () in
        Exn.protect
          ~finally:(fun () -> A.Run_action_service.close other)
          ~f:(fun () ->
            let other_transaction = A.Run_action_service.transaction other in
            assert (Result.is_error (other_transaction.handlers.stage (Wait wake))));
        assert (
          P.Run_wake.equal wake (P.Run_wake.to_json wake |> P.Run_wake.of_json |> get))
      | Some (Continue | Finish _) | None -> failwith "missing scoped checkpoint")
;;
