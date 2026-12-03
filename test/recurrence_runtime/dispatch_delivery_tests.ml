open! Core
open Support
module T = Agent_server_test_support
module Daemon = Agent_server.Daemon
module Registry = Agent_server.Session_registry
module Factory = Agent_server.Session_factory
module Embedded = Agent_server.Embedded
module Client = Agent_client
module Execution = A.Recurrence_execution
module Origin = A.Recurrence_run_origin
module Terminal = A.Recurrence_run_reference
module Res = Openai.Responses

let completed_response () =
  let message : Res.Output_message.t =
    { role = Assistant
    ; id = "485-dispatched-result"
    ; status = "completed"
    ; content =
        [ { annotations = []; text = "485 actual timer result"; _type = "output_text" } ]
    ; phase = None
    ; _type = "message"
    }
  in
  let item = Res.Response_stream.Item.Output_message message in
  [ Res.Response_stream.Output_item_added
      { item; output_index = 0; type_ = "response.output_item.added" }
  ; Output_text_delta
      { item_id = message.id
      ; output_index = 0
      ; content_index = 0
      ; delta = "485 actual timer result"
      ; type_ = "response.output_text.delta"
      }
  ; Output_item_done { item; output_index = 0; type_ = "response.output_item.done" }
  ]
  |> Stdlib.List.to_seq
;;

let protect_cleanup ~finally f =
  match f () with
  | result ->
    Eio.Cancel.protect finally;
    result
  | exception exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    (try Eio.Cancel.protect finally with
     | _ -> ());
    Exn.raise_with_original_backtrace exn backtrace
;;

let start env sw root config mode ~policy =
  Daemon.start
    ~sw
    ~env
    ~config
    ~tool_dir:root
    ~home:root
    ~process_start_identity:None
    ~options:
      { Daemon.default_options with
        startup_mode = mode
      ; qualify_chatml_extensions = true
      ; inference_policy = policy
      }
    ()
  |> protocol_ok
;;

let with_daemon env root config mode ~policy f =
  Eio.Switch.run (fun sw ->
    let daemon = start env sw root config mode ~policy in
    protect_cleanup
      ~finally:(fun () -> Daemon.shutdown daemon |> protocol_ok)
      (fun () -> f sw daemon))
;;

let loaded daemon session_id =
  Registry.find (Daemon.registry daemon) session_id |> Option.value_exn
;;

let await env f =
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 15. (fun () ->
    let rec loop () =
      match f () with
      | Some result -> result
      | None ->
        Eio.Fiber.yield ();
        loop ()
    in
    loop ())
;;

let healthy (state : A.Session_state.t) =
  Option.iter state.failure ~f:(fun error -> raise_s [%sexp (error : P.Error.t)]);
  List.iter state.jobs ~f:(fun job ->
    match job.P.Job.status with
    | Failed error -> raise_s [%sexp (error : P.Error.t)]
    | Cancelled | Interrupted _ -> raise_s [%sexp (job : P.Job.t)]
    | Queued | Running | Waiting_permission _ | Waiting_completion _ | Succeeded -> ());
  List.iter state.moderator_executions ~f:(fun execution ->
    match execution.P.Moderator_execution.status with
    | Failed _ | Interrupted _ -> raise_s [%sexp (execution : P.Moderator_execution.t)]
    | Running | Completed _ -> ())
;;

let row state name =
  C.find (Option.value_exn state.A.Session_state.recurrence_catalog) (id name)
  |> Option.value_exn
;;

let execution state name =
  E.frontier (row state name) |> protocol_ok |> H.executions |> List.hd_exn
;;

let admission state name =
  let execution = execution state name in
  let current = Execution.current_attempt execution in
  let origin = Execution.Attempt.origin current |> Option.value_exn in
  let admission = Origin.admission origin in
  let index = Option.value_exn state.A.Session_state.run_state in
  let run = A.Run_state.find index admission.run_id |> Option.value_exn in
  Origin.validate_run origin ~run ~admission |> protocol_ok;
  let reciprocal = A.Run_state.recurrence_origin index run.id |> Option.value_exn in
  assert (Origin.equal origin reciprocal);
  execution, origin, admission, run
;;

let terminal state name =
  let execution, origin, admission, run = admission state name in
  let retained = Execution.current_attempt execution |> Execution.Attempt.terminal in
  match run.lifecycle, retained with
  | Terminal (Completed _), Some terminal ->
    Terminal.validate terminal ~origin ~run ~receipt:(Terminal.receipt terminal)
    |> protocol_ok;
    assert (not (Execution.is_pending execution));
    execution, admission, terminal
  | (Admitted | Active | Waiting _), _ | Terminal (Completed _), None ->
    failwith "automatic dispatch has not imported its actual terminal reference"
  | Terminal _, _ -> raise_s [%sexp (run : P.Run.t)]
;;

let configured ?targets ?secondary_controller (config : Agent_server.Config.t) session_id =
  let targets = Option.value targets ~default:[ session_id ] in
  let planning =
    Agent_server.Recurrence_automation_configuration.create
      ~principal_id:(P.Id.Principal.of_string "pri_485_timer_planning" |> protocol_ok)
      ~controllers:[ session_id ]
      ~expires_at:None
      ~zone_directory:None
    |> protocol_ok
  in
  let grant session_id existing_targets =
    Agent_server.Recurrence_execution_configuration.Controller.create
      ~session_id
      ~existing_targets
      ~captured_children:false
    |> protocol_ok
  in
  let controllers =
    grant session_id targets
    :: Option.value_map secondary_controller ~default:[] ~f:(fun id ->
      [ grant id [ id ] ])
  in
  let execution =
    Agent_server.Recurrence_execution_configuration.create
      ~principal_id:(P.Id.Principal.of_string "pri_485_timer_execution" |> protocol_ok)
      ~controllers
      ~expires_at:None
    |> protocol_ok
  in
  { config with
    Agent_server.Config.server =
      { config.server with
        recurrence_automation = Some planning
      ; recurrence_execution = Some execution
      }
  }
;;

let bootstrap env root config ~sentinel =
  let policy =
    T.inference_policy ~default_model:"fixture-model" ~post_stream:(fun ~sw:_ ~inputs:_ ->
      failwith "bootstrap invoked inference")
  in
  with_daemon env root config Execute ~policy (fun _sw daemon ->
    let connection = T.connection daemon (T.principal ()) in
    protect_cleanup
      ~finally:(fun () -> Client.Connection.close connection)
      (fun () ->
         T.initialize connection;
         let created, _ = T.create_session ~start_immediately:true connection in
         let entry = loaded daemon created.id in
         await env (fun () ->
           let current =
             A.Session_actor.with_moderator_checkpoint entry.actor (fun () ->
               A.Session_actor.state entry.actor)
             |> protocol_ok
           in
           healthy current;
           match current.runtime_initialization, current.lifecycle.observed with
           | Ready, Idle when not current.pending_initial_start -> Some ()
           | _ -> None)
         |> ignore;
         let controller =
           P.Session_ref.create
             ~server_id:(S.server_id (Daemon.store daemon))
             ~session_id:created.id
         in
         let period =
           Recurrence_rules.Rule.Period.create_ms 600_000L
           |> Result.map_error ~f:(fun error ->
             Sexp.to_string_hum (Recurrence_rules.Timing_error.sexp_of_t error))
           |> Result.ok_or_failwith
         in
         let schedule =
           A.Recurrence_definition.Schedule.Interval
             { rule = Recurrence_rules.Rule.Interval.create ~mode:Fixed_rate ~period
             ; first_due = P.Timestamp.to_time_ns (P.Timestamp.now ())
             }
         in
         create entry.actor ~controller "485_first" schedule |> ignore;
         if sentinel then create entry.actor ~controller "485_sentinel" schedule |> ignore;
         created.id))
;;

let run_page connection session =
  let initialized = Client.Connection.initialization connection |> Option.value_exn in
  let views = Client.Run_views.create connection ~server_id:initialized.server_id in
  Client.Run_views.page
    views
    (P.Run_query.Request.create
       ~session
       ~page:(P.Page.Request.create ~limit:10 () |> protocol_ok)
     |> protocol_ok)
  |> protocol_ok
  |> fun page -> page.P.Page.items
;;

let watch_run_terminal ~sw ~clock connection session (admission : P.Run_receipt.t) =
  let views =
    Client.Run_views.create connection ~server_id:(P.Session_ref.server_id session)
  in
  let terminal, report = Eio.Promise.create () in
  let finish result = ignore (Eio.Promise.try_resolve report result : bool) in
  let on_error error = finish (Error error) in
  let on_result = function
    | P.Run_query.Outcome.Available view ->
      (match view.run.lifecycle with
       | Admitted | Active | Waiting _ -> ()
       | Terminal (Completed _) ->
         assert (Option.exists view.admission_receipt ~f:(P.Run_receipt.equal admission));
         finish (Ok (Option.value_exn view.terminal_receipt))
       | Terminal _ -> raise_s [%sexp (view : P.Run_query.View.t)])
    | Unavailable _ -> failwith "admitted recurrence Run became unavailable"
  in
  let observe =
    Client.Run_views.watch
      views
      ~sw
      ~request:{ session; run_id = admission.run_id }
      ~on_result
      ~on_error
  in
  let observer =
    Client.Session_handle.attach
      ~sw
      ~clock
      ~connection
      ~session_id:(P.Session_ref.session_id session)
      ~mode:Read_only
      ~on_update:(fun projection ->
        if Option.is_none (Eio.Promise.peek terminal) then observe projection)
      ~on_error
      ()
    |> protocol_ok
  in
  observer, terminal
;;

let frontier_diagnostic (current : A.Session_state.t) =
  Option.value_map current.recurrence_catalog ~default:[] ~f:C.entries
  |> List.map ~f:(fun recurrence ->
    let frontier = E.frontier recurrence |> protocol_ok in
    [%sexp
      (E.id recurrence : P.Id.Recurrence.t)
    , (E.control recurrence : E.control)
    , (List.length (H.ready frontier) : int)
    , (List.length (H.executions frontier) : int)
    , (List.length (H.protected_children frontier) : int)
    , (H.issue frontier : H.Issue.t option)
    , (Option.is_some (H.alarm frontier) : bool)])
;;

let daemon_diagnostic daemon session_id =
  let health = Daemon.health daemon ~include_details:true in
  print_s
    [%sexp
      "scheduler health"
    , (List.filter health.components ~f:(fun component ->
         String.is_suffix component.P.Health.Component.name ~suffix:"scheduler")
       : P.Health.Component.t list)];
  match Registry.find (Daemon.registry daemon) session_id with
  | None -> print_s [%sexp "controller not loaded"]
  | Some entry ->
    let current = state entry.actor in
    print_s
      [%sexp
        "controller"
      , (current.lifecycle.desired : P.Session.desired_state)
      , (current.lifecycle.observed : P.Session.observed_state)
      , (current.runtime_initialization : A.Session_state.Runtime_initialization.t)
      , (current.pending_initial_start : bool)
      , (current.halted : bool)
      , (current.failure : P.Error.t option)
      , (Registry.execution_selected (Daemon.registry daemon) entry : bool)
      , (List.length current.jobs : int)
      , (Option.is_some current.active_operation : bool)
      , (frontier_diagnostic current : Sexp.t list)];
    print_s
      [%sexp
        "installed source"
      , (A.Recurrence_source.installed current : (P.Run_source.t, P.Error.t) result)];
    let original = Operator_authorization.trusted_local (T.principal ()) in
    let planning =
      A.Session_actor.read_recurrence_planning
        entry.actor
        ~actor:original
        ~authorize:(fun _ -> Ok ())
      |> Result.map ~f:(fun read -> read.planning)
    in
    print_s
      [%sexp "planning", (planning : (A.Recurrence_planning_status.t, P.Error.t) result)];
    Option.iter (Daemon.recurrence_execution_host daemon) ~f:(fun host ->
      match Agent_server.Recurrence_execution_host.pending_occupancy host with
      | Error error -> print_s [%sexp "occupancy error", (error : P.Error.t)]
      | Ok occupancy ->
        print_s
          [%sexp
            "occupancy"
          , (List.length occupancy.known : int)
          , (List.map occupancy.unknown ~f:(fun row -> row.error) : P.Error.t list)])
;;

let embedded_diagnostic host session_id =
  let connection = Embedded.host_connection host in
  let health =
    Client.Connection.request_without_history
      connection
      (P.Command.Server_health { include_details = true })
  in
  (match health with
   | Ok (Server_health health) ->
     print_s [%sexp "embedded health", (health.components : P.Health.Component.t list)]
   | Ok _ -> failwith "health diagnostic returned another method"
   | Error error -> print_s [%sexp "embedded health error", (error : P.Error.t)]);
  match
    Client.Connection.request
      connection
      (P.Command.Session_get { session_id; history = None })
  with
  | Ok (Session_get snapshot) ->
    let snapshot = P.Public_snapshot.fields snapshot in
    print_s
      [%sexp
        "embedded controller"
      , (snapshot.session.desired_state : P.Session.desired_state)
      , (snapshot.session.observed_state : P.Session.observed_state)
      , (snapshot.halted : bool)
      , (snapshot.failure : P.Error.t option)
      , (List.length snapshot.jobs : int)
      , (Option.is_some snapshot.session.active_operation : bool)]
  | Ok _ -> failwith "session diagnostic returned another method"
  | Error error -> print_s [%sexp "embedded session error", (error : P.Error.t)]
;;

let with_diagnostics env ~stage ~count ~diagnose f =
  try Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 20. f with
  | Eio.Time.Timeout as exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    print_s [%sexp "automatic delivery timed out", (!stage : string), (!count : int)];
    (try
       Eio.Cancel.protect (fun () ->
         Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 2. diagnose)
     with
     | secondary ->
       print_s [%sexp "diagnostic unavailable", (Exn.to_string secondary : string)]);
    Exn.raise_with_original_backtrace exn backtrace
;;

let with_fixture ~sentinel f =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    let root = T.temporary_root env in
    protect_cleanup
      ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true Eio.Path.(env#fs / root))
      (fun () ->
         let prompt = Filename.concat root "controller.chatmd" in
         Eio.Path.save
           ~create:(`Exclusive 0o600)
           Eio.Path.(env#fs / prompt)
           {|<developer>Real sole-scheduler input delivery.</developer>
<script id="controller" language="chatml" kind="moderator" api="extensibility-v1">
let initial_state = 0
let on_event ctx state event = Task.pure(state)
</script>|};
         let config = T.config root root prompt in
         let session_id = bootstrap env root config ~sentinel in
         let entered, signal_entered = Eio.Promise.create () in
         let release, signal_release = Eio.Promise.create () in
         let second, signal_second = Eio.Promise.create () in
         let release_second, signal_release_second = Eio.Promise.create () in
         let count = ref 0 in
         let resolve_once promise resolver =
           if Option.is_none (Eio.Promise.peek promise)
           then Eio.Promise.resolve resolver ()
         in
         let policy =
           T.inference_policy
             ~default_model:"fixture-model"
             ~post_stream:(fun ~sw:_ ~inputs:_ ->
               Int.incr count;
               (match !count with
                | 1 ->
                  Eio.Promise.resolve signal_entered ();
                  Eio.Promise.await release
                | 2 when sentinel ->
                  Eio.Promise.resolve signal_second ();
                  Eio.Promise.await release_second
                | _ -> failwith "unexpected automatic inference replay");
               completed_response ())
         in
         protect_cleanup
           ~finally:(fun () ->
             resolve_once release signal_release;
             resolve_once release_second signal_release_second)
           (fun () ->
              f
                env
                root
                config
                (configured config session_id)
                session_id
                policy
                count
                entered
                (fun () -> resolve_once release signal_release)
                second
                (fun () -> resolve_once release_second signal_release_second))))
;;

let%expect_test "sole daemon timer activates and imports the actual terminal Run" =
  with_fixture
    ~sentinel:false
    (fun env root _base config session_id policy count entered release _ _ ->
       with_daemon env root config Execute ~policy (fun _sw daemon ->
         protect_cleanup ~finally:release (fun () ->
           let stage = ref "first provider" in
           with_diagnostics
             env
             ~stage
             ~count
             ~diagnose:(fun () -> daemon_diagnostic daemon session_id)
             (fun () ->
                Eio.Promise.await entered;
                stage := "terminal controller import";
                let target = loaded daemon session_id in
                let before = state target.actor in
                healthy before;
                let _, origin, receipt, run = admission before "485_first" in
                assert (P.Run.Mode.equal run.mode Single_turn);
                assert (
                  P.Id.Principal.equal
                    receipt.principal_id
                    (P.Id.Principal.of_string "pri_485_timer_execution" |> protocol_ok));
                assert (not (P.Id.Principal.equal receipt.principal_id principal.id));
                assert (
                  Origin.equal
                    origin
                    (Option.value_exn
                       (A.Run_state.recurrence_origin
                          (Option.value_exn before.run_state)
                          run.id)));
                [%test_eq: int] 1 !count;
                release ();
                let final =
                  await env (fun () ->
                    let current = state target.actor in
                    healthy current;
                    let execution = execution current "485_first" in
                    if
                      Option.is_some
                        (Execution.current_attempt execution |> Execution.Attempt.terminal)
                    then Some current
                    else None)
                in
                let execution, exact, _ = terminal final "485_first" in
                assert (P.Run_receipt.equal receipt exact);
                [%test_eq: int] 1 (List.length (Execution.attempts execution));
                [%test_eq: int] 1 !count;
                assert (Option.is_none final.active_operation)))));
  print_endline
    "sole timer: real controller ACK and reciprocal Admission precede inference; exact \
     terminal import settles once";
  [%expect
    {| sole timer: real controller ACK and reciprocal Admission precede inference; exact terminal import settles once |}]
;;

let%expect_test "embedded sole timer imports before a same-target progress sentinel" =
  with_fixture
    ~sentinel:true
    (fun
        env
         root
         base
         config
         session_id
         policy
         count
         entered
         release
         second
         release_second
       ->
       let first_receipt, first_terminal =
         Eio.Switch.run (fun sw ->
           let host =
             Embedded.open_host
               ~sw
               ~env
               ~startup_mode:Execute
               ~config
               ~tool_dir:root
               ~home:root
               ~event_capacity:64
               ~daemon_options:
                 { Daemon.default_options with
                   qualify_chatml_extensions = true
                 ; inference_policy = policy
                 }
               ()
             |> protocol_ok
           in
           protect_cleanup
             ~finally:(fun () ->
               release ();
               release_second ();
               Embedded.close_host host)
             (fun () ->
                let during stage f =
                  with_diagnostics
                    env
                    ~stage:(ref stage)
                    ~count
                    ~diagnose:(fun () -> embedded_diagnostic host session_id)
                    f
                in
                let connection, session, receipt, observer, terminal =
                  during "first provider and Run admission" (fun () ->
                    Eio.Promise.await entered;
                    let connection = Embedded.host_connection host in
                    let initialized =
                      Client.Connection.initialization connection |> Option.value_exn
                    in
                    let session =
                      P.Session_ref.create ~server_id:initialized.server_id ~session_id
                    in
                    (* The held provider exposes only its own admitted Run. *)
                    let first =
                      match run_page connection session with
                      | [ first ] -> first
                      | runs -> raise_s [%sexp (runs : P.Run_query.View.t list)]
                    in
                    let receipt = Option.value_exn first.admission_receipt in
                    assert (P.Run.Mode.equal first.run.mode Single_turn);
                    [%test_eq: int] 1 !count;
                    let observer, terminal =
                      watch_run_terminal
                        ~sw
                        ~clock:(Eio.Stdenv.clock env)
                        connection
                        session
                        receipt
                    in
                    connection, session, receipt, observer, terminal)
                in
                protect_cleanup
                  ~finally:(fun () -> Client.Session_handle.close observer)
                  (fun () ->
                     release ();
                     let imported =
                       during "first Run terminal" (fun () ->
                         Eio.Promise.await terminal |> protocol_ok)
                     in
                     (* The same-target Run must also enter the real provider after
                     retirement of the first. The observation never starts work. *)
                     during "same-target second provider sentinel" (fun () ->
                       Eio.Promise.await second;
                       let runs = run_page connection session in
                       [%test_eq: int] 2 (List.length runs);
                       let successor =
                         List.find_exn runs ~f:(fun view ->
                           not
                             (P.Id.Run.equal view.P.Run_query.View.run.id receipt.run_id))
                       in
                       assert (P.Run.Mode.equal successor.run.mode Single_turn);
                       assert (Option.is_some successor.admission_receipt);
                       [%test_eq: int] 2 !count);
                     release_second ();
                     receipt, imported)))
       in
       (* Joined host close releases the same root. An operator-only immutable read
       checks the actual persisted first import without selecting or replaying. *)
       let no_inference =
         T.inference_policy
           ~default_model:"fixture-model"
           ~post_stream:(fun ~sw:_ ~inputs:_ ->
             failwith "factual check replayed inference")
       in
       with_daemon env root base Operator_only ~policy:no_inference (fun _sw daemon ->
         [%test_eq: int] 0 (Registry.stats (Daemon.registry daemon)).loaded;
         let session =
           P.Session_ref.create ~server_id:(S.server_id (Daemon.store daemon)) ~session_id
         in
         let original = Operator_authorization.trusted_local (T.principal ()) in
         let saved =
           Factory.read_recurrence_state
             (Daemon.factory daemon)
             ~session
             ~actor:original
             ~authorize:(fun summary ->
               if Agent_server.Authorization.session_visible_to (T.principal ()) summary
               then Ok ()
               else
                 Error
                   (P.Error.create
                      Permission_denied
                      ~message:"hidden final import"
                      ~retryable:false
                      ()))
           |> protocol_ok
         in
         let _, receipt, reference = terminal saved "485_first" in
         assert (P.Run_receipt.equal first_receipt receipt);
         assert (P.Id.Run.equal first_receipt.run_id (Terminal.run_id reference));
         assert (P.Run_receipt.equal first_terminal (Terminal.receipt reference));
         [%test_eq: int] 0 (Registry.stats (Daemon.registry daemon)).loaded;
         [%test_eq: int] 2 !count));
  print_endline
    "embedded: same-target admission is a progress sentinel; joined close preserves \
     exact first terminal import";
  [%expect
    {| embedded: same-target admission is a progress sentinel; joined close preserves exact first terminal import |}]
;;

let%expect_test
    "real removed, reset and retired-source targets pause independently after restart"
  =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    let root = T.temporary_root env in
    protect_cleanup
      ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true Eio.Path.(env#fs / root))
      (fun () ->
         let prompt = Filename.concat root "controller.chatmd" in
         let retired_prompt = Filename.concat root "retired-source.chatmd" in
         let retired_prompt_id = "retired.source" in
         let retired_definition =
           Agent_server.Catalog_identity.prompt_definition retired_prompt_id
         in
         let original =
           {|<developer>Verify permanent target invalidation with the actual host.</developer>
<script id="controller" language="chatml" kind="moderator" api="extensibility-v1">
let initial_state = 0
let on_event ctx state event = Task.pure(state)
</script>|}
         in
         List.iter [ prompt; retired_prompt ] ~f:(fun path ->
           Eio.Path.save ~create:(`Exclusive 0o600) Eio.Path.(env#fs / path) original);
         let base = T.config root root prompt in
         let main_prompt = List.hd_exn base.prompts in
         let config =
           { base with
             prompts =
               [ main_prompt
               ; { main_prompt with id = retired_prompt_id; path = retired_prompt }
               ]
           ; workspaces =
               List.map base.workspaces ~f:(fun workspace ->
                 let limit =
                   List.hd_exn workspace.Agent_server.Config.Workspace.prompt_limits
                 in
                 { workspace with
                   prompt_limits =
                     [ { limit with max_root_agents = 3 }
                     ; { limit with prompt = retired_prompt_id }
                     ]
                 })
           }
         in
         let inference_calls = ref 0 in
         let policy =
           T.inference_policy
             ~default_model:"fixture-model"
             ~post_stream:(fun ~sw:_ ~inputs:_ ->
               Int.incr inference_calls;
               completed_response ())
         in
         let removed_name = "674_removed" in
         let reset_name = "674_reset" in
         let retired_name = "674_source_retired" in
         let unrelated_name = "674_unrelated" in
         let key text = P.Idempotency_key.of_string text |> protocol_ok in
         let controller_id, removed_id, invalidated, unrelated_receipt =
           with_daemon env root config Execute ~policy (fun _ daemon ->
             let connection = T.connection daemon (T.principal ()) in
             protect_cleanup
               ~finally:(fun () -> Client.Connection.close connection)
               (fun () ->
                  T.initialize connection;
                  let controller, _ =
                    T.create_session
                      ~start_immediately:true
                      ~key:"674-controller"
                      connection
                  in
                  let target, writer =
                    T.create_session ~start_immediately:true ~key:"674-target" connection
                  in
                  let reset_target, reset_writer =
                    T.create_session
                      ~start_immediately:true
                      ~key:"674-reset-target"
                      connection
                  in
                  let retired_target, retired_writer =
                    let request =
                      T.create_request
                        ~start_immediately:true
                        ~key:"674-retired-target"
                        ()
                    in
                    let spec =
                      { request.spec with prompt = Catalog retired_definition }
                    in
                    match
                      Client.Connection.request
                        connection
                        (Session_create { request with spec })
                      |> protocol_ok
                    with
                    | Session_create result ->
                      result.session, (Option.value_exn result.attachment).attachment
                    | _ -> failwith "unexpected source target creation result"
                  in
                  let controller_entry = loaded daemon controller.id in
                  let target_entry = loaded daemon target.id in
                  let reset_entry = loaded daemon reset_target.id in
                  let retired_entry = loaded daemon retired_target.id in
                  let await_idle entry =
                    await env (fun () ->
                      let current =
                        A.Session_actor.with_moderator_checkpoint
                          entry.Registry.actor
                          (fun () -> A.Session_actor.state entry.actor)
                        |> protocol_ok
                      in
                      healthy current;
                      match
                        current.runtime_initialization, current.lifecycle.observed
                      with
                      | Ready, Idle when not current.pending_initial_start -> Some current
                      | _ -> None)
                  in
                  let controller_state = await_idle controller_entry in
                  let target_state = await_idle target_entry in
                  let reset_state = await_idle reset_entry in
                  let retired_state = await_idle retired_entry in
                  let period =
                    Recurrence_rules.Rule.Period.create_ms 600_000L
                    |> Result.map_error ~f:(fun error ->
                      Sexp.to_string_hum (Recurrence_rules.Timing_error.sexp_of_t error))
                    |> Result.ok_or_failwith
                  in
                  let now = P.Timestamp.to_time_ns (P.Timestamp.now ()) in
                  let create_for name (target_state : A.Session_state.t) ~first_due =
                    let _, source =
                      A.Goal_catalog_source.capture target_state |> protocol_ok
                    in
                    let target =
                      A.Recurrence_target.create_existing
                        ~session:
                          (P.Session_ref.create
                             ~server_id:(S.server_id (Daemon.store daemon))
                             ~session_id:target_state.identity.session_id)
                        ~source
                        ~configuration_revision:target_state.spec.configuration_revision
                        ~input:
                          { kind = Plain_text
                          ; text = "never delivered"
                          ; attachments = []
                          }
                      |> protocol_ok
                    in
                    let schedule =
                      A.Recurrence_definition.Schedule.Interval
                        { rule =
                            Recurrence_rules.Rule.Interval.create ~mode:Fixed_rate ~period
                        ; first_due
                        }
                    in
                    mutate
                      controller_entry.actor
                      ("create-" ^ name)
                      (Create
                         ( id name
                         , { schedule; target; policy = A.Recurrence_policy.default } ))
                    |> ignore;
                    mutate controller_entry.actor ("enable-" ^ name) (Enable (id name))
                  in
                  let removed_receipt =
                    create_for removed_name target_state ~first_due:now
                  in
                  let reset_receipt = create_for reset_name reset_state ~first_due:now in
                  let retired_receipt =
                    create_for retired_name retired_state ~first_due:now
                  in
                  let unrelated_receipt =
                    create_for
                      unrelated_name
                      controller_state
                      ~first_due:(Time_ns.add now (Time_ns.Span.of_int_sec 600))
                  in
                  let stop ~session_id ~attachment_id ~idempotency_key =
                    Client.Connection.request
                      connection
                      (Session_stop
                         { session_id; attachment_id; mode = Cancel; idempotency_key })
                    |> protocol_ok
                    |> ignore
                  in
                  stop
                    ~session_id:reset_target.id
                    ~attachment_id:reset_writer.id
                    ~idempotency_key:(key "674-stop-reset-target");
                  (match
                     Client.Connection.request_without_history
                       connection
                       (Session_reset
                          { session_id = reset_target.id
                          ; attachment_id = reset_writer.id
                          ; expected_revision =
                              (state reset_entry.actor).counters.revision
                          ; keep_history = true
                          ; keep_tasks = true
                          ; keep_cache = true
                          ; keep_workspace = true
                          ; keep_grants = true
                          ; keep_labels = true
                          ; idempotency_key = key "674-replace-target-generation"
                          })
                     |> protocol_ok
                   with
                   | Session_reset _ ->
                     assert (
                       (state reset_entry.actor).identity.generation
                       > reset_state.identity.generation)
                   | _ -> failwith "unexpected Reset result");
                  stop
                    ~session_id:retired_target.id
                    ~attachment_id:retired_writer.id
                    ~idempotency_key:(key "674-stop-retired-target");
                  let original_installation =
                    Option.value_exn retired_state.run_state |> A.Run_state.installation
                  in
                  assert (Option.is_some original_installation.source);
                  Eio.Path.save
                    ~create:(`Or_truncate 0o600)
                    Eio.Path.(env#fs / retired_prompt)
                    "<developer>The moderator has been removed from this \
                     source.</developer>";
                  let prompts = Daemon.prompts daemon in
                  let definitions =
                    List.map (A.Prompt_catalog.entries prompts) ~f:(fun entry ->
                      entry.definition)
                  in
                  A.Prompt_catalog.prepare
                    prompts
                    ~transaction_id:(fun _ -> P.Id.Transaction.create ())
                    ~created_at:(P.Timestamp.now ())
                    definitions
                  |> A.Prompt_catalog.install prompts;
                  let revision =
                    match
                      (A.Prompt_catalog.find prompts retired_definition
                       |> Option.value_exn)
                        .availability
                    with
                    | Ready revision -> A.Prompt_revision.id revision
                    | Disabled | Unavailable _ ->
                      failwith "moderator-free prompt is unavailable"
                  in
                  (match
                     Client.Connection.request_without_history
                       connection
                       (Session_upgrade_prompt
                          { session_id = retired_target.id
                          ; attachment_id = retired_writer.id
                          ; expected_revision =
                              (state retired_entry.actor).counters.revision
                          ; target_revision = revision
                          ; allow_migration = true
                          ; require_current_catalog = false
                          ; idempotency_key = key "674-retire-installed-source"
                          })
                     |> protocol_ok
                   with
                   | Session_upgrade_prompt _ -> ()
                   | _ -> failwith "unexpected prompt upgrade result");
                  let upgraded = state retired_entry.actor in
                  [%test_eq: int]
                    retired_state.identity.generation
                    upgraded.identity.generation;
                  assert (
                    P.Id.Prompt_revision.equal upgraded.spec.prompt_revision_id revision);
                  let installation =
                    Option.value_exn upgraded.run_state |> A.Run_state.installation
                  in
                  assert (Int64.(installation.epoch > original_installation.epoch));
                  assert (Option.is_none installation.source);
                  stop
                    ~session_id:target.id
                    ~attachment_id:writer.id
                    ~idempotency_key:(key "674-stop-target");
                  let directory =
                    Agent_store.Data_root.session_path
                      (S.data_root (Daemon.store daemon))
                      target.id
                  in
                  (* Exercise the existing physical retirement case for a session
                  whose actual workspace is the separate fixture root. *)
                  let workspace =
                    Eio.Path.(env#fs / Filename.concat directory "workspace")
                  in
                  if Eio.Path.is_directory workspace then Eio.Path.rmdir workspace;
                  let deleted =
                    Client.Connection.request_without_history
                      connection
                      (Session_delete
                         { session_id = target.id
                         ; attachment_id = writer.id
                         ; expected_revision =
                             (state target_entry.actor).counters.revision
                         ; policy = Remove
                         ; confirmation = P.Id.Session.to_string target.id
                         ; idempotency_key = key "674-remove-target"
                         })
                    |> protocol_ok
                  in
                  (match deleted with
                   | Session_delete result ->
                     assert (P.Id.Session.equal result.session_id target.id)
                   | _ -> failwith "unexpected lifecycle result");
                  assert (not (Eio.Path.is_directory Eio.Path.(env#fs / directory)));
                  assert (
                    List.is_empty (S.pending_removal_ids (Daemon.store daemon) |> store_ok));
                  let invalidated =
                    [ ( removed_name
                      , target.id
                      , E.Pause.Target.Removed
                      , removed_receipt.control_revision )
                    ; ( reset_name
                      , reset_target.id
                      , Superseded
                      , reset_receipt.control_revision )
                    ; ( retired_name
                      , retired_target.id
                      , Source_retired
                      , retired_receipt.control_revision )
                    ]
                  in
                  controller.id, target.id, invalidated, unrelated_receipt))
         in
         let config =
           (* A removed target can also be a configured controller. Its unknown
              historical occupancy still fences activation, not factual pauses. *)
           configured
             ~targets:
               (controller_id
                :: List.map invalidated ~f:(fun (_, session_id, _, _) -> session_id))
             ~secondary_controller:removed_id
             config
             controller_id
         in
         let assert_paused (controller : Registry.entry) name reason control_revision =
           let entry =
             await env (fun () ->
               let saved = row (state controller.actor) name in
               match E.control saved with
               | Paused (Target_invalidated observed)
                 when E.Pause.Target.equal observed reason -> Some saved
               | Enabled -> None
               | other ->
                 raise_s [%sexp "unexpected recurrence control", (other : E.control)])
           in
           [%test_eq: int64] (Int64.succ control_revision) (E.control_revision entry);
           let frontier = E.frontier entry |> protocol_ok in
           assert (
             List.is_empty (H.ready frontier) && List.is_empty (H.executions frontier));
           List.iter
             [ A.Recurrence_query.Status (id name); History (id name) ]
             ~f:(fun request ->
               let result =
                 A.Session_actor.query_recurrences
                   controller.actor
                   ~actor:proof
                   ~authorize
                   ~request
                 |> protocol_ok
               in
               let field json name =
                 match Document_schema.Json.field json ~name with
                 | Value json -> json
                 | Absent | Null -> failwith "controller status field is missing"
               in
               let rendered =
                 A.Recurrence_query.render result ~read_target:(fun _ ->
                   failwith "pre-admission pause should require no target history read")
                 |> protocol_ok
               in
               let control = field (field (field rendered "result") "entry") "control" in
               assert (
                 Jsonaf.exactly_equal (field control "reason") (`String "target_review")))
         in
         let assert_recovered daemon =
           let controller = loaded daemon controller_id in
           List.iter invalidated ~f:(fun (name, _, reason, revision) ->
             assert_paused controller name reason revision);
           let current = state controller.actor in
           let unrelated = row current unrelated_name in
           assert (E.equal_control (E.control unrelated) Enabled);
           let catalog = Option.value_exn current.recurrence_catalog in
           assert (
             Option.exists
               (C.find_receipt
                  catalog
                  ~principal_id:unrelated_receipt.principal_id
                  ~key:unrelated_receipt.key)
               ~f:(A.Recurrence_command_receipt.equal unrelated_receipt))
         in
         with_daemon env root config Execute ~policy (fun _ daemon ->
           assert_recovered daemon);
         with_daemon env root config Execute ~policy (fun _ daemon ->
           assert_recovered daemon);
         [%test_eq: int] 0 !inference_calls));
  print_endline
    "real Remove, Reset and same-generation moderator retirement paused independently \
     across restart; unrelated receipt retained";
  [%expect
    {| real Remove, Reset and same-generation moderator retirement paused independently across restart; unrelated receipt retained |}]
;;
