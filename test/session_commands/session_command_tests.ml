open! Core
module P = Agent_protocol
module C = Agent_client
module Commands = C.Session_commands

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let command_ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : Commands.Error.t)]
;;

let generator byte = P.Id.Generator.create ~bytes:(fun length -> String.make length byte)
let time = P.Timestamp.of_string "2026-12-02T00:00:00Z" |> ok

let implementation =
  P.Initialize.Implementation.create ~name:"command-test" ~version:"1" |> ok
;;

let scopes =
  [ P.Scope.View_session_transcript; Send_messages; Create_sessions; View_organization ]
;;

let initialization ?(server = 'a') ?(principal = 'p') scopes =
  let principal =
    P.Principal.create
      ~id:(P.Id.Principal.create_with (generator principal))
      ~authentication_kind:"embedded"
      ~scopes:(P.Scope.Set.of_list scopes)
      ~attributes:[]
    |> ok
  in
  P.Initialize.Response.create
    ~protocol_name:"ochat.agent"
    ~selected_version:P.Version.current
    ~implementation
    ~server_id:(P.Id.Server.create_with (generator server))
    ~enabled_features:[]
    ~extensions:None
    ~principal
    ~limits:
      { max_request_bytes = 65536
      ; max_event_bytes = 65536
      ; max_page_size = 100
      ; max_attachments_per_connection = 8
      }
    ~event_retention:
      { minimum_age_ms = 1000; maximum_events = 1024; oldest_replayable_sequence = None }
    ~timing:
      { heartbeat_interval_ms = 1000
      ; owner_lease_duration_ms = 1000
      ; owner_renew_after_ms = 500
      ; disconnect_grace_default_ms = 100
      }
    ~server_time:time
  |> ok
;;

let initialize =
  P.Command.Protocol_initialize
    (P.Initialize.Request.create
       ~implementation
       ~protocol_min:P.Version.current
       ~protocol_max:P.Version.current
       ~features:[]
       ~event_encodings:[ Json ]
       ~max_inbound_event_bytes:65536
       ()
     |> ok)
;;

let spec =
  P.Session.Spec.create
    ~execution_host:Daemon
    ~prompt:(Catalog (P.Id.Prompt_definition.create_with (generator 'p')))
    ~workspace:Current
    ~liveness:Detached
    ~persistence:Durable
    ~start_immediately:false
    ~labels:[]
    ()
  |> ok
;;

let session : P.Session.t =
  { id = P.Id.Session.create_with (generator 's')
  ; creator = None
  ; created_at = time
  ; updated_at = time
  ; generation = 3
  ; spec
  ; desired_state = Running
  ; observed_state = Idle
  ; prompt_revision = Some (P.Id.Prompt_revision.create_with (generator 'r'))
  ; workspace_instance = None
  ; active_operation = None
  ; revision = 12L
  ; metadata_revision = 0L
  ; organization = P.Session_organization.Values.empty
  ; latest_event_sequence = 18L
  ; inference_summary = Absent
  }
;;

let attachment : P.Session.Attachment.t =
  { id = P.Id.Attachment.create_with (generator 't')
  ; session_id = session.id
  ; mode = Read_write
  ; owner_lease = None
  }
;;

let source member =
  P.Authoring.Source_read.Host_read_request.create
    ~root:(P.Id.Authoring_root.create_with (generator 'q'))
    ~member
  |> ok
  |> Commands.Source.create ~revision:(Option.value_exn session.prompt_revision)
;;

let selection ?(session = session) ?(attachment = attachment) initialized_as =
  let session_ref =
    P.Session_ref.create
      ~server_id:initialized_as.P.Initialize.Response.server_id
      ~session_id:session.id
  in
  { Commands.Selection.session_ref
  ; session
  ; attachment = Some attachment
  ; sections =
      Commands.Section.Set.of_list [ Details; Runs; Goals; Schedules; Skills; Recovery ]
  ; source = Some (source "Agents/MixedCase.Review.chatml")
  ; has_saved_user_history = true
  ; provider_ready = true
  ; admission_resolved = true
  }
;;

let context ?(epoch = Commands.Epoch.create ()) ?selection initialized_as =
  Commands.Context.create ~epoch ~initialized_as:(Some initialized_as) ~selection
;;

let invocation context ~surface text =
  match Commands.prepare context ~surface (Command text) |> command_ok with
  | Invocation invocation -> invocation
  | Literal _ -> failwith "expected explicit command"
;;

let describe_failure = function
  | Error error -> print_s [%sexp (error : Commands.Error.t)]
  | Ok _ -> failwith "expected command rejection"
;;

let current_value = function
  | Commands.Delivery.Current value -> value
  | Superseded _ -> failwith "expected current delivery"
;;

let available context ~surface id =
  Commands.help context ~surface
  |> List.find_exn ~f:(fun row -> Commands.Id.equal row.Commands.Row.metadata.id id)
  |> fun row -> print_s [%sexp (row.Commands.Row.availability : Commands.Availability.t)]
;;

let%expect_test "approved discovery, exact values, and explicit input modes" =
  let initialized_as = initialization scopes in
  let selected = selection initialized_as in
  let context = context initialized_as ~selection:selected in
  let completions surface query =
    Commands.complete context ~surface ~query
    |> List.map ~f:(fun row -> Commands.Id.name row.Commands.Row.metadata.id)
    |> [%sexp_of: string list]
    |> print_s
  in
  completions Composer "/";
  completions Launcher "pRoViDeR";
  completions Launcher "chAtML repl";
  completions Terminal ":CM";
  completions Terminal "/Fi";
  let raw = "  Account=AcmeNorth Model=GPT-Mixed/Canary Path=Agents/MixedCase.chatml  " in
  let find_target find =
    Commands.dispatch
      find
      ~current:(fun () -> context)
      ~run:(function
        | Navigate (Find (target, Some text)) ->
          [%test_eq: P.Session_ref.t] target selected.session_ref;
          Ok text
        | _ -> failwith "expected conversation Find")
    |> command_ok
    |> current_value
  in
  let find surface prefix = find_target (invocation context ~surface (prefix ^ raw)) in
  print_s [%sexp (find Composer "/FiNd " : string)];
  List.iter [ "/FiNd "; ":FiNd "; "FiNd " ] ~f:(fun prefix ->
    [%test_eq: string] (find Terminal prefix) raw);
  let completion =
    Commands.select_completion context ~surface:Composer ~query:("/Fi " ^ raw) Find
    |> command_ok
  in
  [%test_eq: string] (find_target completion) raw;
  let work = invocation context ~surface:Terminal ":JoBs" in
  Commands.dispatch
    work
    ~current:(fun () -> context)
    ~run:(function
      | Navigate (Work target) ->
        [%test_eq: P.Session_ref.t] target selected.session_ref;
        Ok ()
      | _ -> failwith "expected exact attached Work view")
  |> command_ok
  |> current_value;
  let multiline = "/source\n/CONTINUE\r\n" in
  List.iter [ Commands.Surface.Composer; Terminal ] ~f:(fun surface ->
    List.iter
      [ multiline; "/FiNd " ^ raw; ":FiNd " ^ raw ]
      ~f:(fun text ->
        match Commands.prepare context ~surface (Literal text) |> command_ok with
        | Literal original -> [%test_eq: string] original text
        | Invocation _ -> failwith "literal draft became a command"));
  List.iter
    [ "/"
    ; "/Unknown"
    ; "/continue\n"
    ; "/details GPT-Mixed"
    ; "/source /\n    "
    ; "/compact"
    ; "/find \000"
    ; "/find \255"
    ; String.make 4097 'x'
    ]
    ~f:(fun text ->
      Commands.prepare context ~surface:Composer (Command text) |> describe_failure);
  [%expect
    {|
    (find details runs goals schedules skills recovery continue cancel source)
    (hosts)
    (repl)
    (compact)
    (find)
    "  Account=AcmeNorth Model=GPT-Mixed/Canary Path=Agents/MixedCase.chatml  "
    Empty_command
    Unknown_command
    Invalid_command_line
    (Unexpected_argument Details)
    Invalid_command_line
    Wrong_surface
    Invalid_command_line
    Invalid_command_line
    Invalid_command_line
    |}]
;;

let%expect_test "availability and stable authorized targets" =
  let initialized_as = initialization scopes in
  let selected = selection initialized_as in
  let epoch = Commands.Epoch.create () in
  let observed selected = context initialized_as ~epoch ~selection:selected in
  let ready = observed selected in
  available ready ~surface:Composer Continue;
  available ready ~surface:Composer Cancel;
  available (observed { selected with provider_ready = false }) ~surface:Composer Continue;
  available
    (observed { selected with admission_resolved = false })
    ~surface:Composer
    Continue;
  available
    (observed { selected with has_saved_user_history = false })
    ~surface:Composer
    Continue;
  let stopped = { session with desired_state = Stopped; observed_state = Stopped } in
  available (observed { selected with session = stopped }) ~surface:Composer Continue;
  available (observed { selected with session = stopped }) ~surface:Terminal Compact;
  available (observed { selected with attachment = None }) ~surface:Composer Continue;
  available
    (observed { selected with sections = Commands.Section.Set.empty })
    ~surface:Composer
    Schedules;
  available (observed { selected with source = None }) ~surface:Composer Source;
  let passive = { attachment with mode = Read_only } in
  let viewer = initialization [ View_session_transcript ] in
  let selected_viewer = selection viewer ~attachment:passive in
  let read_only = context viewer ~selection:selected_viewer in
  available read_only ~surface:Composer Details;
  available read_only ~surface:Composer Continue;
  available (context viewer ~selection:selected) ~surface:Composer Continue;
  available
    (context (initialization [ Send_messages ]) ~selection:selected)
    ~surface:Composer
    Find;
  available
    (context (initialization ~server:'b' scopes) ~selection:selected)
    ~surface:Composer
    Find;
  available (context initialized_as) ~surface:Composer Find;
  let open_source = invocation ready ~surface:Composer "/source" in
  Commands.dispatch
    open_source
    ~current:(fun () -> ready)
    ~run:(function
      | Navigate (Source (target, source)) ->
        [%test_eq: P.Session_ref.t] selected.session_ref target;
        Ok source.read.member
      | _ -> failwith "expected pinned source")
  |> command_ok
  |> current_value
  |> print_endline;
  let last_source_context = ref ready in
  (match
     Commands.dispatch
       open_source
       ~current:(fun () -> !last_source_context)
       ~run:(fun _ ->
         last_source_context := observed { selected with source = None };
         Ok ())
     |> command_ok
   with
   | Superseded (Ok ()) -> print_endline "source access lost before delivery"
   | _ -> failwith "published source after access was lost");
  let details = invocation ready ~surface:Launcher "/details" in
  let assert_unrouted command context =
    Commands.dispatch
      command
      ~current:(fun () -> context)
      ~run:(fun _ -> failwith "stale command was routed")
    |> describe_failure
  in
  assert_unrouted
    open_source
    (observed { selected with source = Some (source "Agents/mixedCase.Review.chatml") });
  assert_unrouted details (context initialized_as ~selection:selected);
  assert_unrouted
    details
    (context (initialization ~principal:'v' scopes) ~epoch ~selection:selected);
  assert_unrouted details (context viewer ~epoch ~selection:selected);
  assert_unrouted
    details
    (observed { selected with session = { session with generation = 4 } });
  assert_unrouted
    details
    (observed
       { selected with
         attachment =
           Some { attachment with id = P.Id.Attachment.create_with (generator 'u') }
       });
  [%expect
    {|
    Available
    (Unavailable No_cancellable_operation)
    (Unavailable Provider_unavailable)
    (Unavailable Admission_unresolved)
    (Unavailable No_saved_user_history)
    (Unavailable Session_not_idle)
    Available
    (Unavailable Attachment_required)
    (Unavailable Section_unavailable)
    (Unavailable Source_unavailable)
    Available
    (Unavailable Read_only)
    (Unavailable (Missing_scope Send_messages))
    (Unavailable (Missing_scope View_session_transcript))
    (Unavailable Selection_changed)
    (Unavailable Session_required)
    Agents/MixedCase.Review.chatml
    source access lost before delivery
    Context_changed
    Context_changed
    Context_changed
    Context_changed
    Context_changed
    Context_changed
    |}]
;;

let stable_serial =
  P.Mutation_result.
    { revision = session.revision; latest_event_sequence = session.latest_event_sequence }
;;

let non_history value =
  P.Public.Result.Non_history.of_internal value
  |> Result.map ~f:(fun value -> P.Public.Result.Non_history value)
;;

let operation byte : P.Operation.t =
  { id = P.Id.Operation.create_with (generator byte)
  ; generation = session.generation
  ; kind = Turn User_submit
  ; state = Running
  ; started_at = time
  ; updated_at = time
  }
;;

let active_summary (operation : P.Operation.t) =
  { session with
    active_operation = Some operation
  ; observed_state = Running_turn operation.id
  }
;;

let observed_snapshot session =
  P.Public.Snapshot.create
    { session
    ; lifecycle = None
    ; canonical_history =
        { entries = []
        ; previous_cursor = None
        ; next_cursor = None
        ; reached_start = true
        ; reached_end = true
        ; structurally_complete = true
        }
    ; archived_revisions = []
    ; effective_history = None
    ; deferred_entries = []
    ; permissions = []
    ; grants = []
    ; jobs = []
    ; instruction_status = None
    ; extension_status = []
    ; schedules = []
    ; goals = []
    ; active_tool_calls = []
    ; active_agent_calls = []
    ; halted = false
    ; halt_reason = None
    ; failure = None
    ; revision = session.revision
    ; latest_event_sequence = session.latest_event_sequence
    }
  |> ok
;;

let selected_control execute = function
  | Commands.Action.Control control -> execute control
  | Navigate _ -> failwith "expected selected control"
;;

let with_attached ?(reconnecting = false) f =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    let clock = Eio.Stdenv.clock env in
    Eio.Time.with_timeout_exn clock 3. (fun () ->
      Eio.Switch.run (fun sw ->
        let initialized_as = initialization scopes in
        let snapshot = observed_snapshot session in
        let on_request = ref (fun _ -> failwith "unexpected command at transport") in
        let request = function
          | P.Command.Session_attach _ ->
            Ok
              (P.Public.Result.Session_attach
                 { attachment
                 ; replay = Snapshot snapshot
                 ; latest_event_sequence = session.latest_event_sequence
                 ; reclaim_token = None
                 })
          | Session_detach _ -> non_history (Session_detach stable_serial)
          | command -> !on_request command
        in
        let transport =
          C.Transport.create
            ~request
            ~next_notification:(fun () -> Eio.Fiber.await_cancel ())
            ~close:ignore
        in
        let connection = C.Connection.create transport in
        (on_request
         := function
            | Protocol_initialize _ -> non_history (Protocol_initialize initialized_as)
            | _ -> failwith "expected Initialize");
        ignore
          (C.Connection.request_without_history connection initialize |> ok
           : P.Method_result.t);
        let initial_proof = C.Connection.initialization connection |> Option.value_exn in
        Exn.protect
          ~finally:(fun () -> C.Connection.close connection)
          ~f:(fun () ->
            if reconnecting
            then (
              let manager =
                C.Reconnect.attach_initialized
                  ~sw
                  ~clock
                  ~connection:(connection, initial_proof)
                  ~reconnect:None
                  ~session_id:session.id
                  ~mode:Read_write
                  ()
                |> ok
              in
              let execute =
                selected_control (fun control ->
                  Commands.Control.execute_reconnecting control manager)
              in
              Exn.protect
                ~f:(fun () -> f connection execute initial_proof on_request)
                ~finally:(fun () -> C.Reconnect.close manager))
            else (
              let handle =
                C.Session_handle.attach
                  ~sw
                  ~clock
                  ~connection
                  ~session_id:session.id
                  ~mode:Read_write
                  ~subscribe:false
                  ()
                |> ok
              in
              let execute =
                selected_control (fun control -> Commands.Control.execute control handle)
              in
              Exn.protect
                ~f:(fun () -> f connection execute initial_proof on_request)
                ~finally:(fun () -> C.Session_handle.close handle))))))
;;

let%expect_test "exact control dispatch, host reauthorization, and superseded success" =
  with_attached ~reconnecting:true (fun connection execute initialized_as on_request ->
    let selected = selection initialized_as in
    let epoch = Commands.Epoch.create () in
    let before = context initialized_as ~epoch ~selection:selected in
    let observation = ref before in
    let current () = !observation in
    let first = operation '1'
    and second = operation '2' in
    let with_active operation =
      context
        initialized_as
        ~epoch
        ~selection:{ selected with session = active_summary operation }
    in
    let assert_target session_id attachment_id =
      [%test_eq: P.Id.Session.t] session_id session.id;
      [%test_eq: P.Id.Attachment.t] attachment_id attachment.id
    in
    (on_request
     := function
        | Session_continue_history request ->
          assert_target request.session_id request.attachment_id;
          printf
            "continue generation=%d revision=%Ld\n"
            request.expected_generation
            request.expected_revision;
          Error
            (P.Error.create
               Permission_denied
               ~message:"writer authorization revoked"
               ~retryable:false
               ())
        | Session_compact request ->
          assert_target request.session_id request.attachment_id;
          [%test_eq: int64 option] request.expected_revision (Some session.revision);
          print_endline "compact with the shown revision";
          non_history (Session_compact { session; mutation = stable_serial })
        | Session_cancel_operation request ->
          assert_target request.session_id request.attachment_id;
          [%test_eq: P.Id.Operation.t] request.operation_id first.id;
          observation := context initialized_as ~selection:selected;
          non_history (Session_cancel_operation { session; mutation = stable_serial })
        | _ -> failwith "unexpected wire effect");
    let continuation = invocation before ~surface:Composer "/continue" in
    (match Commands.dispatch continuation ~current ~run:execute with
     | Error (Service { code = Permission_denied; _ }) ->
       print_endline "host denial preserved"
     | _ -> failwith "missing host denial");
    let compact = invocation before ~surface:Terminal ":CmP" in
    (match
       Commands.dispatch compact ~current ~run:execute |> command_ok |> current_value
     with
     | Compacted _ -> ()
     | _ -> failwith "expected compaction result");
    let first_state = with_active first in
    let cancel = invocation first_state ~surface:Composer "/cancel" in
    observation := with_active second;
    Commands.dispatch cancel ~current ~run:(fun _ -> failwith "retargeted cancellation")
    |> describe_failure;
    observation := first_state;
    (match Commands.dispatch cancel ~current ~run:execute |> command_ok with
     | Superseded (Ok (Cancellation_requested _)) ->
       print_endline "original cancellation receipt kept after route change"
     | _ -> failwith "lost superseded cancellation receipt");
    observation := before;
    let original_key = ref None in
    (on_request
     := function
        | Session_compact request ->
          original_key := Some request.idempotency_key;
          observation := context initialized_as ~selection:selected;
          Error
            (P.Error.create Interrupted ~message:"lost original reply" ~retryable:true ())
        | _ -> failwith "unexpected retry");
    (match Commands.dispatch compact ~current ~run:execute |> command_ok with
     | Superseded (Error { code = Interrupted; _ }) -> ()
     | _ -> failwith "lost superseded uncertain outcome");
    match C.Connection.pending_commands connection with
    | [ pending ] ->
      let identity = C.Connection.pending_identity pending in
      [%test_eq: string] identity.method_name "session.compact";
      [%test_eq: P.Idempotency_key.t option] identity.idempotency_key !original_key;
      print_endline "lost reply retains the original command and key"
    | _ -> failwith "unexpected pending custody");
  [%expect
    {|
    continue generation=3 revision=12
    host denial preserved
    compact with the shown revision
    Context_changed
    original cancellation receipt kept after route change
    lost reply retains the original command and key
    |}]
;;

let%expect_test
    "actual request lane rejects a queued command after Initialize or selection changes"
  =
  let scenario ~reinitialize =
    with_attached (fun connection execute initialized_as on_request ->
      let selected = selection initialized_as in
      let epoch = Commands.Epoch.create () in
      let before = context initialized_as ~epoch ~selection:selected in
      let observation = ref before in
      let queued = invocation before ~surface:Terminal ":c" in
      let blocker_entered, enter_blocker = Eio.Promise.create () in
      let blocker_exit, exit_blocker = Eio.Promise.create () in
      let ready_to_send, sending = Eio.Promise.create () in
      (on_request
       := function
          | Protocol_initialize _ ->
            Eio.Promise.resolve enter_blocker ();
            Eio.Promise.await blocker_exit;
            if reinitialize
            then
              non_history
                (Protocol_initialize (initialization [ View_session_transcript ]))
            else
              Error (P.Error.invalid_request "test failed Initialize does not swap proof")
          | Session_compact _ -> failwith "stale command crossed the request lane"
          | _ -> failwith "unexpected wire effect");
      let (_, result), () =
        Eio.Fiber.pair
          (fun () ->
             Eio.Fiber.pair
               (fun () -> C.Connection.request_without_history connection initialize)
               (fun () ->
                  Eio.Promise.await blocker_entered;
                  Commands.dispatch
                    queued
                    ~current:(fun () -> !observation)
                    ~run:(fun action ->
                      Eio.Promise.resolve sending ();
                      execute action)))
          (fun () ->
             Eio.Promise.await ready_to_send;
             if not reinitialize
             then observation := context initialized_as ~selection:selected;
             Eio.Promise.resolve exit_blocker ())
      in
      match result with
      | Error (Service { code = Interrupted; _ }) when reinitialize ->
        print_endline "same principal and host, changed Initialize: blocked"
      | Ok (Superseded (Error { code = Interrupted; _ })) when not reinitialize ->
        print_endline "changed route while waiting for request lock: blocked"
      | _ -> failwith "expected guard rejection before transport")
  in
  scenario ~reinitialize:true;
  scenario ~reinitialize:false;
  [%expect
    {|
    same principal and host, changed Initialize: blocked
    changed route while waiting for request lock: blocked
    |}]
;;
