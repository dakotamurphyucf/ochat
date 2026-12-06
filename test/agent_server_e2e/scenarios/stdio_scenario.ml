open Core
module Config_fixture = Support.Config_fixture
module Daemon_process = Support.Daemon_process
module Port_reservation = Support.Port_reservation
module Process_manager = Support.Process_manager
module Stdio_client = Support.Stdio_client
module Stdio_process = Support.Stdio_process
module Temporary_environment = Support.Temporary_environment
module Unix_driver = Support.Unix_driver

let fail message = raise_s [%sexp "E2E assertion failed", (message : string)]
let require condition message = if not condition then fail message

let protocol_ok = function
  | Ok value -> value
  | Error error ->
    raise_s [%sexp "protocol operation failed", (error : Agent_protocol.Error.t)]
;;

let absolute env path =
  if Filename.is_absolute path
  then path
  else Filename.concat (Eio.Path.native_exn (Eio.Stdenv.cwd env)) path
;;

let fallback_executable env =
  Filename.concat
    (Eio.Path.native_exn (Eio.Stdenv.cwd env))
    "_build/default/bin/ochat_agent_stdio.exe"
;;

let executable env =
  let candidate =
    Sys.getenv "OCHAT_E2E_STDIO_EXE"
    |> Option.value ~default:(fallback_executable env)
    |> absolute env
  in
  if Eio.Path.is_file Eio.Path.(Eio.Stdenv.fs env / candidate)
  then candidate
  else raise_s [%sexp "ochat-agent-stdio executable is unavailable", (candidate : string)]
;;

let reserve_port env =
  Eio.Switch.run (fun sw ->
    let reservation = Port_reservation.create ~sw ~env in
    let port = Port_reservation.port reservation in
    Port_reservation.release reservation;
    port)
;;

let fixture env environment name =
  Config_fixture.create environment ~name ~http_port:(reserve_port env)
;;

let child_environment fixture =
  Temporary_environment.child_environment
    (Config_fixture.environment fixture)
    ~base:(Core_unix.environment ())
;;

let spawn_stdio ~sw env fixture arguments =
  Support.Provider_fixture.provision ~env fixture;
  Stdio_process.spawn
    ~sw
    ~env
    ~environment:(child_environment fixture)
    ~max_output_bytes:(2 * 1024 * 1024)
    (executable env :: arguments)
;;

let run_stdio_cli ~sw env fixture arguments =
  Support.Provider_fixture.provision ~env fixture;
  Process_manager.spawn
    ~sw
    ~env
    ~environment:(child_environment fixture)
    ~max_output_bytes:(1024 * 1024)
    (executable env :: arguments)
  |> Process_manager.await
;;

let local_arguments fixture =
  [ "--local"
  ; "--prompt"
  ; Config_fixture.prompt_path fixture
  ; "--workspace"
  ; Config_fixture.physical_workspace fixture
  ; "--data-root"
  ; Config_fixture.data_dir fixture
  ]
;;

let require_exit result expected message =
  if not (Process_manager.equal_exit result.Process_manager.exit expected)
  then
    raise_s
      [%sexp
        "E2E exit assertion failed"
      , { message : string
        ; expected : Process_manager.exit
        ; actual = (result.exit : Process_manager.exit)
        ; stdout = (result.stdout.contents : string)
        ; stderr = (result.stderr.contents : string)
        }]
;;

let await_process env process =
  match
    Eio.Time.with_timeout (Eio.Stdenv.clock env) 5. (fun () ->
      Ok (Stdio_process.await process))
  with
  | Ok result -> result
  | Error `Timeout ->
    Stdio_process.terminate process ~clock:(Eio.Stdenv.clock env) ~grace_seconds:1.
    |> fun (termination : Process_manager.termination) -> termination.result
;;

let finish_process env process =
  Stdio_process.close_stdin process;
  await_process env process
;;

let stop_process env process =
  match Stdio_process.poll_result process with
  | Some _ -> ()
  | None ->
    ignore
      (Stdio_process.terminate process ~clock:(Eio.Stdenv.clock env) ~grace_seconds:1.
       : Process_manager.termination)
;;

let assert_stdout_pure output =
  require (not output.Process_manager.truncated) "stdio stdout capture was truncated";
  output.contents
  |> String.split_lines
  |> List.filter ~f:(Fn.non String.is_empty)
  |> List.iter ~f:(fun line ->
    match Result.try_with (fun () -> Jsonaf.of_string line) with
    | Error _ -> fail ("stdio stdout contained non-JSON text: " ^ line)
    | Ok json ->
      (match Agent_protocol.Envelope.of_json json with
       | Ok _ -> ()
       | Error _ -> fail ("stdio stdout contained a non-protocol JSON value: " ^ line)))
;;

let with_stdio ~sw env fixture arguments f =
  let process = spawn_stdio ~sw env fixture arguments in
  Exn.protect ~f:(fun () -> f process) ~finally:(fun () -> stop_process env process)
;;

let typed_request client command = Stdio_client.request client command |> protocol_ok
let initialize client = Stdio_client.initialize client |> protocol_ok |> fst

let ping client =
  let response = typed_request client (Protocol_ping { payload = None }) in
  match response.result |> Support.Public_view.non_history with
  | Protocol_ping ping -> ping
  | _ -> fail "protocol.ping returned the wrong result variant"
;;

let page_request () = Agent_protocol.Page.Request.create ~limit:100 () |> protocol_ok

let list_sessions client =
  let request =
    Agent_protocol.Session.List_request.
      { organization = Agent_protocol.Session_organization.Query.default
      ; page = page_request ()
      ; desired_state = None
      ; prompt_id = None
      ; workspace_id = None
      ; owner_principal_id = None
      ; creator_principal_id = None
      ; active_owner_principal_id = None
      ; sort = Agent_protocol.Session_catalog_query.Sort.default
      ; archive = Active
      ; labels = []
      }
  in
  match
    (typed_request client (Session_list request)).result
    |> Support.Public_view.non_history
  with
  | Session_list page ->
    List.map page.items ~f:(fun entry -> entry.Agent_protocol.Session_catalog.session)
  | _ -> fail "session.list returned the wrong result variant"
;;

let catalog client =
  let prompt_request =
    Agent_protocol.Prompt.List_request.
      { page = page_request (); enabled = Some true; available = Some true }
  in
  let workspace_request =
    Agent_protocol.Workspace.List_request.
      { page = page_request (); kind = None; access = None; available = Some true }
  in
  let prompts =
    match
      (typed_request client (Prompt_list prompt_request)).result
      |> Support.Public_view.non_history
    with
    | Prompt_list page -> page.items
    | _ -> fail "prompt.list returned the wrong result variant"
  in
  let workspaces =
    match
      (typed_request client (Workspace_list workspace_request)).result
      |> Support.Public_view.non_history
    with
    | Workspace_list page -> page.items
    | _ -> fail "workspace.list returned the wrong result variant"
  in
  List.hd_exn prompts, List.hd_exn workspaces
;;

let idempotency_key name = Agent_protocol.Idempotency_key.of_string name |> protocol_ok

let session_spec client =
  let prompt, workspace = catalog client in
  Agent_protocol.Session.Spec.create
    ~execution_host:Daemon
    ~prompt:(Catalog prompt.id)
    ~workspace:(Configured workspace.id)
    ~liveness:Detached
    ~persistence:Durable
    ~permission_profile:"unattended"
    ~start_immediately:false
    ~labels:[ "suite", "stdio-e2e" ]
    ()
  |> protocol_ok
;;

let create_session client key =
  let request =
    Agent_protocol.Session.Create_request.
      { spec = session_spec client
      ; requested_mode = Some Read_write
      ; subscribe = true
      ; idempotency_key = idempotency_key key
      }
  in
  let response = typed_request client (Session_create request) in
  match response.result with
  | Session_create created -> created, response.notifications
  | _ -> fail "session.create returned the wrong result variant"
;;

let start_session client session attachment key =
  let request =
    Agent_protocol.Session.Start_request.
      { session_id = session.Agent_protocol.Session.id
      ; attachment_id = attachment.Agent_protocol.Session.Attachment.id
      ; queue_if_limited = false
      ; idempotency_key = idempotency_key key
      }
  in
  let response = typed_request client (Session_start request) in
  match response.result |> Support.Public_view.non_history with
  | Session_start mutation -> mutation.session, response.notifications
  | _ -> fail "session.start returned the wrong result variant"
;;

let durable_event session_id = function
  | Agent_protocol.Envelope.Notification { method_ = "session.event"; params } ->
    (match Agent_protocol.Public.Durable.of_json params with
     | Ok event when Agent_protocol.Id.Session.compare event.session_id session_id = 0 ->
       Some event
     | Ok _ -> None
     | Error error ->
       raise_s [%sexp "invalid durable stdio event", (error : Agent_protocol.Error.t)])
  | Notification _ -> None
  | Request _ | Response _ -> fail "expected a stdio notification"
;;

let rec next_durable_event client session_id queued =
  match queued with
  | envelope :: rest ->
    (match durable_event session_id envelope with
     | Some event -> event, rest
     | None -> next_durable_event client session_id rest)
  | [] ->
    let envelope = Stdio_client.next_envelope client ~timeout_seconds:5. |> protocol_ok in
    next_durable_event client session_id [ envelope ]
;;

let rec collect_through client session_id previous through queued events =
  if Int64.(previous >= through)
  then List.rev events
  else (
    let event, queued = next_durable_event client session_id queued in
    require
      (Int64.equal event.sequence Int64.(previous + 1L))
      "stdio durable event sequence was not contiguous";
    collect_through client session_id event.sequence through queued (event :: events))
;;

let readiness_failure daemon error =
  raise_s
    [%sexp
      "daemon did not become ready"
    , { error : Daemon_process.readiness_error
      ; stdout = ((Daemon_process.stdout daemon).contents : string)
      ; stderr = ((Daemon_process.stderr daemon).contents : string)
      }]
;;

let stop_daemon env daemon =
  match Daemon_process.result daemon with
  | Some _ -> ()
  | None -> ignore (Daemon_process.stop daemon ~env ~grace_seconds:1.)
;;

let with_daemon ~sw env fixture config_path f =
  let daemon = Daemon_process.start ~sw ~env ~fixture ~config_path in
  let health =
    match Daemon_process.wait_ready daemon ~env ~timeout_seconds:5. with
    | Ok health -> health
    | Error error -> readiness_failure daemon error
  in
  Exn.protect ~f:(fun () -> f daemon health) ~finally:(fun () -> stop_daemon env daemon)
;;

let write_bearer_file environment name contents =
  let roots : Temporary_environment.roots = Temporary_environment.roots environment in
  let path = Filename.concat roots.config name in
  Eio.Path.save
    ~create:(`Exclusive 0o600)
    (Temporary_environment.path environment path)
    contents;
  Temporary_environment.register_secret environment (String.strip contents);
  path
;;

let gateway_arguments environment fixture = function
  | `Unix -> [ "--connect"; "unix://" ^ Config_fixture.unix_socket fixture ]
  | `Http ->
    let token_file =
      write_bearer_file
        environment
        "stdio-http.token"
        (Config_fixture.admin_token fixture ^ "\n")
    in
    [ "--connect"
    ; sprintf "http://127.0.0.1:%d" (Config_fixture.http_port fixture)
    ; "--bearer-token-file"
    ; token_file
    ]
;;

let test_local_initialize env environment =
  let fixture = fixture env environment "stdio-local-init" in
  Eio.Switch.run (fun sw ->
    with_stdio ~sw env fixture (local_arguments fixture) (fun process ->
      let client = Stdio_client.create ~process ~clock:(Eio.Stdenv.clock env) in
      let initialized = initialize client in
      require
        (String.equal initialized.protocol_name "ochat.agent")
        "local stdio protocol name differs";
      require (ping client).ready "local stdio ping did not report ready";
      let result = finish_process env process in
      require_exit result (Exited 0) "local stdio did not exit on EOF";
      assert_stdout_pure result.stdout;
      require (String.is_empty result.stderr.contents) "valid local stdio wrote stderr"))
;;

let test_local_transient_bootstrap env environment =
  let fixture = fixture env environment "stdio-local-transient" in
  let temporary = (Temporary_environment.roots environment).temporary in
  let transient_roots () =
    Eio.Path.read_dir Eio.Path.(Eio.Stdenv.fs env / temporary)
    |> List.filter ~f:(String.is_prefix ~prefix:"ochat-embedded-")
    |> List.sort ~compare:String.compare
  in
  let before = transient_roots () in
  Eio.Switch.run (fun sw ->
    with_stdio
      ~sw
      env
      fixture
      [ "--local"
      ; "--transient"
      ; "--prompt"
      ; Config_fixture.prompt_path fixture
      ; "--workspace"
      ; Config_fixture.physical_workspace fixture
      ]
      (fun process ->
         let client = Stdio_client.create ~process ~clock:(Eio.Stdenv.clock env) in
         let initialized = initialize client in
         let metadata = Option.value_exn initialized.extensions in
         require
           (Agent_protocol.Extension_capabilities.equal_host
              metadata.host
              Embedded_transient)
           "local stdio without data root reported another host";
         let sessions = list_sessions client in
         require (List.length sessions = 1) "transient stdio created extra sessions";
         let spec = (List.hd_exn sessions).spec in
         require
           (Agent_protocol.Session.equal_persistence spec.persistence Transient
            && Agent_protocol.Session.equal_liveness spec.liveness Process_bound)
           "transient stdio changed its persistence/lifetime";
         require
           (List.length (transient_roots ()) = List.length before + 1)
           "transient stdio did not allocate its private root";
         let result = finish_process env process in
         require_exit result (Exited 0) "transient stdio did not exit cleanly on EOF";
         assert_stdout_pure result.stdout;
         require
           (String.is_empty result.stderr.contents)
           "transient bootstrap wrote stderr";
         require
           (List.equal String.equal before (transient_roots ()))
           "transient stdio retained its temporary data root"))
;;

let test_local_process_bound_eof env environment =
  let module P = Agent_protocol in
  let module Windows = Agent_client.Recovery_windows in
  let fixture = fixture env environment "stdio-local-eof" in
  let with_connection f =
    Eio.Switch.run (fun sw ->
      with_stdio ~sw env fixture (local_arguments fixture) (fun process ->
        let client = Stdio_client.create ~process ~clock:(Eio.Stdenv.clock env) in
        let connection =
          Agent_client.Transport.create
            ~request:(fun command ->
              Result.map (Stdio_client.request client command) ~f:(fun reply ->
                reply.result))
            ~next_notification:(fun () -> None)
            ~close:(fun () -> ())
          |> Agent_client.Connection.create
        in
        let initialized =
          Agent_client.Session_handle.initialize_with_features
            connection
            ~implementation_name:"local-recovery-reopen-e2e"
            ~implementation_version:"dev"
            ~features:[ P.Recovery_query.Features.windows ]
          |> protocol_ok
        in
        let answer = f client connection initialized in
        let result = finish_process env process in
        require_exit result (Exited 0) "process-bound local stdio survived EOF";
        assert_stdout_pure result.stdout;
        answer))
  in
  let enable client connection initialized (session : P.Session.t) ~key =
    let attachment_id =
      match
        (typed_request
           client
           (Session_attach
              { session_id = session.id
              ; requested_mode = Owner_read_write
              ; subscribe = false
              ; after_sequence = None
              ; history_budget = None
              ; reclaim_token = None
              ; idempotency_key = idempotency_key key
              }))
          .result
      with
      | Session_attach result -> result.attachment.id
      | _ -> fail "attached stdio source did not return an owner writer"
    in
    Windows.enable
      connection
      { session =
          P.Session_ref.create
            ~server_id:initialized.P.Initialize.Response.server_id
            ~session_id:session.id
      ; attachment_id
      ; expected_generation = session.generation
      }
    |> protocol_ok
  in
  let scope, before =
    with_connection (fun client connection initialized ->
      let sessions = list_sessions client in
      require (List.length sessions = 1) "local stdio did not expose one embedded session";
      let session = List.hd_exn sessions in
      require
        (P.Session.equal_liveness session.spec.liveness Process_bound
         && P.Session.equal_execution_host session.spec.execution_host Embedded
         && P.Session.equal_persistence session.spec.persistence Durable)
        "local stdio session did not declare its actual durable process-bound lifetime";
      let scope = enable client connection initialized session ~key:"stdio-enroll" in
      scope, initialized)
  in
  let module Embedded = Agent_server.Embedded in
  let roots = Temporary_environment.roots environment in
  let storage =
    Agent_server.Local_storage.Root.create ~path:(Config_fixture.data_dir fixture) ()
    |> protocol_ok
  in
  let options : Embedded.options =
    { prompt_file = Config_fixture.prompt_path fixture
    ; workspace = Config_fixture.physical_workspace fixture
    ; tool_dir = roots.root
    ; home = Some roots.home
    ; storage = Durable storage
    ; start_immediately = false
    ; permission_profile = Embedded.default_permission_profile
    ; attachment_mode = Owner_read_write
    ; event_capacity = 64
    }
  in
  Support.Provider_fixture.with_host ~env fixture (fun inference_host ->
    let daemon_options = Inference_composition.daemon_options inference_host in
    Eio.Switch.run (fun sw ->
      Embedded.with_local_host ~sw ~env ~daemon_options options ~f:(fun host ->
        let connection = Embedded.host_connection host in
        let after =
          Agent_client.Session_handle.initialize_with_features
            connection
            ~implementation_name:"local-recovery-reopen-embedded"
            ~implementation_version:"dev"
            ~features:[ P.Recovery_query.Features.windows ]
          |> protocol_ok
        in
        require
          (P.Id.Server.equal before.server_id after.server_id
           && P.Id.Principal.equal before.principal.id after.principal.id)
          "local stdio EOF changed the reopened durable identity";
        let session = P.Recovery_window.Scope.session scope in
        let session_id = P.Session_ref.session_id session in
        let fields =
          Agent_client.Admin.get_session connection session_id
          |> protocol_ok
          |> P.Public.Snapshot.fields
        in
        let expected =
          Option.value_exn fields.lifecycle |> P.Session_lifecycle.Observation.expected
        in
        let selected =
          Embedded.attach_retained host ~mode:Owner_read_write ~expected |> protocol_ok
        in
        let request =
          P.Recovery_query.Enable.
            { session
            ; attachment_id = (Embedded.attachment selected).id
            ; expected_generation = fields.session.generation
            }
        in
        let actual = Windows.enable connection request |> protocol_ok in
        require
          (P.Recovery_window.Scope.equal actual scope)
          "explicit local selection after subprocess EOF changed the retained window";
        Ok ())
      |> protocol_ok))
;;

let test_local_malformed_input env environment =
  let fixture = fixture env environment "stdio-local-malformed" in
  Eio.Switch.run (fun sw ->
    with_stdio ~sw env fixture (local_arguments fixture) (fun process ->
      let client = Stdio_client.create ~process ~clock:(Eio.Stdenv.clock env) in
      ignore (initialize client : Agent_protocol.Initialize.Response.t);
      Stdio_client.send_raw_line client {|{"jsonrpc":"2.0","id":|} |> protocol_ok;
      require (ping client).ready "local stdio did not recover after malformed input";
      let result = finish_process env process in
      require_exit result (Exited 0) "malformed input prevented clean EOF shutdown";
      assert_stdout_pure result.stdout;
      require
        (String.is_substring result.stderr.contents ~substring:"Invalid_request")
        "malformed input diagnostic was not written to stderr"))
;;

let test_local_oversized_input env environment =
  let fixture = fixture env environment "stdio-local-oversized" in
  Eio.Switch.run (fun sw ->
    with_stdio ~sw env fixture (local_arguments fixture) (fun process ->
      let oversized = String.make ((16 * 1024 * 1024) + 1) 'x' in
      ignore
        (Result.try_with (fun () -> Stdio_process.send_line process oversized)
         : (unit, exn) result);
      Stdio_process.close_stdin process;
      let result = await_process env process in
      require_exit result (Exited 0) "oversized local input did not close cleanly";
      assert_stdout_pure result.stdout;
      require
        (String.is_substring result.stderr.contents ~substring:"Invalid_request")
        "oversized local input diagnostic was not written to stderr"))
;;

let test_gateway_events transport env environment =
  let suffix =
    match transport with
    | `Unix -> "unix"
    | `Http -> "http"
  in
  let fixture = fixture env environment ("stdio-gateway-" ^ suffix) in
  Eio.Switch.run (fun sw ->
    with_daemon
      ~sw
      env
      fixture
      (Config_fixture.config_path fixture)
      (fun _daemon _health ->
         let arguments = gateway_arguments environment fixture transport in
         with_stdio ~sw env fixture arguments (fun process ->
           let client = Stdio_client.create ~process ~clock:(Eio.Stdenv.clock env) in
           ignore (initialize client : Agent_protocol.Initialize.Response.t);
           let created, create_notifications =
             create_session client ("create-" ^ suffix)
           in
           let attachment =
             Option.value_exn created.attachment
             |> fun (attached : Agent_protocol.Public.Result.Attach.t) ->
             attached.attachment
           in
           let started, start_notifications =
             start_session client created.session attachment ("start-" ^ suffix)
           in
           let events =
             collect_through
               client
               created.session.id
               created.session.latest_event_sequence
               started.latest_event_sequence
               (create_notifications @ start_notifications)
               []
           in
           require (not (List.is_empty events)) "stdio gateway delivered no start events";
           let result = finish_process env process in
           require_exit result (Exited 0) "stdio gateway did not exit on EOF";
           assert_stdout_pure result.stdout;
           require
             (String.is_empty result.stderr.contents)
             "valid stdio gateway wrote stderr")))
;;

let test_gateway_unix_events = test_gateway_events `Unix
let test_gateway_http_events = test_gateway_events `Http

let single_attachment_config fixture =
  Config_fixture.configuration fixture ()
  |> String.substr_replace_first
       ~pattern:"(max_attachments_per_session 16)"
       ~with_:"(max_attachments_per_session 1)"
  |> Config_fixture.write_configuration fixture ~name:"single-attachment.sexp"
;;

let attach_direct connection session_id =
  let request =
    Agent_protocol.Session.Attach_request.
      { session_id
      ; requested_mode = Read_only
      ; subscribe = false
      ; after_sequence = None
      ; history_budget = None
      ; reclaim_token = None
      ; idempotency_key =
          Agent_protocol.Id.Transaction.create ()
          |> Agent_protocol.Id.Transaction.to_string
          |> idempotency_key
      }
  in
  match Agent_client.Connection.request connection (Session_attach request) with
  | Ok (Session_attach attached) -> Ok attached
  | Ok _ -> Error (Agent_protocol.Error.invalid_request "unexpected direct attach result")
  | Error error -> Error error
;;

let rec await_detached_cleanup env connection session_id deadline =
  match attach_direct connection session_id with
  | Ok attached -> attached
  | Error error when Agent_protocol.Error.equal_code error.code Resource_limit ->
    if Float.(Eio.Time.now (Eio.Stdenv.clock env) >= deadline)
    then
      raise_s
        [%sexp "gateway attachment was not cleaned", (error : Agent_protocol.Error.t)]
    else (
      Eio.Time.sleep (Eio.Stdenv.clock env) 0.02;
      await_detached_cleanup env connection session_id deadline)
  | Error error ->
    raise_s [%sexp "direct cleanup attach failed", (error : Agent_protocol.Error.t)]
;;

let test_gateway_eof_detaches_only env environment =
  let fixture = fixture env environment "stdio-gateway-eof" in
  Eio.Switch.run (fun sw ->
    with_daemon ~sw env fixture (single_attachment_config fixture) (fun _daemon _health ->
      let session_id =
        with_stdio
          ~sw
          env
          fixture
          (gateway_arguments environment fixture `Unix)
          (fun process ->
             let client = Stdio_client.create ~process ~clock:(Eio.Stdenv.clock env) in
             ignore (initialize client : Agent_protocol.Initialize.Response.t);
             let created, _ = create_session client "eof-create" in
             let attachment =
               Option.value_exn created.attachment
               |> fun (attached : Agent_protocol.Public.Result.Attach.t) ->
               attached.attachment
             in
             ignore (start_session client created.session attachment "eof-start");
             let result = finish_process env process in
             require_exit result (Exited 0) "gateway did not exit after EOF";
             created.session.id)
      in
      Eio.Switch.run (fun client_sw ->
        let connection =
          Unix_driver.connect
            ~sw:client_sw
            ~env
            ~socket_path:(Config_fixture.unix_socket fixture)
        in
        ignore
          (Unix_driver.initialize connection |> protocol_ok
           : Agent_protocol.Initialize.Response.t);
        let deadline = Eio.Time.now (Eio.Stdenv.clock env) +. 2. in
        ignore (await_detached_cleanup env connection session_id deadline);
        let snapshot =
          Agent_client.Admin.get_session connection session_id
          |> protocol_ok
          |> Agent_protocol.Public.Snapshot.fields
        in
        require
          (Agent_protocol.Session.equal_desired_state
             snapshot.session.desired_state
             Running)
          "gateway EOF stopped the detached daemon session";
        Agent_client.Connection.close connection)))
;;

let test_gateway_bad_bearer_file env environment =
  let fixture = fixture env environment "stdio-bad-bearer" in
  let token_file = write_bearer_file environment "invalid.token" "invalid token\n" in
  Eio.Switch.run (fun sw ->
    let result =
      run_stdio_cli
        ~sw
        env
        fixture
        [ "--connect"
        ; sprintf "http://127.0.0.1:%d" (reserve_port env)
        ; "--bearer-token-file"
        ; token_file
        ]
    in
    require_exit result (Exited 1) "invalid bearer-token file was accepted";
    require (String.is_empty result.stdout.contents) "bearer-token error polluted stdout";
    require
      (String.is_substring result.stderr.contents ~substring:"bearer token")
      "bearer-token diagnostic differs")
;;

let test_stdout_purity env environment =
  let fixture = fixture env environment "stdio-stdout-purity" in
  Eio.Switch.run (fun sw ->
    let result = run_stdio_cli ~sw env fixture [ "--local" ] in
    require_exit result (Exited 1) "invalid stdio CLI invocation succeeded";
    require (String.is_empty result.stdout.contents) "CLI diagnostic polluted stdout";
    require (not (String.is_empty result.stderr.contents)) "CLI diagnostic omitted stderr")
;;

let test_local_developer_check ?(transient = false) env environment =
  let module P = Agent_protocol in
  let module D = P.Developer_common in
  let module W = P.Developer_wire in
  let fixture =
    fixture
      env
      environment
      (if transient then "stdio-local-transient-developer" else "stdio-local-developer")
  in
  let root = Filename.dirname (Config_fixture.prompt_path fixture) in
  let member = "check.chatml" in
  Eio.Path.save
    ~create:(`Exclusive 0o600)
    Eio.Path.(Eio.Stdenv.fs env / Filename.concat root member)
    "let main input = Task.pure(input)";
  let root_atom = Sexp.to_string_mach (Sexp.Atom root) in
  let capacity =
    Agent_server.Developer_startup_configuration.Capacity.standard_v1
    |> Agent_server.Developer_startup_configuration.Capacity.sexp_of_t
    |> Sexp.to_string_mach
  in
  let policy =
    sprintf
      {|(project_sources ((external_roots (%s))))
        (authoring_project_access
         ((read_grants (((root %s) (principal_id Embedded_operator)
                         (authentication_kind embedded.local))))
          (selections (((root %s) (project %s)
                        (request (entry ((name main)))) (target one_off_v1))))))
        (developer
         ((selections
           (((source (Local_source (root %s) (member %s)))
             (target One_off_v1)
             (principals (((principal_id Embedded_operator)
                           (authentication_kind embedded.local)))))))
          (capacity %s) (model Disabled) (approvals Disabled)
          (repl Disabled) (portable true)))
        (developer_scopes (developer.check))|}
      root_atom
      root_atom
      root_atom
      member
      root_atom
      member
      capacity
  in
  let policy_path =
    Filename.concat
      (Temporary_environment.roots environment).config
      (if transient then "developer-local-transient.sexp" else "developer-local.sexp")
  in
  Eio.Path.save
    ~create:(`Exclusive 0o600)
    Eio.Path.(Eio.Stdenv.fs env / policy_path)
    policy;
  let transient_roots () =
    let temporary = (Temporary_environment.roots environment).temporary in
    Eio.Path.read_dir Eio.Path.(Eio.Stdenv.fs env / temporary)
    |> List.filter ~f:(String.is_prefix ~prefix:"ochat-embedded-")
    |> List.sort ~compare:String.compare
  in
  let roots_before = if transient then transient_roots () else [] in
  Eio.Switch.run (fun sw ->
    let arguments =
      if transient
      then
        [ "--local"
        ; "--transient"
        ; "--prompt"
        ; Config_fixture.prompt_path fixture
        ; "--workspace"
        ; Config_fixture.physical_workspace fixture
        ]
      else local_arguments fixture
    in
    with_stdio
      ~sw
      env
      fixture
      (arguments @ [ "--developer-policy"; policy_path ])
      (fun process ->
         let client = Stdio_client.create ~process ~clock:(Eio.Stdenv.clock env) in
         let next_id = ref 0 in
         let rec response method_ expected_id remaining =
           if remaining = 0 then fail "too many local Developer notifications";
           match
             Stdio_client.next_envelope client ~timeout_seconds:10. |> protocol_ok
           with
           | P.Envelope.Notification _ -> response method_ expected_id (remaining - 1)
           | P.Envelope.Response { id; outcome } ->
             require
               (P.Envelope.Request_id.compare id expected_id = 0)
               "local Developer response ID changed";
             (match outcome with
              | Ok value -> value
              | Error error ->
                raise_s
                  [%sexp
                    "local Developer method failed"
                  , (method_ : string)
                  , (error : P.Error.t)])
           | P.Envelope.Request _ -> fail "local Developer returned a request"
         in
         let call method_ params =
           Int.incr next_id;
           let id =
             P.Envelope.Request_id.of_json (`Number (Int.to_string !next_id))
             |> protocol_ok
           in
           let request = P.Envelope.request ~id ~method_ ~params () in
           Stdio_client.send_raw_line
             client
             (P.Envelope.to_json request |> Jsonaf.to_string)
           |> protocol_ok;
           response method_ id 16
         in
         let implementation =
           P.Initialize.Implementation.create ~name:"local-developer-e2e" ~version:"1"
           |> protocol_ok
         in
         let request =
           P.Initialize.Request.create
             ~implementation
             ~protocol_min:P.Version.current
             ~protocol_max:P.Version.current
             ~features:[ D.Features.run ]
             ~event_encodings:[ Json ]
             ~max_inbound_event_bytes:(2 * 1024 * 1024)
             ()
           |> protocol_ok
         in
         let initialized =
           call "protocol.initialize" (P.Initialize.Request.to_json request)
           |> P.Initialize.Response.of_json
           |> protocol_ok
         in
         require
           (List.mem initialized.enabled_features D.Features.run ~equal:String.equal)
           "local Developer run feature was not installed";
         let capabilities =
           call "developer.capabilities" (`Object [])
           |> D.Capabilities.of_json
           |> protocol_ok
         in
         require
           (D.Capabilities.supports capabilities D.Method.Submit)
           "local Developer submit was not installed";
         let limits = D.Capabilities.limits capabilities in
         let member = Source.Portable_path.create member |> Or_error.ok_exn in
         let route =
           D.Route.local_source ~limits:(D.Limits.request limits) ~root_index:0 ~member
           |> protocol_ok
         in
         let run_id = P.Id.Developer_run.create () in
         let key = P.Idempotency_key.of_string "local-check" |> protocol_ok in
         let submit =
           D.Submit.create
             ~limits
             ~run_id
             ~key
             ~kind:P.Developer_receipt.Kind.Check
             ~route
             ~target:D.Target.One_off_v1
             ~prompt:None
             ~workspace:None
             ~entrypoint:"main"
             ~input:(`Object [])
             ~fixtures:None
             ~requested_execution:None
             ~requested_max_output_bytes:None
           |> protocol_ok
         in
         let submitted = W.Request.Submit submit in
         let view =
           call (W.Request.method_name submitted) (W.Request.params submitted)
           |> W.Response.of_method_and_json
                ~limits
                ~method_:(W.Request.method_name submitted)
           |> protocol_ok
         in
         (match view with
          | W.Response.Submit _ -> ()
          | _ -> fail "local Developer submit returned another response");
         let lookup = D.Lookup.create ~run_id ~key in
         let await = W.Request.Await_terminal lookup in
         let terminal =
           call (W.Request.method_name await) (W.Request.params await)
           |> W.Response.of_method_and_json ~limits ~method_:(W.Request.method_name await)
           |> protocol_ok
         in
         (match terminal with
          | W.Response.Await_terminal view ->
            (match D.View.phase view with
             | D.View.Terminal { receipt; execution_started = false } ->
               (match P.Developer_receipt.value receipt with
                | P.Developer_receipt.Check P.Developer_receipt.Check.Ready -> ()
                | _ -> fail "local Check was not ready")
             | _ -> fail "local Check was not a pre-execution terminal")
          | _ -> fail "local Developer await returned another response");
         let result = finish_process env process in
         require_exit result (Exited 0) "local Developer stdio did not exit on EOF";
         assert_stdout_pure result.stdout));
  if transient
  then
    require
      (List.equal String.equal roots_before (transient_roots ()))
      "transient Developer stdio retained its private root"
;;

let test_local_typed_repl env environment =
  let module P = Agent_protocol in
  let module D = P.Developer_common in
  let module R = P.Developer_repl_wire in
  let module Client = Agent_transport_stdio.Client in
  let fixture = fixture env environment "stdio-local-typed-repl" in
  let root = Filename.dirname (Config_fixture.prompt_path fixture) in
  let member_name = "check.chatml" in
  Eio.Path.save
    ~create:(`Exclusive 0o600)
    Eio.Path.(Eio.Stdenv.fs env / Filename.concat root member_name)
    "let main input = Task.pure(input)";
  let root_atom = Sexp.to_string_mach (Sexp.Atom root) in
  let capacity =
    Agent_server.Developer_startup_configuration.Capacity.standard_v1
    |> Agent_server.Developer_startup_configuration.Capacity.sexp_of_t
    |> Sexp.to_string_mach
  in
  let policy =
    sprintf
      {|(project_sources ((external_roots (%s))))
        (authoring_project_access
         ((read_grants (((root %s) (principal_id Embedded_operator)
                         (authentication_kind embedded.local))))
          (selections (((root %s) (project %s)
                        (request (entry ((name main)))) (target one_off_v1))))))
        (developer
         ((selections
           (((source (Local_source (root %s) (member %s)))
             (target One_off_v1)
             (principals (((principal_id Embedded_operator)
                           (authentication_kind embedded.local)))))))
          (capacity %s) (model Disabled) (approvals Disabled)
          (repl Standard_v1) (portable true)))
        (developer_scopes (developer.check developer.live.run developer.repl))|}
      root_atom
      root_atom
      root_atom
      member_name
      root_atom
      member_name
      capacity
  in
  let policy_path =
    Filename.concat (Temporary_environment.roots environment).config "typed-repl.sexp"
  in
  Eio.Path.save
    ~create:(`Exclusive 0o600)
    Eio.Path.(Eio.Stdenv.fs env / policy_path)
    policy;
  let limits =
    Client.Limits.create
      ~max_line_length:(16 * 1024 * 1024)
      ~notification_capacity:64
      ~max_stderr_bytes:4096
      ~shutdown_grace_seconds:1.
    |> protocol_ok
  in
  Support.Provider_fixture.provision ~env fixture;
  let argv =
    [ "/usr/bin/env"; "-i" ]
    @ Array.to_list (child_environment fixture)
    @ (executable env :: local_arguments fixture)
    @ [ "--developer-policy"; policy_path ]
  in
  let key name = P.Idempotency_key.of_string name |> protocol_ok in
  Client.with_spawned ~env ~argv ~limits ~f:(fun child ->
    let connection = Client.connection child in
    let implementation =
      P.Initialize.Implementation.create ~name:"typed-local-stdio-repl" ~version:"1"
      |> protocol_ok
    in
    let request =
      P.Initialize.Request.create
        ~implementation
        ~protocol_min:P.Version.current
        ~protocol_max:P.Version.current
        ~features:[ D.Features.run; R.Features.repl; R.Features.events ]
        ~event_encodings:[ Json ]
        ~max_inbound_event_bytes:(2 * 1024 * 1024)
        ()
      |> protocol_ok
    in
    let initialized =
      match
        Agent_client.Connection.request_without_history
          connection
          (Protocol_initialize request)
      with
      | Ok (Protocol_initialize response) -> response
      | Ok _ -> fail "typed local Initialize changed method"
      | Error error ->
        raise_s
          [%sexp
            "typed local Initialize failed"
          , (error : P.Error.t)
          , (Client.stderr_tail child : string)]
    in
    require
      (List.mem initialized.enabled_features R.Features.repl ~equal:String.equal)
      "typed local REPL feature was not selected";
    let repl = Agent_client.Developer_repl_connection.create connection |> protocol_ok in
    let repl_limits =
      Agent_client.Developer_repl_connection.capabilities repl |> R.Capabilities.limits
    in
    let member = Source.Portable_path.create member_name |> Or_error.ok_exn in
    let route =
      D.Route.local_source ~limits:(R.Limits.request repl_limits) ~root_index:0 ~member
      |> protocol_ok
    in
    let created =
      R.Create.create
        ~limits:repl_limits
        ~run_id:(P.Id.Developer_run.create ())
        ~key:(key "typed-stdio-repl-create")
        ~route
        ~target:One_off_v1
        ~prompt:(Agent_server.Catalog_identity.prompt_definition "embedded.prompt")
        ~workspace:
          (Agent_server.Catalog_identity.workspace_definition "embedded.workspace")
        ~requested_execution:None
        ~requested_max_output_bytes:None
      |> protocol_ok
      |> Agent_client.Developer_repl_connection.create_instance repl
      |> protocol_ok
    in
    let submit_key = key "typed-stdio-repl-submit" in
    let lookup = R.Lookup.create ~instance:(R.View.instance created) ~key:submit_key in
    let lease = Agent_client.Connection.claim_notifications connection |> protocol_ok in
    Exn.protect
      ~f:(fun () ->
        let submitted =
          R.Submit.create
            ~limits:repl_limits
            ~instance:(R.View.instance created)
            ~epoch:(R.View.epoch created)
            ~expected_revision:(R.View.revision created)
            ~key:submit_key
            ~source:"Task.pure(8)"
          |> protocol_ok
          |> Agent_client.Developer_repl_connection.submit repl
          |> protocol_ok
        in
        let baseline =
          Agent_client.Developer_repl_connection.watch_and_observe_repl repl lookup
          |> protocol_ok
          |> Option.value_exn
        in
        require
          (R.Wire_id.Revision.equal
             (R.Submission.revision submitted)
             (R.Submission.revision baseline))
          "typed stdio REPL Watch/Observe changed its baseline";
        let reference = R.Submission.task_references submitted |> List.hd_exn in
        let task_key = key "typed-stdio-repl-task" in
        let task =
          R.Task_submit.create
            ~limits:repl_limits
            ~key:task_key
            ~reference
            ~requested_execution:None
            ~requested_max_output_bytes:None
            ~fresh_epoch:(Some (R.View.instance created, R.View.epoch created))
          |> protocol_ok
          |> Agent_client.Developer_repl_connection.task_submit repl ~view:created
          |> protocol_ok
        in
        let terminal =
          Agent_client.Developer_repl_connection.task_await_terminal
            repl
            (D.Lookup.create ~run_id:(R.View.run_id created) ~key:task_key)
          |> protocol_ok
        in
        require
          (P.Developer_command_id.equal
             (R.Task_view.command_id task)
             (R.Task_view.command_id terminal))
          "typed stdio Task command identity changed";
        (match R.Task_view.phase terminal with
         | Terminal { execution_started = true; outcome = Succeeded (Some "8") } -> ()
         | _ -> fail "typed stdio Task was not successful");
        let held_key = key "typed-stdio-repl-held-submit" in
        let held_lookup =
          R.Lookup.create ~instance:(R.View.instance created) ~key:held_key
        in
        let held_request =
          R.Submit.create
            ~limits:repl_limits
            ~instance:(R.View.instance created)
            ~epoch:(R.View.epoch created)
            ~expected_revision:(R.Submission.revision submitted)
            ~key:held_key
            ~source:"let rec loop x = loop(x)\nlet never = loop(0)"
          |> protocol_ok
        in
        let held_result = ref None in
        let cancelled_result = ref None in
        Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 10. (fun () ->
          Eio.Fiber.both
            (fun () ->
               held_result
               := Some (Agent_client.Developer_repl_connection.submit repl held_request))
            (fun () ->
               let rec cancel_exact () =
                 match
                   Agent_client.Developer_repl_connection.cancel_submission
                     repl
                     held_lookup
                 with
                 | Error { code = P.Error.Lease_stale; _ } ->
                   Eio.Fiber.yield ();
                   cancel_exact ()
                 | result -> cancelled_result := Some result
               in
               cancel_exact ()));
        let held = Option.value_exn !held_result |> protocol_ok in
        let cancelled = Option.value_exn !cancelled_result |> protocol_ok in
        require
          (R.Wire_id.Revision.equal
             (R.Submission.revision held)
             (R.Submission.revision cancelled))
          "typed stdio control changed the held submission identity";
        (match R.Submission.status held with
         | Stopped (Some diagnostic)
           when String.is_substring
                  (R.Submission.Diagnostic.message diagnostic)
                  ~substring:"cancelled" -> ()
         | _ -> fail "typed stdio held submission was not cancelled");
        let reset =
          Agent_client.Developer_repl_connection.reset_and_wait
            repl
            (R.Current_epoch.create
               ~instance:(R.View.instance created)
               ~epoch:(R.View.epoch created)
               ~key:(key "typed-stdio-repl-reset"))
          |> protocol_ok
        in
        require
          (not (R.Wire_id.Epoch.equal (R.View.epoch created) (R.View.epoch reset)))
          "typed stdio Reset did not replace its epoch";
        let rec await_hint remaining =
          if remaining = 0 then fail "typed stdio REPL changed hint was absent";
          let envelope =
            Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 10. (fun () ->
              Agent_client.Connection.next_owned_notification lease |> protocol_ok)
          in
          match envelope with
          | None -> fail "typed stdio notification lane closed early"
          | Some envelope ->
            (match
               Agent_client.Developer_repl_connection.change_of_notification repl envelope
               |> protocol_ok
             with
             | Some change ->
               (match R.Change.key change with
                | R.Watch_key.Repl changed
                  when R.Wire_id.Instance.equal
                         (R.Lookup.instance changed)
                         (R.Lookup.instance lookup)
                       && P.Idempotency_key.equal
                            (R.Lookup.key changed)
                            (R.Lookup.key lookup) -> ()
                | _ -> await_hint (remaining - 1))
             | None -> await_hint (remaining - 1))
        in
        await_hint 16;
        let observed =
          Agent_client.Developer_repl_connection.observe repl lookup
          |> protocol_ok
          |> Option.value_exn
        in
        require
          (R.Wire_id.Revision.equal
             (R.Submission.revision submitted)
             (R.Submission.revision observed))
          "typed stdio REPL hint changed the exact submission";
        let exit_status = Client.close_and_wait child |> protocol_ok in
        (match exit_status with
         | `Exited 0 -> ()
         | _ -> fail "typed local stdio did not exit cleanly on EOF");
        require
          (Result.is_error
             (Agent_client.Connection.request_repl
                connection
                ~limits:repl_limits
                (R.Request.Observe lookup)))
          "typed local stdio published after its joined close";
        Ok ())
      ~finally:(fun () -> Agent_client.Connection.release_notifications lease))
  |> protocol_ok
;;

let cases =
  [ "stdio.local-initialize", test_local_initialize
  ; "stdio.local-transient-bootstrap", test_local_transient_bootstrap
  ; "stdio.local-process-bound-eof", test_local_process_bound_eof
  ; "stdio.local-malformed-input", test_local_malformed_input
  ; "stdio.local-oversized-input", test_local_oversized_input
  ; "stdio.gateway-unix-events", test_gateway_unix_events
  ; "stdio.gateway-http-events", test_gateway_http_events
  ; "stdio.gateway-eof-detaches-only", test_gateway_eof_detaches_only
  ; "stdio.gateway-bad-bearer-file", test_gateway_bad_bearer_file
  ; "stdio.stdout-purity", test_stdout_purity
  ; ( "stdio.local-developer-check"
    , fun env environment -> test_local_developer_check env environment )
  ; ( "stdio.local-transient-developer-check"
    , fun env environment -> test_local_developer_check ~transient:true env environment )
  ; "stdio.local-typed-repl", test_local_typed_repl
  ]
;;

let select case =
  match case with
  | None -> cases
  | Some name ->
    (match List.Assoc.find cases name ~equal:String.equal with
     | Some test -> [ name, test ]
     | None -> raise_s [%sexp "unknown stdio case", (name : string)])
;;

let run env ~case =
  Temporary_environment.with_ ~scenario:"stdio-modes" ~env (fun environment ->
    let selected = select case in
    List.iter selected ~f:(fun (_name, test) -> test env environment);
    print_s
      [%sexp
        { scenario = ("stdio-modes" : string)
        ; selected_case = (case : string option)
        ; passed_cases = (List.map selected ~f:fst : string list)
        }])
;;
