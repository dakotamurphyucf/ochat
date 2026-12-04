open! Core
open Ochat_desktop_hosts
module P = Agent_protocol
module Profile = Runtime_profile
module Descriptor = Profile.Descriptor
module C = Agent_client
module Daemon = Agent_server.Daemon
module Support = Agent_server_test_support
module Runtime = Ochat_desktop_session.Session_runtime

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let require_error code = function
  | Error (error : P.Error.t) when P.Error.equal_code error.code code -> error
  | Error error -> raise_s [%sexp (error : P.Error.t)]
  | Ok _ -> failwith "expected a runtime profile error"
;;

let live () = true

let principal name kind scopes =
  P.Principal.create
    ~id:(P.Id.Principal.of_string name |> ok)
    ~authentication_kind:kind
    ~scopes:(P.Scope.Set.of_list scopes)
    ~attributes:[]
  |> ok
;;

let check_insecure env ~sw ~root =
  let tries = ref 0 in
  let watched : Eio_unix.Stdenv.base =
    object
      method stdin = env#stdin
      method stdout = env#stdout
      method stderr = env#stderr

      method net =
        incr tries;
        env#net

      method fs =
        incr tries;
        env#fs

      method cwd =
        incr tries;
        env#cwd

      method domain_mgr = env#domain_mgr
      method process_mgr = env#process_mgr
      method clock = env#clock
      method mono_clock = env#mono_clock
      method secure_random = env#secure_random
      method debug = env#debug
      method backend_id = env#backend_id
    end
  in
  let home = Some root in
  let reject endpoint =
    let name = "Unsafe host" in
    let daemon_credential_file = Some (Filename.concat root "must-not-be-opened") in
    let serializable =
      Descriptor.create
        ~home
        ~name
        ~endpoint
        ~daemon_credential_file
        ~expected_server:None
      |> ok
    in
    let new_error =
      Profile.create_descriptor ~home ~name ~endpoint ~daemon_credential_file
      |> require_error Invalid_request
    in
    let (error : P.Error.t) =
      Profile.probe serializable ~sw ~env:watched ~still_current:live ()
      |> require_error Invalid_request
    in
    let stored =
      `Object
        [ ( "descriptor"
          , Document_schema.Document.json (Descriptor.to_document serializable |> ok) )
        ; ("server", P.Id.Server.(create () |> to_json))
        ; ("principal", P.Id.Principal.(of_string "pri_fixture" |> ok |> to_json))
        ; "authentication_kind", `String "synthetic.bearer"
        ]
    in
    let loaded_error = Profile.of_json ~home stored |> require_error Invalid_request in
    assert (String.equal error.message new_error.message);
    assert (String.equal error.message loaded_error.message)
  in
  List.iter
    [ "http://192.0.2.23:43123"
    ; "http://localhost:43123"
    ; "http://127.42:43123"
    ; "http://[::ffff:127.0.0.1]:43123"
    ]
    ~f:reject;
  List.iter
    [ "http://127.0.0.1:43123"
    ; "http://127.42.23.7:43123"
    ; "http://[::1]:43123"
    ; "https://127.0.0.1:43123"
    ; "unix:///tmp/local-runtime.sock"
    ]
    ~f:(fun endpoint ->
      ignore
        (Profile.create_descriptor
           ~home
           ~name:"Safe host"
           ~endpoint
           ~daemon_credential_file:None
         |> ok
         : Descriptor.t));
  assert (Int.equal !tries 0);
  print_endline
    "nonlocal plaintext rejected at entry, reload and probe before credential access or \
     dial"
;;

let address env =
  Eio.Switch.run (fun sw ->
    Eio.Net.listen
      ~sw
      ~backlog:1
      (Eio.Stdenv.net env)
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    |> Eio.Net.listening_addr)
;;

let provider_fixture ~sw:_ ~server_id =
  Ok
    (Agent_server.Provider_operator_port.create
       ~dispatch:(fun ~actor:_ -> function
          | Provider_status { profile = None } ->
            Ok
              (P.Method_result.Provider_status
                 { server_id
                 ; setup_required = true
                 ; profiles = []
                 ; flows = []
                 ; selection = None
                 })
          | _ -> Error Unsupported)
       ~receipt:(fun ~actor:_ _ -> Error Unsupported)
       ~current_model_bridge:(fun () -> Error Unsupported)
       ~close:ignore)
;;

let with_http
      ?(post_stream = fun ~sw:_ ~inputs:_ -> failwith "unexpected provider network")
      ?(request_guidance = false)
      ?(configure = Fn.id)
      ?profile
      ?config
      ?daemon_env
      ?(daemon_options = Daemon.default_options)
      ?(before_listening = fun ~sw:_ _ -> ())
      env
      ~root
      ~prompt
      ~authenticate
      f
  =
  Eio.Switch.run (fun sw ->
    let options =
      { daemon_options with
        provider_operator_factory = Some provider_fixture
      ; inference_policy =
          (if request_guidance
           then
             Support.guidance_inference_policy ~default_model:"synthetic" ~post_stream ()
           else Support.inference_policy ~default_model:"synthetic" ~post_stream)
      }
    in
    let daemon =
      Daemon.start
        ~sw
        ~env:(Option.value daemon_env ~default:env)
        ~config:
          (configure
             (Option.value_or_thunk config ~default:(fun () ->
                Support.config ?profile root root prompt)))
        ~tool_dir:root
        ~home:root
        ~process_start_identity:None
        ~options
        ()
      |> ok
    in
    Exn.protect
      ~finally:(fun () -> Daemon.shutdown daemon |> ok)
      ~f:(fun () ->
        before_listening ~sw daemon;
        Eio.Switch.run (fun listener_sw ->
          let address = address env in
          Eio.Fiber.fork_daemon ~sw:listener_sw (fun () ->
            Eio.Switch.run (fun server_sw ->
              Agent_transport_http.Server.run
                ~sw:server_sw
                ~env
                ~address
                ~dispatcher:(Daemon.dispatcher daemon)
                ~registry:(Daemon.registry daemon)
                ~blob_store:(Daemon.blob_store daemon)
                ~health:(Daemon.health daemon)
                ~close_connection:(Daemon.close_connection daemon)
                ~authenticate
                ~max_body_bytes:1048576
                ~max_batch_size:16
                ~batch_concurrency:4
                ~outgoing_capacity:16
                ~max_connections:16
                ~max_attachments:8
                ~idle_connection_timeout:60.
                ~on_error:raise);
            `Stop_daemon);
          let rec wait_ready () =
            match
              Eio.Switch.run (fun probe_sw ->
                Eio.Net.connect ~sw:probe_sw (Eio.Stdenv.net env) address
                |> Eio.Flow.close)
            with
            | () -> ()
            | exception Eio.Io (Eio.Net.E (Connection_failure (Refused _)), _) ->
              Eio.Fiber.yield ();
              wait_ready ()
          in
          Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 5. wait_ready;
          match address with
          | `Tcp (_, port) ->
            f ~server_id:(Agent_store.Session_store.server_id (Daemon.store daemon)) port
          | `Unix _ -> assert false)))
;;

let use_local env ~root ~prompt f =
  Eio.Switch.run (fun sw ->
    let local_store = Filename.concat root "embedded-sessions" in
    let options =
      { Agent_server.Embedded.prompt_file = prompt
      ; workspace = root
      ; tool_dir = root
      ; home = Some root
      ; storage =
          Durable (Agent_server.Local_storage.Root.create ~path:local_store () |> ok)
      ; start_immediately = false
      ; permission_profile = Agent_server.Embedded.default_permission_profile
      ; attachment_mode = Owner_read_write
      ; event_capacity = 64
      }
    in
    Runtime.with_local ~sw ~env options ~f |> ok)
;;

let verify_local runtime =
  match Runtime.connect runtime ~max_inbound_event_bytes:None with
  | Error _ -> failwith "local Embedded authority unavailable"
  | Ok (connection, initialized) ->
    Exn.protect
      ~finally:(fun () -> C.Connection.close connection)
      ~f:(fun () ->
        let page = P.Page.Request.create ~limit:8 () |> ok in
        ignore
          (C.Catalog.prompts_page connection { page; enabled = None; available = None }
           |> ok
           : P.Prompt.t P.Page.t);
        initialized.server_id)
;;

let save path data = Eio.Path.save ~create:(`Or_truncate 0o600) path data

let authenticate_fixture _ token =
  let actor name kind scopes =
    Ok (Operator_authorization.trusted_local (principal name kind scopes))
  in
  match token with
  | Some "fixture-daemon-viewer" ->
    actor "pri_named_fixture" "synthetic.bearer" [ Provider_view ]
  | Some "fixture-daemon-reader" ->
    actor
      "pri_named_fixture"
      "synthetic.bearer"
      [ Provider_view; List_prompts; List_workspaces; View_session_transcript ]
  | Some "fixture-daemon-writer" ->
    actor
      "pri_named_fixture"
      "synthetic.bearer"
      [ Provider_view
      ; List_prompts
      ; List_workspaces
      ; View_session_transcript
      ; Send_messages
      ]
  | Some "fixture-daemon-conversation" ->
    actor
      "pri_named_fixture"
      "synthetic.bearer"
      [ List_prompts
      ; List_workspaces
      ; Create_sessions
      ; View_session_transcript
      ; Send_messages
      ]
  | Some "fixture-daemon-goals-writer" ->
    actor
      "pri_named_fixture"
      "synthetic.bearer"
      [ List_prompts
      ; List_workspaces
      ; Create_sessions
      ; View_session_transcript
      ; View_security_state
      ; Send_messages
      ]
  | Some "fixture-daemon-goals-reader" ->
    actor
      "pri_named_fixture"
      "synthetic.bearer"
      [ List_prompts; List_workspaces; View_session_transcript; View_security_state ]
  | Some "fixture-daemon-removal" ->
    actor
      "pri_named_fixture"
      "synthetic.bearer"
      [ List_prompts
      ; List_workspaces
      ; Create_sessions
      ; View_session_transcript
      ; Send_messages
      ; Stop_sessions
      ; Delete_sessions
      ]
  | Some token when String.equal token Runtime_prompt_upgrade_fixture.token ->
    actor
      Runtime_prompt_upgrade_fixture.principal_id
      "synthetic.bearer"
      Runtime_prompt_upgrade_fixture.scopes
  | Some token when String.equal token Runtime_studio_publication_fixture.authoring_token
    ->
    actor
      "pri_named_fixture"
      "synthetic.bearer"
      [ List_prompts
      ; List_workspaces
      ; Create_sessions
      ; View_session_transcript
      ; Send_messages
      ; Developer_check
      ; Developer_fixture_run
      ; Developer_live_run
      ; Developer_repl
      ]
  | Some "fixture-daemon-publication" ->
    actor
      "pri_named_fixture"
      "synthetic.bearer"
      [ List_prompts
      ; List_workspaces
      ; Create_sessions
      ; View_session_transcript
      ; Send_messages
      ; Developer_check
      ]
  | Some "fixture-daemon-inputs" ->
    actor
      "pri_named_fixture"
      "synthetic.bearer"
      [ List_prompts
      ; List_workspaces
      ; Create_sessions
      ; View_session_transcript
      ; Send_messages
      ; Answer_approvals
      ; View_security_state
      ]
  | Some token when String.equal token Runtime_schedules_fixture.token ->
    actor "pri_named_fixture" "synthetic.bearer" Runtime_schedules_fixture.scopes
  | Some "fixture-daemon-control" ->
    actor "pri_named_fixture" "synthetic.bearer" [ Stop_sessions ]
  | Some "fixture-daemon-reader-control" ->
    actor
      "pri_named_fixture"
      "synthetic.bearer"
      [ View_session_transcript; Answer_approvals ]
  | Some "fixture-daemon-other" ->
    actor "pri_different_fixture" "synthetic.bearer" [ Provider_view ]
  | Some "fixture-daemon-changed-kind" ->
    actor "pri_named_fixture" "synthetic.other" [ Provider_view ]
  | _ ->
    Error
      (P.Error.create
         Unauthenticated
         ~message:"unexpected synthetic daemon credential source"
         ~retryable:false
         ())
;;

let change_unopened_session env ~endpoint ~archive session_id =
  Eio.Switch.run (fun sw ->
    let connection =
      Agent_transport_http.Client.connect
        ~sw
        ~env
        ~uri:(Uri.of_string endpoint)
        ~bearer_token:(Some "fixture-creation-lifecycle")
        ~notification_capacity:8
      |> ok
    in
    Exn.protect
      ~finally:(fun () -> C.Connection.close connection)
      ~f:(fun () ->
        ignore
          (C.Session_handle.initialize
             connection
             ~implementation_name:"creation-recovery-fixture"
             ~implementation_version:"1"
           |> ok
           : P.Initialize.Response.t);
        let key () =
          P.Id.Transaction.(create () |> to_string) |> P.Idempotency_key.of_string |> ok
        in
        let attachment_id =
          match
            C.Connection.request
              connection
              (Session_attach
                 { session_id
                 ; requested_mode = Owner_read_write
                 ; subscribe = false
                 ; after_sequence = None
                 ; history_budget = None
                 ; reclaim_token = None
                 ; idempotency_key = key ()
                 })
            |> ok
          with
          | Session_attach reply -> reply.attachment.id
          | _ -> failwith "fixture could not acquire the separate lifecycle attachment"
        in
        let observation () =
          match
            C.Connection.request connection (Session_get { session_id; history = None })
            |> ok
          with
          | Session_get snapshot -> P.Public.Snapshot.fields snapshot
          | _ -> failwith "fixture could not read the original session"
        in
        let original = (observation ()).session in
        assert (Int.equal original.generation 0);
        let command : P.Command.t =
          if archive
          then
            Session_delete
              { session_id
              ; attachment_id
              ; expected_revision = original.revision
              ; policy = Archive
              ; confirmation = P.Id.Session.to_string session_id
              ; idempotency_key = key ()
              }
          else
            Session_reset
              { session_id
              ; attachment_id
              ; expected_revision = original.revision
              ; keep_history = true
              ; keep_tasks = true
              ; keep_cache = true
              ; keep_workspace = true
              ; keep_grants = true
              ; keep_labels = true
              ; idempotency_key = key ()
              }
        in
        ignore (C.Connection.request connection command |> ok : P.Public.Result.t);
        let current = observation () in
        let module L = P.Session_lifecycle in
        let lifecycle = Option.value_exn current.lifecycle in
        if archive
        then (
          assert (Int.equal current.session.generation 0);
          assert (L.Result.Status.equal (L.Observation.status lifecycle) Archived);
          None)
        else (
          assert (Int.equal current.session.generation 1);
          Some (L.Observation.expected lifecycle))))
;;

type creation_reset =
  | No_reset
  | Before_attach
  | After_lost_attach
  | Archived_before_attach
[@@deriving equal, sexp_of]

let exercise_borrowed env ~endpoint ~credential ~store ~profile ~replace_approval =
  let module Controller = Ochat_desktop_session.Session_controller in
  let module Expected = P.Session_lifecycle.Expected in
  let authority = Profile.authority profile in
  let features =
    [ P.History_budget.feature
    ; P.Session_lifecycle.Observed_attach.feature
    ; P.Session.Upgrade_prompt_request.current_catalog_feature
    ]
  in
  let open_physical profile ~sw ~max_inbound_event_bytes =
    let recheck () = Runtime_profiles.check_current store ~env profile in
    match
      Profile.connect
        profile
        ~sw
        ~env
        ~still_current:live
        ~recheck
        ~notification_capacity:64
        ?max_inbound_event_bytes
        ~features
        ()
    with
    | Ok (Verified opened) -> Ok opened
    | Ok (Mismatch _) ->
      Error
        (P.Error.create
           Permission_denied
           ~message:"The fixture pairing no longer matches the initialized account."
           ~retryable:false
           ())
    | Error _ as failure -> failure
  in
  let with_runtime ?intercept profile ~f =
    let initialized =
      Eio.Switch.run (fun sw ->
        let opened = open_physical profile ~sw ~max_inbound_event_bytes:None |> ok in
        C.Connection.close opened.connection;
        opened.initialized)
    in
    let last_connection = ref None in
    Runtime.with_borrowed_scoped
      ~authority:(Runtime.Authority.of_initialized initialized)
      ~verify:(fun () -> Runtime_profiles.check_current store ~env profile)
      ~connect:(fun ~sw ~max_inbound_event_bytes ->
        Result.bind (open_physical profile ~sw ~max_inbound_event_bytes) ~f:(fun opened ->
          last_connection := Some opened.connection;
          match intercept with
          | None -> Ok opened.connection
          | Some intercept ->
            let wrapped =
              C.Transport.create
                ~request:(function
                  | Protocol_initialize _ ->
                    P.Public.Result.Non_history.of_internal
                      (Protocol_initialize opened.initialized)
                    |> Result.map ~f:(fun result -> P.Public.Result.Non_history result)
                  | command ->
                    intercept command ~forward:(fun () ->
                      C.Connection.request opened.connection command))
                ~next_notification:(fun () ->
                  C.Connection.next_notification opened.connection)
                ~close:(fun () -> C.Connection.close opened.connection)
              |> C.Connection.create
            in
            (match
               C.Session_handle.initialize_with_features
                 wrapped
                 ~implementation_name:"creation-recovery-fixture"
                 ~implementation_version:"1"
                 ~features
             with
             | Ok _ -> Ok wrapped
             | Error _ as failure ->
               C.Connection.close wrapped;
               failure)))
      ~f:(fun runtime ->
        f runtime ~selected_connection:(fun () -> Option.value_exn !last_connection))
  in
  let choose_catalog () =
    Eio.Switch.run (fun sw ->
      let opened = open_physical profile ~sw ~max_inbound_event_bytes:None |> ok in
      Exn.protect
        ~finally:(fun () -> C.Connection.close opened.connection)
        ~f:(fun () ->
          let page = P.Page.Request.create ~limit:8 () |> ok in
          let prompts =
            C.Catalog.prompts_page
              opened.connection
              { page; enabled = Some true; available = Some true }
            |> ok
          in
          let workspaces =
            C.Catalog.workspaces_page
              opened.connection
              { page; kind = None; access = None; available = Some true }
            |> ok
          in
          let prompt =
            List.find_exn prompts.items ~f:(fun row ->
              String.equal row.P.Prompt.name "restart.prompt")
          in
          let workspace =
            List.find_exn workspaces.items ~f:(fun row ->
              String.equal row.P.Workspace.name "restart.workspace")
          in
          prompt, workspace))
  in
  let wait binding =
    let rec wait state =
      match Controller.State.view state with
      | Opening ->
        Controller.Binding.await_after binding (Controller.State.revision state)
        |> Option.value_exn
        |> wait
      | settled -> settled
    in
    Controller.Binding.read binding |> Option.value_exn |> wait
  in
  let with_controller runtime selection ~f =
    let owner =
      Controller.open_session
        ~runtime
        ~clock:(Eio.Stdenv.clock env)
        ~selection
        ~mode:Read_write
        ()
      |> ok
    in
    Exn.protect
      ~finally:(fun () -> Controller.close owner)
      ~f:(fun () ->
        let binding = Controller.bind owner |> ok in
        f owner binding (wait binding))
  in
  save credential "fixture-daemon-conversation";
  let prompt, workspace = choose_catalog () in
  let spec =
    P.Session.Spec.create
      ~execution_host:Daemon
      ~prompt:(Catalog prompt.id)
      ~workspace:(Configured workspace.id)
      ~liveness:Detached
      ~persistence:Durable
      ~start_immediately:false
      ~display_name:"Borrowed fixture"
      ~labels:[]
      ()
    |> ok
  in
  let check_creation_recovery reset =
    let creates = ref 0
    and created = ref None
    and attaches = ref [] in
    let change_session ~archive original =
      change_unopened_session env ~endpoint ~archive original
    in
    let lost () =
      Error
        (P.Error.create
           Interrupted
           ~message:"fixture lost the committed reply"
           ~retryable:true
           ())
    in
    let intercept command ~forward =
      match command with
      | P.Command.Session_create _ ->
        Int.incr creates;
        (match forward () |> ok with
         | P.Public.Result.Session_create reply -> created := Some reply.session.id
         | _ -> failwith "fixture did not observe a successful Create");
        lost ()
      | Session_attach_observed request ->
        let first = List.is_empty !attaches in
        attaches := request.expected :: !attaches;
        if
          first
          && (equal_creation_reset reset No_reset
              || equal_creation_reset reset After_lost_attach)
        then (
          ignore (forward () |> ok : P.Public.Result.t);
          lost ())
        else forward ()
      | _ -> forward ()
    in
    let passed, current =
      with_runtime ~intercept profile ~f:(fun runtime ~selected_connection:_ ->
        let prompt_revision = Option.value_exn prompt.current_revision in
        with_controller
          runtime
          (Create_verified { spec; prompt_revision })
          ~f:(fun owner binding view ->
            (match view with
             | Failed _ -> ()
             | _ -> failwith "fixture did not lose Create reply");
            let pending () =
              Controller.Binding.read binding
              |> Option.value_exn
              |> Controller.State.pending
              |> List.hd_exn
            in
            let await request =
              Controller.Request.await request ~for_binding:binding |> Option.value_exn
            in
            let reconcile original =
              Controller.reconcile owner ~binding original |> ok |> await |> ok
            in
            let original = Option.value_exn !created in
            let current =
              match reset with
              | Before_attach -> change_session ~archive:false original
              | Archived_before_attach -> change_session ~archive:true original
              | No_reset | After_lost_attach -> None
            in
            (match reconcile (pending ()) with
             | Committed (Created_session id) -> assert (P.Id.Session.equal id original)
             | _ -> failwith "fixture lacked the real committed Create receipt");
            let retry () = Controller.retry_attachment owner ~binding |> ok |> await in
            let current =
              match reset with
              | Before_attach | Archived_before_attach -> current
              | No_reset | After_lost_attach ->
                (match retry () with
                 | Uncertain original ->
                   assert (Controller.Pending.is_attachment original)
                 | _ -> failwith "fixture did not lose the first guarded Attach reply");
                let current =
                  if equal_creation_reset reset After_lost_attach
                  then change_session ~archive:false original
                  else None
                in
                (match reconcile (pending ()) with
                 | Committed (Attached_session id) ->
                   assert (P.Id.Session.equal id original)
                 | _ ->
                   failwith "fixture lacked the real committed guarded Attach receipt");
                current
            in
            let outcome = retry () in
            assert (Int.equal !creates 1);
            let expected_dispatches =
              match reset with
              | No_reset -> 2
              | Before_attach | Archived_before_attach -> 0
              | After_lost_attach -> 1
            in
            let matched =
              match reset, outcome with
              | No_reset, Accepted () ->
                (match wait binding with
                 | Ready { mode = Read_write; projection } ->
                   let session =
                     (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session
                   in
                   P.Id.Session.equal session.id original
                   && Int.equal session.generation 0
                 | _ -> false)
              | ( (Before_attach | After_lost_attach | Archived_before_attach)
                , Rejected { code = Conflict; retryable = false; _ } ) ->
                Option.is_some (Controller.creation_requires_selection owner)
              | _ -> false
            in
            let passed =
              matched
              && Int.equal (List.length !attaches) expected_dispatches
              && List.for_all !attaches ~f:(fun expected ->
                Int.equal (Expected.generation expected) 0
                && P.Id.Session.equal
                     (P.Session_ref.session_id (Expected.reference expected))
                     original)
            in
            passed, current))
    in
    Option.iter current ~f:(fun expected ->
      with_runtime profile ~f:(fun runtime ~selected_connection:_ ->
        with_controller runtime (Attach_verified expected) ~f:(fun _ _ -> function
          | Ready { mode = Read_write; projection } ->
            let session =
              (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session
            in
            assert (Int.equal session.generation 1);
            assert (
              P.Id.Session.equal
                session.id
                (P.Session_ref.session_id (Expected.reference expected)))
          | _ ->
            failwith
              "an explicit current Library selection did not reopen the reset session")));
    print_s [%sexp "named Create recovery", (reset : creation_reset), (passed : bool)];
    passed
  in
  assert (
    List.for_all
      (List.map
         [ No_reset; Before_attach; After_lost_attach; Archived_before_attach ]
         ~f:check_creation_recovery)
      ~f:Fn.id);
  let check_confirmed_create_prompt_pin () =
    let module L = P.Session_lifecycle in
    let module Public = P.Public.Result in
    let installed_revision = Option.value_exn prompt.current_revision in
    let reviewed_revision =
      P.Id.Prompt_revision.of_string "prv_reviewed_before_reload" |> ok
    in
    assert (not (P.Id.Prompt_revision.equal reviewed_revision installed_revision));
    let reviewed = ref false in
    let created = ref None in
    let observed_birth = ref false in
    let attempted_attach = ref false in
    let check_installed_pin (session : P.Session.t) =
      assert (Int.equal session.generation 0);
      assert (
        Option.equal
          P.Id.Prompt_revision.equal
          session.prompt_revision
          (Some installed_revision))
    in
    let intercept (command : P.Command.t) ~forward =
      match command with
      | Session_attach _ | Session_attach_observed _ ->
        attempted_attach := true;
        Error (P.Error.invalid_request "fixture blocked an unexpected Attach")
      | _ ->
        let reply = forward () |> ok in
        (match command, reply with
         | Prompt_get _, Public.Non_history result ->
           (match Public.Non_history.value result with
            | Prompt_get row ->
              assert (P.Id.Prompt_definition.equal row.id prompt.id);
              (* The last catalog read still sees the reviewed pin. Create and
                 its retained observation come unchanged from the daemon. *)
              reviewed := true;
              Public.Non_history.of_internal
                (Prompt_get { row with current_revision = Some reviewed_revision })
              |> Result.map ~f:(fun result -> Public.Non_history result)
            | _ -> failwith "missing prompt catalog read before Create")
         | Session_create _, Public.Session_create { session; attachment = None; _ } ->
           assert !reviewed;
           assert (Option.is_none !created);
           check_installed_pin session;
           created
           := Some
                (P.Session_ref.create ~server_id:authority.server ~session_id:session.id);
           Ok reply
         | Session_get { session_id; _ }, Public.Session_get snapshot ->
           let fields = P.Public.Snapshot.fields snapshot in
           let lifecycle = Option.value_exn fields.lifecycle in
           let expected = L.Observation.expected lifecycle in
           let original = Option.value_exn !created in
           check_installed_pin fields.session;
           assert (P.Id.Session.equal (P.Session_ref.session_id original) session_id);
           assert (L.Observation.matches_session lifecycle fields.session);
           assert (P.Session_ref.equal (Expected.reference expected) original);
           assert (L.Revision.equal (Expected.lifecycle_revision expected) L.Revision.zero);
           assert (L.Result.Status.equal (L.Observation.status lifecycle) Active);
           assert (L.Result.Admission.equal (L.Observation.admission lifecycle) Automatic);
           observed_birth := true;
           Ok reply
         | _ -> Ok reply)
    in
    with_runtime ~intercept profile ~f:(fun runtime ~selected_connection:_ ->
      with_controller
        runtime
        (Create_verified { spec; prompt_revision = reviewed_revision })
        ~f:(fun owner _ view ->
          if !attempted_attach
          then failwith "Create dispatched Attach for a different prompt revision";
          match view with
          | Created_unattached (reference, Some { code = Conflict; retryable = false; _ })
            ->
            assert !observed_birth;
            assert (P.Session_ref.equal reference (Option.value_exn !created));
            assert (Option.is_some (Controller.creation_requires_selection owner))
          | _ ->
            failwith "confirmed Create did not require selection after the pin changed"));
    print_endline "confirmed named Create refused Attach for a changed prompt revision"
  in
  check_confirmed_create_prompt_pin ();
  let expected =
    with_runtime profile ~f:(fun runtime ~selected_connection ->
      let prompt_revision = Option.value_exn prompt.current_revision in
      with_controller
        runtime
        (Create_verified { spec; prompt_revision })
        ~f:(fun owner binding -> function
          | Ready { mode = Read_write; projection } ->
            let row =
              (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session
            in
            assert (
              P.Id.Server.equal
                authority.server
                (Runtime.Authority.server_id (Runtime.authority runtime)));
            (match row.observed_state with
             | Stopped -> ()
             | _ -> failwith "Create activated the remote session");
            assert (
              Option.equal
                P.Id.Prompt_revision.equal
                row.prompt_revision
                (Some prompt_revision));
            let observed = Controller.observed_incarnation owner |> Option.value_exn in
            let selected = Controller.Selected.acquire owner ~binding |> ok in
            assert (Controller.Selected.can_review_prompt_upgrade selected);
            let lookup =
              Controller.Selected.read selected (Prompt_upgrade_target prompt.id)
              |> ok
              |> Controller.Request.await ~for_binding:binding
              |> Option.value_exn
              |> ok
            in
            assert (P.Id.Prompt_definition.equal lookup.id prompt.id);
            let ready = Controller.Binding.read binding |> Option.value_exn in
            C.Connection.close (selected_connection ());
            let disconnected =
              Controller.Binding.await_after binding (Controller.State.revision ready)
              |> Option.value_exn
            in
            (match Controller.State.view disconnected with
             | Access_fenced { code = Interrupted; _ } -> ()
             | _ -> failwith "a disconnected named client retained its projection");
            assert (Controller.State.can_reconnect_verified disconnected);
            assert (Option.is_none (Controller.State.session disconnected));
            assert (not (Controller.Selected.is_current selected));
            with_controller
              runtime
              (Attach_verified observed)
              ~f:(fun fresh binding -> function
              | Ready { projection; mode = Read_write } ->
                let original_connection = selected_connection () in
                let row =
                  (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session
                in
                assert (
                  P.Id.Session.equal
                    row.id
                    (P.Session_ref.session_id (Expected.reference observed)));
                assert (Int.equal row.generation (Expected.generation observed));
                Controller.take_receipts fresh ~from:owner |> ok;
                let verify_reselection () =
                  Controller.verify_writer_reselection
                    fresh
                    ~binding
                    ~expected:observed
                    ~require_writer:false
                    ~still_selected:live
                  |> ok
                  |> Controller.Request.await ~for_binding:binding
                  |> Option.value_exn
                  |> ok
                in
                let original =
                  Controller.command_observation fresh ~binding |> Option.value_exn
                in
                let preserved () =
                  let current =
                    Controller.command_observation fresh ~binding |> Option.value_exn
                  in
                  assert (
                    P.Id.Attachment.equal original.attachment.id current.attachment.id);
                  match wait binding with
                  | Ready { projection = current; mode = Read_write } ->
                    assert (phys_equal projection current)
                  | _ -> failwith "the retained writer's live projection changed"
                in
                (match verify_reselection () with
                 | Reuse_writer -> preserved ()
                 | Reattach_writer ->
                   failwith "an unchanged writer required a new attachment");
                save credential "fixture-daemon-reader";
                (match verify_reselection () with
                 | Reattach_writer -> preserved ()
                 | Reuse_writer -> failwith "a reduced grant reused the live writer");
                save credential "fixture-daemon-conversation";
                with_controller
                  runtime
                  (Attach_verified observed)
                  ~f:(fun temporary binding -> function
                  | Ready { mode = Read_write; _ } ->
                    let selected = Controller.Selected.acquire temporary ~binding |> ok in
                    let settlement =
                      Controller.Selected.detach selected ~receipt_binding:binding
                      |> ok
                      |> Controller.Selected.await_detach ~for_binding:binding
                    in
                    (match settlement, wait binding with
                     | Some (Accepted ()), Detached -> ()
                     | _ -> failwith "detach acknowledgement kept a writer in Ready")
                  | _ -> failwith "independent attachment failed");
                (match verify_reselection () with
                 | Reattach_writer -> preserved ()
                 | Reuse_writer ->
                   failwith "a revision-only host advance reused a stale writer");
                let ready = Controller.Binding.read binding |> Option.value_exn in
                C.Connection.close original_connection;
                let disconnected =
                  Controller.Binding.await_after binding (Controller.State.revision ready)
                  |> Option.value_exn
                in
                assert (Controller.State.can_reconnect_verified disconnected);
                save credential "fixture-daemon-changed-kind";
                with_controller runtime (Attach_verified observed) ~f:(fun _ _ -> function
                  | Access_fenced ({ code = Permission_denied; _ } as failure) ->
                    Controller.reject_verified_reconnect fresh failure
                  | _ -> failwith "a new authentication kind reopened the conversation");
                let denied = Controller.Binding.read binding |> Option.value_exn in
                assert (not (Controller.State.can_reconnect_verified denied));
                assert (Option.is_none (Controller.State.session denied))
              | _ -> failwith "explicit reconnect did not verify the original session");
            observed
          | Unattached (_, Some error)
          | Created_unattached (_, Some error)
          | Failed error
          | Access_fenced error -> raise_s [%sexp (error : P.Error.t)]
          | _ -> failwith "borrowed create did not install the negotiated writer"))
  in
  save credential "fixture-daemon-conversation";
  with_runtime profile ~f:(fun runtime ~selected_connection ->
    with_controller runtime (Attach_verified expected) ~f:(fun owner binding -> function
      | Ready { mode = Read_write; _ } ->
        let original =
          Controller.command_observation owner ~binding |> Option.value_exn
        in
        let key = P.Idempotency_key.of_string "retained-writer-detached-by-peer" |> ok in
        let detached =
          C.Connection.request
            (selected_connection ())
            (Session_detach
               { session_id = original.attachment.session_id
               ; attachment_id = original.attachment.id
               ; idempotency_key = key
               })
          |> ok
        in
        (match detached with
         | Non_history result ->
           (match P.Public.Result.Non_history.value result with
            | Session_detach _ -> ()
            | _ -> failwith "the fixture did not acknowledge the external detach")
         | _ -> failwith "the fixture returned an unexpected detach response");
        let request =
          Controller.verify_writer_reselection
            owner
            ~binding
            ~expected
            ~require_writer:false
            ~still_selected:live
          |> ok
        in
        assert (Option.is_none (Controller.Request.await request ~for_binding:binding));
        let fenced = Controller.Binding.read binding |> Option.value_exn in
        (match Controller.State.view fenced with
         | Access_fenced { code = Permission_denied; _ } ->
           assert (Controller.State.can_reconnect_verified fenced)
         | _ -> failwith "a missing writer did not preserve verified reconnect");
        with_controller
          runtime
          (Attach_verified expected)
          ~f:(fun fresh binding -> function
          | Ready { mode = Read_write; _ } ->
            Controller.take_receipts fresh ~from:owner |> ok;
            let current =
              Controller.command_observation fresh ~binding |> Option.value_exn
            in
            assert (
              not (P.Id.Attachment.equal original.attachment.id current.attachment.id))
          | _ -> failwith "the missing writer could not be reopened")
      | _ -> failwith "the old attachment was unavailable before the fixture detach"));
  save credential "fixture-daemon-reader";
  let replacement =
    with_runtime profile ~f:(fun runtime ~selected_connection:_ ->
      let stale =
        Expected.create
          ~reference:(Expected.reference expected)
          ~generation:(Expected.generation expected + 1)
          ~session_revision:(Expected.session_revision expected)
          ~lifecycle_revision:(Expected.lifecycle_revision expected)
        |> ok
      in
      with_controller runtime (Attach_verified stale) ~f:(fun _ _ -> function
        | Unattached (_, Some { code = Conflict; _ }) -> ()
        | _ -> failwith "changed incarnation was not rejected before publication");
      with_controller runtime (Attach_verified_writer expected) ~f:(fun _ _ -> function
        | Unattached (_, Some { code = Permission_denied; _ }) -> ()
        | Access_fenced { code = Permission_denied; _ } -> ()
        | _ ->
          failwith "the explicit edit request admitted an unrequested read-only lease");
      with_controller runtime (Attach_verified expected) ~f:(fun owner binding -> function
        | Ready { mode = Read_only; _ } ->
          let labels = Controller.borrowed_labels owner |> Option.value_exn in
          assert (Option.equal String.equal labels.agent (Some prompt.name));
          assert (Option.equal String.equal labels.workspace (Some workspace.name));
          let replacement = replace_approval () in
          let request = Controller.history_page owner ~binding ~position:Latest |> ok in
          (* The old physical Initialize and subscription are still alive at
             revocation. A read must fence rather than returning its contents. *)
          assert (Option.is_none (Controller.Request.await request ~for_binding:binding));
          (match wait binding with
           | Access_fenced { code = Conflict; _ } -> ()
           | _ -> failwith "the live old projection survived durable revocation");
          let fenced = Controller.Binding.read binding |> Option.value_exn in
          assert (not (Controller.State.can_reconnect_verified fenced));
          replacement
        | Unattached (_, Some error) | Failed error | Access_fenced error ->
          raise_s [%sexp (error : P.Error.t)]
        | _ ->
          failwith "the actual fresh account did not reduce the attachment to read only"))
  in
  with_runtime replacement ~f:(fun runtime ~selected_connection:_ ->
    with_controller runtime (Attach_verified expected) ~f:(fun _ _ -> function
      | Ready { projection; mode = Read_only } ->
        let row = (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session in
        assert (
          P.Id.Session.equal
            row.id
            (P.Session_ref.session_id (Expected.reference expected)))
      | _ -> failwith "closing the retired clients changed the host-owned session"));
  print_endline
    "borrowed guarded Create, explicit verified reconnect, stale selection, fresh \
     read-only mode, live revocation and re-pair passed"
;;

let check_library_observation ~previous ~replacement =
  let still_visible = ref true in
  let updates = ref [] in
  let observer =
    Profile_observation.create
      ~profile:previous
      ~still_visible:(fun () -> !still_visible)
      ~notify:(fun update -> updates := update :: !updates)
  in
  let checked = Profile_observation.checked observer in
  let locked =
    P.Error.create Store_locked ~message:"test lease busy" ~retryable:true ()
  in
  checked (Ok [ previous ]);
  checked (Ok [ previous ]);
  checked (Error locked);
  checked (Error locked);
  still_visible := false;
  checked (Ok [ replacement ]);
  assert (List.length !updates = 2);
  still_visible := true;
  checked (Ok [ previous ]);
  checked (Ok [ replacement ]);
  checked (Ok [ previous ]);
  Profile_observation.failed observer locked;
  (match !updates with
   | [ Changed (Some readback); Current; Unavailable error; Current ] ->
     assert (Profile.same_approval readback replacement |> ok);
     assert (phys_equal error locked)
   | _ -> failwith "the visible Library did not get exact and deduplicated approval state");
  assert (not (Profile_observation.visible observer));
  let fresh =
    Profile_observation.create
      ~profile:replacement
      ~still_visible:live
      ~notify:(fun update -> updates := update :: !updates)
  in
  Profile_observation.failed fresh locked;
  Profile_observation.checked fresh (Ok [ replacement ]);
  match List.hd_exn !updates with
  | Monitoring_failed error -> assert (phys_equal error locked)
  | Current | Changed _ | Unavailable _ ->
    failwith "a failed monitor regained the visible Library's approval"
;;

let publish_after_shared_lease env ~root store pair =
  let module Storage = Private_storage in
  let storage_ok = function
    | Ok value -> value
    | Error error -> raise_s (Storage.Error.sexp_of_t error)
  in
  Eio.Switch.run (fun sw ->
    let name value = Storage.Name.create value |> storage_ok in
    let directory =
      Storage.Directory.open_or_create
        ~sw
        ~anchor:Eio.Path.(Eio.Stdenv.fs env / root)
        ~components:[ name ".ochat"; name "desktop" ]
      |> storage_ok
    in
    let lease =
      Storage.Lock.acquire directory (name "runtime-hosts.lock") ~sw ~mode:Shared
      |> storage_ok
    in
    let admissions = ref 0 in
    let admit () =
      Int.incr admissions;
      true
    in
    let publish ~still_current =
      Runtime_profiles.update store ~env ~still_current ~admit pair
    in
    ignore (publish ~still_current:live |> require_error Store_locked : P.Error.t);
    let wait_until_contended ~still_current =
      let check_count = ref 0 in
      let waited, see_wait = Eio.Promise.create () in
      let outcome =
        Eio.Fiber.fork_promise ~sw (fun () ->
          publish ~still_current:(fun () ->
            Int.incr check_count;
            if Int.equal !check_count 2 then Eio.Promise.resolve see_wait ();
            still_current ()))
      in
      Eio.Promise.await waited;
      assert (Int.equal !admissions 0);
      outcome
    in
    let current = ref true in
    let retired = wait_until_contended ~still_current:(fun () -> !current) in
    current := false;
    ignore (Eio.Promise.await_exn retired |> require_error Interrupted : P.Error.t);
    assert (List.is_empty (Runtime_profiles.load store ~env |> ok));
    let confirmed = wait_until_contended ~still_current:live in
    Storage.Lock.release lease;
    let settlement = Eio.Promise.await_exn confirmed |> ok in
    assert (Int.equal !admissions 1);
    settlement)
;;

let check_http env ~root ~prompt ~sw ~runtime =
  let gate = ref None in
  let admissions = ref 0
  and initializations = ref 0
  and streams = ref 0
  and closes = ref 0 in
  let authenticate (request : Agent_server.Authenticator.Request_identity.t) token =
    incr admissions;
    let header name =
      List.find_map request.headers ~f:(fun (key, value) ->
        if String.Caseless.equal key name then Some value else None)
    in
    (match header "accept", header "ochat-connection-id" with
     | Some "application/json", None -> incr initializations
     | Some "text/event-stream", _ -> incr streams
     | _, Some _ when Option.is_none (header "content-type") -> incr closes
     | _ -> ());
    (match !gate with
     | None -> ()
     | Some (entered, wait) ->
       gate := None;
       Eio.Promise.resolve entered ();
       Eio.Promise.await wait);
    match token with
    | Some "fixture-creation-lifecycle" ->
      Ok
        (Operator_authorization.trusted_local
           (principal
              "pri_named_fixture"
              "synthetic.bearer"
              [ View_session_transcript; Send_messages; Own_sessions; Delete_sessions ]))
    | _ -> authenticate_fixture request token
  in
  let path name = Eio.Path.(Eio.Stdenv.fs env / root / name) in
  save (path "provider.fixture") "synthetic-provider-secret";
  save (path "daemon.fixture") "fixture-daemon-viewer";
  let home = Some root in
  let local_id = verify_local runtime in
  with_http env ~root ~prompt ~authenticate (fun ~server_id:_ port ->
    let endpoint = sprintf "http://127.0.0.1:%d" port in
    let daemon_credential_file = Some (Filename.concat root "daemon.fixture") in
    let descriptor =
      Profile.create_descriptor ~home ~name:"Build host" ~endpoint ~daemon_credential_file
      |> ok
    in
    let probe ?expected ~still_current () =
      Profile.probe descriptor ~sw ~env ?expected ~still_current () |> ok
    in
    let original =
      match probe ~still_current:live () with
      | Verified initialized ->
        assert (P.Principal.has_scope initialized.principal Provider_view);
        assert (not (P.Principal.has_scope initialized.principal Create_sessions));
        assert (not (P.Principal.has_scope initialized.principal View_session_transcript));
        assert (not (P.Id.Server.equal initialized.server_id local_id));
        initialized
      | Mismatch _ -> failwith "unexpected initial pairing mismatch"
    in
    let authority = Profile.Authority.of_initialize original in
    let proposal =
      match probe ~expected:authority ~still_current:live () with
      | Verified confirmed ->
        Profile.confirm descriptor ~authority:(Profile.Authority.of_initialize confirmed)
        |> ok
      | Mismatch _ -> failwith "fresh confirmation did not verify reviewed authority"
    in
    assert (Int.equal !initializations 2 && Int.equal !streams 0 && Int.equal !closes 2);
    let store = Runtime_profiles.create ~home |> ok in
    let other_store = Runtime_profiles.create ~home |> ok in
    let restart_read () = Runtime_profiles.load other_store ~env |> ok in
    let publish store ?(admit = live) update =
      Runtime_profiles.update store ~env ~admit update
    in
    let publication = function
      | Ok (settled : Runtime_profiles.settlement) -> settled.result |> ok
      | Error error -> raise_s [%sexp (error : P.Error.t)]
    in
    let pair = Runtime_profiles.Pair { previous = None; paired = proposal } in
    assert (List.is_empty (restart_read ()));
    ignore
      (publish store ~admit:(fun () -> false) pair |> require_error Interrupted
       : P.Error.t);
    assert (List.is_empty (restart_read ()));
    let settlement = publish_after_shared_lease env ~root store pair in
    ignore (publication (Ok settlement) : Runtime_profiles.publication);
    let metadata = Eio.Path.load (path ".ochat/desktop/runtime-hosts.json") in
    assert (not (String.is_substring metadata ~substring:"fixture-daemon-viewer"));
    assert (not (String.is_substring metadata ~substring:"synthetic-provider-secret"));
    let paired =
      match restart_read () with
      | [ profile ] -> profile
      | _ -> failwith "expected exactly one saved runtime profile"
    in
    assert (Profile.Authority.equal authority (Profile.authority paired));
    let reconnect () =
      Profile.connect
        paired
        ~sw
        ~env
        ~still_current:live
        ~recheck:(fun () -> Runtime_profiles.check_current store ~env paired)
        ~notification_capacity:4
        ~features:[ P.History_budget.feature ]
        ()
      |> ok
    in
    (match reconnect () with
     | Verified opened ->
       Exn.protect
         ~finally:(fun () -> C.Connection.close opened.connection)
         ~f:(fun () ->
           assert (P.Id.Server.equal opened.initialized.server_id authority.server);
           assert (P.Principal.has_scope opened.initialized.principal Provider_view);
           let status =
             C.Provider_login.status opened.connection { profile = None } |> ok
           in
           assert (
             P.Id.Server.equal status.server_id authority.server && status.setup_required);
           assert (
             not
               (P.Principal.has_scope
                  opened.initialized.principal
                  View_session_transcript));
           assert (
             Option.exists (C.Connection.initialization opened.connection) ~f:(fun seen ->
               phys_equal seen opened.initialized)))
     | Mismatch _ -> failwith "same known host did not reconnect");
    List.iter
      [ "fixture-daemon-reader", Runtime_access.Read_only
      ; "fixture-daemon-control", Limited
      ; "fixture-daemon-reader-control", Read_and_control
      ]
      ~f:(fun (credential, expected) ->
        save (path "daemon.fixture") credential;
        match probe ~expected:authority ~still_current:live () with
        | Verified observed ->
          let access = Runtime_access.of_principal observed.principal in
          assert (Runtime_access.equal_session expected access.session);
          assert (
            Bool.equal
              access.provider_view
              (String.equal credential "fixture-daemon-reader"))
        | Mismatch _ -> failwith "the reduced grant changed the account identity");
    List.iter
      [ "fixture-daemon-other"; "fixture-daemon-changed-kind" ]
      ~f:(fun credential ->
        save (path "daemon.fixture") credential;
        match reconnect () with
        | Mismatch (Account_changed { expected; received }) ->
          assert (Profile.Account.equal expected authority.account);
          assert (not (Profile.Account.equal received expected))
        | _ -> failwith "changed principal or authentication kind was accepted");
    let borrowed ~authority ~observe f =
      Runtime.with_borrowed
        ~authority
        ~connect:(fun () ->
          match
            Descriptor.connect_checked
              descriptor
              ~sw
              ~env
              ~notification_capacity:4
              ~features:[ P.History_budget.feature ]
              ()
          with
          | Ok (Connected opened) ->
            observe opened.connection;
            Ok opened.connection
          | Ok (Different_server _) -> failwith "unexpected descriptor identity"
          | Error failure -> Error failure)
        ~f
    in
    let runtime_authority = Runtime.Authority.of_initialized original in
    borrowed ~authority:runtime_authority ~observe:ignore (fun runtime ->
      match Runtime.connect runtime ~max_inbound_event_bytes:None with
      | Error (Authority_changed _) -> ()
      | _ -> failwith "borrowed session accepted a different authentication kind");
    save (path "daemon.fixture") "fixture-daemon-viewer";
    let prior = !initializations in
    borrowed ~authority:runtime_authority ~observe:ignore (fun runtime ->
      match Runtime.connect runtime ~max_inbound_event_bytes:None with
      | Ok (client, accepted) ->
        C.Connection.close client;
        assert (P.Id.Server.equal accepted.server_id authority.server)
      | Error _ -> failwith "qualified same-authority client was rejected");
    assert (Int.equal !initializations (prior + 1));
    let pinned_wrong =
      Descriptor.create
        ~home
        ~name:"Wrong host"
        ~endpoint
        ~daemon_credential_file
        ~expected_server:(Some local_id)
      |> ok
    in
    (match Profile.probe pinned_wrong ~sw ~env ~still_current:live () |> ok with
     | Mismatch (Server_changed { expected; received }) ->
       assert (P.Id.Server.equal expected local_id);
       assert (P.Id.Server.equal received authority.server)
     | _ -> failwith "expected-server mismatch was accepted");
    let entered, mark_entered = Eio.Promise.create () in
    let ready, release = Eio.Promise.create () in
    gate := Some (mark_entered, ready);
    let current = ref true in
    let pending =
      Eio.Fiber.fork_promise ~sw (fun () ->
        Profile.probe descriptor ~sw ~env ~still_current:(fun () -> !current) ())
    in
    Eio.Promise.await entered;
    current := false;
    Eio.Promise.resolve release ();
    ignore (Eio.Promise.await_exn pending |> require_error Interrupted : P.Error.t);
    assert (P.Id.Server.equal local_id (verify_local runtime));
    let entered, mark_entered = Eio.Promise.create () in
    let ready, release = Eio.Promise.create () in
    gate := Some (mark_entered, ready);
    let stale =
      Eio.Fiber.fork_promise ~sw (fun () ->
        Profile.probe
          descriptor
          ~sw
          ~env
          ~still_current:live
          ~recheck:(fun () -> Runtime_profiles.check_current store ~env paired)
          ~expected:authority
          ())
    in
    Eio.Promise.await entered;
    ignore
      (publish other_store (Forget paired) |> publication : Runtime_profiles.publication);
    let now = (publish other_store pair |> publication).paired |> Option.value_exn in
    assert (not (Profile.same_approval paired now |> ok));
    Eio.Promise.resolve release ();
    ignore (Eio.Promise.await_exn stale |> require_error Conflict : P.Error.t);
    let admit_count = !admissions in
    ignore
      (Profile.probe
         descriptor
         ~sw
         ~env
         ~still_current:live
         ~recheck:(fun () -> Runtime_profiles.check_current store ~env paired)
         ()
       |> require_error Conflict
       : P.Error.t);
    assert (Int.equal admit_count !admissions);
    let stale_forget = publish store (Forget paired) |> ok in
    ignore (stale_forget.result |> require_error Conflict : P.Error.t);
    assert (List.length stale_forget.profiles = 1);
    let deliver ~admitted ~still_current ~apply =
      Profile_delivery.reconcile
        (Ok store)
        ~env
        ~allowed:(fun () -> admitted || still_current ())
        ~apply:(fun rows -> apply (ok rows))
    in
    let resolve_at_delivery ~still_current approval =
      let result = ref None in
      deliver
        ~admitted:true
        ~still_current:(fun () -> still_current)
        ~apply:(fun rows ->
          result := Some (Profile_delivery.resolve rows ~still_current approval));
      Option.value_exn !result
    in
    (match resolve_at_delivery ~still_current:true paired with
     | Replaced current -> assert (Profile.same_approval current now |> ok)
     | _ -> failwith "the obsolete Forget delivery did not see the replacement approval");
    (match resolve_at_delivery ~still_current:false paired with
     | Retired -> ()
     | _ -> failwith "an earlier selection can still deliver into a new one");
    let publication_state = Profile_publication.create () in
    let native_done, complete_native = Eio.Promise.create () in
    let readback, release_readback = Eio.Promise.create () in
    let pending =
      Eio.Fiber.fork_promise ~sw (fun () ->
        Runtime_profiles.For_testing.update
          store
          ~env
          ~admit:(fun () -> Profile_publication.admit publication_state)
          ~fault:Before_directory_sync
          ~after_native:(fun () ->
            Eio.Promise.resolve complete_native ();
            Eio.Promise.await readback)
          (Forget now))
    in
    Eio.Promise.await native_done;
    let observed = ref false in
    let busy =
      Runtime_profiles.with_snapshot other_store ~env (fun _ -> observed := true)
    in
    ignore (busy |> require_error Store_locked : P.Error.t);
    assert (not !observed);
    (match Profile_publication.retire publication_state with
     | Await_readback -> ()
     | Cancel_pending -> failwith "an admitted native write lost its owner");
    Eio.Promise.resolve release_readback ();
    let settled = Eio.Promise.await_exn pending |> ok in
    assert (List.is_empty settled.profiles);
    (match settled.result |> ok with
     | { paired = None; durability = Unconfirmed } -> ()
     | _ -> failwith "published native removal did not reconcile after view retirement");
    assert (List.is_empty (restart_read ()));
    (* Window A read back Pair before its mailbox ran. Window B can remove and
       re-approve the same descriptor before A's model receives the result. *)
    let a_receipt = publish store pair |> publication in
    let a_approval = Option.value_exn a_receipt.paired in
    (match resolve_at_delivery ~still_current:true a_approval with
     | Current exact -> assert (Profile.same_approval exact a_approval |> ok)
     | _ -> failwith "unchanged approval did not survive delivery");
    let mailbox, deliver_mailbox = Eio.Promise.create () in
    let current_view = ref true in
    let route_observation = ref None in
    let route_delivery =
      Eio.Fiber.fork_promise ~sw (fun () ->
        Eio.Promise.await mailbox;
        deliver
          ~admitted:false
          ~still_current:(fun () -> !current_view)
          ~apply:(fun rows ->
            route_observation
            := Some (Profile_delivery.resolve rows ~still_current:true a_approval)))
    in
    let receipt_delivery =
      Eio.Fiber.fork_promise ~sw (fun () ->
        Eio.Promise.await mailbox;
        resolve_at_delivery ~still_current:true a_approval)
    in
    ignore
      (publish other_store (Forget a_approval) |> publication
       : Runtime_profiles.publication);
    let b_approval =
      (publish other_store pair |> publication).paired |> Option.value_exn
    in
    current_view := false;
    Eio.Promise.resolve deliver_mailbox ();
    Eio.Promise.await_exn route_delivery;
    assert (Option.is_none !route_observation);
    (match Eio.Promise.await_exn receipt_delivery with
     | Replaced replacement -> assert (Profile.same_approval b_approval replacement |> ok)
     | _ -> failwith "old Pair or Reconnect delivery retained verified authority");
    (match resolve_at_delivery ~still_current:false a_approval with
     | Retired -> ()
     | _ -> failwith "a retired pairing sheet regained its original completion");
    assert (List.length (restart_read ()) = 1);
    check_library_observation ~previous:a_approval ~replacement:b_approval;
    exercise_borrowed
      env
      ~endpoint
      ~credential:(path "daemon.fixture")
      ~store
      ~profile:b_approval
      ~replace_approval:(fun () ->
        ignore
          (publish other_store (Forget b_approval) |> publication
           : Runtime_profiles.publication);
        (publish other_store pair |> publication).paired |> Option.value_exn);
    assert (!admissions > 0));
  print_endline
    "HTTP probe/close, restricted grant, session authentication kind, approval \
     replacement, uncertain publication and UI delivery fences, and Embedded browse \
     passed"
;;

let check_approval_watch () =
  let check ?exception_ ~register ~after_exit () =
    let watch = Approval_watch.create () in
    let failures = ref 0 in
    let on_failure () =
      assert (not (Approval_watch.available watch));
      Int.incr failures
    in
    assert (not (Approval_watch.available watch));
    (match Approval_watch.start watch ~register ~on_failure with
     | () -> assert (Option.is_none exception_)
     | exception exn -> assert (Option.exists exception_ ~f:(phys_equal exn)));
    after_exit watch;
    assert (not (Approval_watch.available watch));
    Approval_watch.start watch ~register:(fun ~on_exit:_ -> assert false) ~on_failure;
    assert (Int.equal !failures 1)
  in
  check ~register:(fun ~on_exit:_ -> Error ()) ~after_exit:(fun _ -> ()) ();
  let cancelled = Eio.Cancel.Cancelled Exit in
  check
    ~exception_:cancelled
    ~register:(fun ~on_exit:_ -> raise cancelled)
    ~after_exit:(fun _ -> ())
    ();
  let exit = ref ignore in
  check
    ~register:(fun ~on_exit ->
      exit := on_exit;
      Ok ())
    ~after_exit:(fun watch ->
      assert (Approval_watch.available watch);
      !exit ();
      !exit ())
    ();
  print_endline "approval watch registration failure and producer exit fence named use"
;;

let verify env =
  check_approval_watch ();
  let root = Support.temporary_root env in
  let path = Eio.Path.(Eio.Stdenv.fs env / root) in
  Exn.protect
    ~finally:(fun () -> Eio.Path.rmtree path)
    ~f:(fun () ->
      Eio.Switch.run (fun sw ->
        Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 25. (fun () ->
          check_insecure env ~sw ~root;
          let prompt = Filename.concat root "runtime.chatmd" in
          save
            Eio.Path.(path / "runtime.chatmd")
            "<developer>Runtime host acceptance.</developer>";
          use_local env ~root ~prompt (fun runtime ->
            check_http env ~root ~prompt ~sw ~runtime;
            Ok ()))))
;;

let serve
      ?post_stream
      ?request_guidance
      ?configure
      ?profile
      ?before_listening
      ?daemon_env
      ?daemon_options
      ?(prompt_source = "<developer>Named runtime acceptance.</developer>")
      ?(control = fun _ -> failwith "invalid fixture control")
      env
      root
  =
  let prompt = Filename.concat root "named-runtime.chatmd" in
  save Eio.Path.(Eio.Stdenv.fs env / prompt) prompt_source;
  with_http
    ?post_stream
    ?request_guidance
    ?configure
    ?profile
    ?before_listening
    ?daemon_env
    ?daemon_options
    env
    ~root
    ~prompt
    ~authenticate:authenticate_fixture
    (fun ~server_id port ->
       printf "http://127.0.0.1:%d %s\n%!" port (P.Id.Server.to_string server_id);
       (* The native driver owns this stdin and closes it before waiting for shutdown. *)
       let reader = Eio.Buf_read.of_flow ~max_size:64 (Eio.Stdenv.stdin env) in
       let rec read () =
         match Eio.Buf_read.line reader with
         | "stop" -> ()
         | command ->
           control command;
           read ()
         | exception End_of_file -> ()
       in
       read ())
;;

let serve_authorized_sources env root ~prepare =
  let working_copy = Filename.concat root "working-copy" in
  let project_sources =
    { Agent_server.Project_source_configuration.local_only with
      external_roots = [ working_copy ]
    }
  in
  let authoring_project_access : Agent_server.Authoring_project_access_configuration.t =
    { read_grants =
        [ { root = working_copy
          ; principal_id = P.Id.Principal.of_string "pri_named_fixture" |> ok
          ; authentication_kind = "synthetic.bearer"
          }
        ]
    ; selections = []
    }
  in
  let configure (config : Agent_server.Config.t) =
    { config with
      server =
        { config.server with
          project_sources = Some project_sources
        ; authoring_project_access = Some authoring_project_access
        }
    }
  in
  let copy = Eio.Path.(Eio.Stdenv.fs env / working_copy) in
  Eio.Path.mkdir ~perm:0o700 copy;
  prepare copy;
  serve ~configure env root
;;

let serve_recovery_notes env root =
  let module Fixture = Runtime_recovery_notes_fixture in
  let written, confirm_written = Eio.Promise.create () in
  serve
    ~post_stream:(Fixture.post_stream ~confirm_written)
    ~request_guidance:true
    ~prompt_source:Fixture.prompt
    ~before_listening:(fun ~sw daemon -> Fixture.prepare ~sw env daemon ~written)
    env
    root
;;

let serve_studio env root =
  serve_authorized_sources env root ~prepare:(fun copy ->
    save Eio.Path.(copy / "review.chatml") "let source = \"Borrowed Studio document\"\n")
;;

let serve_studio_publication env root ~rebind =
  let project_root = Runtime_studio_publication_fixture.prepare env root in
  let configure = Runtime_studio_publication_fixture.configure ~project_root ~rebind in
  serve ~configure env root
;;

let serve_skills env root =
  serve_authorized_sources env root ~prepare:(fun copy ->
    let skill slug description contents =
      let directory = Eio.Path.(copy / slug) in
      Eio.Path.mkdir ~perm:0o700 directory;
      save
        Eio.Path.(directory / "SKILL.md")
        (sprintf "---\nname: %s\ndescription: %s\n---\n%s\n" slug description contents)
    in
    skill
      "repository-review"
      "Review the source"
      "Inspect the checked source and cite the concrete evidence.";
    skill "release-review" "Review packaging" "Confirm the packaging inputs and receipts.";
    save
      Eio.Path.(copy / "AGENTS.md")
      "Project guidance is separate from selected skills.\n")
;;

let serve_prompt_upgrade env root =
  let module Fixture = Runtime_prompt_upgrade_fixture in
  let prompt = Filename.concat root "named-runtime.chatmd" in
  let provider_requested = ref false in
  let witness = ref None in
  with_http
    ~post_stream:(fun ~sw:_ ~inputs:_ ->
      provider_requested := true;
      failwith "prompt upgrade must not dispatch inference")
    ~config:(Fixture.config env ~root ~prompt)
    ~before_listening:(fun ~sw daemon ->
      witness
      := Some
           (Fixture.prepare
              ~sw
              env
              ~root
              ~prompt
              ~provider_requested:(fun () -> !provider_requested)
              daemon))
    env
    ~root
    ~prompt
    ~authenticate:authenticate_fixture
    (fun ~server_id port ->
       printf "http://127.0.0.1:%d %s\n%!" port (P.Id.Server.to_string server_id);
       let reader = Eio.Buf_read.of_flow ~max_size:32 (Eio.Stdenv.stdin env) in
       let witness = Option.value_exn !witness in
       let rec control () =
         match Eio.Buf_read.line reader with
         | "publish-next" ->
           witness.publish_next ();
           control ()
         | "stop" -> witness.verify ()
         | _ -> failwith "invalid fixture control"
         | exception End_of_file -> ()
       in
       control ())
;;

type provider_function_call =
  { name : string
  ; arguments : Jsonaf.t
  }

let serve_conversation
      ?configure
      ?profile
      ?prompt_source
      ?tool_approval
      ?provider_call
      ?hold
      ?(history_receipts = fun _ -> [])
      ?control
      ?before_listening
      ?daemon_env
      ?daemon_options
      env
      root
  =
  let module Res = Openai.Responses in
  let operation = ref 0 in
  let file name = Eio.Path.(Eio.Stdenv.fs env / root / name) in
  let clock = Eio.Stdenv.clock env in
  let post_stream ~sw:_ ~inputs =
    incr operation;
    let operation = !operation in
    let admission = file (sprintf "provider-request-%d" operation) in
    let staging = file (sprintf "provider-request-%d.next" operation) in
    let input = `Array (List.map inputs ~f:Res.Item.jsonaf_of_t) |> Jsonaf.to_string in
    save staging input;
    Eio.Path.rename staging admission;
    let rec wait () =
      if
        Option.value_map
          hold
          ~default:(Option.is_none tool_approval || Int.equal operation 1)
          ~f:(fun hold -> hold operation)
        && not (Eio.Path.is_file (file (sprintf "release-%d" operation)))
      then (
        Eio.Time.sleep clock 0.020;
        wait ())
    in
    Eio.Time.with_timeout_exn clock 120. wait;
    let tool_call =
      match Option.bind provider_call ~f:(fun call -> call ~operation inputs) with
      | Some _ as call -> call
      | None ->
        Option.bind tool_approval ~f:(fun tool -> tool input)
        |> Option.map ~f:(fun marker ->
          { name = "append_to_file"
          ; arguments =
              `Object
                [ "path", `String marker; "content", `String "unexpected execution" ]
          })
    in
    match tool_call with
    | Some { name; arguments } ->
      let item_id = sprintf "permission-item-%d" operation in
      let call_id = sprintf "permission-call-%d" operation in
      if Option.is_some provider_call
      then (
        let staging = file "provider-tool-call.json.next" in
        let witness =
          `Object
            [ "operation", `Number (Int.to_string operation)
            ; "call_id", `String call_id
            ; "name", `String name
            ; "arguments", arguments
            ]
        in
        save staging (Jsonaf.to_string witness);
        Eio.Path.rename staging (file "provider-tool-call.json"));
      let arguments = Jsonaf.to_string arguments in
      let call : Res.Function_call.t =
        { name
        ; arguments = ""
        ; call_id
        ; _type = "function_call"
        ; id = Some item_id
        ; status = Some "in_progress"
        }
      in
      [ Res.Response_stream.Output_item_added
          { item = Function_call call
          ; output_index = 0
          ; type_ = "response.output_item.added"
          }
      ; Function_call_arguments_done
          { arguments
          ; item_id
          ; output_index = 0
          ; type_ = "response.function_call_arguments.done"
          }
      ; Output_item_done
          { item = Function_call { call with arguments; status = Some "completed" }
          ; output_index = 0
          ; type_ = "response.output_item.done"
          }
      ]
      |> Stdlib.List.to_seq
    | None ->
      let texts =
        match history_receipts operation with
        | [] -> [ sprintf "Borrowed host completed operation %d." operation ]
        | receipts -> receipts
      in
      List.concat_mapi texts ~f:(fun output_index text ->
        let id =
          if Int.equal output_index 0
          then sprintf "borrowed-fixture-message-%d" operation
          else sprintf "borrowed-fixture-message-%d-%d" operation output_index
        in
        let message : Res.Output_message.t =
          { role = Assistant
          ; id
          ; status = "completed"
          ; content = [ { annotations = []; text; _type = "output_text" } ]
          ; phase = None
          ; _type = "message"
          }
        in
        let item = Res.Response_stream.Item.Output_message message in
        [ Res.Response_stream.Output_item_added
            { item; output_index; type_ = "response.output_item.added" }
        ; Output_text_delta
            { item_id = id
            ; output_index
            ; content_index = 0
            ; delta = text
            ; type_ = "response.output_text.delta"
            }
        ; Output_item_done { item; output_index; type_ = "response.output_item.done" }
        ])
      |> Stdlib.List.to_seq
  in
  serve
    ~post_stream
    ?configure
    ?profile
    ?prompt_source
    ?control
    ?before_listening
    ?daemon_env
    ?daemon_options
    env
    root
;;

let serve_studio_authoring env root ~upload =
  let module Fixture = Runtime_studio_publication_fixture in
  let project_root = Fixture.prepare_authoring env root in
  let configure =
    Fixture.configure ~joined_authoring:true ~upload ~project_root ~rebind:upload
  in
  let witnesses =
    Runtime_command_center_fixture.create ~root:Eio.Path.(Eio.Stdenv.fs env / root)
  in
  serve_conversation
    ~configure
    ~prompt_source:Fixture.authoring_prompt
    ~hold:(Int.equal 2)
    ~history_receipts:(fun operation ->
      if Int.equal operation 1
      then
        List.init 33 ~f:(fun index ->
          sprintf "Authoring history receipt %02d." (index + 1))
      else [])
    ~before_listening:(fun ~sw:_ -> Runtime_command_center_fixture.observe witnesses)
    ~control:(function
      | "read-terminal" ->
        Runtime_command_center_fixture.write_authoring_terminal
          witnesses
          ~display_name:Fixture.authoring_session
      | _ -> failwith "Invalid authoring fixture witness request")
    env
    root
;;

let serve_command_center ?(library = false) env root =
  let module Fixture = Runtime_command_center_fixture in
  let fixture = Fixture.create ~root:Eio.Path.(Eio.Stdenv.fs env / root) in
  let profile =
    if library
    then { Fixture.profile with approval_timeout_ms = Some 90_000 }
    else Fixture.profile
  in
  let control =
    if library
    then Fixture.library_control fixture ~clock:(Eio.Stdenv.clock env)
    else Fixture.control fixture
  in
  let configure (config : Agent_server.Config.t) =
    if not library
    then config
    else (
      let id = "library.secondary" in
      let path = Filename.concat root id in
      Eio.Path.mkdir ~perm:0o700 Eio.Path.(Eio.Stdenv.fs env / path);
      let workspace : Agent_server.Config.Workspace.t =
        { id
        ; source = Physical path
        ; access = Shared_write
        ; conflict_domain = None
        ; prompt_limits = []
        }
      in
      { config with workspaces = config.workspaces @ [ workspace ] })
  in
  serve_conversation
    ~configure
    ~profile
    ~prompt_source:Fixture.prompt_source
    ~tool_approval:(Fixture.tool_approval fixture)
    ~hold:Fixture.hold
    ~history_receipts:Fixture.history_receipts
    ~before_listening:(fun ~sw:_ -> Fixture.observe fixture)
    ~control
    env
    root
;;

let serve_recovery_chooser env root =
  let configure (config : Agent_server.Config.t) =
    let workspaces =
      List.init 13 ~f:(fun index ->
        let id = sprintf "chooser-%02d" index in
        let directory = Filename.concat root id in
        Eio.Path.mkdir ~perm:0o700 Eio.Path.(Eio.Stdenv.fs env / directory);
        { Agent_server.Config.Workspace.id
        ; source = Physical directory
        ; access = Shared_write
        ; conflict_domain = None
        ; prompt_limits = []
        })
      @ config.workspaces
    in
    let prompts =
      List.map config.prompts ~f:(fun prompt ->
        { prompt with allowed_workspaces = List.map workspaces ~f:(fun row -> row.id) })
    in
    { config with workspaces; prompts }
  in
  serve_conversation ~configure env root
;;

let serve_input_workflow env root =
  let profile : Agent_server.Config.Permission_profile.t =
    { id = "native-input.permission"
    ; tool_default = Ask
    ; approval_timeout_ms = Some 16_000
    ; approval_fallback = Deny
    ; manifest_authorization = Assume_authorized
    }
  in
  let prompt_source =
    {|<developer>Exercise a held permission request in the isolated workspace.</developer>
<tool name="append_to_file"><write path="${workspace}"/></tool>|}
  in
  let issued = String.Hash_set.create () in
  let tool_approval input =
    List.find_map
      [ "Hold this approval workflow.", "denied-marker.txt"
      ; "Expire the held approval.", "expired-marker.txt"
      ]
      ~f:(fun (text, marker) ->
        if String.is_substring input ~substring:text && not (Hash_set.mem issued marker)
        then (
          Hash_set.add issued marker;
          Some marker)
        else None)
  in
  serve_conversation ~profile ~prompt_source ~tool_approval env root
;;

let serve_managed_runs env root =
  let profile : Agent_server.Config.Permission_profile.t =
    { id = "native-run.permission"
    ; tool_default = Ask
    ; approval_timeout_ms = Some 45_000
    ; approval_fallback = Deny
    ; manifest_authorization = Assume_authorized
    }
  in
  let prompt_source =
    {|<developer>Exercise managed runs within the isolated fixture workspace.</developer>
<tool name="append_to_file"><write path="${workspace}"/></tool>
<script id="native_runs" language="chatml" kind="moderator" api="extensibility-v1">
let initial_state = 0
let completed = `Object([
  {key = "kind"; value = `String("finish")},
  {key = "terminal"; value = `Object([{key = "kind"; value = `String("completed")}])},
  {key = "relinquish"; value = `Array([])}])
let on_event ctx state event = match (|state, event|) with
  | (|0, `Turn_end|) -> Task.pure(1)
  | (|1, `Turn_end|) -> Task.map(Run.finish(completed), fun ignored -> 2)
  | _ -> Task.pure(state)
</script>|}
  in
  let issued = ref false in
  let tool_approval input =
    if (not !issued) && String.is_substring input ~substring:"Review the managed run."
    then (
      issued := true;
      Some "never-approved-run.txt")
    else None
  in
  let hold operation = Int.equal operation 2 || Int.equal operation 4 in
  serve_conversation ~profile ~prompt_source ~tool_approval ~hold env root
;;

let serve_fresh_runs env root =
  let module Res = Openai.Responses in
  let fixture = Eio.Path.(Eio.Stdenv.fs env / root) in
  let profile : Agent_server.Config.Permission_profile.t =
    { id = "native-fresh-run.permission"
    ; tool_default = Ask
    ; approval_timeout_ms = Some 95_000
    ; approval_fallback = Deny
    ; manifest_authorization = Assume_authorized
    }
  in
  let prompt_source =
    {|<developer>Exercise an explicitly declared child while the parent remains busy.</developer>
<tool name="researcher" agent="fresh-worker.chatmd" local persistence="optional"/>|}
  in
  save
    Eio.Path.(fixture / "fresh-worker.chatmd")
    {|<developer>The captured child owns its private workspace read.</developer>
<tool name="read_file"><read id="private" path="${workspace}"/></tool>
<script id="native_fresh_worker" language="chatml" kind="moderator" api="extensibility-v1">
type state = [ `Ready | `Reviewing | `Finish_staged ]
let initial_state : state = `Ready
let completed = `Object([
  { key = "kind"; value = `String("finish") },
  { key = "terminal"; value = `Object([{ key = "kind"; value = `String("completed") }]) },
  { key = "relinquish"; value = `Array([]) }])
let on_event ctx state event = match (|state, event|) with
| (|`Ready, `Session_start|) -> Task.map(Run.continue(), fun ignored -> `Reviewing)
| (|`Reviewing, `Turn_end|) -> Task.map(Run.finish(completed), fun ignored -> `Finish_staged)
| _ -> Task.pure(state)
</script>|};
  save Eio.Path.(fixture / "fresh-worker-value.txt") "OCHAT-FRESH-NATIVE-VALUE\n";
  let provider_call ~operation inputs =
    if Int.equal operation 3
    then (
      let child_input =
        List.exists inputs ~f:(function
          | Res.Item.Input_message { role = Developer; content; _ } ->
            List.exists content ~f:(function
              | Text { text; _ } ->
                String.equal text "The captured child owns its private workspace read."
              | Image _ -> false)
          | _ -> false)
      in
      if not child_input then failwith "The isolated Fresh Run child input was not found";
      Some
        { name = "read_file"
        ; arguments =
            `Object
              [ "root", `String "private"; "file", `String "fresh-worker-value.txt" ]
        })
    else None
  in
  (* Keep the parent held. Offer the child's read only after its writable attachment. *)
  let hold operation = Int.equal operation 2 || Int.equal operation 3 in
  serve_conversation ~profile ~prompt_source ~provider_call ~hold env root
;;

let serve_schedules env root =
  let module Fixture = Runtime_schedules_fixture in
  let clocked, advance = Fixture.clock env in
  let prompt = Filename.concat root "named-runtime.chatmd" in
  save Eio.Path.(env#fs / prompt) Fixture.prompt;
  save Eio.Path.(env#fs / root / "worker.chatmd") Fixture.worker_prompt;
  let controller = ref None in
  with_http
    env
    ~daemon_env:clocked
    ~root
    ~prompt
    ~authenticate:authenticate_fixture
    ~before_listening:(fun ~sw daemon ->
      controller := Some (Fixture.prepare env ~sw daemon))
    (fun ~server_id:_ _ -> ());
  let controller = Option.value_exn !controller in
  save
    Eio.Path.(env#fs / root / "schedule-controller-id")
    (P.Id.Session.to_string controller);
  let configure = Fixture.configure env root controller in
  let control command =
    match String.chop_prefix command ~prefix:"advance " with
    | Some instant -> advance instant
    | None -> failwith "invalid schedule fixture control"
  in
  serve_conversation
    ~configure
    ~control
    ~prompt_source:Fixture.prompt
    ~hold:(fun _ -> false)
    ~daemon_env:clocked
    ~daemon_options:Fixture.daemon_options
    env
    root
;;

(* Acts as another store owner while the packaged app keeps its original live
   client. Readback uses the normal verified daemon path before the new Pair. *)
let repair_approval env home name =
  let store = Runtime_profiles.create ~home:(Some home) |> ok in
  let old =
    Runtime_profiles.load store ~env
    |> ok
    |> List.find_exn ~f:(fun profile -> String.equal (Profile.name profile) name)
  in
  let descriptor = Profile.descriptor old in
  let expected = Profile.authority old in
  let recheck () = Runtime_profiles.check_current store ~env old in
  let proposal =
    Eio.Switch.run (fun sw ->
      match
        Profile.probe descriptor ~sw ~env ~expected ~still_current:live ~recheck () |> ok
      with
      | Verified initialized ->
        Profile.confirm
          descriptor
          ~authority:(Profile.Authority.of_initialize initialized)
        |> ok
      | Mismatch _ -> failwith "external fixture did not verify the original host")
  in
  let write update =
    (Runtime_profiles.update store ~env ~admit:live update |> ok).result |> ok
  in
  ignore (write (Forget old) : Runtime_profiles.publication);
  let fresh =
    (write (Pair { previous = None; paired = proposal })).paired |> Option.value_exn
  in
  assert (not (Profile.same_approval old fresh |> ok));
  printf "approved replacement verified de novo\n%!"
;;

let () =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    match Array.to_list (Sys.get_argv ()) with
    | [ _ ] -> verify env
    | [ _; "--serve"; root ] when Filename.is_absolute root -> serve env root
    | [ _; "--serve-recovery-notes"; root ] when Filename.is_absolute root ->
      serve_recovery_notes env root
    | [ _; "--serve-studio"; root ] when Filename.is_absolute root ->
      serve_studio env root
    | [ _; "--serve-studio-publication"; root ] when Filename.is_absolute root ->
      serve_studio_publication env root ~rebind:true
    | [ _; "--serve-studio-publication-denied-rebind"; root ]
      when Filename.is_absolute root -> serve_studio_publication env root ~rebind:false
    | [ _; "--serve-studio-authoring"; root ] when Filename.is_absolute root ->
      serve_studio_authoring env root ~upload:true
    | [ _; "--serve-studio-authoring-denied-upload"; root ] when Filename.is_absolute root
      -> serve_studio_authoring env root ~upload:false
    | [ _; "--serve-skills"; root ] when Filename.is_absolute root ->
      serve_skills env root
    | [ _; "--serve-conversation"; root ] when Filename.is_absolute root ->
      serve_conversation env root
    | [ _; "--serve-command-center"; root ] when Filename.is_absolute root ->
      serve_command_center env root
    | [ _; "--serve-library-all-hosts"; root ] when Filename.is_absolute root ->
      serve_command_center ~library:true env root
    | [ _; "--serve-recovery-chooser"; root ] when Filename.is_absolute root ->
      serve_recovery_chooser env root
    | [ _; "--serve-input-workflow"; root ] when Filename.is_absolute root ->
      serve_input_workflow env root
    | [ _; "--serve-goals"; root; definition ]
      when Filename.is_absolute root && Filename.is_absolute definition ->
      let prompt_source = Eio.Path.load Eio.Path.(Eio.Stdenv.fs env / definition) in
      serve_conversation ~prompt_source ~hold:(fun _ -> false) env root
    | [ _; "--serve-managed-runs"; root ] when Filename.is_absolute root ->
      serve_managed_runs env root
    | [ _; "--serve-fresh-runs"; root ] when Filename.is_absolute root ->
      serve_fresh_runs env root
    | [ _; "--serve-schedules"; root ] when Filename.is_absolute root ->
      serve_schedules env root
    | [ _; "--serve-prompt-upgrade"; root ] when Filename.is_absolute root ->
      serve_prompt_upgrade env root
    | [ _; "--repair-approval"; home; name ] when Filename.is_absolute home ->
      repair_approval env home name
    | _ -> failwith "invalid runtime fixture invocation")
;;
