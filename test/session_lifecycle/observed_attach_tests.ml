open! Core
open Agent_server_test_support
module P = Agent_protocol
module C = Agent_client
module L = P.Session_lifecycle
module A = L.Observed_attach
module R = Agent_server.Session_registry

let key value = P.Idempotency_key.of_string value |> protocol_ok

let inspect connection session_id =
  C.Admin.get_session connection session_id |> protocol_ok |> P.Public.Snapshot.fields
;;

let expected (snapshot : P.Public.Snapshot.Fields.t) =
  snapshot.lifecycle |> Option.value_exn |> L.Observation.expected
;;

let require_error code = function
  | Error (error : P.Error.t) -> [%test_eq: P.Error.code] code error.code
  | Ok _ -> failwith "guarded attachment unexpectedly succeeded"
;;

let initialize_guarded connection features =
  C.Session_handle.initialize_with_features
    connection
    ~implementation_name:"observed-attach-test"
    ~implementation_version:"dev"
    ~features
  |> protocol_ok
  |> ignore;
  C.Connection.initialization connection |> Option.value_exn
;;

let check_regressing_reply initialized response request =
  let transport =
    C.Transport.create
      ~request:(function
        | Protocol_initialize _ ->
          Ok
            (P.Public.Result.Non_history
               (P.Public.Result.Non_history.of_internal (Protocol_initialize initialized)
                |> protocol_ok))
        | Session_attach_observed _ -> Ok (Session_attach_observed response)
        | _ -> failwith "unexpected malformed-peer test request")
      ~next_notification:(fun () -> None)
      ~close:ignore
  in
  let connection = C.Connection.create transport in
  let initialized_as =
    initialize_guarded connection [ A.feature; P.History_budget.feature ]
  in
  require_error
    Invalid_request
    (C.Connection.attach_observed_session connection ~initialized_as request);
  C.Connection.close connection
;;

let start_daemon sw env ~root ~configuration ~post_stream =
  Agent_server.Daemon.start
    ~options:
      { Agent_server.Daemon.default_options with
        inference_policy = inference_policy ~default_model:"fixture-model" ~post_stream
      }
    ~sw
    ~env
    ~config:configuration
    ~tool_dir:root
    ~home:root
    ~process_start_identity:None
    ()
  |> protocol_ok
;;

let prepare_cold_selection ~env ~root ~configuration =
  let session_id, stale_lifecycle, stale_generation, older_projection =
    Eio.Switch.run (fun sw ->
      let daemon =
        start_daemon sw env ~root ~configuration ~post_stream:(fun ~sw:_ ~inputs:_ ->
          failwith "setting up the retained observation unexpectedly invoked the provider")
      in
      let client = connection daemon (principal ()) in
      initialize client;
      let session, attachment = create_session ~key:"selected-original" client in
      let original = inspect client session.id in
      C.Connection.request_without_history
        client
        (Session_delete
           { session_id = session.id
           ; attachment_id = attachment.id
           ; expected_revision = original.revision
           ; policy = Archive
           ; confirmation = P.Id.Session.to_string session.id
           ; idempotency_key = key "selected-archive"
           })
      |> protocol_ok
      |> ignore;
      let lifecycle_request name =
        L.Request.create
          ~expected:(expected (inspect client session.id))
          ~idempotency_key:(key name)
      in
      C.Admin.restore_session client (lifecycle_request "selected-restore")
      |> protocol_ok
      |> ignore;
      C.Admin.resume_session client (lifecycle_request "selected-resume")
      |> protocol_ok
      |> ignore;
      let attached =
        C.Connection.attach_session
          client
          { session_id = session.id
          ; requested_mode = Read_write
          ; subscribe = false
          ; after_sequence = None
          ; history_budget = None
          ; reclaim_token = None
          ; idempotency_key = key "legacy-before-reset"
          }
        |> protocol_ok
      in
      let before_reset = inspect client session.id in
      let review =
        C.Admin.list_sessions_page
          client
          { organization = P.Session_organization.Query.default
          ; page = P.Page.Request.create ~limit:2 () |> protocol_ok
          ; desired_state = None
          ; prompt_id = None
          ; workspace_id = None
          ; owner_principal_id = None
          ; creator_principal_id = None
          ; active_owner_principal_id = None
          ; labels = []
          ; sort = P.Session_catalog_query.Sort.default
          ; archive = Active
          }
        |> protocol_ok
      in
      let reviewed_row =
        List.find_exn review.items ~f:(fun row ->
          P.Id.Session.equal row.P.Session_catalog.session.id session.id)
      in
      let reviewed =
        P.Session_catalog.lifecycle_expected
          reviewed_row
          ~server_id:
            (P.Session_ref.server_id (L.Expected.reference (expected before_reset)))
        |> protocol_ok
      in
      assert (L.Expected.equal (expected before_reset) reviewed);
      let data_root =
        Agent_store.Data_root.open_existing ~env ~path:(Filename.concat root "data")
        |> Result.map_error ~f:Agent_store.Store_error.to_protocol_error
        |> protocol_ok
      in
      let project_file directory name = Eio.Path.(Eio.Stdenv.fs env / directory / name) in
      let older_projection =
        [ project_file
            (Agent_store.Data_root.session_path data_root session.id)
            "metadata.sexp"
        ; project_file (Agent_store.Data_root.indexes_path data_root) "sessions.snapshot"
        ]
        |> List.map ~f:(fun path -> path, Eio.Path.load path)
      in
      C.Connection.request_without_history
        client
        (Session_reset
           { session_id = session.id
           ; attachment_id = attached.attachment.id
           ; expected_revision = before_reset.revision
           ; keep_history = true
           ; keep_tasks = true
           ; keep_cache = true
           ; keep_workspace = true
           ; keep_grants = true
           ; keep_labels = true
           ; idempotency_key = key "selected-reset"
           })
      |> protocol_ok
      |> ignore;
      assert (
        (inspect client session.id).session.generation > before_reset.session.generation);
      C.Connection.close client;
      Agent_server.Daemon.shutdown daemon |> protocol_ok;
      session.id, expected original, reviewed, older_projection)
  in
  (* Model a crash after durability of Reset, before its canonical projection
     update. The old projection bytes were emitted by this same real daemon. *)
  List.iter older_projection ~f:(fun (path, bytes) ->
    Eio.Path.save ~create:(`Or_truncate 0o600) path bytes);
  session_id, stale_lifecycle, stale_generation
;;

let hold_turn env client (session : P.Session.t) (attachment : P.Session.Attachment.t) =
  let clock = Eio.Stdenv.clock env in
  let rec await_idle () =
    if not (observed_idle (inspect client session.id).session.observed_state)
    then (
      Eio.Time.sleep clock 0.01;
      await_idle ())
  in
  with_stage_timeout ~clock ~seconds:10. ~stage:"second session start" await_idle;
  let before_message = expected (inspect client session.id) in
  let admitted =
    C.Connection.request_without_history
      client
      (Session_send_message
         { session_id = session.id
         ; attachment_id = attachment.id
         ; content =
             { kind = Plain_text; text = "Hold exact unrelated work."; attachments = [] }
         ; timing = Safe_boundary
         ; idempotency_key = key "unrelated-turn"
         })
    |> protocol_ok
  in
  match admitted with
  | Session_send_message { operation_id = Some id; _ } -> id, before_message
  | _ -> failwith "the unrelated turn was not admitted"
;;

let%expect_test "observed attach fences a changed cold and loaded incarnation" =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    let root = temporary_root env in
    let fs = Eio.Stdenv.fs env in
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true Eio.Path.(fs / root))
      ~f:(fun () ->
        let workspace = Filename.concat root "workspace" in
        Eio.Path.mkdir ~perm:0o700 Eio.Path.(fs / workspace);
        let prompt = Filename.concat root "root.chatmd" in
        Eio.Path.save
          ~create:(`Exclusive 0o600)
          Eio.Path.(fs / prompt)
          "<developer>Guarded attachment fixture.</developer>";
        let configuration = config root workspace prompt in
        let session_id, stale, previous_generation =
          prepare_cold_selection ~env ~root ~configuration
        in
        Eio.Switch.run (fun sw ->
          let entered, enter = Eio.Promise.create () in
          let daemon =
            start_daemon sw env ~root ~configuration ~post_stream:(fun ~sw:_ ~inputs:_ ->
              Eio.Promise.resolve enter ();
              Eio.Fiber.await_cancel ())
          in
          let registry = Agent_server.Daemon.registry daemon in
          let account = principal () in
          let owner = connection daemon account in
          initialize owner;
          let unrelated, attachment =
            create_session ~start_immediately:true ~key:"unrelated-create" owner
          in
          let operation_id, before_message = hold_turn env owner unrelated attachment in
          with_stage_timeout
            ~clock:(Eio.Stdenv.clock env)
            ~seconds:10.
            ~stage:"unrelated provider entry"
            (fun () -> Eio.Promise.await entered);
          let client = connection daemon account in
          let features = [ A.feature; P.History_budget.feature ] in
          let initialized_as = initialize_guarded client features in
          List.iter features ~f:(fun feature ->
            assert (List.mem initialized_as.enabled_features feature ~equal:String.equal));
          let history_budget =
            P.History_budget.create ~max_entries:6 ~max_bytes:65536 |> protocol_ok
          in
          let request expected key_text =
            A.create
              ~expected
              ~mode:Read_write
              ~history_budget
              ~idempotency_key:(key key_text)
          in
          let attach = C.Connection.attach_observed_session client ~initialized_as in
          let stale_request = request stale "stale-cold" in
          let current = inspect client session_id in
          let stored_projection =
            Agent_store.Session_index.find_checked
              (Agent_store.Session_store.session_index (Agent_server.Daemon.store daemon))
              session_id
            |> Result.map_error ~f:Agent_store.Store_error.to_protocol_error
            |> protocol_ok
            |> Option.value_exn
          in
          [%test_eq: int]
            (L.Expected.generation previous_generation)
            stored_projection.session.generation;
          assert (current.session.generation > stored_projection.session.generation);
          assert (Option.is_none (R.find registry session_id));
          let unnegotiated = connection daemon account in
          let without_history = initialize_guarded unnegotiated [ A.feature ] in
          assert (
            not (List.mem without_history.enabled_features A.feature ~equal:String.equal));
          require_error
            Incompatible_protocol
            (C.Connection.request unnegotiated (Session_attach_observed stale_request));
          C.Connection.close unnegotiated;
          let outsider =
            connection
              daemon
              (principal_with_scopes
                 "pri_observed_outsider"
                 (P.Scope.Set.of_list [ View_session_transcript; Send_messages ]))
          in
          let outsider_as = initialize_guarded outsider features in
          require_error
            Permission_denied
            (C.Connection.attach_observed_session
               outsider
               ~initialized_as:outsider_as
               stale_request);
          C.Connection.close outsider;
          require_error Conflict (attach stale_request);
          require_error Conflict (attach stale_request);
          require_error
            Conflict
            (attach (request previous_generation "stale-cold-generation"));
          assert (Option.is_none (R.find registry session_id));
          [%test_eq: int64] current.revision (inspect client session_id).revision;
          let original = request (expected current) "observed-attach" in
          let handle =
            C.Session_handle.attach_observed
              ~sw
              ~clock:(Eio.Stdenv.clock env)
              ~connection:client
              ~initialized_as
              ~request:original
              ()
            |> protocol_ok
          in
          let a = C.Session_handle.attachment handle in
          let replay = attach original |> protocol_ok in
          [%test_eq: P.Id.Attachment.t] a.id replay.attachment.id;
          [%test_eq: P.Session.attachment_mode] Read_write a.mode;
          assert (Option.is_none a.owner_lease && Option.is_none replay.reclaim_token);
          require_error Idempotency_conflict (attach (request stale "observed-attach"));
          let fresh = inspect client session_id in
          let stale_client = connection daemon account in
          let stale_as = initialize_guarded stale_client features in
          let stale_attach =
            C.Connection.attach_observed_session stale_client ~initialized_as:stale_as
          in
          require_error Conflict (stale_attach (request stale "stale-loaded"));
          require_error Permission_denied (stale_attach original);
          let original_command = P.Command.Session_attach_observed original in
          (match
             C.Connection.request_without_history
               stale_client
               (Command_receipt
                  { method_name = P.Command.method_name original_command
                  ; original_params = P.Command.params original_command
                  })
             |> protocol_ok
           with
           | Command_receipt (Committed (Attached_session id)) ->
             [%test_eq: P.Id.Session.t] session_id id
           | _ -> failwith "replacement connection could not read the original receipt");
          [%test_eq: int64] fresh.revision (inspect client session_id).revision;
          let original_expected = expected fresh in
          let revision_ahead =
            L.Expected.create
              ~reference:(L.Expected.reference original_expected)
              ~generation:(L.Expected.generation original_expected)
              ~lifecycle_revision:(L.Expected.lifecycle_revision original_expected)
              ~session_revision:(Int64.succ fresh.revision)
            |> protocol_ok
          in
          let future_request = request revision_ahead "future-loaded-floor" in
          require_error Conflict (stale_attach future_request);
          [%test_eq: int64] fresh.revision (inspect client session_id).revision;
          let exact_loaded =
            stale_attach (request original_expected "exact-loaded-delta") |> protocol_ok
          in
          let fields =
            match exact_loaded.replay with
            | Bounded_snapshot { snapshot; _ } -> P.Public.Snapshot.fields snapshot
            | _ -> failwith "observed attach omitted its bounded snapshot"
          in
          [%test_eq: int64] (Int64.succ fresh.revision) fields.revision;
          [%test_eq: int] fresh.session.generation fields.session.generation;
          check_regressing_reply stale_as exact_loaded future_request;
          C.Connection.close stale_client;
          C.Session_handle.close handle;
          C.Connection.close client;
          let reading = connection daemon account in
          let reading_as = initialize_guarded reading features in
          let after_message =
            C.Connection.attach_observed_session
              reading
              ~initialized_as:reading_as
              (request before_message "after-harmless-append")
            |> protocol_ok
          in
          (match after_message.replay with
           | Bounded_snapshot { snapshot; _ } ->
             let fields = P.Public.Snapshot.fields snapshot in
             assert (
               Int64.(fields.revision > L.Expected.session_revision before_message + 1L))
           | _ -> failwith "observed attach omitted its bounded snapshot");
          C.Connection.close reading;
          let active =
            (inspect owner unrelated.id).session.active_operation |> Option.value_exn
          in
          [%test_eq: P.Id.Operation.t] operation_id active.id;
          C.Connection.request_without_history
            owner
            (Session_cancel_operation
               { session_id = unrelated.id
               ; attachment_id = attachment.id
               ; operation_id
               ; idempotency_key = key "unrelated-explicit-cancel"
               })
          |> protocol_ok
          |> ignore;
          C.Connection.close owner;
          Agent_server.Daemon.shutdown daemon |> protocol_ok)));
  print_endline
    "cold and loaded guards rejected stale selection, replay retained its exact \
     subscription, unrelated work survived";
  [%expect
    {| cold and loaded guards rejected stale selection, replay retained its exact subscription, unrelated work survived |}]
;;
