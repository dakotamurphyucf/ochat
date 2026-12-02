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

let with_http env ~root ~prompt ~authenticate f =
  Eio.Switch.run (fun sw ->
    let options =
      { Daemon.default_options with
        provider_operator_factory = Some provider_fixture
      ; inference_policy =
          Support.inference_policy
            ~default_model:"synthetic"
            ~post_stream:(fun ~sw:_ ~inputs:_ -> failwith "unexpected provider network")
      }
    in
    let daemon =
      Daemon.start
        ~sw
        ~env
        ~config:(Support.config root root prompt)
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
    authenticate_fixture request token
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
    ignore (publish store pair |> publication : Runtime_profiles.publication);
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
    assert (!admissions > 0));
  print_endline
    "HTTP probe/close, restricted grant, session authentication kind, approval \
     replacement, uncertain publication and UI delivery fences, and Embedded browse \
     passed"
;;

let verify env =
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

let serve env root =
  let prompt = Filename.concat root "named-runtime.chatmd" in
  save
    Eio.Path.(Eio.Stdenv.fs env / prompt)
    "<developer>Named runtime acceptance.</developer>";
  with_http env ~root ~prompt ~authenticate:authenticate_fixture (fun ~server_id port ->
    printf "http://127.0.0.1:%d %s\n%!" port (P.Id.Server.to_string server_id);
    (* The native driver owns this stdin and closes it before waiting for shutdown. *)
    let reader = Eio.Buf_read.of_flow ~max_size:32 (Eio.Stdenv.stdin env) in
    match Eio.Buf_read.line reader with
    | "stop" -> ()
    | _ -> failwith "invalid fixture control"
    | exception End_of_file -> ())
;;

let () =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    match Array.to_list (Sys.get_argv ()) with
    | [ _ ] -> verify env
    | [ _; "--serve"; root ] when Filename.is_absolute root -> serve env root
    | _ -> failwith "expected --serve ABSOLUTE_FIXTURE_DIRECTORY or no arguments")
;;
