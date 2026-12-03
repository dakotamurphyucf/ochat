open! Core
open Agent_server_test_support
module P = Agent_protocol
module W = P.Recovery_note_shared_read
module A = Agent_session.Session_actor
module C = Recovery_notes.Catalog
module D = Agent_server.Daemon
module R = Agent_server.Session_registry
module Dispatcher = Agent_server.Dispatcher
module Context = Agent_server.Connection_context
module Connection = Agent_client.Connection
module H = Agent_client.Session_handle
module F = Recovery_note_provider_scenario
module Shares = Agent_server.Session_factory.Recovery_note_shares
module Share = Agent_session.Recovery_note_share

let key name = P.Idempotency_key.of_string name |> protocol_ok
let note_body = "Original private β\r\nCombining x́ and 👨‍👩‍👧‍👦"

let equal_denial error =
  [%test_eq: bool]
    (Document_schema.Json.equal
       (P.Error.to_json error)
       (P.Error.to_json (W.unavailable ())))
    true
;;

let require_denied = function
  | Ok _ -> failwith "expected the shared note to be unavailable"
  | Error error -> equal_denial error
;;

let prepare dispatcher context request =
  P.Envelope.request
    ~id:(P.Envelope.Request_id.of_json (`String "shared-note-held-output") |> protocol_ok)
    ~method_:W.method_name
    ~params:(W.Request.to_json request)
    ()
  |> Dispatcher.dispatch_output dispatcher ~context
  |> protocol_ok
  |> Option.value_exn
;;

let released output =
  match Dispatcher.Output.materialize output with
  | P.Envelope.Response { outcome = Ok json; _ } -> W.Reply.of_json json
  | Response { outcome = Error error; _ } -> Error error
  | Request _ | Notification _ -> failwith "expected a shared note response"
;;

let run env environment =
  let auth ~sw:_ _ = Openai.Responses_driver.Auth.bearer "shared-note-operator-fixture" in
  F.with_fixture
    env
    environment
    ~auth
    ~max_sessions:3
    (fun ~sw ~provider ~daemon ~proof ~client ->
       let registry = D.registry daemon in
       let dispatcher = D.dispatcher daemon in
       let factory = D.factory daemon in
       let server_id = Agent_store.Session_store.server_id (D.store daemon) in
       let reference handle =
         P.Session_ref.create ~server_id ~session_id:(H.session_id handle)
       in
       let entry handle = R.find registry (H.session_id handle) |> Option.value_exn in
       let state handle = A.state (entry handle).actor |> protocol_ok in
       let attach handle (state : Agent_session.Session_state.t) =
         W.Share.Source.create
           (reference handle)
           ~attachment_id:(H.attachment handle).id
           ~expected_generation:state.identity.generation
         |> protocol_ok
       in
       let selection_live = ref true in
       let retire_on_reply = ref false in
       let authority_live = ref true in
       let context =
         Context.create_authenticated
           ~actor:
             (Operator_authorization.restrict proof ~is_current:(fun () ->
                !authority_live))
           ~connection_id:"shared-note-recipient"
           ~transport:In_memory
           ~publish_notification:ignore
           ~max_attachments:4
       in
       let recipient_connection =
         Agent_client.Transport.create
           ~request:(fun command ->
             let result = Dispatcher.dispatch_command dispatcher ~context command in
             (match command, result with
              | Recovery_note_shared_read _, Ok _ when !retire_on_reply ->
                selection_live := false
              | _ -> ());
             result)
           ~next_notification:(fun () -> None)
           ~close:(fun () -> D.close_connection daemon context)
         |> Connection.create
       in
       Exn.protect
         ~finally:(fun () -> Connection.close recipient_connection)
         ~f:(fun () ->
           ignore
             (H.initialize_with_features
                recipient_connection
                ~implementation_name:"shared-note-recipient"
                ~implementation_version:"dev"
                ~features:[ W.feature ]
              |> protocol_ok
              : P.Initialize.Response.t);
           let initialized =
             Connection.initialization recipient_connection |> Option.value_exn
           in
           let source = F.open_session sw env client ~mode:Owner_read_write in
           let recipient =
             F.open_session sw env recipient_connection ~mode:Owner_read_write
           in
           let other = F.open_session sw env recipient_connection ~mode:Read_only in
           let source_entry = entry source in
           let access =
             Agent_session.Recovery_note_access.operator
               proof
               ~owner:(reference source)
               ~generation:(state source).identity.generation
               ~attachment_id:(Some (H.attachment source).id)
               ~authorize:(fun _ ->
                 Agent_server.Session_factory.check_registered_owner
                   factory
                   source_entry
                   ~session:(reference source))
           in
           let mutate label operation =
             A.mutate_recovery_note_operator
               source_entry.actor
               ~access
               ~key:(key label)
               operation
             |> protocol_ok
           in
           let note =
             mutate
               "operator-note-create"
               (Create
                  { expected_catalog_revision =
                      C.Catalog_revision.of_int64 0L |> protocol_ok
                  ; path = C.Note_path.of_string "handoff/operator" |> protocol_ok
                  ; content = C.Content.of_string note_body |> protocol_ok
                  })
           in
           let revision () =
             Shares.management_revision factory ~source:source_entry ~access
             |> protocol_ok
           in
           let later ms = P.Timestamp.add_ms (P.Timestamp.now ()) ms |> protocol_ok in
           let grant (note : C.Receipt.t) label expires_at =
             Shares.create
               factory
               ~source:source_entry
               ~access
               ~recipient:(reference recipient)
               ~key:(key label)
               { expected_revision = revision ()
               ; expected_catalog_revision = note.catalog_revision
               ; selection = note.selection
               ; expires_at
               }
             |> protocol_ok
             |> Share.Receipt.reference
           in
           let request handle reference =
             W.Request.{ recipient = attach handle (state handle); reference }
           in
           let read request = released (prepare dispatcher context request) in
           let hold request =
             let output = prepare dispatcher context request in
             [%test_eq: bool] (Dispatcher.Output.requires_check output) true;
             output
           in
           let shared = grant note "operator-share" (later 60_000) in
           let request_shared = request recipient shared in
           let current = read request_shared |> protocol_ok in
           [%test_eq: string] current.text note_body;
           require_denied (read (request other shared));
           let guard =
             Connection.Selection_guard.create
               ~initialized_as:initialized
               ~still_selected:(fun () -> !selection_live)
           in
           let selected =
             Connection.Selected_session.create
               recipient_connection
               ~guard
               ~mode:Owner_read_write
               ~session:(reference recipient)
               ~attachment_id:(H.attachment recipient).id
             |> Agent_client.Recovery_windows.Selected.create
           in
           retire_on_reply := true;
           (match
              Agent_client.Recovery_windows.Selected.read_shared_note
                selected
                request_shared
            with
            | Error { code = Interrupted; _ } -> ()
            | Ok _ | Error _ ->
              failwith "retired selected client published a pending read");
           [%test_eq: bool] !selection_live false;
           retire_on_reply := false;
           let pending = hold request_shared in
           ignore
             (Shares.revoke
                factory
                ~source:source_entry
                ~access
                ~key:(key "operator-revoke")
                { expected_revision = revision (); reference = shared }
              |> protocol_ok
              : Share.Receipt.t);
           require_denied (released pending);
           require_denied (read request_shared);
           let expires_at = later 1800 in
           let expiration = request recipient (grant note "operator-expiry" expires_at) in
           let pending = hold expiration in
           Eio.Time.sleep_until
             (Eio.Stdenv.clock env)
             (P.Timestamp.to_time_ns expires_at
              |> Time_ns.to_span_since_epoch
              |> Time_ns.Span.to_sec);
           require_denied (released pending);
           require_denied (read expiration);
           let pinned = request recipient (grant note "operator-edit" (later 60_000)) in
           let pending = hold pinned in
           let edited =
             let suffix = "Owner changed the exact private note." in
             String.make
               (P.Recovery_note_read.max_note_bytes - String.length suffix)
               '\001'
             ^ suffix
           in
           let revised =
             mutate
               "operator-note-replace"
               (Replace
                  { expected = note.selection
                  ; content = C.Content.of_string edited |> protocol_ok
                  })
           in
           require_denied (released pending);
           require_denied (read pinned);
           let shared = grant revised "operator-recipient-reset" (later 60_000) in
           let pending = hold (request recipient shared) in
           let before =
             A.state (entry recipient).actor
             |> protocol_ok
             |> Agent_session.Session_state.summary
           in
           let replaced =
             H.reset
               recipient
               ~expected_revision:before.revision
               ~keep_history:true
               ~keep_tasks:true
               ~keep_cache:true
               ~keep_workspace:true
               ~keep_grants:true
               ~keep_labels:true
             |> protocol_ok
           in
           [%test_eq: bool] (replaced.generation > before.generation) true;
           require_denied (released pending);
           let recipient =
             H.attach
               ~sw
               ~clock:(Eio.Stdenv.clock env)
               ~connection:recipient_connection
               ~session_id:(H.session_id recipient)
               ~mode:Read_only
               ~subscribe:false
               ()
             |> protocol_ok
           in
           require_denied (read (request recipient shared));
           let current_shared =
             request recipient (grant revised "operator-cold-source" (later 60_000))
           in
           let stale_loaded = hold current_shared in
           (* End the exact source owner and install its ordinary durable index
           without recovering it, while the selected recipient remains attached. *)
           let source_id = H.session_id source in
           R.with_lifecycle registry source_id (fun reservation ->
             R.close_entry source_entry;
             R.commit_retired registry reservation ~store:(D.store daemon)
             |> Result.map ~f:ignore)
           |> protocol_ok;
           require_denied (released stale_loaded);
           let cold = read current_shared |> protocol_ok in
           [%test_eq: bool] (String.equal cold.text edited) true;
           [%test_eq: bool] (Option.is_none (R.find registry source_id)) true;
           let pending = hold current_shared in
           authority_live := false;
           require_denied (released pending);
           [%test_eq: int] (Support.Tui_stream_provider.request_count provider) 0))
;;
