open! Core
module P = Agent_protocol
module W = P.Recovery_note_delivery_control
module Read = P.Recovery_note_shared_read
module Selected = Agent_client.Recovery_windows.Selected
module Shares = Agent_client.Recovery_windows.Note_shares
module Delivery = Agent_client.Recovery_windows.Note_delivery
module Conn = Agent_client.Connection
module Fixture = Recovery_note_share_operator_scenario
module F = Crash_recovery_fixture
module Config = Support.Config_fixture
module Stock = Recovery_capacity_scenario
module Http = Support.Http_driver
module Integrity = Support.Data_integrity_http
module Provider = Support.Tui_stream_provider

let protocol_ok = F.protocol_ok
let request connection command = Delivery.request connection command |> protocol_ok
let features = [ W.Share.feature; W.feature; Read.feature ]

let initialize connection =
  ignore (Fixture.capabilities connection features : P.Initialize.Response.t)
;;

let code result ~code = ignore (Fixture.expect_error result ~code : P.Error.t)

let attached client (session : P.Session.t) key =
  match
    Http.request
      client
      (Session_attach
         { session_id = session.id
         ; requested_mode = Read_only
         ; subscribe = false
         ; after_sequence = None
         ; history_budget = None
         ; reclaim_token = None
         ; idempotency_key = F.key key
         })
    |> protocol_ok
  with
  | { result = Session_attach result; _ } -> result.attachment.id
  | _ -> F.fail "missing read-only attachment"
;;

let selected server_id (session : P.Session.t) attachment_id =
  W.Share.Source.create
    (P.Session_ref.create ~server_id ~session_id:session.id)
    ~attachment_id
    ~expected_generation:session.generation
  |> protocol_ok
;;

let observed client session =
  let fields = F.get client session.P.Session.id in
  Option.value_exn fields.lifecycle |> P.Session_lifecycle.Observation.expected
;;

let received connection selection =
  match request connection (List_received selection) with
  | Received rows -> rows
  | _ -> F.fail "missing received share list"
;;

let assert_received connection selection reference =
  match received connection selection with
  | [ row ] ->
    F.require (W.Share.Reference.equal row.reference reference) "wrong received reference"
  | _ -> F.fail "expected exactly one opaque reference"
;;

let read_reference connection (recipient : W.Share.Source.t) reference =
  let guard =
    Conn.Selection_guard.create
      ~initialized_as:(Conn.initialization connection |> Option.value_exn)
      ~still_selected:(fun () -> true)
  in
  let selected =
    Conn.Selected_session.create
      connection
      ~guard
      ~mode:Read_only
      ~session:recipient.session
      ~attachment_id:recipient.attachment_id
    |> Selected.create
  in
  Selected.read_shared_note selected Read.Request.{ recipient; reference }
;;

let require_unavailable = function
  | Ok _ -> F.fail "unavailable delivered reference disclosed its note"
  | Error error ->
    [%test_eq: bool]
      (Document_schema.Json.equal
         (P.Error.to_json error)
         (P.Error.to_json (Read.unavailable ())))
      true
;;

let issued connection source =
  match request connection (List_issued source) with
  | Issued rows -> rows
  | _ -> F.fail "missing issued shares"
;;

let read_status connection source reference expected =
  let actual =
    List.find_map (issued connection source) ~f:(fun row ->
      if W.Share.Reference.equal reference row.reference then Some row.status else None)
  in
  F.require
    (Option.equal W.Status.equal actual (Some expected))
    "unexpected issued share status"
;;

let assert_indexed client ~server_id session_id =
  let page = P.Page.Request.create ~limit:8 () |> protocol_ok in
  let catalog =
    P.Session.List_request.
      { organization = P.Session_organization.Query.default
      ; page
      ; desired_state = None
      ; prompt_id = None
      ; workspace_id = None
      ; owner_principal_id = None
      ; creator_principal_id = None
      ; active_owner_principal_id = None
      ; sort = P.Session_catalog_query.Sort.default
      ; archive = Active
      ; labels = []
      }
  in
  let query =
    P.Activity_query.create ~server_id ~catalog ~reasons:[] ~scan_limit:8 |> protocol_ok
  in
  match Http.request_without_history client (Activity_list query) |> protocol_ok with
  | Activity_list page ->
    let row =
      List.find_exn page.items ~f:(fun activity ->
        P.Id.Session.equal (P.Session_ref.session_id activity.summary.session) session_id)
    in
    (match row.transient with
     | Unavailable -> ()
     | Live _ -> F.fail "listing activated the indexed source")
  | _ -> F.fail "missing source activity observation"
;;

let incomplete_received_listing (failure : P.Error.t) =
  P.Error.equal_code failure.code Persistence_error
  && failure.retryable
  && String.equal failure.message "private recovery notes could not be verified"
;;

let expect_incomplete_when_journal_is_unavailable env fixture ~source connection chosen =
  let journal = Filename.dirname (F.current_journal env fixture source) in
  let path = F.path env in
  let live = path journal in
  let held = path (journal ^ ".held-by-note-delivery-fixture") in
  Eio.Path.rename live held;
  Exn.protect
    ~finally:(fun () -> Eio.Cancel.protect (fun () -> Eio.Path.rename held live))
    ~f:(fun () ->
      let failure =
        Fixture.expect_error
          (Delivery.request connection (List_received chosen))
          ~code:Persistence_error
      in
      F.require
        (incomplete_received_listing failure)
        "temporarily unavailable source did not return one private retryable error")
;;

let ack_losing_connection client =
  let lost = ref false in
  let transport =
    Agent_client.Transport.create
      ~request:(fun command ->
        match command, Http.request client command with
        | Recovery_note_delivery (Share_and_deliver _), Ok _ ->
          lost := true;
          Error
            (P.Error.create
               Interrupted
               ~message:"fixture dropped the committed reply"
               ~retryable:true
               ())
        | _, result -> Result.map result ~f:(fun rpc -> rpc.result))
      ~next_notification:(fun () -> None)
      ~close:(fun () -> ())
  in
  Conn.create transport, fun () -> !lost
;;

let create_request ~source ~recipient (base : W.Share.Metadata.t) ~expires_at key =
  W.Request.
    { source
    ; recipient
    ; expected = base.basis
    ; selection = Option.value_exn base.selection
    ; expires_at
    ; key = F.key key
    }
;;

let run env environment =
  let body = "Only explicit reads may disclose this fixture note." in
  let fixture = F.fixture env environment "note-delivery" in
  Config.grant_public_scopes
    fixture
    [ List_prompts; List_workspaces; Create_sessions; View_session_transcript ];
  F.write env (Config.prompt_path fixture) Fixture.Notes.default_prompt;
  let config_path =
    Stock.configuration fixture ""
    |> String.substr_replace_first
         ~pattern:"(idle_connection_timeout_ms 5000)"
         ~with_:"(idle_connection_timeout_ms 60000)"
    |> Config.write_configuration fixture ~name:"notes-delivery.sexp"
  in
  Eio.Switch.run (fun sw ->
    let port = Support.Port_reservation.create ~sw ~env in
    let provider_port = Support.Port_reservation.port port in
    Support.Port_reservation.release port;
    let provider = Provider.start ~sw ~env ~port:provider_port in
    let with_reader f =
      let client = Fixture.fresh_client ~sw env fixture (Config.public_token fixture) in
      Exn.protect
        ~finally:(fun () -> Http.shutdown client)
        ~f:(fun () ->
          let connection = Integrity.connection client in
          initialize connection;
          f client connection)
    in
    let stop env daemon =
      if Option.is_none (Support.Daemon_process.result daemon)
      then Support.Daemon_process.signal daemon Stdlib.Sys.sigkill;
      ignore
        (Support.Daemon_process.stop daemon ~env ~grace_seconds:2.
         : Support.Process_manager.termination)
    in
    let source, recipient, original, route =
      Stock.with_stock
        ~stop
        env
        fixture
        ~port:provider_port
        ~config_path
        (fun owner connection server_id ->
           with_reader (fun reader transport ->
             initialize connection;
             let source, owner_attachment =
               Fixture.create_session owner ~mode:Owner_read_write "delivery-source"
             in
             let recipient, _ =
               Integrity.create ~mode:Read_only reader "delivery-recipient"
             in
             let unrelated, _ =
               Integrity.create ~mode:Read_only reader "delivery-unrelated"
             in
             let writer = selected server_id source owner_attachment.id in
             let note_path =
               W.Share.Path.of_string "handoff/private-delivery" |> protocol_ok
             in
             let note =
               Fixture.tool
                 env
                 provider
                 owner
                 source
                 owner_attachment.id
                 ~name:"recovery_note_write"
                 ~call_id:"delivery-write-source-note"
                 (`Object
                     [ "kind", `String "create"
                     ; "expected", `Null
                     ; "expected_catalog_revision", `String "0"
                     ; "path", `String (W.Share.Path.to_string note_path)
                     ; "content", `String body
                     ])
             in
             (match note with
              | Complete `Null -> ()
              | _ -> F.fail "could not establish source note");
             let selection () =
               Shares.inspect connection writer ~path:note_path () |> protocol_ok
             in
             let start = selection () in
             let recipient_ref =
               P.Session_ref.create ~server_id ~session_id:recipient.id
             in
             let expires_at =
               P.Timestamp.add_ms (P.Timestamp.now ()) 120_000 |> protocol_ok
             in
             let target =
               match
                 request
                   connection
                   (Observe_recipient
                      { source = writer; recipient = observed owner recipient })
               with
               | Observed_recipient target -> target
               | _ -> F.fail "missing recipient observation"
             in
             ignore
               (Shares.create
                  connection
                  writer
                  ~expected:start.basis
                  ~selection:(Option.value_exn start.selection)
                  ~recipient:recipient_ref
                  ~expires_at
                  ~key:(F.key "grant-only")
                |> protocol_ok
                : W.Share.Receipt.t);
             let chosen =
               selected
                 server_id
                 recipient
                 (attached reader recipient "initial-recipient-read")
             in
             let unrelated_selection =
               selected
                 server_id
                 unrelated
                 (attached reader unrelated "initial-unrelated-read")
             in
             code
               (Delivery.request transport (List_issued chosen))
               ~code:Permission_denied;
             F.require
               (List.is_empty (received transport chosen))
               "manual grant was delivered automatically";
             let wrong_attachment =
               W.Share.Source.create
                 chosen.session
                 ~attachment_id:writer.attachment_id
                 ~expected_generation:chosen.expected_generation
               |> protocol_ok
             in
             code
               (Delivery.request transport (List_received wrong_attachment))
               ~code:Conflict;
             let base = selection () in
             let original =
               create_request
                 ~source:writer
                 ~recipient:target
                 base
                 ~expires_at
                 "delivery-original"
             in
             let stale =
               W.Share.Selection.create
                 ~id:original.selection.id
                 ~revision:(Int64.succ original.selection.revision)
               |> protocol_ok
             in
             code
               (Delivery.request
                  connection
                  (Share_and_deliver { original with selection = stale }))
               ~code:Conflict;
             let superseded_recipient =
               W.Recipient.create
                 ~session:(W.Recipient.session target)
                 ~generation:(W.Recipient.generation target)
                 ~nonce:(P.Id.Session_incarnation.create ())
               |> protocol_ok
             in
             code
               (Delivery.request
                  connection
                  (Share_and_deliver { original with recipient = superseded_recipient }))
               ~code:Conflict;
             F.require
               (List.is_empty (received transport chosen))
               "superseded recipient incarnation exposed a staged route";
             let losing, dropped = ack_losing_connection owner in
             initialize losing;
             code (Delivery.request losing (Share_and_deliver original)) ~code:Interrupted;
             F.require (dropped ()) "transport did not lose the committed acknowledgment";
             F.require
               (List.is_empty (received transport unrelated_selection))
               "unrelated session saw a private handoff";
             let route =
               match received transport chosen with
               | [ row ] -> row.reference
               | _ -> F.fail "committed delivery was not discoverable without sender ACK"
             in
             read_status connection writer route Shared;
             let visible =
               F.get owner recipient.id
               |> P.Public.Snapshot.Fields.sexp_of_t
               |> Sexp.to_string
             in
             F.require
               (not (String.is_substring visible ~substring:body))
               "delivery copied a body into the recipient";
             (match
                F.request
                  owner
                  (Session_stop
                     { session_id = source.id
                     ; attachment_id = writer.attachment_id
                     ; mode = Graceful
                     ; idempotency_key = F.key "cold-delivery-source-stop"
                     })
              with
              | Session_stop { session = { observed_state = Stopped; _ }; _ } -> ()
              | _ -> F.fail "could not leave the source indexed on restart");
             source, recipient, original, route))
    in
    Stock.with_stock
      env
      fixture
      ~port:provider_port
      ~config_path
      (fun owner connection server_id ->
         initialize connection;
         assert_indexed owner ~server_id source.id;
         with_reader (fun reader transport ->
           let chosen =
             selected
               server_id
               recipient
               (attached reader recipient "restart-recipient-read")
           in
           assert_received transport chosen route;
           assert_indexed owner ~server_id source.id;
           expect_incomplete_when_journal_is_unavailable
             env
             fixture
             ~source:source.id
             transport
             chosen;
           assert_received transport chosen route;
           let opened = read_reference transport chosen route |> protocol_ok in
           [%test_eq: string] opened.text body;
           assert_indexed owner ~server_id source.id;
           let writer =
             selected
               server_id
               source
               (Stock.reattach owner source "delivery-source-reopened")
           in
           let original = { original with W.Request.source = writer } in
           let deliver request_ =
             match request connection (Share_and_deliver request_) with
             | Delivered receipt -> receipt
             | _ -> F.fail "missing durable delivery receipt"
           in
           let receipt = deliver original in
           F.require
             (W.Share.Reference.equal receipt.reference route)
             "restart changed original delivery receipt";
           let changed_expiry =
             P.Timestamp.add_ms original.expires_at 1000 |> protocol_ok
           in
           code
             (Delivery.request
                connection
                (Share_and_deliver { original with expires_at = changed_expiry }))
             ~code:Idempotency_conflict;
           assert_received transport chosen receipt.reference;
           let revoke =
             Shares.revoke
               connection
               writer
               ~expected_share_revision:receipt.share_revision
               receipt.reference
               ~key:(F.key "delivery-revoke")
             |> protocol_ok
           in
           F.require
             (List.is_empty (received transport chosen))
             "revoked route remained discoverable";
           read_reference transport chosen receipt.reference |> require_unavailable;
           read_status connection writer receipt.reference Revoked;
           let expiry = P.Timestamp.add_ms (P.Timestamp.now ()) 2500 |> protocol_ok in
           let expiring =
             deliver
               { original with
                 expires_at = expiry
               ; key = F.key "delivery-expiring"
               ; expected =
                   W.Share.Basis.create
                     ~share_revision:revoke.share_revision
                     ~catalog_revision:original.expected.catalog_revision
                   |> protocol_ok
               }
           in
           assert_received transport chosen expiring.reference;
           Support.Background_fixture.await env "delivery expiry" (fun () ->
             match Delivery.request transport (List_received chosen) with
             | Ok (Received []) -> Some ()
             | Ok (Received [ row ])
               when W.Share.Reference.equal row.reference expiring.reference -> None
             (* Expiry can cross the host's verification and final release checks. *)
             | Error failure when incomplete_received_listing failure -> None
             | result ->
               ignore (protocol_ok result : W.Response.t);
               F.fail "unexpected received delivery during expiry");
           read_reference transport chosen expiring.reference |> require_unavailable;
           read_status connection writer expiring.reference Expired)))
;;
