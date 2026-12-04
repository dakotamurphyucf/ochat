open! Core
module P = Agent_protocol
module C = Agent_client
module Embedded = Agent_server.Embedded
module Controller = Ochat_desktop_session.Session_controller
module Runtime = Ochat_desktop_session.Session_runtime
module State = Controller.State
module Binding = Controller.Binding

let ok = function
  | Ok value -> value
  | Error failure -> raise_s [%sexp (failure : P.Error.t)]
;;

let expect_code code = function
  | Error failure -> [%test_eq: P.Error.code] failure.P.Error.code code
  | Ok _ -> failwith "expected protocol failure"
;;

let await binding request =
  Controller.Request.await request ~for_binding:binding |> Option.value_exn
;;

let accepted = function
  | Controller.Outcome.Accepted value -> value
  | Rejected failure -> raise_s [%sexp (failure : P.Error.t)]
  | Uncertain _ -> failwith "unexpected uncertain command"
;;

let uncertain = function
  | Controller.Outcome.Uncertain token -> token
  | Rejected failure -> raise_s [%sexp (failure : P.Error.t)]
  | Accepted _ -> failwith "unexpected accepted command"
;;

let rec observe binding ~find state =
  match find (State.view state) with
  | Some result -> state, result
  | None ->
    let next = Binding.await_after binding (State.revision state) |> Option.value_exn in
    observe binding ~find next
;;

let observe binding ~find =
  observe binding ~find (Binding.read binding |> Option.value_exn)
;;

let ready binding =
  observe binding ~find:(function
    | Ready { projection; mode } -> Some (projection, mode)
    | Access_fenced failure
    | Failed failure
    | Unattached (_, Some failure)
    | Created_unattached (_, Some failure) -> raise_s [%sexp (failure : P.Error.t)]
    | _ -> None)
;;

let fields projection = P.Public.Snapshot.fields (C.Projection.snapshot projection)

let current_session binding ~find =
  observe binding ~find:(function
    | Ready { projection; _ } -> find projection (fields projection).session
    | Failed failure | Access_fenced failure -> raise_s [%sexp (failure : P.Error.t)]
    | _ -> None)
  |> snd
;;

let idle binding =
  current_session binding ~find:(fun projection session ->
    match session.P.Session.observed_state with
    | Idle -> Some projection
    | _ -> None)
;;

let content text = P.Session.Message_content.{ kind = Plain_text; text; attachments = [] }

let reconnect_policy =
  { C.Reconnect.default_policy with
    initial_delay = Time_ns.Span.zero
  ; jitter_ratio = 0.
  ; maximum_attempts = Some 1
  }
;;

let start_controller env runtime selection mode =
  Controller.open_session
    ~clock:(Eio.Stdenv.clock env)
    ~runtime
    ~selection
    ~mode
    ~reconnect_policy
    ()
  |> ok
;;

let with_fixture f =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    let nonce = P.Id.Transaction.(create () |> to_string) in
    let path = "/tmp/ochat-desktop-controller-" ^ nonce in
    let root = Eio.Path.(Eio.Stdenv.fs env / path) in
    Eio.Path.mkdir ~perm:0o700 root;
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true root)
      ~f:(fun () ->
        let workspace = Filename.concat path "workspace" in
        let prompt_file = Filename.concat path "agent.chatmd" in
        Eio.Path.mkdir ~perm:0o700 Eio.Path.(root / "workspace");
        Eio.Path.save
          ~create:(`Exclusive 0o600)
          Eio.Path.(root / "agent.chatmd")
          "<developer>You are a desktop controller test agent.</developer>";
        let options =
          Embedded.
            { workspace
            ; prompt_file
            ; tool_dir = workspace
            ; home = Some path
            ; storage = Agent_server.Local_storage.Transient
            ; start_immediately = true
            ; permission_profile = default_permission_profile
            ; attachment_mode = Read_write
            ; event_capacity = 128
            }
        in
        Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 12. (fun () ->
          Eio.Switch.run (fun sw -> f env sw options))))
;;

let inference post_stream =
  { Agent_server.Daemon.default_options with
    inference_policy =
      Agent_server_test_support.inference_policy
        ~default_model:"fixture-model"
        ~post_stream
  }
;;

let request_result result =
  P.Public.Result.Non_history.of_internal result
  |> Result.map ~f:(fun value -> P.Public.Result.Non_history value)
;;

let latest_page controller binding =
  Controller.history_page controller ~binding ~position:Latest
  |> ok
  |> await binding
  |> ok
;;

let admitted_operation binding =
  current_session binding ~find:(fun _ session -> session.P.Session.active_operation)
;;

let wait_terminal binding id =
  current_session binding ~find:(fun projection _ ->
    match C.Projection.terminal_operation projection with
    | Some operation when P.Id.Operation.equal operation.id id -> Some operation
    | Some _ | None -> None)
;;

let live_workflow () =
  with_fixture (fun env sw options ->
    let entered, enter = Eio.Promise.create () in
    let calls = ref 0 in
    let daemon_options =
      inference (fun ~sw:_ ~inputs:_ ->
        Int.incr calls;
        Eio.Promise.resolve enter ();
        Eio.Fiber.await_cancel ())
    in
    let spec = Embedded.session_spec options |> ok in
    let retired =
      Runtime.with_local ~sw ~env ~daemon_options options ~f:(fun runtime ->
        let controller = start_controller env runtime (Create spec) Read_write in
        let first = Controller.bind controller |> ok in
        let second = Controller.bind controller |> ok in
        let service = Controller.bind controller |> ok in
        let projection = idle service in
        let budget = C.Projection.history_budget projection |> Option.value_exn in
        assert (budget.max_entries <= 24);
        assert (budget.max_bytes <= 512 * 1024);
        [%test_eq: int] !calls 0;
        let earlier = Binding.read second |> Option.value_exn in
        let woke, wake = Eio.Promise.create () in
        let lane_free, free_lane = Eio.Promise.create () in
        let delivered, deliver = Eio.Promise.create () in
        Eio.Fiber.fork ~sw (fun () ->
          assert (Option.is_some (Binding.await_after second (State.revision earlier)));
          Eio.Promise.resolve wake ();
          Eio.Promise.await lane_free;
          Eio.Promise.resolve deliver (Binding.read second |> Option.value_exn));
        let exact = "  exact π draft\nsecond line\t " in
        let send = Controller.submit controller ~binding:first (content exact) |> ok in
        Binding.close first;
        assert (Option.is_none (Controller.Request.await send ~for_binding:first));
        Eio.Promise.await entered;
        Eio.Promise.await woke;
        let operation = admitted_operation service in
        let selected = Controller.Selected.acquire controller ~binding:service |> ok in
        expect_code
          Conflict
          (Controller.Selected.write
             selected
             (Stop_gracefully { generation = operation.generation + 1 }));
        let stopped =
          Controller.Selected.write
            selected
            (Stop_gracefully { generation = operation.generation })
          |> ok
          |> await service
          |> accepted
        in
        [%test_eq: P.Session.desired_state] stopped.desired_state Stopped;
        [%test_eq: P.Id.Operation.t]
          (Option.value_exn stopped.active_operation).id
          operation.id;
        [%test_eq: int] !calls 1;
        expect_code
          Conflict
          (Controller.cancel
             controller
             ~binding:service
             ~generation:(operation.generation + 1)
             ~operation_id:operation.id);
        expect_code
          Conflict
          (Controller.cancel
             controller
             ~binding:service
             ~generation:operation.generation
             ~operation_id:(P.Id.Operation.create ()));
        Controller.cancel
          controller
          ~binding:service
          ~generation:operation.generation
          ~operation_id:operation.id
        |> ok
        |> await service
        |> accepted
        |> ignore;
        let terminal = wait_terminal service operation.id in
        (match terminal.state with
         | Cancelled -> ()
         | _ -> raise_s [%sexp (terminal : P.Operation.t)]);
        (* The UI lane has held its wake since the first reduced update.
           Delivery rereads the terminal observation without a following push. *)
        let newest = Binding.read service |> Option.value_exn in
        Eio.Promise.resolve free_lane ();
        let seen = Eio.Promise.await delivered in
        assert (State.compare_revision (State.revision seen) (State.revision newest) >= 0);
        (match State.view seen with
         | Ready { projection; _ } ->
           let terminal =
             C.Projection.terminal_operation projection |> Option.value_exn
           in
           [%test_eq: P.Id.Operation.t] terminal.id operation.id
         | _ -> failwith "the delivered latest observation lost the terminal view");
        let reopened = Controller.bind controller |> ok in
        assert (
          phys_equal
            (Binding.read service |> Option.value_exn)
            (Binding.read reopened |> Option.value_exn));
        let page = latest_page controller reopened in
        let text entry =
          let module Payload = History_entry.Payload in
          match P.Public_history.full_payload entry with
          | Some payload ->
            (match Payload.Semantic.view (Payload.semantic payload) with
             | Message { role = User; content = [ Text { text; _ } ]; _ } -> Some text
             | _ -> None)
          | None ->
            (match entry.P.Public_history.body with
             | Visible (Message { role = User; content = [ Text text ]; _ }) -> Some text
             | _ -> None)
        in
        let texts = List.filter_map page.window.entries ~f:text in
        [%test_eq: string list] texts [ exact ];
        assert (List.length page.window.entries <= budget.max_entries);
        [%test_eq: int] !calls 1;
        let target = State.session newest |> Option.value_exn in
        let read_only = start_controller env runtime (Attach target) Read_only in
        let viewer = Controller.bind read_only |> ok in
        let _, (_, mode) = ready viewer in
        [%test_eq: P.Session.attachment_mode] mode Read_only;
        expect_code
          Permission_denied
          (Controller.submit read_only ~binding:viewer (content "no"));
        Ok reopened)
      |> ok
    in
    assert (Option.is_none (Binding.read retired)));
  print_endline
    "bounded live Embedded session, exact submission, identified cancellation, and \
     coalesced bindings"
;;

module Harness = struct
  type t =
    { host : Embedded.host
    ; mutable disconnect : unit Eio.Promise.u option
    ; mutable open_clients : int
    ; mutable last_client : C.Connection.t option
    ; mutable on_forward : P.Command.t -> P.Command.t
    ; mutable on_request :
        P.Command.t
        -> forward:(unit -> (P.Public.Result.t, P.Error.t) result)
        -> (P.Public.Result.t, P.Error.t) result
    }

  let create host =
    { host
    ; disconnect = None
    ; open_clients = 0
    ; last_client = None
    ; on_forward = Fn.id
    ; on_request = (fun _ ~forward -> forward ())
    }
  ;;

  let authority t =
    C.Connection.initialization (Embedded.host_connection t.host)
    |> Option.value_exn
    |> Runtime.Authority.of_initialized
  ;;

  let connect t () =
    Embedded.connect_host t.host
    |> Result.map ~f:(fun connection ->
      let broken, break = Eio.Promise.create () in
      t.disconnect <- Some break;
      t.open_clients <- t.open_clients + 1;
      let client =
        C.Transport.create
          ~request:(fun request ->
            t.on_request request ~forward:(fun () ->
              C.Connection.request connection (t.on_forward request)))
          ~next_notification:(fun () ->
            Eio.Fiber.first
              (fun () ->
                 Eio.Promise.await broken;
                 None)
              (fun () -> C.Connection.next_notification connection))
          ~close:(fun () ->
            C.Connection.close connection;
            t.open_clients <- t.open_clients - 1)
        |> C.Connection.create
      in
      t.last_client <- Some client;
      client)
  ;;

  let drop_notifications t = Eio.Promise.resolve (Option.value_exn t.disconnect) ()

  let with_runtime t ~f =
    Runtime.with_borrowed ~authority:(authority t) ~connect:(connect t) ~f
  ;;

  let lost_reply () =
    P.Error.create Interrupted ~message:"test reply was lost" ~retryable:true ()
  ;;

  let with_host ~post_stream f =
    with_fixture (fun env sw options ->
      Embedded.with_local_host
        ~sw
        ~env
        ~daemon_options:(inference post_stream)
        options
        ~f:(fun host ->
          f env options (create host);
          Ok ())
      |> ok)
  ;;
end

let create_receipt_and_exact_retry () =
  Harness.with_host
    ~post_stream:(fun ~sw:_ ~inputs:_ -> Seq.empty)
    (fun env options peer ->
       let creates = ref [] in
       let attaches = ref [] in
       let receipt_reads = ref [] in
       let receipt_entered, enter_receipt = Eio.Promise.create () in
       let receipt_return, return_receipt = Eio.Promise.create () in
       peer.on_request
       <- (fun request ~forward ->
            match request with
            | Session_create request ->
              assert (Option.is_none request.requested_mode && not request.subscribe);
              creates := request.idempotency_key :: !creates;
              ignore (forward () |> ok : P.Public.Result.t);
              Error (Harness.lost_reply ())
            | Session_attach request ->
              attaches := request.session_id :: !attaches;
              (match List.length !attaches with
               | 1 -> Error (P.Error.invalid_request "test first attach admission")
               | 2 ->
                 ignore (forward () |> ok : P.Public.Result.t);
                 Error (Harness.lost_reply ())
               | _ -> forward ())
            | Command_receipt request ->
              receipt_reads := request.method_name :: !receipt_reads;
              if Int.equal (List.length !receipt_reads) 1
              then (
                Eio.Promise.resolve enter_receipt ();
                Eio.Promise.await receipt_return;
                request_result (Command_receipt Missing))
              else forward ()
            | _ -> forward ());
       Harness.with_runtime peer ~f:(fun runtime ->
         let controller =
           start_controller
             env
             runtime
             (Create (Embedded.session_spec options |> ok))
             Read_write
         in
         let first = Controller.bind controller |> ok in
         let second = Controller.bind controller |> ok in
         let state, () =
           observe first ~find:(function
             | Failed _ -> Some ()
             | _ -> None)
         in
         let token = List.hd_exn (State.pending state) in
         let identity = Controller.Pending.identity token in
         [%test_eq: string] identity.method_name "session.create";
         [%test_eq: P.Idempotency_key.t option]
           identity.idempotency_key
           (List.hd !creates);
         assert (Controller.has_receipt_custody_after_revocation controller);
         let request = Controller.reconcile controller ~binding:first token |> ok in
         Eio.Promise.await receipt_entered;
         let shared = Controller.reconcile controller ~binding:second token |> ok in
         Binding.close first;
         Eio.Promise.resolve return_receipt ();
         assert (Option.is_none (Controller.Request.await request ~for_binding:first));
         (match await second shared |> ok with
          | Missing -> ()
          | _ -> failwith "expected unresolved missing receipt");
         [%test_eq: int] (List.length !receipt_reads) 1;
         assert (
           phys_equal
             token
             (Binding.read second |> Option.value_exn |> State.pending |> List.hd_exn));
         let created_id =
           match
             Controller.reconcile controller ~binding:second token
             |> ok
             |> await second
             |> ok
           with
           | Committed (Created_session session_id) -> session_id
           | _ -> failwith "missing real committed create receipt"
         in
         let selection_left () =
           Error (P.Error.invalid_request "the fixture's selection is no longer current")
         in
         expect_code
           Invalid_request
           (Controller.retry_attachment
              controller
              ~binding:second
              ~can_dispatch:selection_left);
         assert (List.is_empty !attaches);
         let retry () =
           Controller.retry_attachment controller ~binding:second |> ok |> await second
         in
         (match retry () with
          | Rejected { code = Invalid_request; _ } -> ()
          | _ -> failwith "expected first attach rejection");
         (match Binding.read second |> Option.value_exn |> State.view with
          | Created_unattached (reference, Some _) ->
            [%test_eq: P.Id.Session.t] (P.Session_ref.session_id reference) created_id
          | _ -> failwith "a committed session was lost after its attach failed");
         let uncertain_attach = retry () |> uncertain in
         assert (Controller.Pending.is_attachment uncertain_attach);
         assert (Controller.has_receipt_custody controller);
         assert (not (Controller.has_receipt_custody_after_revocation controller));
         [%test_eq: string]
           (Controller.Pending.identity uncertain_attach).method_name
           "session.attach";
         expect_code Conflict (Controller.retry_attachment controller ~binding:second);
         (match
            Controller.reconcile controller ~binding:second uncertain_attach
            |> ok
            |> await second
            |> ok
          with
          | Committed (Attached_session attached_id) ->
            [%test_eq: P.Id.Session.t] attached_id created_id
          | receipt -> raise_s [%sexp (receipt : P.Command_receipt.t)]);
         retry () |> accepted;
         let state, _ = ready second in
         let attached = State.session state |> Option.value_exn in
         [%test_eq: P.Id.Session.t] (P.Session_ref.session_id attached) created_id;
         [%test_eq: P.Id.Session.t list] !attaches [ created_id; created_id; created_id ];
         [%test_eq: int] (List.length !creates) 1);
       [%test_eq: int] peer.open_clients 0);
  print_endline
    "lost create reply, one coalesced receipt, and exact create-then-attach retry"
;;

(* Reuse the idle Embedded session and its canonical user input. Deliver one
   mismatched result for the lost Save-only response, then the real receipt. *)
let qualify_history_receipt peer controller binding =
  let module Selected = Controller.Selected in
  let projection = idle binding in
  let basis = fields projection in
  let entry =
    List.find_exn basis.canonical_history.entries ~f:(fun entry ->
      Option.exists (P.Public.History.full_payload entry) ~f:(fun payload ->
        Option.is_some
          (P.History_edit.plain_user_parts payload ~provenance:entry.provenance)))
  in
  let edit =
    P.History_edit.create
      ~history_id:entry.id
      ~expected_content_revision:entry.content_revision
      ~text:"edited after reconnect"
      ~mode:Save_only
    |> ok
  in
  let command =
    C.Reconnect.Selected.Edit_history
      { revision = basis.revision; generation = basis.session.generation; edit }
  in
  let selected () = Selected.acquire controller ~binding |> ok in
  let forwarded = ref [] in
  let corrupt = ref true in
  let original_peer = peer.Harness.on_request in
  peer.Harness.on_request
  <- (fun request ~forward ->
       match request with
       | Session_edit_history r ->
         forwarded := r.idempotency_key :: !forwarded;
         if List.length !forwarded = 1
         then (
           ignore (forward () |> ok : P.Public.Result.t);
           Error (Harness.lost_reply ()))
         else forward ()
       | Command_receipt _ when !corrupt ->
         corrupt := false;
         (match forward () |> ok with
          | Non_history receipt ->
            (match P.Public.Result.Non_history.value receipt with
             | Command_receipt (Committed (Edited_history saved)) ->
               request_result
                 (Command_receipt
                    (Committed
                       (Edited_history { saved with continuation = Not_started Stopped })))
             | _ -> failwith "expected committed history edit")
          | _ -> failwith "expected receipt envelope")
       | _ -> forward ());
  let token =
    Selected.write (selected ()) ~receipt_binding:binding command
    |> ok
    |> await binding
    |> uncertain
  in
  [%test_eq: P.Idempotency_key.t option]
    (Controller.Pending.identity token).idempotency_key
    (List.hd !forwarded);
  expect_code Conflict (Selected.write (selected ()) command);
  let reconcile () =
    Controller.reconcile controller ~binding token |> ok |> await binding
  in
  expect_code Invalid_request (reconcile ());
  expect_code Conflict (Selected.write (selected ()) command);
  (match reconcile () |> ok with
   | Committed (Edited_history { continuation = Not_requested; history_id; _ }) ->
     [%test_eq: P.History.Id.t] history_id entry.id
   | _ -> failwith "expected original Save-only receipt");
  [%test_eq: int] (List.length !forwarded) 1;
  (match Selected.write (selected ()) command |> ok |> await binding with
   | Rejected error -> [%test_eq: P.Error.code] error.code Conflict
   | _ -> failwith "stale review overwrote newer history");
  peer.on_request <- original_peer
;;

let lost_send_reconnects ~fence_before_retry =
  let provider_calls = ref 0 in
  Harness.with_host
    ~post_stream:(fun ~sw:_ ~inputs:_ ->
      Int.incr provider_calls;
      Seq.empty)
    (fun env options peer ->
       let sends = ref [] in
       let attaches = ref 0 in
       let receipt_reads = ref 0 in
       let wrong_principal = ref false in
       let holding_request, hold_request = Eio.Promise.create () in
       let release_request, free_request = Eio.Promise.create () in
       let forwarded, note_forwarded = Eio.Promise.create () in
       let release_send, free_send = Eio.Promise.create () in
       let early_receipt, release_receipt = Eio.Promise.create () in
       let receipt_started, start_receipt = Eio.Promise.create () in
       peer.on_request
       <- (fun request ~forward ->
            match request with
            | Protocol_initialize _ when !wrong_principal ->
              let result = forward () |> ok in
              (match result with
               | Non_history result ->
                 (match P.Public.Result.Non_history.value result with
                  | Protocol_initialize response ->
                    let principal =
                      { response.principal with id = P.Id.Principal.create () }
                    in
                    request_result (Protocol_initialize { response with principal })
                  | _ -> failwith "unexpected Initialize response")
               | _ -> failwith "unexpected Initialize envelope")
            | Session_configuration_get _ ->
              Eio.Promise.resolve hold_request ();
              Eio.Promise.await release_request;
              forward ()
            | Session_send_message request ->
              sends := request.idempotency_key :: !sends;
              if Int.equal (List.length !sends) 1
              then (
                ignore (forward () |> ok : P.Public.Result.t);
                Eio.Promise.resolve note_forwarded ();
                Eio.Promise.await release_send;
                Harness.drop_notifications peer;
                Error (Harness.lost_reply ()))
              else forward ()
            | Session_attach _ ->
              Int.incr attaches;
              forward ()
            | Command_receipt _ ->
              Int.incr receipt_reads;
              if fence_before_retry && Int.equal !receipt_reads 1
              then request_result (Command_receipt Unavailable)
              else (
                let result = forward () in
                Eio.Promise.resolve start_receipt ();
                Eio.Promise.await early_receipt;
                result)
            | _ -> forward ());
       Harness.with_runtime peer ~f:(fun runtime ->
         let controller =
           start_controller
             env
             runtime
             (Create (Embedded.session_spec options |> ok))
             Read_write
         in
         let binding = Controller.bind controller |> ok in
         ignore (idle binding : C.Projection.t);
         let module Selected = Controller.Selected in
         let message = content "one original send" in
         let selected view = Selected.acquire controller ~binding:view |> ok in
         let write view =
           Selected.write
             (selected view)
             ~receipt_binding:binding
             (C.Reconnect.Selected.Send (Safe_boundary, message))
           |> ok
         in
         let first_view = Controller.bind controller |> ok in
         let reference = Selected.reference (selected first_view) in
         let session_id = P.Session_ref.session_id reference in
         Eio.Switch.run (fun sw ->
           let client = Option.value_exn peer.last_client in
           let blocker =
             Eio.Fiber.fork_promise ~sw (fun () ->
               C.Connection.request client (Session_configuration_get { session_id }))
           in
           Eio.Promise.await holding_request;
           let queued = write first_view in
           Eio.Fiber.yield ();
           Binding.close first_view;
           Eio.Promise.resolve free_request ();
           ignore (Eio.Promise.await_exn blocker |> ok : P.Public.Result.t);
           (match await binding queued with
            | Rejected { code = Interrupted; _ } -> ()
            | _ -> failwith "a retired view dispatched through the physical request lane");
           [%test_eq: int] (List.length !sends) 0);
         let second_view = Controller.bind controller |> ok in
         let original = write second_view in
         Eio.Promise.await forwarded;
         Binding.close second_view;
         assert (
           Option.is_none (Controller.Request.await original ~for_binding:second_view));
         wrong_principal := fence_before_retry;
         Eio.Promise.resolve free_send ();
         let controller, binding, token =
           if not fence_before_retry
           then (
             let token = await binding original |> uncertain in
             let fresh_view = Controller.bind controller |> ok in
             let pending =
               Controller.Binding.read fresh_view |> Option.value_exn |> State.pending
             in
             assert (List.exists pending ~f:(phys_equal token));
             controller, binding, token)
           else (
             let fenced, () =
               observe binding ~find:(function
                 | Access_fenced _ -> Some ()
                 | _ -> None)
             in
             assert (State.fenced_command fenced);
             assert (List.is_empty (State.pending fenced));
             assert (
               Option.is_none (Controller.Request.await original ~for_binding:binding));
             let unavailable =
               start_controller env runtime (Attach reference) Read_write
             in
             let hidden = Controller.bind unavailable |> ok in
             ignore
               (observe hidden ~find:(function
                  | Access_fenced _ -> Some ()
                  | _ -> None)
                : State.t * unit);
             expect_code
               Permission_denied
               (Controller.take_receipts unavailable ~from:controller);
             assert (
               List.is_empty
                 (Controller.Binding.read hidden |> Option.value_exn |> State.pending));
             Controller.close unavailable;
             wrong_principal := false;
             let renewed = start_controller env runtime (Attach reference) Read_write in
             let fresh = Controller.bind renewed |> ok in
             ignore (ready fresh : State.t * (C.Projection.t * P.Session.attachment_mode));
             Controller.take_receipts renewed ~from:controller |> ok;
             Controller.close controller;
             let token =
               Controller.Binding.read fresh
               |> Option.value_exn
               |> State.pending
               |> List.hd_exn
             in
             assert (Controller.Pending.is_send token);
             (match
                Controller.reconcile renewed ~binding:fresh token
                |> ok
                |> await fresh
                |> ok
              with
              | Unavailable -> ()
              | _ -> failwith "expected the first receipt read to be unavailable");
             expect_code Conflict (Controller.submit renewed ~binding:fresh message);
             renewed, fresh, token)
         in
         let identity = Controller.Pending.identity token in
         [%test_eq: string] identity.method_name "session.send_message";
         [%test_eq: P.Idempotency_key.t option] identity.idempotency_key (List.hd !sends);
         expect_code Conflict (Controller.submit controller ~binding message);
         let _, (projection, _) =
           observe binding ~find:(function
             | Ready { projection; mode } when !attaches >= 2 -> Some (projection, mode)
             | Failed failure | Access_fenced failure ->
               raise_s [%sexp (failure : P.Error.t)]
             | _ -> None)
         in
         assert (Option.is_some (C.Projection.history_budget projection));
         if fence_before_retry
         then (
           let latest = latest_page controller binding in
           assert latest.window.reached_end;
           let reviewed = [ token ] in
           let send reviewed ~still_confirmed =
             Selected.send_separately
               (Selected.acquire controller ~binding |> ok)
               ~reviewed
               ~still_confirmed
               ~receipt_binding:binding
               ~on_accept:ignore
               Safe_boundary
               message
           in
           expect_code Conflict (send [] ~still_confirmed:(fun () -> true));
           (* Consent can retire while an unrelated read holds the physical
              request lock. No second request should reach the host. *)
           let entered, enter = Eio.Promise.create () in
           let released, release = Eio.Promise.create () in
           let current = ref true in
           let prior = peer.on_request in
           peer.on_request
           <- (fun command ~forward ->
                match command with
                | Session_configuration_get _ ->
                  Eio.Promise.resolve enter ();
                  Eio.Promise.await released;
                  forward ()
                | _ -> prior command ~forward);
           Eio.Switch.run (fun sw ->
             let client = Option.value_exn peer.last_client in
             let occupied =
               Eio.Fiber.fork_promise ~sw (fun () ->
                 C.Connection.request client (Session_configuration_get { session_id }))
             in
             Eio.Promise.await entered;
             let queued = send reviewed ~still_confirmed:(fun () -> !current) |> ok in
             Eio.Fiber.yield ();
             current := false;
             Eio.Promise.resolve release ();
             ignore (Eio.Promise.await_exn occupied |> ok : P.Public.Result.t);
             match await binding queued with
             | Rejected _ -> ()
             | _ -> failwith "expired consent admitted a separate send");
           peer.on_request <- prior;
           [%test_eq: int] (List.length !sends) 1;
           ignore
             (send reviewed ~still_confirmed:(fun () -> true)
              |> ok
              |> await binding
              |> accepted
              : P.Method_result.Send_message.t);
           assert (
             not
               (P.Idempotency_key.equal
                  (List.hd_exn !sends)
                  (Option.value_exn identity.idempotency_key)));
           assert (
             List.mem
               (Binding.read binding |> Option.value_exn |> State.pending)
               token
               ~equal:phys_equal);
           expect_code Conflict (Controller.submit controller ~binding message));
         let receipt =
           Eio.Switch.run (fun sw ->
             let reconciliation = Controller.reconcile controller ~binding token |> ok in
             Eio.Promise.await receipt_started;
             let copy_started, start_copy = Eio.Promise.create () in
             let client = Option.value_exn peer.last_client in
             let pending_copy =
               Eio.Fiber.fork_promise ~sw (fun () ->
                 Eio.Promise.resolve start_copy ();
                 C.Connection.pending_commands client)
             in
             Eio.Promise.await copy_started;
             Eio.Promise.resolve release_receipt ();
             let receipt = await binding reconciliation |> ok in
             (* A pending-copy reader can queue while the receipt owns the
                ordinary request lock. It must see the post-receipt ledger. *)
             [%test_eq: int] (Eio.Promise.await_exn pending_copy |> List.length) 0;
             receipt)
         in
         (match receipt with
          | Committed (Sent_message { operation_id = Some _; _ }) -> ()
          | _ -> raise_s [%sexp (receipt : P.Command_receipt.t)]);
         ignore (idle binding : C.Projection.t);
         let expected_sends = if fence_before_retry then 2 else 1 in
         [%test_eq: int] !provider_calls expected_sends;
         [%test_eq: int] !receipt_reads (if fence_before_retry then 2 else 1);
         [%test_eq: int] (List.length !sends) expected_sends;
         [%test_eq: int]
           (Binding.read binding |> Option.value_exn |> State.pending |> List.length)
           0;
         if not fence_before_retry then qualify_history_receipt peer controller binding;
         Controller.submit controller ~binding message
         |> ok
         |> await binding
         |> accepted
         |> ignore;
         [%test_eq: int] (List.length !sends) (expected_sends + 1));
       [%test_eq: int] peer.open_clients 0);
  print_endline
    (if fence_before_retry
     then
       "lost send stays protected through access loss, unavailable receipt and verified \
        reauthorization"
     else
       "lost send reply, same-authority reconnect, and one original receipt and inference")
;;

let selected_pending_workflow () =
  let module Selected = Controller.Selected in
  let module Commands = C.Reconnect.Selected in
  let entered, enter = Eio.Promise.create () in
  let provider_calls = ref 0 in
  Harness.with_host
    ~post_stream:(fun ~sw:_ ~inputs:_ ->
      Int.incr provider_calls;
      Eio.Promise.resolve enter ();
      Eio.Fiber.await_cancel ())
    (fun env options peer ->
       let hold_configuration, configuration_held = Eio.Promise.create () in
       let release_configuration, free_configuration = Eio.Promise.create () in
       let reinitialize_held, hold_reinitialize = Eio.Promise.create () in
       let release_initialize, free_initialize = Eio.Promise.create () in
       let run_response_held, hold_run_response = Eio.Promise.create () in
       let release_run_response, free_run_response = Eio.Promise.create () in
       let hold_read = ref false in
       let attaches = ref 0 in
       let narrow = ref false in
       let replacements = ref [] in
       let goal_reads = ref 0 in
       let goal_writes = ref 0 in
       let run_reads = ref 0 in
       let organization_writes = ref 0 in
       let stop_writes = ref 0 in
       peer.on_forward
       <- (function
            | Protocol_initialize request when !narrow ->
              let features =
                List.filter request.features ~f:(fun feature ->
                  not (String.equal feature P.Goal_query.Features.inspect))
              in
              Protocol_initialize { request with features }
            | request -> request);
       peer.on_request
       <- (fun command ~forward ->
            match command with
            | Protocol_initialize _ when !narrow ->
              Eio.Promise.resolve hold_reinitialize ();
              Eio.Promise.await release_initialize;
              (match forward () |> ok with
               | Non_history result ->
                 (match P.Public.Result.Non_history.value result with
                  | Protocol_initialize initialized ->
                    let principal =
                      { initialized.principal with
                        scopes =
                          Set.remove
                            (Set.remove
                               (Set.remove initialized.principal.scopes Stop_sessions)
                               Manage_organization)
                            View_security_state
                      }
                    in
                    assert (
                      List.mem
                        initialized.enabled_features
                        P.Goal_control.Features.control
                        ~equal:String.equal
                      && not
                           (List.mem
                              initialized.enabled_features
                              P.Goal_query.Features.inspect
                              ~equal:String.equal));
                    request_result (Protocol_initialize { initialized with principal })
                  | _ -> failwith "unexpected reinitialize reply")
               | _ -> failwith "unexpected reinitialize envelope")
            | Session_attach _ ->
              Int.incr attaches;
              forward ()
            | Session_configuration_get _ when !hold_read ->
              Eio.Promise.resolve configuration_held ();
              Eio.Promise.await release_configuration;
              forward ()
            | Session_stop _ ->
              Int.incr stop_writes;
              forward ()
            | Session_update_organization _ ->
              Int.incr organization_writes;
              forward ()
            | Goal_query _ ->
              Int.incr goal_reads;
              forward ()
            | Session_run _ ->
              Int.incr run_reads;
              let result = forward () in
              ignore (ok result : P.Public.Result.t);
              Eio.Promise.resolve hold_run_response ();
              Eio.Promise.await release_run_response;
              result
            | Goal_control _ ->
              Int.incr goal_writes;
              forward ()
            | Session_replace_pending_input request ->
              replacements := request.target.idempotency_key :: !replacements;
              ignore (forward () |> ok : P.Public.Result.t);
              narrow := true;
              Harness.drop_notifications peer;
              Error (Harness.lost_reply ())
            | _ -> forward ());
       Harness.with_runtime peer ~f:(fun runtime ->
         let controller =
           start_controller
             env
             runtime
             (Create (Embedded.session_spec options |> ok))
             Read_write
         in
         let binding = Controller.bind controller |> ok in
         let retired = Controller.bind controller |> ok in
         let projection = idle binding in
         let old = Selected.acquire controller ~binding |> ok in
         assert (Selected.can_inspect_full_history old);
         let retiring = Selected.acquire controller ~binding:retired |> ok in
         let child = Selected.goals retiring |> ok in
         ignore (C.Goal_controls.list child |> ok : P.Goal_query.Result.outcome);
         [%test_eq: int] !goal_reads 1;
         (* This valid command shape targets a disposable fixture ID. If it
            reaches the daemon, even a host rejection would fail this test. *)
         let goal_intent =
           P.Goal_command.create
             ~session_id:(P.Session_ref.session_id (Selected.reference retiring))
             ~generation:(Selected.generation retiring)
             ~source:None
             ~expected_catalog_revision:0L
             ~expected_goal_revision:(Some 0L)
             ~key:(P.Idempotency_key.of_string "retired-desktop-goal-hold" |> ok)
             ~mutation:(Hold (P.Id.Goal.create (), Operator_pause))
           |> ok
         in
         hold_read := true;
         let configuration = Selected.read retiring Commands.Configuration |> ok in
         Eio.Promise.await hold_configuration;
         Eio.Switch.run (fun sw ->
           let runs = Selected.runs retiring |> ok in
           let deliveries = ref 0 in
           let watch () =
             C.Run_views.watch
               runs
               ~sw
               ~request:
                 { session = Selected.reference retiring; run_id = P.Id.Run.create () }
               ~on_result:(fun _ -> Int.incr deliveries)
               ~on_error:(fun _ -> Int.incr deliveries)
           in
           let refresh = watch () in
           let publish_sync_error = watch () in
           refresh projection;
           let queued, queue = Eio.Promise.create () in
           let child_write =
             Eio.Fiber.fork_promise ~sw (fun () ->
               Eio.Promise.resolve queue ();
               C.Goal_controls.command child goal_intent)
           in
           Eio.Promise.await queued;
           Eio.Fiber.yield ();
           let stale =
             C.Projection.mark_stale
               projection
               (P.Error.create
                  Snapshot_required
                  ~message:"test stale projection"
                  ~retryable:false
                  ())
           in
           publish_sync_error stale;
           Binding.close retired;
           Eio.Promise.resolve free_configuration ();
           expect_code Interrupted (Eio.Promise.await_exn child_write);
           Eio.Fiber.yield ();
           [%test_eq: int] !deliveries 0);
         [%test_eq: int] !run_reads 0;
         assert (
           Option.is_none (Controller.Request.await configuration ~for_binding:retired));
         [%test_eq: int] !goal_reads 1;
         [%test_eq: int] !goal_writes 0;
         hold_read := false;
         Eio.Switch.run (fun sw ->
           let retired = Controller.bind controller |> ok in
           let selected = Selected.acquire controller ~binding:retired |> ok in
           let views = Selected.runs selected |> ok in
           let unexpected _ = failwith "retired Run watcher received a late reply" in
           let refresh =
             C.Run_views.watch
               views
               ~sw
               ~request:
                 { session = Selected.reference selected; run_id = P.Id.Run.create () }
               ~on_result:unexpected
               ~on_error:unexpected
           in
           refresh projection;
           Eio.Promise.await run_response_held;
           Binding.close retired;
           Eio.Promise.resolve free_run_response ();
           (* Wait for a separate binding's read through the same request lane. *)
           ignore
             (Selected.read old Commands.Configuration |> ok |> await binding |> ok
              : P.Session_configuration.t));
         [%test_eq: int] !run_reads 1;
         Selected.write old (Send (Safe_boundary, content "hold the active root"))
         |> ok
         |> await binding
         |> accepted
         |> ignore;
         Eio.Promise.await entered;
         let root = admitted_operation binding in
         let sent =
           Selected.write
             old
             (Send (After_current_operation, content "original queue text"))
           |> ok
           |> await binding
           |> accepted
         in
         [%test_eq: P.Method_result.Send_message.disposition] sent.disposition Deferred;
         let page = P.Page.Request.create ~limit:8 () |> ok in
         let pending =
           Selected.read old (Pending_inputs page) |> ok |> await binding |> ok
         in
         let original = List.hd_exn pending.page.items in
         [%test_eq: P.History.Id.t] original.history.id sent.history_id;
         let target =
           Commands.
             { expected_generation = original.generation
             ; expected_pending_revision = pending.pending_revision
             ; history_id = original.history.id
             ; expected_content_revision = original.history.content_revision
             }
         in
         let replacement =
           Selected.write old (Replace_pending (target, "edited queue text")) |> ok
         in
         Eio.Promise.await reinitialize_held;
         assert (not (Selected.is_current old));
         expect_code Interrupted (Selected.acquire controller ~binding);
         expect_code Interrupted (Selected.read old (Pending_input original.history.id));
         assert (
           Option.is_none (Controller.Request.await replacement ~for_binding:binding));
         Eio.Promise.resolve free_initialize ();
         let _, (projection, _) = ready binding in
         let current = Selected.acquire controller ~binding |> ok in
         [%test_eq: int] !attaches 2;
         [%test_eq: P.Session_ref.t] (Selected.reference current) (Selected.reference old);
         assert (not (Selected.can_inspect_full_history old));
         assert (not (Selected.can_inspect_full_history current));
         let control_only = Selected.goals current |> ok in
         expect_code Incompatible_protocol (C.Goal_controls.list control_only);
         let control_intent =
           P.Goal_command.create
             ~session_id:(P.Session_ref.session_id (Selected.reference current))
             ~generation:(Selected.generation current)
             ~source:None
             ~expected_catalog_revision:0L
             ~expected_goal_revision:(Some 0L)
             ~key:(P.Idempotency_key.of_string "desktop-control-only-goal-hold" |> ok)
             ~mutation:goal_intent.mutation
           |> ok
         in
         (* The exact test Goal does not exist. Only dispatch is required here. *)
         ignore
           (C.Goal_controls.command control_only control_intent
            : (P.Goal_command_receipt.t, P.Error.t) result);
         [%test_eq: int] !goal_writes 1;
         [%test_eq: int] !goal_reads 1;
         let update =
           Commands.Update_organization
             { metadata_revision = (fields projection).session.metadata_revision
             ; patch =
                 P.Session_organization.Patch.create
                   ~project:Keep
                   ~add_collections:[]
                   ~remove_collections:[]
                 |> ok
             }
         in
         expect_code Permission_denied (Selected.can_write current update);
         expect_code Permission_denied (Selected.write current update);
         [%test_eq: int] !organization_writes 0;
         let stop =
           Commands.Stop_gracefully { generation = Selected.generation current }
         in
         expect_code Permission_denied (Selected.can_write current stop);
         expect_code Permission_denied (Selected.write current stop);
         [%test_eq: int] !stop_writes 0;
         let token =
           Binding.read binding |> Option.value_exn |> State.pending |> List.hd_exn
         in
         let identity = Controller.Pending.identity token in
         [%test_eq: string] identity.method_name "session.replace_pending_input";
         [%test_eq: P.Idempotency_key.t option]
           identity.idempotency_key
           (List.hd !replacements);
         let receipt =
           Controller.reconcile controller ~binding token |> ok |> await binding |> ok
         in
         (match receipt with
          | Committed (Session_mutation { session_id; _ }) ->
            [%test_eq: P.Id.Session.t]
              session_id
              (P.Session_ref.session_id (Selected.reference current))
          | _ -> raise_s [%sexp (receipt : P.Command_receipt.t)]);
         let read =
           Selected.read current (Pending_input original.history.id)
           |> ok
           |> await binding
           |> ok
         in
         let item =
           match read with
           | Pending item ->
             [%test_eq: P.History.Id.t] item.history.id original.history.id;
             [%test_eq: int64]
               (P.History.Content_revision.to_int64 item.history.content_revision)
               (Int64.succ
                  (P.History.Content_revision.to_int64 original.history.content_revision));
             item
           | _ -> raise_s [%sexp (read : P.Pending_query.Outcome.t)]
         in
         let pending =
           Selected.read current (Pending_inputs page) |> ok |> await binding |> ok
         in
         let cancelled =
           Selected.write
             current
             (Cancel_pending
                { target with
                  expected_pending_revision = pending.pending_revision
                ; expected_content_revision = item.history.content_revision
                })
           |> ok
           |> await binding
           |> accepted
         in
         (match cancelled.outcome with
          | Cancelled id -> [%test_eq: P.History.Id.t] id sent.history_id
          | _ -> failwith "fresh selected cancellation did not settle the pending item");
         [%test_eq: int] (List.length !replacements) 1;
         [%test_eq: int] !provider_calls 1;
         assert (List.is_empty (Binding.read binding |> Option.value_exn |> State.pending));
         Controller.cancel
           controller
           ~binding
           ~generation:root.generation
           ~operation_id:root.id
         |> ok
         |> await binding
         |> accepted
         |> ignore);
       [%test_eq: int] peer.open_clients 0);
  print_endline
    "selected pending CAS reconnects with the original key and retires old children"
;;

let authority_fence () =
  let run ~change_principal =
    Harness.with_host
      ~post_stream:(fun ~sw:_ ~inputs:_ -> Eio.Fiber.await_cancel ())
      (fun env options peer ->
         let foreign = ref false in
         let target_requests = ref 0 in
         let configuration_requests = ref 0 in
         peer.on_request
         <- (fun command ~forward ->
              if not !foreign
              then (
                (match command with
                 | Session_configuration_get _ -> Int.incr configuration_requests
                 | _ -> ());
                forward ())
              else (
                match command with
                | Protocol_initialize _ ->
                  (match forward () |> ok with
                   | Non_history result ->
                     (match P.Public.Result.Non_history.value result with
                      | Protocol_initialize response ->
                        let response =
                          if change_principal
                          then
                            { response with
                              principal =
                                { response.principal with id = P.Id.Principal.create () }
                            }
                          else { response with server_id = P.Id.Server.create () }
                        in
                        request_result (Protocol_initialize response)
                      | _ -> failwith "unexpected Initialize response")
                   | _ -> failwith "unexpected Initialize envelope")
                | _ ->
                  Int.incr target_requests;
                  forward ()));
         Harness.with_runtime peer ~f:(fun runtime ->
           let controller =
             start_controller
               env
               runtime
               (Create (Embedded.session_spec options |> ok))
               Read_write
           in
           let binding = Controller.bind controller |> ok in
           ignore (idle binding : C.Projection.t);
           let latest, _ = ready binding in
           let reference = State.session latest |> Option.value_exn in
           let selected = Controller.Selected.acquire controller ~binding |> ok in
           let queued_completion =
             Controller.history_page controller ~binding ~position:Latest |> ok
           in
           let retired = Controller.bind controller |> ok in
           let retiring = Controller.Selected.acquire controller ~binding:retired |> ok in
           let read_configuration = C.Reconnect.Selected.Configuration in
           expect_code Conflict (Controller.Selected.read selected read_configuration);
           let retired_configuration =
             Controller.Selected.read_when_available retiring read_configuration |> ok
           in
           expect_code
             Conflict
             (Controller.Selected.read_when_available selected read_configuration);
           let first_waiter =
             Controller.history_page controller ~binding:retired ~position:Latest |> ok
           in
           assert (
             Result.is_error
               (Controller.history_page controller ~binding ~position:Latest));
           Binding.close retired;
           let replacement =
             Controller.history_page controller ~binding ~position:Latest |> ok
           in
           let configuration =
             Controller.Selected.read_when_available selected read_configuration |> ok
           in
           assert (
             Option.is_none
               (Controller.Request.await retired_configuration ~for_binding:retired));
           assert (
             Option.is_none (Controller.Request.await first_waiter ~for_binding:retired));
           ignore (await binding replacement |> ok : C.Session_handle.history_page);
           ignore (await binding queued_completion |> ok : C.Session_handle.history_page);
           ignore (await binding configuration |> ok : P.Session_configuration.t);
           [%test_eq: int] !configuration_requests 1;
           assert (Controller.Request.is_current queued_completion ~for_binding:binding);
           Controller.submit controller ~binding (content "held during authority change")
           |> ok
           |> await binding
           |> accepted
           |> ignore;
           let operation =
             current_session binding ~find:(fun _ (session : P.Session.t) ->
               session.active_operation)
           in
           assert (
             Controller.Binding.read binding |> Option.value_exn |> State.observed_work);
           foreign := true;
           Harness.drop_notifications peer;
           let fenced, error =
             observe binding ~find:(function
               | Access_fenced error -> Some error
               | _ -> None)
           in
           [%test_eq: P.Error.code] error.code Permission_denied;
           assert (Option.is_none (State.session fenced));
           assert (List.is_empty (State.pending fenced));
           assert (State.observed_work fenced);
           assert (not (State.fenced_command fenced));
           expect_code Permission_denied (Controller.Selected.acquire controller ~binding);
           expect_code
             Interrupted
             (Controller.Selected.read selected C.Reconnect.Selected.Configuration);
           assert (
             not (Controller.Request.is_current queued_completion ~for_binding:binding));
           assert (
             Option.is_none
               (Controller.Request.await queued_completion ~for_binding:binding));
           expect_code
             Permission_denied
             (Controller.submit controller ~binding (content "blocked"));
           [%test_eq: int] !target_requests 0;
           Controller.close controller;
           foreign := false;
           let reopened = start_controller env runtime (Attach reference) Read_write in
           let reopened_binding = Controller.bind reopened |> ok in
           let original =
             current_session reopened_binding ~find:(fun _ (session : P.Session.t) ->
               session.active_operation)
           in
           [%test_eq: P.Id.Operation.t] operation.id original.id;
           Controller.cancel
             reopened
             ~binding:reopened_binding
             ~generation:original.generation
             ~operation_id:original.id
           |> ok
           |> await reopened_binding
           |> accepted
           |> ignore;
           ignore (idle reopened_binding : C.Projection.t);
           assert (
             not
               (Controller.Binding.read reopened_binding
                |> Option.value_exn
                |> State.observed_work)));
         [%test_eq: int] peer.open_clients 0)
  in
  run ~change_principal:false;
  run ~change_principal:true;
  print_endline
    "wrong host and wrong principal fence stale views while a held turn survives until \
     verified reattachment"
;;

let detach_and_borrowed_quit () =
  let entered, enter = Eio.Promise.create () in
  Harness.with_host
    ~post_stream:(fun ~sw:_ ~inputs:_ ->
      Eio.Promise.resolve enter ();
      Eio.Fiber.await_cancel ())
    (fun env options peer ->
       let detaches = ref [] in
       peer.on_request
       <- (fun command ~forward ->
            match command with
            | Session_detach request ->
              detaches := request.idempotency_key :: !detaches;
              if Int.equal (List.length !detaches) 1
              then
                Error
                  (P.Error.create
                     Conflict
                     ~message:"fixture reservation"
                     ~retryable:true
                     ())
              else forward ()
            | _ -> forward ());
       let target, operation, retired =
         Harness.with_runtime peer ~f:(fun runtime ->
           let first =
             start_controller
               env
               runtime
               (Create (Embedded.session_spec options |> ok))
               Read_write
           in
           let binding = Controller.bind first |> ok in
           let state, _ = ready binding in
           let target = State.session state |> Option.value_exn in
           let view = Controller.bind first |> ok in
           let selected =
             Controller.Selected.acquire_current
               first
               ~binding:view
               ~still_selected:(fun () -> true)
             |> ok
           in
           Binding.close view;
           let retired =
             Controller.Selected.detach selected ~receipt_binding:binding
             |> ok
             |> await binding
           in
           (match retired with
            | Rejected _ -> [%test_eq: int] (List.length !detaches) 0
            | _ -> failwith "a retired management sheet sent a detach");
           let view = Controller.bind first |> ok in
           let detach () =
             let selected = Controller.Selected.acquire first ~binding:view |> ok in
             Controller.Selected.detach selected ~receipt_binding:binding
             |> ok
             |> await binding
           in
           (match detach () with
            | Rejected { code = Conflict; retryable = true; _ } -> ()
            | _ -> failwith "expected retryable detach");
           ignore (ready binding : State.t * (C.Projection.t * P.Session.attachment_mode));
           assert (
             List.is_empty (Binding.read binding |> Option.value_exn |> State.pending));
           detach () |> accepted;
           [%test_eq: int] (List.length !detaches) 2;
           [%test_eq: P.Idempotency_key.t]
             (List.nth_exn !detaches 0)
             (List.nth_exn !detaches 1);
           (match Binding.read binding |> Option.value_exn |> State.view with
            | Detached -> ()
            | _ -> failwith "explicit detach left a live view");
           Controller.close first;
           let second = start_controller env runtime (Attach target) Read_write in
           let reopened = Controller.bind second |> ok in
           ignore (idle reopened : C.Projection.t);
           Controller.submit
             second
             ~binding:reopened
             (content "still running after borrowed quit")
           |> ok
           |> await reopened
           |> accepted
           |> ignore;
           Eio.Promise.await entered;
           let operation = admitted_operation reopened in
           assert (peer.open_clients > 0);
           target, operation, reopened)
       in
       [%test_eq: int] peer.open_clients 0;
       assert (Option.is_none (Binding.read retired));
       let session_id = P.Session_ref.session_id target in
       let probe = Embedded.host_connection peer.host in
       let inspection =
         C.Connection.request probe (Session_get { session_id; history = None }) |> ok
       in
       match inspection with
       | Session_get snapshot ->
         let active = (P.Public.Snapshot.fields snapshot).session.active_operation in
         let active = Option.value_exn active in
         [%test_eq: P.Id.Operation.t] operation.id active.id
       | _ -> failwith "borrowed runtime quit lost the independently owned session");
  print_endline
    "retryable detach keeps the live handle and original key; borrowed quit closes only \
     clients"
;;

let selected_dispatch_verification () =
  Harness.with_host
    ~post_stream:(fun ~sw:_ ~inputs:_ -> Seq.empty)
    (fun env options peer ->
       let lane_held, hold_lane = Eio.Promise.create () in
       let lane_release, release_lane = Eio.Promise.create () in
       let detaches = ref 0 in
       peer.on_request
       <- (fun command ~forward ->
            match command with
            | Server_info ->
              Eio.Promise.resolve hold_lane ();
              Eio.Promise.await lane_release;
              forward ()
            | Session_detach _ ->
              Int.incr detaches;
              forward ()
            | _ -> forward ());
       let connection = Harness.connect peer () |> ok in
       Exn.protect
         ~finally:(fun () -> C.Connection.close connection)
         ~f:(fun () ->
           ignore
             (C.Session_handle.initialize
                connection
                ~implementation_name:"desktop-late-authority-test"
                ~implementation_version:"dev"
              |> ok
              : P.Initialize.Response.t);
           Eio.Switch.run (fun sw ->
             let handle =
               C.Session_handle.create
                 ~sw
                 ~clock:(Eio.Stdenv.clock env)
                 ~connection
                 ~spec:(Embedded.session_spec options |> ok)
                 ~mode:Read_write
                 ~subscribe:false
                 ()
               |> ok
             in
             let module Selected = C.Session_handle.Selected in
             let approval_current = ref true in
             let view_current = ref true in
             let selected () =
               Selected.create handle ~still_selected:(fun () -> !view_current) |> ok
             in
             let verified = ref false in
             let guarded =
               Selected.with_dispatch_verification (selected ()) ~verify:(fun () ->
                 verified := true;
                 if !approval_current
                 then Ok ()
                 else
                   Error
                     (P.Error.create
                        Permission_denied
                        ~message:"test durable approval was replaced"
                        ~retryable:false
                        ()))
             in
             let occupies_lane =
               Eio.Fiber.fork_promise ~sw (fun () ->
                 C.Connection.request connection Server_info)
             in
             Eio.Promise.await lane_held;
             let queued, queue = Eio.Promise.create () in
             let detach =
               Eio.Fiber.fork_promise ~sw (fun () ->
                 Eio.Promise.resolve queue ();
                 Selected.detach guarded)
             in
             Eio.Promise.await queued;
             assert (not !verified);
             approval_current := false;
             Eio.Promise.resolve release_lane ();
             ignore (Eio.Promise.await_exn occupies_lane |> ok : P.Public.Result.t);
             expect_code Permission_denied (Eio.Promise.await_exn detach);
             assert !verified;
             [%test_eq: int] !detaches 0;
             let verifying, verify = Eio.Promise.create () in
             let resume, finish = Eio.Promise.create () in
             let guarded =
               Selected.with_dispatch_verification (selected ()) ~verify:(fun () ->
                 Eio.Promise.resolve verify ();
                 Eio.Promise.await resume;
                 Ok ())
             in
             let detach =
               Eio.Fiber.fork_promise ~sw (fun () -> Selected.detach guarded)
             in
             Eio.Promise.await verifying;
             view_current := false;
             Eio.Promise.resolve finish ();
             expect_code Interrupted (Eio.Promise.await_exn detach);
             [%test_eq: int] !detaches 0;
             view_current := true;
             Selected.detach (selected ()) |> ok;
             [%test_eq: int] !detaches 1)));
  print_endline
    "selected dispatch rechecks durable authority inside the lane and live view after it"
;;

let obsolete_initialization () =
  Harness.with_host
    ~post_stream:(fun ~sw:_ ~inputs:_ -> Seq.empty)
    (fun env options peer ->
       let attach_calls = ref 0 in
       let blocking_lane, block_lane = Eio.Promise.create () in
       let release_lane, release = Eio.Promise.create () in
       peer.on_request
       <- (fun command ~forward ->
            match command with
            | Session_attach _ ->
              Int.incr attach_calls;
              forward ()
            | Server_info ->
              Eio.Promise.resolve block_lane ();
              Eio.Promise.await release_lane;
              forward ()
            | _ -> forward ());
       let connection = Harness.connect peer () |> ok in
       Exn.protect
         ~finally:(fun () -> C.Connection.close connection)
         ~f:(fun () ->
           let initialize max_inbound_event_bytes =
             C.Session_handle.initialize
               ~bounded_history:true
               ~max_inbound_event_bytes
               connection
               ~implementation_name:"desktop-stale-proof-test"
               ~implementation_version:"dev"
             |> ok
             |> ignore;
             C.Connection.initialization connection |> Option.value_exn
           in
           let reviewed = initialize (64 * 1024) in
           let history_budget =
             P.History_budget.create ~max_entries:1 ~max_bytes:4096 |> ok
           in
           Eio.Switch.run (fun sw ->
             let occupying_lane =
               Eio.Fiber.fork_promise ~sw (fun () ->
                 C.Connection.request connection Server_info)
             in
             Eio.Promise.await blocking_lane;
             let reinit_queued, queue_reinit = Eio.Promise.create () in
             let reinitialized =
               Eio.Fiber.fork_promise ~sw (fun () ->
                 Eio.Promise.resolve queue_reinit ();
                 initialize (128 * 1024))
             in
             Eio.Promise.await reinit_queued;
             let attach_queued, queue_attach = Eio.Promise.create () in
             let attached =
               Eio.Fiber.fork_promise ~sw (fun () ->
                 Eio.Promise.resolve queue_attach ();
                 C.Reconnect.attach_initialized
                   ~sw
                   ~clock:(Eio.Stdenv.clock env)
                   ~connection:(connection, reviewed)
                   ~reconnect:None
                   ~session_id:(P.Id.Session.create ())
                   ~mode:Read_only
                   ~history_budget
                   ())
             in
             Eio.Promise.await attach_queued;
             assert (
               phys_equal
                 reviewed
                 (C.Connection.initialization connection |> Option.value_exn));
             Eio.Promise.resolve release ();
             ignore (Eio.Promise.await_exn occupying_lane |> ok : P.Public.Result.t);
             let current = Eio.Promise.await_exn reinitialized in
             assert (not (phys_equal reviewed current));
             [%test_eq: P.Id.Principal.t] reviewed.principal.id current.principal.id;
             [%test_eq: P.Id.Server.t] reviewed.server_id current.server_id;
             assert (
               not
                 (Int.equal
                    reviewed.limits.max_event_bytes
                    current.limits.max_event_bytes));
             Eio.Promise.await_exn attached |> expect_code Interrupted));
       [%test_eq: int] !attach_calls 0;
       let connection = Harness.connect peer () |> ok in
       Exn.protect
         ~finally:(fun () -> C.Connection.close connection)
         ~f:(fun () ->
           let initialize max_inbound_event_bytes =
             C.Session_handle.initialize
               ~max_inbound_event_bytes
               connection
               ~implementation_name:"desktop-stale-selection-test"
               ~implementation_version:"dev"
             |> ok
           in
           ignore (initialize (64 * 1024) : P.Initialize.Response.t);
           Eio.Switch.run (fun sw ->
             let handle =
               C.Session_handle.create
                 ~sw
                 ~clock:(Eio.Stdenv.clock env)
                 ~connection
                 ~spec:(Embedded.session_spec options |> ok)
                 ~mode:Read_write
                 ~subscribe:false
                 ()
               |> ok
             in
             let select () =
               C.Session_handle.Selected.create handle ~still_selected:(fun () -> true)
             in
             let selected = select () |> ok in
             ignore (initialize (128 * 1024) : P.Initialize.Response.t);
             assert (not (C.Session_handle.Selected.is_current selected));
             expect_code Interrupted (select ()))));
  print_endline
    "same-authority reinitialization invalidates earlier attachment and selection proofs"
;;

let quit_during_reconnect () =
  Harness.with_host
    ~post_stream:(fun ~sw:_ ~inputs:_ -> Seq.empty)
    (fun env options peer ->
       let stalled, stall = Eio.Promise.create () in
       let retrying = ref false in
       let retry_initializations = ref 0 in
       let cancelled = ref false in
       peer.on_request
       <- (fun command ~forward ->
            match command with
            | Protocol_initialize _ when !retrying ->
              Int.incr retry_initializations;
              forward ()
            | Session_attach _ when !retrying ->
              Eio.Promise.resolve stall ();
              Exn.protect ~finally:(fun () -> cancelled := true) ~f:Eio.Fiber.await_cancel
            | _ -> forward ());
       Harness.with_runtime peer ~f:(fun runtime ->
         let controller =
           start_controller
             env
             runtime
             (Create (Embedded.session_spec options |> ok))
             Read_write
         in
         let binding = Controller.bind controller |> ok in
         ignore (ready binding : State.t * (C.Projection.t * P.Session.attachment_mode));
         retrying := true;
         Harness.drop_notifications peer;
         Eio.Promise.await stalled);
       assert !cancelled;
       [%test_eq: int] !retry_initializations 1;
       [%test_eq: int] peer.open_clients 0);
  print_endline "quit cancels and joins an in-flight reconnect candidate"
;;

exception Application_scope_closed

let retained_expected connection target =
  let session_id = P.Session_ref.session_id target in
  match
    C.Connection.request connection (Session_get { session_id; history = None }) |> ok
  with
  | Session_get snapshot ->
    let observation = (P.Public.Snapshot.fields snapshot).lifecycle |> Option.value_exn in
    P.Session_lifecycle.Observation.expected observation
  | _ -> failwith "unexpected retained observation"
;;

let reopen_owned_host () =
  with_fixture (fun env sw (options : Embedded.options) ->
    let root =
      Filename.concat (Option.value_exn options.home) "durable-host"
      |> fun path -> Agent_server.Local_storage.Root.create ~path () |> ok
    in
    let options =
      { options with
        storage = Agent_server.Local_storage.Durable root
      ; start_immediately = false
      }
    in
    let provider_calls = ref 0 in
    let daemon_options =
      inference (fun ~sw:_ ~inputs:_ ->
        Int.incr provider_calls;
        Seq.empty)
    in
    let ready_for_quit, prepared = Eio.Promise.create () in
    let stopping, request_stop = Eio.Promise.create () in
    let joined, finish = Eio.Promise.create () in
    Eio.Fiber.fork ~sw (fun () ->
      (try
         Eio.Cancel.sub (fun application_scope ->
           Eio.Cancel.protect (fun () ->
             Eio.Switch.run (fun host_switch ->
               Runtime.with_local
                 ~sw:host_switch
                 ~env
                 ~daemon_options
                 options
                 ~f:(fun runtime ->
                   let spec = Embedded.session_spec options |> ok in
                   let first = start_controller env runtime (Create spec) Read_write in
                   let first_binding = Controller.bind first |> ok in
                   let state, (projection, _) = ready first_binding in
                   (match (fields projection).session.observed_state with
                    | Stopped -> ()
                    | _ -> failwith "creating a stopped session started it");
                   let target = State.session state |> Option.value_exn in
                   Controller.close first;
                   let second = start_controller env runtime (Create spec) Read_write in
                   let second_binding = Controller.bind second |> ok in
                   let second_state, _ = ready second_binding in
                   assert (
                     not
                       (P.Session_ref.equal
                          target
                          (State.session second_state |> Option.value_exn)));
                   Controller.close second;
                   let connection, _ =
                     Runtime.connect runtime ~max_inbound_event_bytes:None
                     |> Result.map_error ~f:(function
                         | Unavailable error | Authority_changed error -> error)
                     |> ok
                   in
                   let expected =
                     Exn.protect
                       ~f:(fun () -> retained_expected connection target)
                       ~finally:(fun () -> C.Connection.close connection)
                   in
                   let reopened =
                     start_controller env runtime (Select_retained expected) Read_write
                   in
                   let binding = Controller.bind reopened |> ok in
                   let reopened_state, _ = ready binding in
                   [%test_eq: P.Session_ref.t]
                     (State.session reopened_state |> Option.value_exn)
                     target;
                   Eio.Promise.resolve prepared (application_scope, target);
                   Eio.Promise.await stopping;
                   Ok ())
               |> ok)))
       with
       | Eio.Cancel.Cancelled Application_scope_closed -> ());
      Eio.Promise.resolve finish ());
    let application_scope, target = Eio.Promise.await ready_for_quit in
    Eio.Cancel.cancel application_scope Application_scope_closed;
    Eio.Promise.resolve request_stop ();
    Eio.Promise.await joined;
    let expected =
      Embedded.with_local_host ~sw ~env ~daemon_options options ~f:(fun host ->
        Ok (retained_expected (Embedded.host_connection host) target))
      |> ok
    in
    Runtime.with_local ~sw ~env ~daemon_options options ~f:(fun runtime ->
      let controller =
        start_controller env runtime (Select_retained_writer expected) Read_write
      in
      let binding = Controller.bind controller |> ok in
      let state, (projection, mode) = ready binding in
      assert (P.Session.equal_attachment_mode mode Read_write);
      let admitted =
        (fields projection).lifecycle
        |> Option.value_exn
        |> P.Session_lifecycle.Observation.expected
      in
      let module Expected = P.Session_lifecycle.Expected in
      [%test_eq: int] (Expected.generation admitted) (Expected.generation expected);
      [%test_eq: P.Session_ref.t] (State.session state |> Option.value_exn) target;
      (match (fields projection).session.observed_state with
       | Stopped -> ()
       | _ -> failwith "retained selection implicitly started");
      expect_code
        Invalid_state
        (Controller.submit controller ~binding (content "wait for Start"));
      Controller.start controller ~binding ~queue_if_limited:false
      |> ok
      |> await binding
      |> accepted
      |> ignore;
      ignore (idle binding : C.Projection.t);
      [%test_eq: int] !provider_calls 0;
      Ok ())
    |> ok);
  print_endline
    "owned quit releases durable storage and exact retained selection starts only on \
     command"
;;

let watch_projection manager =
  let weak = Stdlib.Weak.create 1 in
  Stdlib.Weak.set weak 0 (Some (C.Reconnect.projection manager));
  weak
;;

let configuration_receipt () =
  let module Selected = Controller.Selected in
  Harness.with_host
    ~post_stream:(fun ~sw:_ ~inputs:_ -> failwith "Configuration activated inference")
    (fun env options peer ->
       let forwarded, report_forwarded = Eio.Promise.create () in
       let release, release_reply = Eio.Promise.create () in
       let writes = ref [] in
       let receipts = ref [] in
       peer.on_request
       <- (fun command ~forward ->
            match command with
            | Session_configuration_update update ->
              writes := update.idempotency_key :: !writes;
              if List.length !writes = 1
              then (
                ignore (forward () |> ok : P.Public.Result.t);
                Eio.Promise.resolve report_forwarded update;
                Eio.Promise.await release;
                Error (Harness.lost_reply ()))
              else forward ()
            | Command_receipt readback ->
              [%test_eq: string] readback.method_name "session.configuration_update";
              let original =
                P.Session_configuration.Update_request.of_json readback.original_params
                |> ok
              in
              receipts := original.idempotency_key :: !receipts;
              if List.length !receipts = 1
              then (
                let original = Eio.Promise.await forwarded in
                request_result
                  (Command_receipt
                     (Committed
                        (Configuration_updated
                           { session_id = original.session_id
                           ; revision = original.expected_revision
                           }))))
              else forward ()
            | _ -> forward ());
       Harness.with_runtime peer ~f:(fun runtime ->
         let controller =
           start_controller
             env
             runtime
             (Create (Embedded.session_spec options |> ok))
             Read_write
         in
         let view = Controller.bind controller |> ok in
         let owner = Controller.bind controller |> ok in
         ignore (idle view : C.Projection.t);
         let selected = Selected.acquire controller ~binding:view |> ok in
         let initial = Selected.read selected Configuration |> ok |> await view |> ok in
         let patch =
           P.Session_configuration.Patch.create
             ~model:"fixture-next-model"
             ~settings:[]
             ()
           |> ok
         in
         let change =
           C.Reconnect.Selected.Update_configuration
             { generation = Selected.generation selected
             ; revision = initial.revision
             ; patch
             }
         in
         let request = Selected.write selected ~receipt_binding:owner change |> ok in
         let original = Eio.Promise.await forwarded in
         Binding.close view;
         Eio.Promise.resolve release_reply ();
         assert (Option.is_none (Controller.Request.await request ~for_binding:view));
         let pending = await owner request |> uncertain in
         assert (Controller.Pending.is_configuration_update pending);
         [%test_eq: P.Idempotency_key.t option]
           (Controller.Pending.identity pending).idempotency_key
           (Some original.idempotency_key);
         let reconcile () =
           Controller.reconcile controller ~binding:owner pending |> ok |> await owner
         in
         expect_code Invalid_request (reconcile ());
         assert (
           List.exists
             (State.pending (Binding.read owner |> Option.value_exn))
             ~f:(phys_equal pending));
         (match reconcile () |> ok with
          | Committed (Configuration_updated { session_id; revision }) ->
            [%test_eq: P.Id.Session.t] session_id original.session_id;
            [%test_eq: int64] revision (Int64.succ initial.revision)
          | receipt -> raise_s [%sexp (receipt : P.Command_receipt.t)]);
         assert (List.is_empty (State.pending (Binding.read owner |> Option.value_exn)));
         [%test_eq: P.Idempotency_key.t list]
           !receipts
           [ original.idempotency_key; original.idempotency_key ];
         [%test_eq: P.Idempotency_key.t list] !writes [ original.idempotency_key ];
         let remounted = Controller.bind controller |> ok in
         let selected = Selected.acquire controller ~binding:remounted |> ok in
         (match Selected.write selected change |> ok |> await remounted with
          | Rejected { code = Conflict; _ } -> ()
          | _ -> failwith "a stale configuration projection changed the host");
         let current =
           Selected.read selected Configuration |> ok |> await remounted |> ok
         in
         [%test_eq: int64] current.revision (Int64.succ initial.revision);
         Controller.close controller;
         Ok ())
       |> ok;
       [%test_eq: int] peer.open_clients 0);
  print_endline
    "configuration CAS conflict and original receipt survive a retired view and lost \
     reply"
;;

let retired_projections_collect () =
  Harness.with_host
    ~post_stream:(fun ~sw:_ ~inputs:_ -> Seq.empty)
    (fun env options peer ->
       let session_id =
         let spec =
           Embedded.session_spec { options with start_immediately = false } |> ok
         in
         let idempotency_key =
           P.Idempotency_key.of_string "projection-retention-test" |> ok
         in
         let command =
           P.Command.Session_create
             { spec; requested_mode = None; subscribe = false; idempotency_key }
         in
         match
           C.Connection.request (Embedded.host_connection peer.host) command |> ok
         with
         | Session_create { session; _ } -> session.id
         | _ -> failwith "unexpected create result"
       in
       Eio.Switch.run (fun sw ->
         let connected_again, connected = Eio.Promise.create () in
         let observed_first = ref false in
         let history_budget =
           P.History_budget.create ~max_entries:24 ~max_bytes:8192 |> ok
         in
         let manager =
           C.Reconnect.attach
             ~sw
             ~clock:(Eio.Stdenv.clock env)
             ~connection:(Harness.connect peer () |> ok)
             ~reconnect:(Some (Harness.connect peer))
             ~policy:reconnect_policy
             ~session_id
             ~mode:Read_only
             ~history_budget
             ~on_update:(fun _ ->
               if !observed_first
               then ignore (Eio.Promise.try_resolve connected () : bool)
               else observed_first := true)
             ()
           |> ok
         in
         Exn.protect
           ~finally:(fun () -> C.Reconnect.close manager)
           ~f:(fun () ->
             let weak = watch_projection manager in
             assert (Stdlib.Weak.check weak 0);
             Harness.drop_notifications peer;
             Eio.Promise.await connected_again;
             (* Let the old reader and monitor frames finish before collection. The
             same owning switch remains open for the new live attachment. *)
             Eio.Fiber.yield ();
             Stdlib.Gc.full_major ();
             Stdlib.Gc.full_major ();
             assert (not (Stdlib.Weak.check weak 0))));
       [%test_eq: int] peer.open_clients 0);
  print_endline
    "reconnect releases the old bounded projection while the new session is live"
;;

let () =
  live_workflow ();
  create_receipt_and_exact_retry ();
  lost_send_reconnects ~fence_before_retry:false;
  lost_send_reconnects ~fence_before_retry:true;
  selected_pending_workflow ();
  authority_fence ();
  detach_and_borrowed_quit ();
  selected_dispatch_verification ();
  obsolete_initialization ();
  quit_during_reconnect ();
  reopen_owned_host ();
  configuration_receipt ();
  retired_projections_collect ()
;;
