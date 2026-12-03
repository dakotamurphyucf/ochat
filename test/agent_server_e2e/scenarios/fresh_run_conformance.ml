open! Core
module P = Agent_protocol
module C = Agent_client
module H = C.Session_handle
module F = P.Fresh_run
module Fixture = Support.Config_fixture
module Provider = Support.Background_provider
module Await = Support.Background_fixture

let fail message = raise_s [%sexp "fresh authored Run", (message : string)]
let check condition message = if not condition then fail message

let checked = function
  | Ok value -> value
  | Error error -> raise_s [%sexp "fresh Run protocol failure", (error : P.Error.t)]
;;

let configure ~env fixture =
  let write path contents =
    Eio.Path.save
      ~create:(`Or_truncate 0o600)
      Eio.Path.(Eio.Stdenv.fs env / path)
      contents
  in
  (* The fixture exposes only this captured local file reader to the worker. *)
  write
    (Fixture.config_path fixture)
    (Fixture.configuration fixture ()
     |> String.substr_replace_first
          ~pattern:"(tool_default deny)"
          ~with_:"(tool_default allow)");
  let prompt = Fixture.prompt_path fixture in
  write
    prompt
    {|<developer>Fresh Run parent. The worker is explicit and has its own private capabilities.</developer>
<tool name="researcher" agent="fresh-worker.chatmd" local persistence="optional"/>|};
  write
    (Filename.concat (Filename.dirname prompt) "fresh-worker.chatmd")
    {|<developer>Exact runtime-authored fresh worker.</developer>
<tool name="read_file"><read id="private" path="${workspace}"/></tool>
<script id="worker_lifecycle" language="chatml" kind="moderator" api="extensibility-v1">
let initial_state = 0
let on_event ctx state event = match event with
| `Session_start ->
  let request = `Object([
    { key = "root"; value = `String("private") },
    { key = "file"; value = `String("fresh-worker-value.txt") }]) in
  let* result = Tool.call("read_file", request) in
  (match result with
  | `Error(code) -> Task.fail(code)
  | `Ok(`String(text)) ->
    (match String.find(text, "OCHAT-FRESH-PRIVATE-RESULT") with
    | `None -> Task.fail(text)
    | `Some(_) ->
      Task.map(Run.finish(`Object([
        { key = "kind"; value = `String("finish") },
        { key = "terminal"; value = `Object([{ key = "kind"; value = `String("completed") }]) },
        { key = "relinquish"; value = `Array([]) }])), fun ignored -> state + 1))
  | `Ok(_) -> Task.fail("private native result was not text"))
| _ -> Task.pure(state)
</script>|};
  write
    (Filename.concat (Fixture.physical_workspace fixture) "fresh-worker-value.txt")
    "OCHAT-FRESH-PRIVATE-RESULT\n"
;;

let with_connection ~sw ~env fixture f =
  let connection =
    Support.Unix_driver.connect ~sw ~env ~socket_path:(Fixture.unix_socket fixture)
  in
  Exn.protect
    ~finally:(fun () -> C.Connection.close connection)
    ~f:(fun () -> f connection)
;;

let initialize ?(supported = true) connection =
  let response =
    H.initialize_with_features
      connection
      ~implementation_name:"fresh-authored-run-conformance"
      ~implementation_version:"dev"
      ~features:(if supported then [ F.feature ] else [])
    |> checked
  in
  check
    (Bool.equal
       supported
       (List.mem response.enabled_features F.feature ~equal:String.equal))
    "host did not honor negotiated fresh Run support";
  response
;;

let snapshot connection reference =
  let session_id = P.Session_ref.session_id reference in
  match
    C.Connection.request connection (Session_get { session_id; history = None })
    |> checked
  with
  | Session_get snapshot -> P.Public.Snapshot.fields snapshot
  | _ -> fail "expected exact session snapshot"
;;

let controls connection reference ~attachment =
  C.Fresh_runs.create connection ~session:reference ~attachment
;;

let reject result code =
  match result with
  | Error error when P.Error.equal_code error.P.Error.code code -> ()
  | Error error -> raise_s [%sexp "unexpected fresh Run rejection", (error : P.Error.t)]
  | Ok _ -> fail "ineligible fresh Run action succeeded"
;;

let submit_drop connection =
  let received = ref None in
  let request command =
    let result = C.Connection.request connection command in
    match command, result with
    | P.Command.Session_run_fresh_start _, Ok (P.Public.Result.Non_history value) ->
      (match P.Public.Result.Non_history.value value with
       | Session_run_fresh_start (Admitted receipt) ->
         check (Option.is_none !received) "fixture lost more than one acknowledgement";
         received := Some receipt;
         (* The production daemon returned a committed acknowledgement. Lose it
            at the typed transport boundary without closing the actual parent. *)
         C.Connection.close connection;
         Error
           (P.Error.create
              Interrupted
              ~message:"fixture lost committed reply"
              ~retryable:true
              ())
       | _ -> result)
    | _ -> result
  in
  ( C.Connection.create
      (C.Transport.create
         ~request
         ~next_notification:(fun () -> C.Connection.next_notification connection)
         ~close:(fun () -> C.Connection.close connection))
  , received )
;;

type retained =
  { intent : F.Intent.t
  ; original : F.Receipt_query.t
  ; receipt : F.Receipt.t
  ; principal : P.Id.Principal.t
  ; parent_attachment : P.Id.Attachment.t
  ; invocation : P.Extension_status.t
  }

let admission (receipt : F.Receipt.t) =
  match receipt.phase with
  | Run_admitted { admission; _ } -> admission
  | Reserved | Child_created -> fail "receipt has no positive original Run admission"
;;

let observe_terminal ~env connection controls ~original ~receipt:original_receipt =
  let inspect () = C.Fresh_runs.receipt controls original |> checked in
  let validate receipt =
    check
      (P.Session_ref.equal receipt.F.Receipt.child original_receipt.F.Receipt.child)
      "receipt replaced its actual child";
    check
      (P.Run_receipt.equal (admission receipt) (admission original_receipt))
      "receipt replaced its original Run";
    let views =
      C.Run_views.create connection ~server_id:(P.Session_ref.server_id receipt.child)
    in
    match
      C.Run_views.lookup
        views
        { session = receipt.child; run_id = (admission receipt).run_id }
      |> checked
    with
    | Available { run = { lifecycle = Terminal (Completed _); _ }; _ } -> receipt
    | Available { run; _ } ->
      raise_s
        [%sexp "fresh worker did not complete its private native read", (run : P.Run.t)]
    | Unavailable _ -> fail "original child Run was not independently visible"
  in
  let clock = Eio.Stdenv.clock env in
  try
    Eio.Time.with_timeout_exn clock 10. (fun () ->
      let rec wait () =
        match inspect () with
        | Some ({ phase = Run_admitted { terminal = Some _; _ }; _ } as receipt) ->
          validate receipt
        | Some _ | None ->
          Eio.Time.sleep clock 0.02;
          wait ()
      in
      wait ())
  with
  | Eio.Time.Timeout ->
    let child = snapshot connection original_receipt.child in
    raise_s
      [%sexp
        "fresh child's exact terminal receipt timed out"
      , (Option.map (inspect ()) ~f:(fun receipt ->
           F.Receipt.to_json receipt |> Jsonaf.to_string)
         : string option)
      , (child.session.observed_state : P.Session.observed_state)
      , (child.extension_status : P.Extension_status.t list)]
;;

let private_invocation connection child =
  let status = (snapshot connection child).extension_status in
  match
    List.filter status ~f:(fun item -> P.Extension_status.equal_kind item.kind Invocation)
  with
  | [ invocation ] when String.equal invocation.state "resolved.complete" -> invocation
  | _ ->
    raise_s
      [%sexp
        "expected exactly one completed private native invocation in the child"
      , (status : P.Extension_status.t list)]
;;

let exercise ~sw ~env ~fixture ~provider ~spec =
  let clock = Eio.Stdenv.clock env in
  with_connection ~sw ~env fixture (fun base ->
    let connection, dropped = submit_drop base in
    let initialized = initialize connection in
    let handle =
      H.create ~sw ~clock ~connection ~spec ~mode:Read_write ~subscribe:false ()
      |> checked
    in
    let reference =
      P.Session_ref.create
        ~server_id:initialized.server_id
        ~session_id:(H.session_id handle)
    in
    let attachment () = (H.attachment handle).id in
    let fresh = controls connection reference ~attachment in
    let started = H.start handle ~queue_if_limited:false |> checked in
    let parent =
      F.Parent.create ~session:reference ~generation:started.generation |> checked
    in
    let worker =
      Await.await env "one authorized captured native worker" (fun () ->
        match C.Fresh_runs.offers fresh ~parent with
        | Ok offers ->
          let chosen =
            List.find offers ~f:(fun (offer : F.Offer.t) ->
              String.equal offer.worker "researcher"
              && P.Run.Mode.equal offer.mode Workflow)
          in
          Option.iter chosen ~f:(fun offer ->
            check
              (Option.exists
                 started.prompt_revision
                 ~f:(P.Id.Prompt_revision.equal offer.parent_revision))
              "offer did not carry the exact installed parent revision");
          chosen
        | Error { code = Conflict | Invalid_state; _ } -> None
        | Error error -> raise_s [%sexp "capturing actual worker", (error : P.Error.t)])
    in
    let stale =
      F.Parent.create ~session:reference ~generation:(Int.succ started.generation)
      |> checked
    in
    reject (C.Fresh_runs.offers fresh ~parent:stale) Conflict;
    let key = P.Idempotency_key.of_string "fresh-run:conformance-original" |> checked in
    let intent = F.Intent.create ~offer:worker ~key |> checked in
    let original = F.Receipt_query.of_intent intent in
    check
      (Option.is_none (C.Fresh_runs.receipt fresh original |> checked))
      "receipt lookup created a child";
    let sent =
      H.send_message
        handle
        { kind = Plain_text; text = "Hold the parent's existing turn"; attachments = [] }
      |> checked
    in
    let parent_operation = Option.value_exn sent.operation_id in
    Await.await env "parent's own live provider turn" (fun () ->
      Option.some_if
        (Int.equal (Provider.request_count provider) 1
         && Option.exists
              (snapshot connection reference).session.active_operation
              ~f:(fun operation ->
                P.Id.Operation.equal parent_operation operation.P.Operation.id))
        ());
    reject (C.Fresh_runs.start fresh intent) Interrupted;
    let receipt = Option.value_exn !dropped in
    with_connection ~sw ~env fixture (fun connection ->
      ignore (initialize connection : P.Initialize.Response.t);
      let fresh = controls connection reference ~attachment in
      let terminal = observe_terminal ~env connection fresh ~original ~receipt in
      let invocation = private_invocation connection terminal.child in
      check
        (Option.exists
           (snapshot connection reference).session.active_operation
           ~f:(fun operation ->
             P.Id.Operation.equal parent_operation operation.P.Operation.id))
        "fresh admission changed the parent's already running operation";
      check
        (Int.equal (Provider.request_count provider) 1)
        "worker or receipt used the provider";
      let parent_handle =
        H.attach
          ~sw
          ~clock
          ~connection
          ~session_id:(P.Session_ref.session_id reference)
          ~mode:Read_write
          ~subscribe:false
          ()
        |> checked
      in
      Exn.protect
        ~finally:(fun () -> H.close parent_handle)
        ~f:(fun () ->
          let fresh = H.fresh_runs parent_handle |> checked in
          let original_reply = C.Fresh_runs.start fresh intent |> checked in
          (match original_reply with
           | Admitted replay ->
             check
               (F.Receipt.equal replay terminal)
               "same-key replay returned another child or Run"
           | _ -> fail "same-key replay lost positive original Run evidence");
          let other =
            F.Offer.create
              ~parent
              ~parent_revision:worker.parent_revision
              ~worker:worker.worker
              ~capture_revision:worker.capture_revision
              ~capture_sha256:worker.capture_sha256
              ~mode:Single_turn
            |> checked
          in
          reject
            (C.Fresh_runs.start fresh (F.Intent.create ~offer:other ~key |> checked))
            Idempotency_conflict;
          let changed_key =
            P.Idempotency_key.of_string "fresh-run:unmatched-capture" |> checked
          in
          let changed = F.Intent.create ~offer:other ~key:changed_key |> checked in
          (match C.Fresh_runs.start fresh changed |> checked with
           | Rejected { code = Conflict; _ } -> ()
           | _ -> fail "control admitted a mode with another capture's digest");
          check
            (Option.is_none
               (C.Fresh_runs.receipt fresh (F.Receipt_query.of_intent changed) |> checked))
            "rejected capture reserved a child");
      Provider.release provider ~index:0;
      Await.await env "original parent operation to finish normally" (fun () ->
        Option.some_if
          (Option.is_none (snapshot connection reference).session.active_operation)
          ());
      { intent
      ; original
      ; receipt
      ; principal = initialized.principal.id
      ; parent_attachment = attachment ()
      ; invocation
      }))
;;

let check_replaced_source ~sw ~env ~fixture ~daemon retained =
  let parent = retained.original.parent in
  let old_revision = retained.intent.offer.parent_revision in
  Eio.Path.save
    ~create:(`Or_truncate 0o600)
    Eio.Path.(Eio.Stdenv.fs env / Fixture.prompt_path fixture)
    "<developer>Replacement parent source has no worker declaration.</developer>";
  Support.Daemon_process.signal daemon Stdlib.Sys.sighup;
  with_connection ~sw ~env fixture (fun connection ->
    ignore (initialize connection : P.Initialize.Response.t);
    let revision =
      Await.await env "changed live parent source catalog" (fun () ->
        C.Catalog.prompts connection
        |> checked
        |> List.find_map ~f:(fun prompt ->
          if String.equal prompt.name "smoke"
          then
            Option.filter prompt.current_revision ~f:(fun revision ->
              not (P.Id.Prompt_revision.equal old_revision revision))
          else None))
    in
    let handle =
      H.attach
        ~sw
        ~clock:(Eio.Stdenv.clock env)
        ~connection
        ~session_id:(P.Session_ref.session_id parent.session)
        ~mode:Read_write
        ~subscribe:false
        ()
      |> checked
    in
    Exn.protect
      ~finally:(fun () -> H.close handle)
      ~f:(fun () ->
        let key name = P.Idempotency_key.of_string name |> checked in
        ignore (H.stop handle ~mode:Graceful |> checked : P.Session.t);
        let before =
          Await.await env "parent stopped for explicit source replacement" (fun () ->
            let current = snapshot connection parent.session in
            match current.session.desired_state, current.session.observed_state with
            | Stopped, Stopped -> Some current
            | _ -> None)
        in
        (match
           C.Connection.request_without_history
             connection
             (Session_upgrade_prompt
                { session_id = before.session.id
                ; attachment_id = (H.attachment handle).id
                ; expected_revision = before.revision
                ; target_revision = revision
                ; allow_migration = true
                ; require_current_catalog = false
                ; idempotency_key = key "fresh-run:changed-parent-source"
                })
           |> checked
         with
         | Session_upgrade_prompt { session; _ } ->
           check
             (Int.equal session.generation parent.generation
              && Option.exists
                   session.prompt_revision
                   ~f:(P.Id.Prompt_revision.equal revision))
             "fixture did not replace the exact original source within its generation"
         | _ -> fail "source replacement returned a different operation");
        let controls = H.fresh_runs handle |> checked in
        reject (C.Fresh_runs.receipt controls retained.original) Conflict;
        reject (C.Fresh_runs.start controls retained.intent) Conflict;
        ignore (H.start handle ~queue_if_limited:false |> checked : P.Session.t);
        let stale =
          F.Intent.create ~offer:retained.intent.offer ~key:(key "fresh-run:stale-source")
          |> checked
        in
        (match C.Fresh_runs.start controls stale |> checked with
         | Rejected { code = Conflict; _ } -> ()
         | _ -> fail "a replaced source accepted an original worker under another key");
        check
          (Option.is_none
             (C.Fresh_runs.receipt controls (F.Receipt_query.of_intent stale) |> checked))
          "replaced source reserved a child"))
;;

let check_reopen ~sw ~env ~fixture ~daemon retained =
  let parent = retained.original.parent.session in
  let no_attachment () = fail "receipt inspection attempted to acquire an attachment" in
  with_connection ~sw ~env fixture (fun connection ->
    ignore (initialize connection : P.Initialize.Response.t);
    let current =
      observe_terminal
        ~env
        connection
        (controls connection parent ~attachment:no_attachment)
        ~original:retained.original
        ~receipt:retained.receipt
    in
    check
      (P.Extension_status.equal
         retained.invocation
         (private_invocation connection current.child))
      "receipt-only reopen reissued or lost the original private native invocation");
  with_connection ~sw ~env fixture (fun connection ->
    ignore (initialize ~supported:false connection : P.Initialize.Response.t);
    reject
      (C.Fresh_runs.receipt
         (controls connection parent ~attachment:no_attachment)
         retained.original)
      Incompatible_protocol;
    reject
      (C.Connection.request_without_history
         connection
         (Session_run_fresh_query (Receipt retained.original)))
      Incompatible_protocol);
  let foreign =
    Agent_transport_http.Client.connect
      ~sw
      ~env
      ~uri:(Uri.of_string (sprintf "http://127.0.0.1:%d" (Fixture.http_port fixture)))
      ~bearer_token:(Some (Fixture.admin_token fixture))
      ~notification_capacity:16
    |> checked
  in
  Exn.protect
    ~finally:(fun () -> C.Connection.close foreign)
    ~f:(fun () ->
      let initialized = initialize foreign in
      check
        (not (P.Id.Principal.equal initialized.principal.id retained.principal))
        "foreign principal reused original identity";
      let controls =
        controls foreign parent ~attachment:(fun () -> retained.parent_attachment)
      in
      reject (C.Fresh_runs.receipt controls retained.original) Permission_denied;
      reject (C.Fresh_runs.start controls retained.intent) Permission_denied);
  check_replaced_source ~sw ~env ~fixture ~daemon retained
;;
