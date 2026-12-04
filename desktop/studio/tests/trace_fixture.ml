open! Core
module Protocol = Agent_protocol
module D = Protocol.Developer_common
module Wire = Protocol.Developer_trace_wire
module Testing = Studio_testing.Testing_service
module Capture = Studio_testing.Run_capture
module Repl = Studio_repl.Repl_service
module Transcript = Studio_repl.Repl_transcript
module Trace = Studio_trace.Trace_service
module Receipt = Studio_trace.Trace_receipt
module F = Testing_fixture

type t =
  { connection : Agent_client.Connection.t
  ; trace : Trace.t
  ; capture : Capture.t
  ; source_id : Chatml_source.Id.t
  ; testing : Testing.t
  ; repl : Repl.t
  ; fixture : Testing.Receipt_link.t
  ; before_source : (unit -> unit) ref
  }

let require = F.require
let ok = F.ok

let source =
  "(* Read the exact captured source, including 🍜 and café. *)\n" ^ F.source
  |> String.split ~on:'\n'
  |> String.concat ~sep:"\r\n"
;;

let current_repl service =
  Repl.snapshot service |> Repl.Snapshot.instance |> Option.value_exn
;;

let with_repl clock connection service f =
  let module Connection = Agent_client.Connection in
  let receive () =
    let lease = Connection.claim_notifications connection |> ok in
    Exn.protect
      ~finally:(fun () -> Connection.release_notifications lease)
      ~f:(fun () ->
        let rec loop () =
          match Connection.next_owned_notification lease |> ok with
          | None -> Repl.disconnected service ~connection
          | Some event ->
            Repl.notify service ~connection event |> ok;
            loop ()
        in
        loop ())
  in
  Eio.Fiber.first
    (fun () -> Eio.Fiber.both receive (fun () -> Repl.run_observer service ~clock))
    f
;;

let settle_repl_task clock service =
  Eio.Time.with_timeout_exn clock 10. (fun () ->
    let rec wait () =
      let old = Repl.snapshot service in
      match Repl.Snapshot.tasks old with
      | task :: _ when not (Repl.Task.active task) ->
        (match Protocol.Developer_repl_wire.Task_view.phase (Repl.Task.view task) with
         | Terminal { outcome = Succeeded (Some "8"); _ } -> ()
         | _ -> failwith "Explicit trace Task did not settle with 8")
      | _ ->
        Repl.await_after service old;
        wait ()
    in
    wait ())
;;

let repl_receipts ~clock repl connection =
  let request = F.open_request (Agent_client.Authoring.create connection |> ok) in
  let capture =
    Repl.open_capture
      repl
      ~request
      ~selection:Project
      ~target:One_off_v1
      ~entrypoint:"main"
    |> ok
  in
  let selection =
    Repl.Selection.create
      capture
      ~prompt:(Agent_server.Catalog_identity.prompt_definition "embedded.prompt")
      ~workspace:(Agent_server.Catalog_identity.workspace_definition "embedded.workspace")
  in
  ignore (Repl.perform repl (Create selection) |> ok : Repl.acknowledgement);
  ignore
    (Repl.perform repl (Submit { instance = current_repl repl; source = "Task.pure(8)" })
     |> ok
     : Repl.acknowledgement);
  let task =
    Repl.snapshot repl
    |> Repl.Snapshot.transcript
    |> Transcript.entries
    |> List.last_exn
    |> Transcript.Entry.tasks
    |> List.hd_exn
  in
  with_repl clock connection repl (fun () ->
    ignore (Repl.perform repl (Run_task task) |> ok : Repl.acknowledgement);
    settle_repl_task clock repl);
  capture
;;

let fixture_receipt ~clock testing connection capture =
  F.with_observation ~clock connection testing (fun () ->
    let plan =
      match F.admission connection capture with
      | Capture { fixture = Some fixture; _ } -> fixture
      | _ -> failwith "Trace acceptance has no exact Fixture admission"
    in
    Testing.submit testing ~capture plan |> ok;
    let link, _ = F.await_receipt ~clock testing Fixture_run in
    link)
;;

let find_source connection =
  let authoring = Agent_client.Authoring.create connection |> ok in
  let context =
    Agent_client.Authoring.open_context authoring (F.open_request authoring) |> ok
  in
  let expected = Protocol.Authoring.Context.Expected.of_view context in
  let result =
    Protocol.Authoring.Source_read.List_request.create
      ~context:expected
      ~package_namespace:None
      ~directory:None
    |> ok
    |> Agent_client.Authoring.list_sources authoring
    |> ok
  in
  let source =
    Protocol.Authoring.Source_read.List_result.sources result
    |> List.find_exn ~f:(fun source ->
      String.equal
        (Protocol.Authoring.Source.id source |> Chatml_source.Id.relative_path)
        "src/main.chatml")
  in
  let request = Protocol.Authoring.Context.Close_request.create ~expected in
  ignore
    (Agent_client.Authoring.close_context authoring request |> ok
     : Protocol.Authoring.Context.Close_result.t);
  Protocol.Authoring.Source.id source
;;

let receipts t = Receipt.testing t.testing @ Receipt.repl t.repl

let with_services ~env ~root f =
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run (fun sw ->
    F.with_host ~repl:true ~source ~sw ~env ~root ~live:true (fun host ->
      F.with_connection ~repl:true host (fun connection ->
        let testing = Testing.create connection |> ok in
        let capture = F.open_capture testing connection in
        let repl = Repl.create connection |> ok in
        let repl_capture = repl_receipts ~clock repl connection in
        let fixture = fixture_receipt ~clock testing connection capture in
        let source_id = find_source connection in
        let before_source = ref Fn.id in
        let trace =
          Trace.create connection ~resolve_capture:(fun ~connection:authorized receipt ->
            !before_source ();
            if
              phys_equal connection authorized
              && Capture.Summary.equal (Receipt.capture receipt) (Capture.summary capture)
            then Ok capture
            else
              Error
                (Protocol.Error.create
                   Operation_not_found
                   ~message:"Original capture no longer retained"
                   ~retryable:false
                   ()))
          |> ok
        in
        let t =
          { connection; trace; capture; source_id; testing; repl; fixture; before_source }
        in
        Trace.set_receipts trace (receipts t);
        Exn.protect
          ~finally:(fun () ->
            ignore (Capture.close capture : (_, _) result);
            ignore (Capture.close repl_capture : (_, _) result))
          ~f:(fun () -> f ~clock host t))))
;;

let page t =
  match Trace.Snapshot.status (Trace.snapshot t.trace) with
  | Page page -> page
  | Failed error -> raise_s [%sexp "Trace page", (error : Protocol.Error.t)]
  | _ -> failwith "Real recorded trace has no authorized page"
;;

let source_site t =
  let rec advance remaining =
    if remaining <= 0 then failwith "No exact source event in bounded trace";
    let page = page t in
    match
      List.find_map (Trace.Page.events page) ~f:(fun event ->
        Option.bind (Wire.Event.site event) ~f:(fun location ->
          Option.some_if
            (Chatml_source.Id.equal t.source_id (Wire.Location.source location))
            (Wire.Event.sequence event, location)))
    with
    | Some site -> site
    | None ->
      require (Trace.Page.next page) "Fixture retained no authored site";
      Trace.next t.trace;
      advance (remaining - 1)
  in
  advance 32
;;

let with_trace_transport host ~map_principal ~before_capabilities f =
  let module Client = Agent_client in
  let inner = Agent_server.Embedded.connect_host host |> ok in
  let request command =
    let open Result.Let_syntax in
    let%bind response = Client.Connection.request inner command in
    match response with
    | Protocol.Public.Result.Non_history receipt ->
      (match Protocol.Public.Result.Non_history.value receipt with
       | Protocol_initialize response ->
         let%bind response =
           Protocol.Initialize.Response.create
             ~protocol_name:response.protocol_name
             ~selected_version:response.selected_version
             ~implementation:response.implementation
             ~server_id:response.server_id
             ~enabled_features:response.enabled_features
             ~extensions:response.extensions
             ~principal:(map_principal response.principal)
             ~limits:response.limits
             ~event_retention:response.event_retention
             ~timing:response.timing
             ~server_time:response.server_time
         in
         let%map receipt =
           Protocol.Public.Result.Non_history.of_internal (Protocol_initialize response)
         in
         Protocol.Public.Result.Non_history receipt
       | _ -> Ok response)
    | _ -> Ok response
  in
  let request_trace ~max_request_bytes:_ ~bound:_ request =
    let open Result.Let_syntax in
    (match request with
     | Wire.Request.Capabilities -> before_capabilities ()
     | Page _ -> ());
    let%bind capabilities = Client.Connection.trace_capabilities inner in
    let limits = Wire.Capabilities.limits capabilities in
    let%bind response = Client.Connection.request_trace inner ~limits request in
    Wire.Response.to_json response ~limits
  in
  let absent () =
    Error
      (Protocol.Error.create
         Invalid_state
         ~message:"Only trace is configured"
         ~retryable:false
         ())
  in
  let transport =
    Client.Transport.create_with_developer_repl_trace
      ~request
      ~request_developer:(fun ~bound:_ _ -> absent ())
      ~request_repl:(fun ~max_request_bytes:_ ~bound:_ _ -> absent ())
      ~request_trace
      ~next_notification:(fun () -> None)
      ~close:(fun () -> Client.Connection.close inner)
  in
  let connection = Client.Connection.create transport in
  Exn.protect
    ~finally:(fun () -> Client.Connection.close connection)
    ~f:(fun () ->
      ignore
        (Client.Session_handle.initialize_with_features
           connection
           ~implementation_name:"ochat Studio trace authority fixture"
           ~implementation_version:"1"
           ~features:[ D.Features.run; Wire.Features.trace ]
         |> ok
         : Protocol.Initialize.Response.t);
      f connection)
;;

let verify_reconnect_fence host t ~links =
  let entered, signal_entered = Eio.Promise.create () in
  let release, signal_release = Eio.Promise.create () in
  with_trace_transport
    host
    ~map_principal:Fn.id
    ~before_capabilities:(fun () ->
      Eio.Promise.resolve signal_entered ();
      Eio.Promise.await release)
    (fun delayed ->
       with_trace_transport
         host
         ~map_principal:(fun principal ->
           let id = Protocol.Id.Principal.of_string "pri_trace_fixture_foreign" |> ok in
           { principal with id })
         ~before_capabilities:Fn.id
         (fun foreign ->
            Eio.Fiber.both
              (fun () ->
                 match Trace.reconnect t.trace delayed with
                 | Error { code = Lease_stale; _ } -> ()
                 | _ -> failwith "Superseded same-origin reconnect returned authority")
              (fun () ->
                 Eio.Promise.await entered;
                 require
                   (Result.is_error (Trace.reconnect t.trace foreign))
                   "Foreign Initialize did not revoke the old trace projection";
                 Trace.set_receipts t.trace links;
                 Eio.Promise.resolve signal_release ())));
  let snapshot = Trace.snapshot t.trace in
  require
    (List.is_empty (Trace.Snapshot.receipts snapshot))
    "Retired receipt links were reinstalled";
  match Trace.Snapshot.status snapshot with
  | Unauthorized -> ()
  | _ -> failwith "Delayed same-origin capabilities revived revoked trace"
;;

let verify_source_fence host t ~sequence =
  let entered, signal_entered = Eio.Promise.create () in
  let release, signal_release = Eio.Promise.create () in
  let finished, signal_finished = Eio.Promise.create () in
  (t.before_source
   := fun () ->
        Eio.Promise.resolve signal_entered ();
        Eio.Promise.await release);
  Exn.protect
    ~finally:(fun () -> t.before_source := Fn.id)
    ~f:(fun () ->
      Eio.Fiber.both
        (fun () ->
           require
             (Option.is_none (Trace.open_source t.trace ~sequence))
             "Delayed source access survived a fresh same-locator endpoint";
           Eio.Promise.resolve signal_finished ())
        (fun () ->
           Eio.Promise.await entered;
           F.with_connection ~repl:true host (fun fresh ->
             Trace.reconnect t.trace fresh |> ok;
             (match Capture.read_source t.capture ~connection:fresh t.source_id with
              | Error { code = Operation_not_found; _ } -> ()
              | _ -> failwith "A fresh trace endpoint read an old physical source context");
             require
               (Int.equal (Trace.Page.number (page t)) 1)
               "Fresh authority reused the existing trace cursor";
             Eio.Promise.resolve signal_release ();
             Eio.Promise.await finished;
             Trace.reconnect t.trace t.connection |> ok)))
;;

let verify_resume ~clock t =
  F.with_observation ~clock t.connection t.testing (fun () ->
    let plan = F.live_plan (`String "test exact cancellation") in
    Testing.submit t.testing ~capture:t.capture plan |> ok;
    let lookup =
      match Testing.Snapshot.activity (Testing.snapshot t.testing) with
      | Tracked { attempt; _ } -> Testing.Attempt.lookup attempt
      | _ -> failwith "Resume fixture was not admitted"
    in
    let locator = Wire.Locator.Command lookup in
    Trace.set_receipts t.trace (receipts t);
    Trace.select t.trace locator;
    let rec incomplete_tail () =
      match Trace.Snapshot.status (Trace.snapshot t.trace) with
      | Page page when Trace.Page.incomplete page ->
        if Trace.Page.next page
        then (
          Trace.next t.trace;
          incomplete_tail ())
        else ()
      | No_recording | Unavailable ->
        Eio.Time.sleep clock 0.005;
        Trace.resume t.trace;
        incomplete_tail ()
      | _ -> failwith "Real Live trace did not expose an incomplete retained prefix"
    in
    Eio.Time.with_timeout_exn clock 10. incomplete_tail;
    Testing.cancel t.testing lookup |> ok;
    let link, _ = F.await_receipt ~clock t.testing Live_run in
    require
      (Wire.Locator.equal locator (Receipt.command_locator link))
      "Terminal run retargeted the incomplete receipt";
    let rec terminal () =
      let current = page t in
      if Trace.Page.next current
      then (
        Trace.next t.trace;
        terminal ())
      else if Trace.Page.incomplete current
      then (
        Trace.resume t.trace;
        Eio.Time.sleep clock 0.005;
        terminal ())
      else (
        match Trace.Page.terminal current |> Option.map ~f:Wire.Terminal.disposition with
        | Some Cancelled -> ()
        | _ -> failwith "Resuming the original Live trace did not reach cancellation")
    in
    Trace.resume t.trace;
    Eio.Time.with_timeout_exn clock 10. terminal;
    printf "TRACE_RESUMED_REAL_LIVE_CANCELLED\n%!")
;;

let verify_routed ~clock host t links =
  let find kind =
    List.find_exn links ~f:(fun receipt -> Receipt.equal_kind kind (Receipt.kind receipt))
  in
  F.with_connection ~repl:true host (fun original_repl_connection ->
    let testing_connection = ref t.connection in
    let repl_connection = ref original_repl_connection in
    let verifications = ref 0 in
    let before_verify = ref Fn.id in
    let trace =
      Trace.create_routed ~route:(fun receipt ->
        let owner =
          match Receipt.kind receipt with
          | Check | Fixture | Live -> fun () -> !testing_connection
          | Statement | Task -> fun () -> !repl_connection
        in
        let connection = owner () in
        Some
          (Trace.Route.create
             connection
             ~current:(fun () -> phys_equal (owner ()) connection)
             ~verify:(fun () ->
               Int.incr verifications;
               !before_verify ();
               Ok ())
             ~resolve_capture:(fun () -> Ok t.capture)))
    in
    let require_page kind =
      let snapshot = Trace.snapshot trace in
      require
        (Option.exists (Trace.Snapshot.selected snapshot) ~f:(Receipt.equal (find kind)))
        "Routed selection changed the exact producer receipt";
      match Trace.Snapshot.status snapshot with
      | Page page ->
        require (Int.equal (Trace.Page.number page) 1) "Routed receipt kept another page"
      | _ -> failwith "Routed receipt did not return its real first trace page"
    in
    Trace.set_receipts trace ~select:(find Fixture) links;
    require_page Fixture;
    let sequence, _ = source_site { t with trace } in
    let _, excerpt = Trace.open_source trace ~sequence |> Option.value_exn in
    let deferred_focus = Trace.navigation_guard trace excerpt |> Option.value_exn in
    Trace.finish_source trace excerpt Revealed;
    require (deferred_focus ()) "Successful reveal abandoned the current focus request";
    F.with_connection ~repl:true host (fun replacement ->
      testing_connection := replacement;
      (* The producer's receipt and outcome survive. A render before the
         receipt-change callback must still withdraw the old cached page. *)
      let snapshot = Trace.snapshot trace in
      require
        (match Trace.Snapshot.status snapshot, Trace.Snapshot.source snapshot with
         | Unauthorized, Closed -> true
         | _ -> false)
        "An unchanged receipt retained a page or excerpt from a superseded connection";
      require (not (deferred_focus ())) "A superseded route retained deferred focus";
      Trace.deactivate trace;
      let previous = !verifications in
      Trace.set_receipts trace links;
      require (Int.equal previous !verifications) "Hidden receipts verified an endpoint";
      require
        (List.exists
           (Trace.Snapshot.receipts (Trace.snapshot trace))
           ~f:(Receipt.equal (find Fixture)))
        "Hidden Traces discarded permitted receipt metadata";
      Trace.activate trace;
      require_page Fixture;
      require (!verifications > previous) "Reopening did not verify the fresh endpoint";
      let entered, enter = Eio.Promise.create () in
      let released, release = Eio.Promise.create () in
      (before_verify
       := fun () ->
            Eio.Promise.resolve enter ();
            Eio.Promise.await released);
      Eio.Time.with_timeout_exn clock 10. (fun () ->
        Eio.Fiber.both
          (fun () -> Trace.select_receipt trace (find Statement))
          (fun () ->
             Eio.Promise.await entered;
             Trace.deactivate trace;
             before_verify := Fn.id;
             let previous = !verifications in
             Trace.set_receipts trace links;
             Eio.Promise.resolve release ();
             require
               (Int.equal previous !verifications)
               "Hidden update reverified a route"));
      require
        (match Trace.Snapshot.status (Trace.snapshot trace) with
         | No_receipt -> true
         | _ -> false)
        "A held verification published its page after Traces closed";
      Trace.activate trace;
      require_page Statement);
    testing_connection := t.connection;
    Trace.select_receipt trace (find Statement);
    require_page Statement;
    Trace.select_receipt trace (find Task);
    require_page Task;
    with_trace_transport
      host
      ~before_capabilities:Fn.id
      ~map_principal:(fun principal ->
        let scopes = Set.remove principal.scopes Protocol.Scope.Developer_repl in
        { principal with scopes })
      (fun reduced ->
         repl_connection := reduced;
         require
           (match Trace.Snapshot.status (Trace.snapshot trace) with
            | Unauthorized -> true
            | _ -> false)
           "The old REPL trace survived its physical route retirement";
         Trace.set_receipts trace links;
         require
           (not
              (List.exists
                 (Trace.Snapshot.receipts (Trace.snapshot trace))
                 ~f:(Receipt.equal (find Task))))
           "The reduced grant still exposed the REPL receipt";
         Trace.select_receipt trace (find Fixture);
         require_page Fixture))
;;

let verify_working_range source_id location =
  let module Source = Studio_trace.Trace_source in
  let captured =
    Chatml_source.create
      source_id
      ~contents:source
      ~expected_digest:None
      ~max_bytes:None
      ~checkpoint:Eio.Fiber.check
    |> Or_error.ok_exn
  in
  let destination =
    Chatml_source.Id.create
      ~package_namespace:"authorized-working-copy"
      ~relative_path:(Chatml_source.Id.relative_path source_id)
    |> Or_error.ok_exn
  in
  let local =
    Source.working_location captured location ~destination |> Option.value_exn
  in
  let span = Chatml_source.Location.span local in
  require
    (Chatml_source.Id.equal (Chatml_source.Location.source local) destination
     && Int.equal span.left.offset (Wire.Location.start_byte location)
     && Int.equal span.right.offset (Wire.Location.end_byte location)
     && Int.equal span.left.line (Wire.Location.start_line location))
    "The working editor lost exact UTF-8 byte offsets or CRLF coordinates";
  require
    (Option.is_none
       (Source.working_location
          (Chatml_source.reidentify captured ~id:destination)
          location
          ~destination))
    "Equal bytes and relative path from another source authorized navigation"
;;

let verify ~root =
  Eio_main.run (fun env ->
    with_services ~env ~root (fun ~clock host t ->
      let original = Receipt.command_locator t.fixture in
      let first_page = page t in
      require
        (Trace.Page.next first_page)
        "Real Fixture trace did not have multiple pages";
      Trace.next t.trace;
      require
        (Int.equal (Trace.Page.number (page t)) 2)
        "Next did not advance the bound page";
      Trace.previous t.trace;
      require
        (Int.equal (Trace.Page.number (page t)) 1)
        "Previous did not reauthorize the first page";
      let sequence, location = source_site t in
      verify_working_range t.source_id location;
      let selected, proof = Trace.open_source t.trace ~sequence |> Option.value_exn in
      require
        (Wire.Locator.equal original (Receipt.locator selected))
        "Source retargeted another receipt";
      let module Source = Studio_trace.Trace_source in
      (match Source.line_endings proof with
       | Cr_lf -> ()
       | _ -> failwith "Captured source line endings were inferred from the working copy");
      require
        (String.equal
           (Source.excerpt proof
            |> fun excerpt ->
            String.sub
              excerpt
              ~pos:(Source.start_in_excerpt proof)
              ~len:(Source.end_in_excerpt proof - Source.start_in_excerpt proof))
           (String.sub
              source
              ~pos:(Wire.Location.start_byte location)
              ~len:(Wire.Location.end_byte location - Wire.Location.start_byte location)))
        "Captured source highlight did not repeat the exact authorized bytes";
      Trace.finish_source t.trace proof Historical;
      (match Trace.Snapshot.source (Trace.snapshot t.trace) with
       | Historical_excerpt _ -> ()
       | _ -> failwith "Authorized historical source was not retained");
      verify_resume ~clock t;
      let links = receipts t in
      verify_routed ~clock host t links;
      Trace.set_receipts t.trace links;
      let select_kind locate =
        let receipt =
          List.find_exn links ~f:(fun receipt -> locate (Receipt.locator receipt))
        in
        Trace.select t.trace (Receipt.locator receipt);
        require
          (not (List.is_empty (Trace.Page.events (page t))))
          "Actual REPL trace was empty"
      in
      select_kind (function
        | Repl_statement _ -> true
        | Command _ | Repl_task _ -> false);
      require (not (Trace.can_reveal t.trace proof)) "Retired source proof still revealed";
      select_kind (function
        | Repl_task _ -> true
        | Command _ | Repl_statement _ -> false);
      Trace.select t.trace original;
      let sequence, _ = source_site t in
      Eio.Time.with_timeout_exn clock 10. (fun () -> verify_source_fence host t ~sequence);
      let sequence, _ = source_site t in
      Capture.close t.capture |> ok;
      require
        (Option.is_none (Trace.open_source t.trace ~sequence))
        "Expired capture disclosed source";
      (match Trace.Snapshot.source (Trace.snapshot t.trace) with
       | Expired | Unavailable -> ()
       | _ -> failwith "Unavailable original source did not have a distinct outcome");
      require
        (not (List.is_empty (Trace.Page.events (page t))))
        "Source failure removed authorized trace";
      Trace.disconnected t.trace ~connection:t.connection;
      (match Trace.Snapshot.status (Trace.snapshot t.trace) with
       | Offline -> ()
       | _ -> failwith "Old trace projection survived disconnect");
      Eio.Time.with_timeout_exn clock 10. (fun () -> verify_reconnect_fence host t ~links);
      printf
        "OCH-810 real Fixture/statement/Task, bounded pages, exact captured source, \
         source expiry and reauthorized reconnect passed\n\
         %!"))
;;
