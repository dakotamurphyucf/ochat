open! Core
module F = Testing_fixture
module Fixture = Repl_fixture
module Service = Studio_repl.Repl_service
module Transcript = Studio_repl.Repl_transcript
module R = Service.Wire
module C = Agent_client.Connection
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Input = Gpuio_eio.Text_input
module Bonsai = Bonsai.Cont
module Effect = Bonsai.Effect
module Workspace = Studio_repl_native.Repl_workspace
module UI = Ochat_desktop_ui

let close connection f = Exn.protect ~f ~finally:(fun () -> C.close connection)
let transcript service = Service.Snapshot.transcript (Service.snapshot service)
let last service = Transcript.entries (transcript service) |> List.last_exn

let receipt_text service =
  Transcript.Entry.output (last service)
  |> List.map ~f:Transcript.Output.text
  |> String.concat ~sep:"\n"
;;

let exact_42 service =
  F.require
    (String.is_substring (receipt_text service) ~substring:"int = 42")
    "Embedded REPL did not return the typed expression and value"
;;

let expect_clear = function
  | Service.Statement { clear_draft = true } -> ()
  | Applied | Statement { clear_draft = false } ->
    failwith "Host did not accept the exact expression"
;;

let is_uncertain service =
  match Service.Snapshot.operation (Service.snapshot service) with
  | Uncertain _ -> true
  | Idle | Sending _ -> false
;;

let denied error =
  Agent_protocol.Error.equal_code error.Agent_protocol.Error.code Permission_denied
;;

let expect_denied = function
  | Error error when denied error -> ()
  | Ok _ | Error _ -> failwith "The changed Developer authorization was accepted"
;;

let check_withheld service =
  let snapshot = Service.snapshot service in
  F.require
    (Option.is_some (Service.Snapshot.withheld snapshot)
     && Option.is_none (Service.Snapshot.instance snapshot)
     && List.is_empty (Transcript.entries (Service.Snapshot.transcript snapshot))
     && List.is_empty (Service.Snapshot.tasks snapshot)
     && Option.is_none (Service.Snapshot.continuation snapshot)
     && not (Service.authorized service))
    "A replacement with insufficient authority disclosed the original REPL"
;;

let without_repl_scope (response : Agent_protocol.Initialize.Response.t) =
  let principal = response.principal in
  let scopes = Set.remove principal.scopes Agent_protocol.Scope.Developer_repl in
  { response with principal = { principal with scopes } }
;;

let different_principal (response : Agent_protocol.Initialize.Response.t) =
  let id = Agent_protocol.Id.Principal.create () in
  { response with principal = { response.principal with id } }
;;

let verify_external_reset host service connection selection =
  let other = Fixture.connect host in
  close other (fun () ->
    let module Client = Agent_client.Developer_repl_connection in
    let client = Client.create other |> F.ok in
    let fresh_key () =
      Agent_protocol.Id.Transaction.create ()
      |> Agent_protocol.Id.Transaction.to_string
      |> Agent_protocol.Idempotency_key.of_string
      |> F.ok
    in
    let reset_external prior =
      let wire = Service.Instance.wire prior in
      let reset =
        R.Current_epoch.create
          ~instance:(R.View.instance wire)
          ~epoch:(R.View.epoch wire)
          ~key:(fresh_key ())
        |> Client.reset_and_wait client
        |> F.ok
      in
      F.require
        (not (R.Wire_id.Epoch.equal (R.View.epoch reset) (R.View.epoch wire)))
        "The second physical client failed to rotate the exact instance's epoch";
      reset
    in
    let original = Fixture.instance service in
    let external_epoch = reset_external original in
    (* Studio still holds the prior locally current observation. Its guarded
       Close must therefore reach the real host and be rejected there. *)
    (match Service.perform service (Close original) with
     | Error error when R.Observed_close_rejection.is_epoch_changed error -> ()
     | _ -> failwith "The host accepted Close after the second client rotated its epoch");
    let snapshot = Service.snapshot service in
    let resolved =
      match Service.Snapshot.operation snapshot with
      | Idle -> true
      | Sending _ | Uncertain _ -> false
    in
    F.require
      (resolved
       && (not (Service.can_retry service))
       && Option.is_none (Service.Snapshot.instance snapshot)
       && Service.can_create service
       && Option.exists (Service.Snapshot.notice snapshot) ~f:(fun message ->
         String.is_substring message ~substring:"observed REPL epoch is no longer current")
      )
      "The definitive stale Close left impossible retry or hid explicit recovery";
    R.Completion_request.create
      ~limits:(R.Capabilities.limits (Client.capabilities client))
      ~instance:(R.View.instance external_epoch)
      ~epoch:(R.View.epoch external_epoch)
      ~expected_revision:(R.View.revision external_epoch)
      ~path:[]
      ~prefix:""
      ~limit:1
    |> F.ok
    |> Client.complete client
    |> F.ok
    |> ignore;
    Service.perform service (Create selection) |> F.ok |> ignore;
    let original = Fixture.instance service in
    F.require
      (not
         (R.Wire_id.Instance.equal
            (R.View.instance external_epoch)
            (R.View.instance (Service.Instance.wire original))))
      "Recovery adopted the new externally owned epoch instead of creating a fresh \
       capture";
    R.Current_epoch.create
      ~instance:(R.View.instance external_epoch)
      ~epoch:(R.View.epoch external_epoch)
      ~key:(fresh_key ())
    |> Client.close_observed_epoch_and_wait client
    |> F.ok;
    Fixture.submit service "Task.pure(8)" |> F.ok |> expect_clear;
    let task = Fixture.task service in
    Service.disconnected service ~connection;
    let reset = reset_external original in
    Service.reconnect service ~connection:other |> F.ok;
    check_withheld service;
    F.require
      (List.for_all
         [ Service.Action.Close original
         ; Reset original
         ; Run_task task
         ; Submit { instance = original; source = "3" }
         ]
         ~f:(fun action -> Result.is_error (Service.perform service action)))
      "The retained stale snapshot allowed a control against the external epoch";
    R.Current_epoch.create
      ~instance:(R.View.instance reset)
      ~epoch:(R.View.epoch reset)
      ~key:(fresh_key ())
    |> Client.close_observed_epoch_and_wait client
    |> F.ok)
;;

let with_reconciled_close host service connection f =
  let stale_host = Fixture.connect host ~close_observed_epoch:false in
  close stale_host (fun () ->
    Service.disconnected service ~connection;
    Service.reconnect service ~connection:stale_host |> F.ok;
    F.require
      (Service.authorized service && not (Service.close_supported service))
      "An earlier endpoint unexpectedly negotiated observed Close";
    let instance = Fixture.instance service in
    (match Service.perform service (Close instance) with
     | Error error when Agent_protocol.Error.equal_code error.code Incompatible_protocol
       -> ()
     | _ -> failwith "Studio used an instance-wide fallback on the earlier endpoint");
    Fixture.submit service "21 + 21" |> F.ok |> expect_clear;
    exact_42 service;
    Service.disconnected service ~connection:stale_host);
  let original = ref None in
  let lost =
    Fixture.connect host ~after_request:(fun request result ->
      match request, result with
      | R.Request.Close_observed_epoch_and_wait request, Ok Close_observed_epoch_and_wait
        ->
        original := Some request;
        Error
          (Agent_protocol.Error.create
             Interrupted
             ~message:"Acceptance transport lost the committed Close reply"
             ~retryable:true
             ())
      | _ -> result)
  in
  close lost (fun () ->
    Service.reconnect service ~connection:lost |> F.ok;
    F.require
      (Result.is_error (Service.perform service (Close (Fixture.instance service)))
       && is_uncertain service)
      "The admitted observed Close lost exact receipt custody";
    Service.disconnected service ~connection:lost);
  let unsupported = Fixture.connect host ~close_observed_epoch:false in
  close unsupported (fun () ->
    Service.reconnect service ~connection:unsupported |> F.ok;
    check_withheld service;
    F.require
      ((not (Service.can_retry service)) && Result.is_error (Service.retry service))
      "The unnegotiated endpoint replayed the pending observed Close";
    Service.disconnected service ~connection:unsupported);
  let unconfirmed =
    Fixture.connect host ~after_request:(fun request result ->
      match request, result with
      | R.Request.Close_observed_epoch_and_wait _, Ok Close_observed_epoch_and_wait ->
        Error
          (Agent_protocol.Error.create
             Lease_stale
             ~message:"Acceptance transport cannot verify the original request lease"
             ~retryable:false
             ())
      | _ -> result)
  in
  close unconfirmed (fun () ->
    Service.reconnect service ~connection:unconfirmed |> F.ok;
    F.require
      (Result.is_error (Service.retry service)
       && Service.can_retry service
       && is_uncertain service)
      "A generic lease failure resolved an unknown guarded Close";
    Service.disconnected service ~connection:unconfirmed);
  let seen = ref false in
  let final =
    Fixture.connect host ~after_request:(fun request result ->
      (match request with
       | R.Request.Close_observed_epoch_and_wait replay when not !seen ->
         let expected = Option.value_exn !original in
         F.require
           (Agent_protocol.Idempotency_key.equal
              (R.Current_epoch.key expected)
              (R.Current_epoch.key replay)
            && R.Wire_id.Instance.equal
                 (R.Current_epoch.instance expected)
                 (R.Current_epoch.instance replay)
            && R.Wire_id.Epoch.equal
                 (R.Current_epoch.epoch expected)
                 (R.Current_epoch.epoch replay))
           "Close reconciliation changed its instance, epoch or key";
         seen := true
       | _ -> ());
      result)
  in
  close final (fun () ->
    Service.reconnect service ~connection:final |> F.ok;
    check_withheld service;
    F.require (Service.can_retry service) "Supported endpoint lost the original Close";
    Service.retry service |> F.ok |> ignore;
    F.require
      (!seen && Option.is_none (Service.Snapshot.instance (Service.snapshot service)))
      "Exact Close retry did not retire Studio's original instance";
    f final)
;;

let verify env ~root =
  Eio.Switch.run (fun sw ->
    F.with_host ~repl:true ~source:Fixture.source ~sw ~env ~root ~live:false (fun host ->
      let delivered = ref [] in
      let wait_for = ref None in
      let drop = ref false in
      let connection =
        Fixture.connect host ~after_request:(fun request response ->
          match (request : R.Request.t) with
          | Submit request ->
            delivered := R.Submit.key request :: !delivered;
            (match !wait_for with
             | Some (seen, release) ->
               Eio.Promise.resolve seen ();
               Eio.Promise.await release
             | None -> ());
            if !drop
            then (
              drop := false;
              Error
                (Agent_protocol.Error.create
                   Interrupted
                   ~message:"Acceptance transport lost the original Submit reply"
                   ~retryable:true
                   ()))
            else response
          | _ -> response)
      in
      close connection (fun () ->
        let service = Service.create connection |> F.ok in
        let capture, selection = Fixture.open_capture service connection in
        F.require (Service.can_create service) "Embedded REPL authorization is absent";
        Service.perform service (Create selection) |> F.ok |> ignore;
        let initial = Fixture.instance service in
        let initial_wire = Service.Instance.wire initial in
        let completion =
          Service.complete service ~instance:initial ~path:[ "Task" ] ~prefix:"p" |> F.ok
        in
        F.require
          (List.mem (R.Completion_page.names completion) "pure" ~equal:String.equal)
          "The current host scope omitted Task.pure";
        Fixture.submit service "21 + 21" |> F.ok |> expect_clear;
        exact_42 service;
        let info =
          Service.inspect service (last service) ~statement_index:0 ~selector:Expression
          |> F.ok
        in
        F.require
          (String.equal
             "int"
             (R.Submission.Rendered_type.text (R.Type_inspection.rendered info)))
          "The qualified type inspection did not return int";
        let clock = Eio.Stdenv.clock env in
        Fixture.with_observer ~clock connection service (fun () ->
          Fixture.submit service "Task.pure(8)" |> F.ok |> expect_clear;
          F.require
            (List.is_empty (Service.Snapshot.tasks (Service.snapshot service)))
            "Submitting a Task expression started work";
          let pure = Fixture.task service in
          Service.perform service (Run_task pure) |> F.ok |> ignore;
          let receipt = Fixture.await_task ~clock service in
          (match R.Task_view.phase receipt with
           | Terminal { execution_started = true; outcome = Succeeded (Some "8") } -> ()
           | _ -> failwith "Explicit Task did not produce 8");
          F.require
            (Result.is_error (Service.perform service (Run_task pure)))
            "Task reran for the same row";
          (Fixture.submit
             service
             "Task.bind(Task.pure(0), fun n -> let rec count k total = if k == 0 then \
              total else count(k - 1, total + 1) in Task.pure(count(50000000, n)))"
           |> F.ok
           |> function
           | Service.Statement { clear_draft = true } -> ()
           | _ -> failwith (receipt_text service));
          Service.perform service (Run_task (Fixture.task service)) |> F.ok |> ignore;
          Service.cancel_task service ~observed:(Service.snapshot service) |> F.ok;
          match R.Task_view.phase (Fixture.await_task ~clock service) with
          | Terminal { outcome = Cancelled; _ } -> ()
          | _ -> failwith "Targeted Task cancellation did not produce a Cancelled receipt");
        Fixture.submit service "(" |> F.ok |> expect_clear;
        F.require
          (Option.equal
             String.equal
             (Service.Snapshot.continuation (Service.snapshot service))
             (Some "("))
          "Incomplete submission did not retain the acknowledged prefix";
        Fixture.submit service "21 + 21)" |> F.ok |> expect_clear;
        exact_42 service;
        F.require
          (Option.is_none (Service.Snapshot.continuation (Service.snapshot service)))
          "The completed suffix kept the previous continuation";
        (match Fixture.submit service ")" |> F.ok with
         | Statement { clear_draft = false } -> ()
         | _ -> failwith "Rejected syntax cleared the draft");
        let wait, seen = Eio.Promise.create () in
        let release, _ = Eio.Promise.create () in
        wait_for := Some (seen, release);
        Eio.Fiber.first
          (fun () -> Fixture.submit service "40 + 2" |> F.ok |> ignore)
          (fun () -> Eio.Promise.await wait);
        wait_for := None;
        F.require
          (is_uncertain service)
          "Cancelling the waiter discarded its original key";
        Service.cancel_statement service ~observed:(Service.snapshot service) |> F.ok;
        (Service.retry service
         |> F.ok
         |> function
         | Service.Statement { clear_draft = true } -> ()
         | _ -> failwith (receipt_text service));
        exact_42 service;
        (match !delivered with
         | a :: b :: _ ->
           F.require
             (Agent_protocol.Idempotency_key.equal a b)
             "Cancelled waiter changed the original key"
         | _ -> failwith "Waiter fixture never reached real Embedded transport");
        drop := true;
        F.require
          (Result.is_error (Fixture.submit service "21 + 21"))
          "Reply-loss seam did not run";
        F.require (is_uncertain service) "Loss did not retain canonical pending Submit";
        let original_key = List.hd_exn !delivered in
        let wait_inspection = ref None in
        let replacement =
          Fixture.connect host ~after_request:(fun request result ->
            (match request with
             | R.Request.Submit request ->
               F.require
                 (Agent_protocol.Idempotency_key.equal
                    original_key
                    (R.Submit.key request))
                 "Reconnect synthesized a new Submit key"
             | Inspect_type _ ->
               Option.iter !wait_inspection ~f:(fun (seen, release) ->
                 Eio.Promise.resolve seen ();
                 Eio.Promise.await release)
             | _ -> ());
            result)
        in
        close replacement (fun () ->
          Service.disconnected service ~connection;
          Service.reconnect service ~connection:replacement |> F.ok;
          F.require
            (is_uncertain service)
            "Reconnect resolved work without an authoritative receipt";
          Service.retry service |> F.ok |> expect_clear;
          exact_42 service;
          Service.disconnected service ~connection;
          F.require
            (Service.Snapshot.online (Service.snapshot service))
            "Old disconnect fenced the new host";
          let wait, seen = Eio.Promise.create () in
          let release, finish = Eio.Promise.create () in
          wait_inspection := Some (seen, release);
          let inspected = ref None in
          Eio.Fiber.both
            (fun () ->
               inspected
               := Some
                    (Service.inspect
                       service
                       (last service)
                       ~statement_index:0
                       ~selector:Expression))
            (fun () ->
               Eio.Promise.await wait;
               Service.disconnected service ~connection:replacement;
               F.require
                 ((not (Service.Snapshot.online (Service.snapshot service)))
                  && Option.is_none (Service.Snapshot.withheld (Service.snapshot service))
                 )
                 "Ordinary disconnect withheld the previously authorized projection";
               exact_42 service;
               let denied_endpoint =
                 Fixture.connect host ~initialize:without_repl_scope
               in
               close denied_endpoint (fun () ->
                 Service.reconnect service ~connection:denied_endpoint |> expect_denied;
                 check_withheld service);
               Eio.Promise.resolve finish ());
          F.require
            (Option.exists !inspected ~f:Result.is_error)
            "A deferred read returned protected content after authorization changed";
          check_withheld service;
          let foreign = Fixture.connect host ~initialize:different_principal in
          close foreign (fun () ->
            Service.reconnect service ~connection:foreign |> expect_denied;
            check_withheld service);
          let denied_lookup = ref false in
          let capture_denied =
            Fixture.connect host ~after_request:(fun request response ->
              match (request : R.Request.t) with
              | Observe _ ->
                (match response with
                 | Ok (Observe _) -> denied_lookup := true
                 | _ -> ());
                Error
                  (Agent_protocol.Error.create
                     Permission_denied
                     ~message:"Acceptance revoked capture grant"
                     ~retryable:false
                     ())
              | _ -> response)
          in
          close capture_denied (fun () ->
            Service.reconnect service ~connection:capture_denied |> expect_denied;
            F.require
              !denied_lookup
              "Reconnect did not check the retained capture with the host";
            check_withheld service);
          let reset_key = ref None in
          let final_connection =
            Fixture.connect host ~after_request:(fun request result ->
              match request, result with
              | R.Request.Reset_and_wait original, Ok (Reset_and_wait _) ->
                reset_key := Some (R.Current_epoch.key original);
                Error
                  (Agent_protocol.Error.create
                     Interrupted
                     ~message:"Acceptance transport lost the committed Reset reply"
                     ~retryable:true
                     ())
              | _ -> result)
          in
          close final_connection (fun () ->
            Service.reconnect service ~connection:final_connection |> F.ok;
            F.require
              (Service.authorized service)
              "Authorized reconnect left the projection withheld";
            exact_42 service;
            for _ = 1 to 26 do
              Fixture.submit service "1" |> F.ok |> expect_clear
            done;
            F.require
              (Int.equal 24 (List.length (Transcript.entries (transcript service))))
              "Retained transcript exceeded its row bound";
            F.require
              (Transcript.discarded (transcript service) > 0)
              "Dropped prefix was not reported";
            Fixture.submit service "(" |> F.ok |> expect_clear;
            F.require
              (Option.is_some (Service.Snapshot.continuation (Service.snapshot service)))
              "The Reset case did not start with a pending continuation";
            F.require
              (Result.is_error
                 (Service.perform service (Reset (Fixture.instance service)))
               && is_uncertain service)
              "The accepted Reset lost its original receipt custody";
            Service.disconnected service ~connection:final_connection;
            let recovered =
              Fixture.connect host ~after_request:(fun request result ->
                (match request with
                 | R.Request.Reset_and_wait replay ->
                   F.require
                     (Option.exists !reset_key ~f:(fun expected ->
                        Agent_protocol.Idempotency_key.equal
                          expected
                          (R.Current_epoch.key replay)))
                     "Reset reconciliation changed the original key"
                 | _ -> ());
                result)
            in
            close recovered (fun () ->
              Service.reconnect service ~connection:recovered |> F.ok;
              check_withheld service;
              F.require
                (Service.can_retry service)
                "The changed epoch blocked the exact retained Reset receipt";
              Service.retry service |> F.ok |> ignore;
              let reset = Fixture.instance service |> Service.Instance.wire in
              F.require
                (R.Wire_id.Instance.equal
                   (R.View.instance reset)
                   (R.View.instance initial_wire))
                "Reset replaced the instance";
              F.require
                (not
                   (R.Wire_id.Epoch.equal
                      (R.View.epoch reset)
                      (R.View.epoch initial_wire)))
                "Reset reused the retired epoch";
              F.require
                (Chatml_source.Digest.equal
                   (R.View.capture_fingerprint reset)
                   (R.View.capture_fingerprint initial_wire))
                "Reset changed the original capture";
              F.require
                (List.is_empty (Transcript.entries (transcript service)))
                "Reset retained prior output";
              F.require
                (Option.is_none
                   (Service.Snapshot.continuation (Service.snapshot service)))
                "Reset retained the prior epoch's acknowledged prefix";
              F.require
                (Result.is_error
                   (Service.perform service (Submit { instance = initial; source = "3" })))
                "Reset accepted a stale submission";
              F.require
                (Result.is_error (Service.perform service (Reset initial))
                 && Result.is_error (Service.perform service (Close initial)))
                "An earlier epoch could Reset or Close the current instance";
              with_reconciled_close host service recovered (fun final ->
                Fixture.revise_saved ~env ~root;
                let next_capture, next_selection = Fixture.open_capture service final in
                Service.perform service (Create next_selection) |> F.ok |> ignore;
                let new_instance = Fixture.instance service in
                let new_wire = Service.Instance.wire new_instance in
                F.require
                  (not
                     (R.Wire_id.Instance.equal
                        (R.View.instance reset)
                        (R.View.instance new_wire)))
                  "An explicit separately chosen capture reused the earlier instance";
                F.require
                  (not
                     (Chatml_source.Digest.equal
                        (R.View.capture_fingerprint reset)
                        (R.View.capture_fingerprint new_wire)))
                  "An explicitly saved different source kept the old fingerprint";
                verify_external_reset host service final next_selection;
                Studio_testing.Run_capture.close next_capture |> F.ok;
                Studio_testing.Run_capture.close capture |> F.ok)))))));
  printf
    "OCH809_REPL_SERVICE_OK typed 42, completion, explicit Task 8, targeted cancel, \
     waiter custody, same-key Submit, Reset and observed Close recovery, authorization \
     and epoch redaction, negotiated fallback, bounded history and new capture\n\
     %!"
;;

let bool value = if value then `True else `False

let trace_editor channel snapshot =
  let module Input = Gpuio.Text_input in
  let module Snapshot = Input.Snapshot in
  let selection = Snapshot.selection snapshot in
  let marked = Option.is_some (Snapshot.composition snapshot) in
  let focused = Snapshot.focused snapshot in
  let fields =
    [ "kind", `String channel
    ; "anchor", `Number (Int.to_string (Input.Selection.anchor selection))
    ; "head", `Number (Int.to_string (Input.Selection.head selection))
    ; "focused", bool focused
    ; "marked", bool marked
    ; ( "text"
      , `String (if String.equal channel "composer" then Snapshot.text snapshot else "") )
    ]
  in
  printf "NATIVE %s\n%!" (Jsonaf.to_string (`Object fields))
;;

let trace_viewport (viewport : Gpuio.Virtual_list.Viewport.t) =
  let anchor, offset =
    match viewport.anchor with
    | None -> `Null, `Null
    | Some (key, offset) ->
      `String (Gpuio.Key.to_string key), `Number (sprintf "%.9g" offset)
  in
  let fields =
    [ "kind", `String "viewport"
    ; "anchor", anchor
    ; "offset", offset
    ; "at_end", bool viewport.at_end
    ; "following", bool viewport.following_tail
    ; "first", `Number (Int.to_string viewport.visible_first)
    ]
  in
  printf "NATIVE %s\n%!" (Jsonaf.to_string (`Object fields))
;;

let native ~root ~width ~height ~resources =
  (match UI.Desktop_theme.configure_mono ~resource_directory:resources with
   | IBM_plex_mono -> ()
   | System_mono -> failwith "Acceptance requires bundled IBM Plex Mono");
  App.run (fun env app ->
    let resources = UI.Resources.load Eio.Path.(Eio.Stdenv.fs env / resources) in
    let clock = Eio.Stdenv.clock env in
    let start f =
      Scope.start (App.scope app) ~f ~on_result:(fun result ->
        Effect.of_thunk (fun () -> Or_error.ok_exn result))
      |> Or_error.ok_exn
      |> ignore
    in
    start (fun () ->
      Eio.Switch.run (fun sw ->
        F.with_host
          ~repl:true
          ~source:Fixture.source
          ~sw
          ~env
          ~root
          ~live:false
          (fun host ->
             let connection = Fixture.connect host in
             close connection (fun () ->
               let service = Service.create connection |> F.ok in
               let capture, selected = Fixture.open_capture service connection in
               Exn.protect
                 ~finally:(fun () ->
                   ignore (Studio_testing.Run_capture.close capture : (_, _) result))
                 ~f:(fun () ->
                   let panel_width = if Float.(width <= 700.) then 150. else 178. in
                   let window =
                     App.open_window
                       app
                       ~chrome:Custom
                       ~title:"OChat Studio REPL"
                       ~width
                       ~height
                       (fun window graph ->
                          let open Bonsai.Let_syntax in
                          let workspace =
                            Workspace.create
                              ~window
                              ~service
                              ~selected:(Bonsai.return (Some selected))
                              graph
                          in
                          let style = Gpuio.Style.create_exn in
                          let px = Gpuio.Length.px_exn in
                          let code =
                            Gpuio.Text_input.Config.create
                              ~mode:Multiline
                              ~label:"Saved ChatML source"
                              ~read_only:true
                              ~min_rows:4
                              ~max_rows:40
                              ()
                            |> Or_error.ok_exn
                          in
                          let source =
                            Input.create
                              window
                              ~config:(Bonsai.return code)
                              ~initial_text:Fixture.source
                              graph
                          in
                          let composer =
                            let%arr workspace = workspace in
                            Workspace.composer_snapshot workspace
                          in
                          let viewport =
                            let%arr workspace = workspace in
                            Workspace.transcript_viewport workspace
                          in
                          let source_state =
                            let%arr source = source in
                            Input.snapshot source
                          in
                          let trace_input label =
                            Bonsai.return (fun event ->
                              Effect.of_thunk (fun () ->
                                Option.iter event ~f:(trace_editor label)))
                          in
                          Bonsai.Edge.on_change
                            composer
                            ~equal:(Option.equal phys_equal)
                            ~callback:(trace_input "composer")
                            graph;
                          Bonsai.Edge.on_change
                            source_state
                            ~equal:(Option.equal phys_equal)
                            ~callback:(trace_input "source")
                            graph;
                          Bonsai.Edge.on_change
                            viewport
                            ~equal:(Option.equal Gpuio.Virtual_list.Viewport.equal)
                            ~callback:
                              (Bonsai.return (fun event ->
                                 Effect.of_thunk (fun () ->
                                   Option.iter event ~f:trace_viewport)))
                            graph;
                          let expanded =
                            let%arr workspace = workspace in
                            Workspace.expanded workspace
                          in
                          let slots =
                            let%arr workspace = workspace
                            and source = source in
                            fun ~layout ~resources ->
                              let side ~key ~width label lines =
                                Gpuio.View.column
                                  ~key:(Gpuio.Key.of_string_exn key)
                                  ~style:
                                    (style
                                       [ Width (px width)
                                       ; Shrink 0.
                                       ; Padding (px 12.)
                                       ; Gap (px 10.)
                                       ; Border_right_width 1.
                                       ; Border_color UI.Desktop_theme.line
                                       ; Background
                                           (Gpuio.Background.solid UI.Desktop_theme.panel)
                                       ])
                                  (UI.Desktop_theme.text ~size:12. ~weight:650 label
                                   :: lines)
                              in
                              let explorer =
                                side
                                  ~key:"studio-explorer"
                                  ~width:panel_width
                                  "Explorer"
                                  [ UI.Desktop_theme.text ~size:12. "OChat"
                                  ; UI.Desktop_theme.mono ~size:11. "testing.project.json"
                                  ; UI.Desktop_theme.mono ~size:11. "src/main.chatml"
                                  ]
                              in
                              let inspector =
                                side
                                  ~key:"studio-inspector"
                                  ~width:217.
                                  "Saved capture"
                                  [ UI.Desktop_theme.text ~size:12. "This Mac"
                                  ; UI.Desktop_theme.mono ~size:11. "default"
                                  ; UI.Desktop_theme.mono ~size:11. "main"
                                  ]
                              in
                              let body =
                                Input.view
                                  ~style:
                                    (style
                                       (UI.Desktop_theme.mono_style
                                          ~size:13.
                                          ~weight:500
                                          ~tone:Primary
                                        @ [ Grow 1.; Min_height (px 0.) ]))
                                  source
                              in
                              { UI.Workbench.library =
                                  (fun _ ->
                                    { title = "Sessions"
                                    ; body = Gpuio.View.text "Open Agent Studio"
                                    ; inspector = None
                                    ; developer_dock = None
                                    })
                              ; conversation = None
                              ; studio =
                                  Some
                                    (fun ~origin:_ context ->
                                      Workspace.render
                                        workspace
                                        ~layout:context.layout
                                        ~resources
                                        ~host_name:(fun _ -> "This Mac")
                                        ~source_label:"main.chatml"
                                        ~source:body
                                        ~explorer
                                        ~inspector
                                        ())
                              ; runtime_hosts = None
                              ; sidebar = None
                              ; status = "This Mac · Local runtime"
                              }
                          in
                          UI.Workbench.component
                            ~studio_expanded:expanded
                            ~app
                            ~resources
                            ~window
                            ~initial_width:width
                            ~initial_height:height
                            ~slots
                            graph)
                     |> Or_error.ok_exn
                   in
                   Fixture.with_observer ~clock connection service (fun () ->
                     while not (App.Window.is_closed window) do
                       Eio.Time.sleep clock 0.03
                     done)))))))
;;

let () =
  match Array.to_list (Sys.get_argv ()) with
  | [ _; "--verify"; root ] -> Eio_main.run (fun env -> verify env ~root)
  | [ _; "--native"; root; width; height; resources ] ->
    native
      ~root
      ~width:(Float.of_string width)
      ~height:(Float.of_string height)
      ~resources
  | _ -> failwith "repl_acceptance (--verify ROOT | --native ROOT WIDTH HEIGHT RESOURCES)"
;;
