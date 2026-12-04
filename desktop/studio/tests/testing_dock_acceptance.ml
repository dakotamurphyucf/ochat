open! Core
open Studio_testing
module F = Testing_fixture
module P = Agent_protocol
module D = P.Developer_common
module Model = Testing_model
module Service = Testing_service
module Dock = Studio_testing_native.Developer_dock
module Testing = Studio_testing_native.Testing_view
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Bonsai = Bonsai.Cont
module Desktop_theme = Ochat_desktop_ui.Desktop_theme
module Resources = Ochat_desktop_ui.Resources
module IO = Studio_testing_inputs
module Open_request = Studio_testing_dock.Open_request
module Services = Studio_host_services
module Repl = Studio_repl.Repl_service
module Repl_transcript = Studio_repl.Repl_transcript

let with_installed_observation ?previous ~clock connection f =
  let module C = Agent_client.Connection in
  let changes = ref 0 in
  let binding, testing, repl, value =
    Services.with_connection ?previous connection ~f:(fun binding ->
      let testing = Services.testing binding in
      let repl = Services.repl binding in
      F.require
        (Result.is_error (C.claim_notifications connection))
        "A second physical Studio reader was permitted";
      let action, finish = Eio.Promise.create () in
      Eio.Fiber.both
        (fun () ->
           Services.observe binding ~clock ~changed:(fun () -> Int.incr changes) |> F.ok)
        (fun () ->
           Exn.protect
             ~finally:(fun () -> Services.retire binding)
             ~f:(fun () -> Eio.Promise.resolve finish (f binding)));
      Ok (binding, testing, repl, Eio.Promise.await action))
    |> F.ok
  in
  F.require (!changes > 0) "The installed reader did not publish a snapshot wake";
  F.require
    ((not (Services.is_current binding))
     && Option.for_all testing ~f:(fun service ->
       not (Service.Snapshot.online (Service.snapshot service)))
     && Option.for_all repl ~f:(fun service ->
       not (Repl.Snapshot.online (Repl.snapshot service))))
    "A retired Studio service remained available";
  C.claim_notifications connection |> F.ok |> C.release_notifications;
  binding, value
;;

let verify_open_requests () =
  let request = Open_request.create () in
  F.require (not (Open_request.take request 0)) "Ordinary Studio entry opened Testing";
  Open_request.issue request;
  F.require (Open_request.take request 1) "The first explicit Testing opener was lost";
  F.require (not (Open_request.take request 1)) "Reactivation reopened Testing";
  Open_request.issue request;
  F.require (Open_request.take request 2) "A subsequent explicit Testing opener was lost"
;;

let configured_admission connection capture =
  let fixture = IO.fixture connection {|{"input":"saved fixture result"}|} |> F.ok in
  F.require
    (Result.is_error (IO.fixture connection {|{"input":null} {"input":null}|}))
    "Trailing JSON was accepted as an execution input";
  let catalog = IO.Catalog.read connection |> F.ok in
  let prompt = IO.Catalog.prompts catalog |> List.hd_exn in
  let target = IO.Catalog.targets catalog prompt.id |> List.hd_exn in
  IO.Live_target.verify target connection |> F.ok;
  let live = IO.live connection target {|"saved fixture result"|} |> F.ok in
  Model.Admission.Capture
    { capture; draft_edits_excluded = true; fixture = Some fixture; live = Some live }
;;

let with_saved_edit main f =
  let contents = Eio.Path.load main in
  let write text = Eio.Path.save ~create:(`Or_truncate 0o600) main text in
  Exn.protect
    ~finally:(fun () -> write contents)
    ~f:(fun () ->
      write (contents ^ "\nlet newer_saved_source = 1\n");
      f ())
;;

let with_local_project ~env ~root f =
  let module Saved = Studio_saved_project.Saved in
  let project = Eio.Path.(Eio.Stdenv.fs env / root / "project") in
  Eio.Path.with_open_dir project (fun directory ->
    let files =
      Saved.Files.create directory ~max_bytes:262_144
      |> Result.map_error ~f:(fun error ->
        Sexp.to_string_hum ([%sexp_of: Saved.Files.Error.t] error))
      |> Result.ok_or_failwith
    in
    let member = Source.Portable_path.create "testing.project.json" |> Or_error.ok_exn in
    let declaration = Saved.read_project files member |> Result.ok_or_failwith in
    f files declaration)
;;

let saved_project ~env ~root =
  let module Saved = Studio_saved_project.Saved in
  with_local_project ~env ~root (fun files declaration ->
    Saved.capture files declaration ~entry:(Some "main") ~environment:None
    |> Result.ok_or_failwith)
;;

let project_root binding =
  let module A = Agent_client.Authoring in
  (A.roots (Services.authoring binding) |> F.ok).roots |> List.hd_exn
;;

let prepare_saved ~env ~root binding =
  let project = Eio.Path.(Eio.Stdenv.fs env / root / "project") in
  let host_root = project_root binding in
  let saved = saved_project ~env ~root in
  with_saved_edit
    Eio.Path.(project / "src" / "main.chatml")
    (fun () ->
       match Services.prepare_saved binding ~root:host_root saved with
       | Error { code = Conflict; _ } -> ()
       | Error error -> raise_s [%sexp (error : P.Error.t)]
       | Ok capture ->
         Run_capture.close capture |> F.ok;
         failwith "Testing accepted changed saved bytes under the previous capture");
  Services.prepare_saved binding ~root:host_root saved |> F.ok
;;

let verify_saved ~clock connection service capture =
  let admission = configured_admission connection capture in
  let initial = Service.snapshot service in
  let model = Model.create initial |> fun t -> Model.select_capture t admission in
  let submit model action =
    let model, command = Model.update model action in
    let submission =
      match command with
      | Some (Model.Submit submission) -> submission
      | _ -> failwith "Testing model did not reserve the selected command"
    in
    let _, duplicate = Model.update model action in
    F.require (Option.is_none duplicate) "Testing reserved a duplicate click";
    let result = Model.Submission.send submission service in
    F.ok result;
    let model =
      Model.finish_submission
        model
        submission
        ~result
        ~snapshot:(Service.snapshot service)
    in
    F.require (not (Model.submitting model)) "Testing kept a settled local intent";
    model
  in
  let model = submit model Run_selected in
  (* Publication deliberately precedes subscribing; this must return now. *)
  Eio.Time.with_timeout_exn clock 1. (fun () -> Service.await_after service initial);
  let check_link, check = F.await_receipt ~clock service Check in
  F.require
    (Run_capture.Summary.equal
       (Run_capture.summary capture)
       (Service.Attempt.capture (Service.Receipt_link.attempt check_link)))
    "Check relabelled its saved capture";
  (match
     P.Developer_receipt.value check, Service.Snapshot.activity (Service.snapshot service)
   with
   | Check Ready, Tracked { view; _ } ->
     (match D.View.phase view with
      | Terminal { execution_started = false; _ } -> ()
      | _ -> failwith "Check unexpectedly entered execution")
   | _ ->
     raise_s
       [%sexp
         "Saved Check did not pass while the draft was dirty"
       , (P.Developer_receipt.to_json check : Jsonaf.t)]);
  let model = Model.refresh model (Service.snapshot service) in
  let model, selection = Model.update model (Select_mode Fixture) in
  F.require (Option.is_none selection) "Selecting Fixture started a command";
  let model = submit model Run_selected in
  let link, receipt = F.await_receipt ~clock service Fixture_run in
  (match P.Developer_receipt.value receipt with
   | Fixture (Completed { outcome = Succeeded (`String "saved fixture result"); _ }) -> ()
   | _ -> failwith "Fixture did not return the typed result from the saved capture");
  F.verify_trace connection link;
  let model = Model.refresh model (Service.snapshot service) in
  let model, _ = Model.update model (Select_mode Live) in
  let model, premature = Model.update model Run_selected in
  F.require (Option.is_none premature) "Opening Live review handed off a Submit";
  let old = Model.review model |> Option.value_exn in
  let model = Model.select_capture model admission in
  F.require
    (Option.exists (Model.review model) ~f:(phys_equal old))
    "An identical source projection dismissed the exact reviewed Live operation";
  let model = Model.select_capture model (F.admission ~input:`Null connection capture) in
  let model, stale = Model.update model (Confirm_live old) in
  F.require (Option.is_none stale) "An earlier Live review retargeted changed selection";
  let model = Model.select_capture model admission in
  let model, _ = Model.update model Run_selected in
  let current = Model.review model |> Option.value_exn in
  ignore (submit model (Confirm_live current) : Model.t);
  let _, receipt = F.await_receipt ~clock service Live_run in
  (match P.Developer_receipt.value receipt with
   | Live (Succeeded (`String "saved fixture result")) -> ()
   | _ ->
     failwith "The explicit offline Live grant did not produce its deterministic result");
  F.require
    (Int.equal 3 (List.length (Service.Snapshot.recent (Service.snapshot service))))
    "Testing did not retain three compact result links"
;;

let cancel_admitted ?(while_active = fun f -> f ()) ~clock service capture =
  let plan = F.live_plan (`String "test exact cancellation") in
  Service.submit service ~capture plan |> F.ok;
  let attempt, original =
    match Service.Snapshot.activity (Service.snapshot service) with
    | Tracked { attempt; view; _ } -> attempt, view
    | _ -> failwith "Cancel fixture was not admitted"
  in
  let lookup = Service.Attempt.lookup attempt in
  let foreign = D.Lookup.create ~run_id:(P.Id.Developer_run.create ()) ~key:lookup.key in
  F.require
    (Result.is_error (Service.cancel service foreign))
    "A different run identity cancelled the current command";
  let link, receipt =
    while_active (fun () ->
      Service.cancel service lookup |> F.ok;
      F.await_receipt ~clock service Live_run)
  in
  F.require
    (P.Developer_command_id.equal
       (D.View.command_id original)
       (Service.Receipt_link.command_id link))
    "Cancel retargeted another receipt";
  F.require
    (Run_capture.Summary.equal
       (Run_capture.summary capture)
       (Service.Attempt.capture (Service.Receipt_link.attempt link)))
    "A newer saved file replaced the admitted operation's capture";
  match P.Developer_receipt.value receipt with
  | Live Cancelled -> D.View.command_id original
  | _ -> failwith "Host did not return a cancelled Live receipt"
;;

let verify_cancel ?while_active ~clock service capture =
  let cancelled_command = cancel_admitted ?while_active ~clock service capture in
  let plan = F.live_plan (`String "fresh Live after cancellation") in
  Service.submit service ~capture plan |> F.ok;
  let fresh_link, fresh_receipt = F.await_receipt ~clock service Live_run in
  F.require
    (not
       (P.Developer_command_id.equal
          cancelled_command
          (Service.Receipt_link.command_id fresh_link)))
    "Fresh Live returned the cancelled command's receipt";
  match P.Developer_receipt.value fresh_receipt with
  | Live (Succeeded (`String "fresh Live after cancellation")) -> ()
  | _ -> failwith "Fresh authorized Live could not prepare and execute after cancellation"
;;

let verify_cancel_shutdown ~root =
  Eio_main.run (fun env ->
    let clock = Eio.Stdenv.clock env in
    Eio.Switch.run (fun sw ->
      F.with_host ~sw ~env ~root ~live:true (fun host ->
        F.with_connection host (fun connection ->
          let service = Service.create connection |> F.ok in
          let capture = F.open_capture service connection in
          F.with_observation ~clock connection service (fun () ->
            verify_cancel ~clock service capture);
          Run_capture.close capture |> F.ok;
          printf
            "OCH-808 verified exact cancelled receipt, fresh Live and capture close\n%!"))));
  printf "OCH-808 verified clean Embedded shutdown after cancellation\n%!"
;;

let verify_lost_reply ~clock host =
  let drop = ref true in
  F.with_connection ~lose_first_submit:drop host (fun original ->
    let previous, (service, capture) =
      with_installed_observation ~clock original (fun binding ->
        let service = Services.testing binding |> Option.value_exn in
        let capture = F.open_capture service original in
        let result = Service.submit service ~capture Check in
        F.require
          ((not !drop) && Result.is_error result)
          "The real Submit reply was not dropped";
        service, capture)
    in
    let pending () =
      match Service.Snapshot.activity (Service.snapshot service) with
      | Submission_unknown { attempt; observed; _ } ->
        Service.Attempt.lookup attempt, observed
      | _ -> failwith "Lost Submit did not retain the original lookup"
    in
    let lookup, _ = pending () in
    F.require
      (Result.is_error (Service.submit service ~capture Check))
      "Unresolved Submit allowed another attempt";
    F.with_connection host (fun fresh ->
      let _ =
        with_installed_observation ~previous ~clock fresh (fun binding ->
          F.require
            (Option.exists (Services.testing binding) ~f:(phys_equal service))
            "Testing recovery allocated another logical receipt owner";
          Service.read_original service lookup |> F.ok;
          let _, original_view = pending () in
          let original_view = Option.value_exn original_view in
          F.require
            (Option.is_none (Service.Snapshot.last_receipt (Service.snapshot service)))
            "Reading original discarded the unresolved request";
          Service.retry_original service lookup |> F.ok;
          let link, receipt = F.await_receipt ~clock service Check in
          F.require
            (P.Developer_command_id.equal
               (D.View.command_id original_view)
               (Service.Receipt_link.command_id link)
             && Chatml_source.Digest.equal
                  (D.View.request_fingerprint original_view)
                  (Service.Receipt_link.request_fingerprint link))
            "Same-key retry replaced the admitted execution";
          (match P.Developer_receipt.value receipt with
           | Check Ready -> ()
           | _ -> failwith "Recovered Check did not pass");
          F.require
            (Result.is_error (Service.submit service ~capture Check))
            "Old capture unexpectedly survived the physical connection fence")
      in
      ());
    Run_capture.close capture |> F.ok)
;;

let repl_selection capture =
  Repl.Selection.create
    capture
    ~prompt:(Agent_server.Catalog_identity.prompt_definition "embedded.prompt")
    ~workspace:(Agent_server.Catalog_identity.workspace_definition "embedded.workspace")
;;

let repl_instance service =
  Repl.Snapshot.instance (Repl.snapshot service) |> Option.value_exn
;;

let repl_action service action =
  ignore (Repl.perform service action |> F.ok : Repl.acknowledgement)
;;

let verify_shared_observation ~env ~root ~clock host =
  F.with_connection ~repl:true host (fun original ->
    let prior, (testing, repl, capture) =
      with_installed_observation ~clock original (fun binding ->
        let testing = Services.testing binding |> Option.value_exn in
        let repl = Services.repl binding |> Option.value_exn in
        let capture = prepare_saved ~env ~root binding in
        let selection = repl_selection capture in
        let other_repl = Repl.create original |> F.ok in
        (match Repl.perform other_repl (Create selection) with
         | Error { P.Error.code = Conflict; _ } -> ()
         | _ -> failwith "A distinct wrapper accepted another client's capture");
        repl_action repl (Create selection);
        let member = Eio.Path.(Eio.Stdenv.fs env / root / "project/src/main.chatml") in
        let replacement =
          with_saved_edit member (fun () ->
            Services.prepare_saved
              binding
              ~root:(project_root binding)
              (saved_project ~env ~root)
            |> F.ok)
        in
        F.require
          (not
             (Run_capture.Summary.equal
                (Run_capture.summary replacement)
                (Run_capture.summary capture)))
          "The replacement did not capture different saved bytes";
        let source =
          "Task.bind(Task.pure(0), fun n -> let rec count k total = if k == 0 then total \
           else count(k - 1, total + 1) in Task.pure(count(50000000, n)))"
        in
        repl_action repl (Submit { instance = repl_instance repl; source });
        let task =
          Repl.Snapshot.transcript (Repl.snapshot repl)
          |> Repl_transcript.entries
          |> List.last_exn
          |> Repl_transcript.Entry.tasks
          |> List.hd_exn
        in
        Service.submit testing ~capture (F.live_plan (`String "test exact cancellation"))
        |> F.ok;
        repl_action repl (Run_task task);
        let task = Repl.Snapshot.tasks (Repl.snapshot repl) |> List.hd_exn in
        let lookup, command =
          match Service.Snapshot.activity (Service.snapshot testing) with
          | Tracked { attempt; view; _ } ->
            Service.Attempt.lookup attempt, D.View.command_id view
          | _ -> failwith "The real Testing admission disappeared"
        in
        F.require
          (Repl.Task.active task
           && Service.retains_capture testing capture
           && Services.testing_blocks_replacement binding)
          "Testing and the explicit REPL Task did not overlap on the admitted connection";
        let retired, mark_retired = Eio.Promise.create () in
        Eio.Time.with_timeout_exn clock 12. (fun () ->
          Eio.Fiber.both
            (fun () ->
               Services.retire_saved binding capture;
               Eio.Promise.resolve mark_retired ())
            (fun () ->
               Eio.Fiber.yield ();
               F.require
                 (not (Eio.Promise.is_resolved retired))
                 "Replacing the capture discarded the active Testing custody";
               Repl.cancel_task repl ~observed:(Repl.snapshot repl) |> F.ok;
               Service.cancel testing lookup |> F.ok;
               let link, receipt = F.await_receipt ~clock testing Live_run in
               (match P.Developer_receipt.value receipt with
                | Live Cancelled -> ()
                | _ -> failwith "The running Testing receipt did not cancel");
               F.require
                 (P.Developer_command_id.equal
                    command
                    (Service.Receipt_link.command_id link))
                 "Cancellation changed the Testing command identity";
               let rec await_task () =
                 let snapshot = Repl.snapshot repl in
                 let settled = Repl.Snapshot.tasks snapshot |> List.hd_exn in
                 let module Wire = P.Developer_repl_wire in
                 match Wire.Task_view.phase (Repl.Task.view settled) with
                 | Terminal { outcome = Cancelled; _ } ->
                   let original = Repl.Task.view task in
                   let final = Repl.Task.view settled in
                   F.require
                     (P.Developer_command_id.equal
                        (Wire.Task_view.command_id original)
                        (Wire.Task_view.command_id final)
                      && P.Idempotency_key.equal
                           (Wire.Task_view.key original)
                           (Wire.Task_view.key final))
                     "Cancellation changed the original REPL Task"
                 | Terminal _ -> failwith "The explicit REPL Task did not cancel"
                 | _ ->
                   Repl.await_after repl snapshot;
                   await_task ()
               in
               await_task ()));
        F.require
          (not (Services.testing_blocks_replacement binding))
          "Settled work still blocked retiring the original binding";
        Run_capture.close replacement |> F.ok;
        testing, repl, capture)
    in
    F.with_connection ~repl:true host (fun fresh ->
      let _ =
        with_installed_observation ~previous:prior ~clock fresh (fun binding ->
          F.require
            (Option.exists (Services.testing binding) ~f:(phys_equal testing)
             && Option.exists (Services.repl binding) ~f:(phys_equal repl))
            "An authorized replacement lost one of its logical services";
          F.require
            (Result.is_error (Service.submit testing ~capture Check))
            "A replaced physical connection admitted its old capture";
          repl_action repl (Close (repl_instance repl)))
      in
      ()))
;;

let verify_held_repl_reply ~env ~root ~clock host =
  let module C = Agent_client.Connection in
  let module W = P.Developer_repl_wire in
  let submitted, mark_submitted = Eio.Promise.create () in
  let never, _ = Eio.Promise.create () in
  let after_repl (request : W.Request.t) (response : W.Response.t) =
    match request, response with
    | Submit request, Submit receipt ->
      Eio.Promise.resolve mark_submitted (W.Submit.key request, receipt);
      Eio.Promise.await never
    | _ -> Ok ()
  in
  Eio.Time.with_timeout_exn clock 12. (fun () ->
    Eio.Switch.run (fun sw ->
      F.with_connection ~repl:true ~after_repl host (fun original ->
        let completed, complete = Eio.Promise.create () in
        let previous, service =
          with_installed_observation ~clock original (fun binding ->
            let service = Services.repl binding |> Option.value_exn in
            let capture = prepare_saved ~env ~root binding in
            repl_action service (Create (repl_selection capture));
            Run_capture.close capture |> F.ok;
            Eio.Fiber.fork ~sw (fun () ->
              let result =
                Services.perform_repl
                  binding
                  ~service
                  ~current:(fun () -> true)
                  ~admit:(fun () -> true)
                  ~verify:(fun () -> Ok ())
                  (Submit { instance = repl_instance service; source = "40 + 2" })
              in
              Eio.Promise.resolve complete result);
            ignore (Eio.Promise.await submitted : P.Idempotency_key.t * W.Submission.t);
            service)
        in
        (* The held reply has reached the actual dispatcher, but cannot return
           through the old transport. Close and readmit immediately. *)
        C.close original;
        F.with_connection ~repl:true host (fun fresh ->
          ignore
            (with_installed_observation ~previous ~clock fresh (fun binding ->
               let key, receipt = Eio.Promise.await submitted in
               (match Eio.Promise.await completed with
                | Error { P.Error.code = Interrupted; _ } -> ()
                | _ -> failwith "The retired local REPL waiter was not interrupted");
               F.require
                 (Option.exists (Services.repl binding) ~f:(phys_equal service)
                  && Repl.can_retry service)
                 "Immediate reconnect lost the original pending REPL call";
               F.require
                 (List.is_empty
                    (Repl_transcript.entries
                       (Repl.Snapshot.transcript (Repl.snapshot service))))
                 "Reconnect implicitly retried or projected the lost Submit";
               (match Repl.retry service |> F.ok with
                | Statement { clear_draft = true } -> ()
                | _ -> failwith "Explicit same-key reconciliation did not finish");
               let entry =
                 Repl_transcript.entries
                   (Repl.Snapshot.transcript (Repl.snapshot service))
                 |> List.hd_exn
               in
               F.require
                 (P.Idempotency_key.equal (Repl_transcript.Entry.key entry) key
                  && W.Wire_id.Revision.equal
                       (Repl.Instance.revision (repl_instance service))
                       (W.Submission.revision receipt)
                  && List.exists (Repl_transcript.Entry.output entry) ~f:(function
                    | Value { value = Some "42"; _ } -> true
                    | _ -> false))
                 "The exact held evaluation did not reconcile to its original receipt";
               repl_action service (Close (repl_instance service)))
             : Services.t * unit)))));
  printf
    "OCH-872 verified held REPL reply, immediate reconnect, and original-key recovery\n%!"
;;

let verify_independent_repl ~env ~root ~clock host =
  List.iter [ true; false ] ~f:(fun testing ->
    F.with_connection ~repl:true ~testing host (fun connection ->
      let _ =
        with_installed_observation ~clock connection (fun binding ->
          F.require
            (Bool.equal testing (Option.is_some (Services.testing binding)))
            "Unexpected Testing installation";
          Option.iter (Services.testing binding) ~f:(fun service ->
            F.require
              (not (Service.can_submit service Live_run))
              "The partial grant unexpectedly allows Testing Live");
          let repl = Services.repl binding |> Option.value_exn in
          let capture = prepare_saved ~env ~root binding in
          let selection = repl_selection capture in
          F.require
            (Result.is_error
               (Repl.perform ~admit:(fun () -> false) repl (Create selection))
             && Option.is_none (Repl.Snapshot.instance (Repl.snapshot repl)))
            "A stale selection admitted REPL Create";
          repl_action repl (Create selection);
          if not testing
          then (
            let next = prepare_saved ~env ~root binding in
            F.require
              (not (Run_capture.equal capture next))
              "Live REPL prevented verification of a new saved capture";
            Run_capture.close next |> F.ok);
          repl_action repl (Submit { instance = repl_instance repl; source = "21 + 21" });
          let transcript = Repl.Snapshot.transcript (Repl.snapshot repl) in
          F.require
            (not (List.is_empty (Repl_transcript.entries transcript)))
            "Independent REPL returned no checked statement receipt";
          repl_action repl (Close (repl_instance repl));
          Run_capture.close capture |> F.ok;
          if not testing
          then (
            let module Client = Agent_client in
            let original = Services.authoring binding in
            let initialization =
              Client.Connection.initialization connection |> Option.value_exn
            in
            ignore
              (Client.Session_handle.initialize_with_features
                 connection
                 ~implementation_name:"Studio service generation fixture"
                 ~implementation_version:"1"
                 ~features:initialization.enabled_features
               |> F.ok
               : P.Initialize.Response.t);
            F.require
              ((not (Client.Authoring.is_on_connection original connection))
               && (not (Services.is_current binding))
               && Result.is_error (Repl.create ~authoring:original connection))
              "A superseded Initialize retained authorization on the same connection";
            let current = Client.Authoring.create connection |> F.ok in
            F.require
              (Client.Authoring.is_on_connection current connection)
              "The current Initialize did not establish its own wrapper"))
      in
      ()));
  printf
    "OCH-872 verified partial grants, saved capture selection, and generation fencing\n%!"
;;

let verify_publication_custody ~env ~root ~clock host =
  let module Owner = Studio_publication_owner in
  let module Runtime = Owner.Runtime in
  let module A = Agent_client.Authoring in
  let module C = Agent_client.Connection in
  let module Inbox = Gpuio_eio.Inbox in
  let module Console = Studio_repl_access in
  let module W = P.Developer_repl_wire in
  let drop = ref false in
  let drop_testing_capabilities = ref false in
  let drop_repl_revision = ref false in
  let drop_repl_submit = ref false in
  let retired_key = ref None in
  let original_closes = ref 0 in
  let unavailable =
    Error
      (P.Error.create
         Resource_limit
         ~message:"Fixture interrupted a recovery read"
         ~retryable:true
         ())
  in
  let after_developer (request : P.Developer_wire.Request.t) =
    match request with
    | Capabilities when !drop_testing_capabilities ->
      drop_testing_capabilities := false;
      unavailable
    | _ -> Ok ()
  in
  let after_repl (request : W.Request.t) _ =
    match request with
    | Complete _ when !drop_repl_revision ->
      drop_repl_revision := false;
      unavailable
    | Submit request when !drop_repl_submit ->
      drop_repl_submit := false;
      retired_key := Some (W.Submit.key request);
      Error
        (P.Error.create
           Interrupted
           ~message:"Fixture dropped REPL reply"
           ~retryable:true
           ())
    | Close_observed_epoch_and_wait _ ->
      Int.incr original_closes;
      Ok ()
    | _ -> Ok ()
  in
  let published =
    with_local_project ~env ~root (fun files declaration ->
      Studio_portable_project.capture
        files
        declaration
        ~entry:"main"
        ~environment:None
        ~clock:(Eio.Stdenv.mono_clock env)
      |> Result.ok_or_failwith)
  in
  let candidate =
    with_saved_edit
      Eio.Path.(Eio.Stdenv.fs env / root / "project/src/main.chatml")
      (fun () ->
         with_local_project ~env ~root (fun files declaration ->
           Studio_portable_project.capture
             files
             declaration
             ~entry:"main"
             ~environment:None
             ~clock:(Eio.Stdenv.mono_clock env)
           |> Result.ok_or_failwith))
  in
  F.with_connection ~bundle:true ~repl:true host (fun original ->
    let authoring = A.create original |> F.ok in
    let context = A.open_context authoring (F.open_request authoring) |> F.ok in
    let parent = P.Authoring.Context.Expected.of_view context in
    let authority =
      Runtime.Authority.of_initialized (C.initialization original |> Option.value_exn)
    in
    Runtime.with_borrowed
      ~authority
      ~connect:(fun () ->
        Ok (F.open_connection ~lose_first_submit:drop ~after_developer ~after_repl host))
      ~f:(fun runtime ->
        Eio.Switch.run (fun sw ->
          let inbox = Inbox.create ~capacity:32 () in
          let scope = Scope.Expert.create ~sw ~inbox ~max_tasks:8 in
          Exn.protect
            ~finally:(fun () -> Scope.cancel scope)
            ~f:(fun () ->
              let approval_epoch = 0 in
              let current () = true in
              let owner =
                Owner.create ~runtime ~scope ~clock ~original ~parent ~changed:ignore
              in
              let wait_until predicate =
                Eio.Time.with_timeout_exn clock 10. (fun () ->
                  let rec loop () =
                    List.iter (Inbox.take_turn inbox) ~f:(fun callback -> callback ());
                    if not (predicate ())
                    then (
                      Inbox.await inbox;
                      loop ())
                  in
                  loop ())
              in
              let view () = Owner.view owner ~approval_epoch |> Option.value_exn in
              let verified () =
                Owner.verified owner ~approval_epoch |> Option.value_exn
              in
              let review () =
                Owner.review owner ~approval_epoch ~independent:false |> Option.value_exn
              in
              let publish saved ~verify_saved =
                Effect.Expert.handle
                  (Owner.publish owner saved ~review:(review ()) ~current ~verify_saved);
                wait_until (fun () -> not (view ()).busy);
                view ()
              in
              let withdrawn = review () in
              F.require
                (not
                   (Owner.review_current
                      owner
                      withdrawn
                      ~approval_epoch:(approval_epoch + 1)))
                "A publication confirmation survived its approval epoch";
              let selected = ref true in
              Effect.Expert.handle
                (Owner.publish
                   owner
                   candidate
                   ~review:withdrawn
                   ~current:(fun () -> !selected)
                   ~verify_saved:(fun () ->
                     selected := false;
                     Ok ()));
              wait_until (fun () -> not (view ()).busy);
              F.require
                (Option.is_none (view ()).original_key
                 && not (Owner.can_open_published owner ~approval_epoch))
                "A changed selection during confirmation admitted publication";
              let published_id ({ stage; message; _ } : Owner.View.t) =
                match stage with
                | Published id -> id
                | _ ->
                  failwith (Option.value message ~default:"Expected a published bundle")
              in
              let open_bundle () =
                F.require
                  (Owner.can_open_published owner ~approval_epoch)
                  "No allowed bundle rebind";
                Effect.Expert.handle (Owner.open_published owner ~approval_epoch ~current);
                wait_until (fun () -> not (view ()).busy);
                match Owner.execution_capture owner ~approval_epoch with
                | Some (binding, capture) -> binding, capture
                | None ->
                  failwith
                    (Option.value
                       (view ()).message
                       ~default:"No Testing binding after bundle open")
              in
              let binding, capture =
                ignore
                  (publish published ~verify_saved:(fun () -> Ok ()) |> published_id
                   : P.Id.Authoring_bundle.t);
                open_bundle ()
              in
              let service = Services.testing binding |> Option.value_exn in
              let summary = Run_capture.summary capture in
              let submit_fixture connection capture =
                let plan =
                  IO.fixture connection {|{"input":"published fixture"}|} |> F.ok
                in
                Service.submit service ~capture plan
              in
              let connection = Services.connection binding in
              let repl = Services.repl binding |> Option.value_exn in
              let console = Console.create () in
              let selected () = Owner.execution_capture owner ~approval_epoch in
              let projection services =
                { Console.scope
                ; host_name = "Published fixture"
                ; services
                ; current =
                    (fun () ->
                      Option.exists (selected ()) ~f:(fun (current, _) ->
                        phys_equal services current))
                ; verify = (fun () -> Runtime.verify runtime)
                }
              in
              let origin =
                { Console.runtime
                ; resolve =
                    (fun () ->
                      Option.map (selected ()) ~f:(fun (services, _) ->
                        projection services))
                ; permits_offline_view = (fun () -> current ())
                ; host_name = "Published fixture"
                ; can_reconnect =
                    (fun () -> Owner.can_open_published owner ~approval_epoch)
                ; reconnect =
                    (fun () -> Owner.open_published owner ~approval_epoch ~current)
                }
              in
              let console_access () =
                let selected =
                  Option.map (selected ()) ~f:(fun (services, capture) ->
                    { Console.binding = projection services
                    ; origin
                    ; capture = Some capture
                    ; capture_reason = ""
                    ; verify_capture = (fun () -> Ok ())
                    ; trace_source =
                        (fun connection ->
                          Option.bind (selected ()) ~f:(fun (binding, _) ->
                            Option.some_if
                              (phys_equal (Services.connection binding) connection)
                              { Console.trace_run = capture; working_copy = None }))
                    })
                  |> Result.of_option ~error:"No authorized published capture"
                in
                Console.access console ~selected |> Result.ok_or_failwith
              in
              let console_action action =
                Console.Access.perform (console_access ()) action
              in
              let apply action =
                ignore (console_action action |> F.ok : Repl.acknowledgement)
              in
              let refused =
                Console.Access.perform
                  ~admit:(fun () -> false)
                  (console_access ())
                  (Create (repl_selection capture))
              in
              F.require (Result.is_error refused) "A withdrawn REPL setup admitted Create";
              apply (Create (repl_selection capture));
              F.require
                (Run_capture.Summary.equal
                   summary
                   (Repl.Instance.captured (repl_instance repl)))
                "The published REPL Create did not use the selected immutable capture";
              let original_repl = Repl.Instance.wire (repl_instance repl) in
              submit_fixture connection capture |> F.ok;
              ignore
                (F.await_receipt ~clock service Fixture_run
                 : Service.Receipt_link.t * P.Developer_receipt.t);
              F.require
                (String.equal (verified ()).label "Ready for Check")
                "A successful Fixture was mislabeled as a successful Check";
              let lose_submit connection capture =
                drop := true;
                F.require
                  (Result.is_error (submit_fixture connection capture) && not !drop)
                  "Did not drop the exact published Testing Submit reply";
                F.require
                  (not (verified ()).can_check)
                  "Check remained enabled during a pending Fixture"
              in
              let recover connection ~testing_fault =
                let lookup =
                  match Service.Snapshot.activity (Service.snapshot service) with
                  | Submission_unknown { attempt; _ } -> Service.Attempt.lookup attempt
                  | _ -> failwith "Missing original publication Submit custody"
                in
                C.close connection;
                wait_until (fun () ->
                  not (Service.Snapshot.online (Service.snapshot service)));
                F.require
                  (Option.is_none (Console.retirement console))
                  "An ordinary disconnect exposed permanent REPL release";
                if testing_fault
                then drop_testing_capabilities := true
                else drop_repl_revision := true;
                let binding, rebound = open_bundle () in
                let next = Services.connection binding in
                F.require
                  ((not (!drop_testing_capabilities || !drop_repl_revision))
                   &&
                   if testing_fault
                   then
                     Option.is_none (Services.testing binding)
                     && Option.exists (Services.repl binding) ~f:(phys_equal repl)
                   else
                     Option.exists (Services.testing binding) ~f:(phys_equal service)
                     && Option.is_none (Services.repl binding))
                  "One transient recovery read suppressed the independently admitted role";
                let repaired, checked = open_bundle () in
                F.require
                  (phys_equal repaired binding
                   && Run_capture.equal rebound checked
                   && Option.exists (Services.testing repaired) ~f:(phys_equal service)
                   && Option.exists (Services.repl repaired) ~f:(phys_equal repl))
                  "Explicit same-receipt recovery changed the binding or lost its role";
                F.require
                  (Run_capture.Summary.equal summary (Run_capture.summary rebound))
                  "Reopening switched to the newer published capture or discarded the \
                   original Testing service";
                Service.read_original service lookup |> F.ok;
                let original =
                  match Service.Snapshot.activity (Service.snapshot service) with
                  | Submission_unknown { observed = Some view; _ } -> view
                  | _ -> failwith "The original Testing receipt was not observed"
                in
                Service.retry_original service lookup |> F.ok;
                let link, _ = F.await_receipt ~clock service Fixture_run in
                F.require
                  (P.Developer_command_id.equal
                     (D.View.command_id original)
                     (Service.Receipt_link.command_id link)
                   && Run_capture.Summary.equal
                        summary
                        (Service.Attempt.capture (Service.Receipt_link.attempt link)))
                  "Published recovery changed the original command or capture";
                next, rebound
              in
              F.require
                (Option.is_some (Owner.review owner ~approval_epoch ~independent:false))
                "Second source was not reviewable";
              let raced =
                publish candidate ~verify_saved:(fun () ->
                  lose_submit connection capture;
                  Ok ())
              in
              F.require
                (Option.equal
                   String.equal
                   raced.message
                   (Some "Resolve the current Testing operation before publishing.")
                 && not
                      (Option.is_some
                         (Owner.review owner ~approval_epoch ~independent:false)))
                "Review eligibility let a newer source replace a Testing operation \
                 admitted during verification";
              let connection, rebound = recover connection ~testing_fault:false in
              let candidate_id =
                publish candidate ~verify_saved:(fun () -> Ok ()) |> published_id
              in
              F.require
                (not (Run_capture.Source.equal summary.source (Published candidate_id)))
                "The newer publication did not select a genuinely different bundle";
              lose_submit connection rebound;
              F.require
                (not (Owner.can_open_published owner ~approval_epoch))
                "An online pending Testing operation allowed a different publication to \
                 open";
              let _, _ = recover connection ~testing_fault:true in
              let current, _ =
                Owner.execution_capture owner ~approval_epoch |> Option.value_exn
              in
              let next, newer = open_bundle () in
              F.require
                (phys_equal next current
                 && Option.exists (Services.repl next) ~f:(phys_equal repl))
                "Opening a newer publication replaced its live original REPL or binding";
              F.require
                (Run_capture.Source.equal
                   (Run_capture.summary newer).source
                   (Published candidate_id))
                "The newer bundle could not open after the older Testing operation \
                 settled";
              F.require
                (Result.is_error (console_action (Create (repl_selection newer))))
                "Selecting B allowed its Create while the original console was live";
              F.require
                (Option.exists
                   (Console.original_trace console (console_access ()))
                   ~f:(fun trace ->
                     Run_capture.Summary.equal
                       summary
                       (Run_capture.summary trace.trace_run)))
                "Selecting B changed the original A trace capture despite retained \
                 same-host custody";
              apply (Reset (repl_instance repl));
              let reset = Repl.Instance.wire (repl_instance repl) in
              F.require
                (W.Wire_id.Instance.equal
                   (W.View.instance original_repl)
                   (W.View.instance reset)
                 && (not
                       (W.Wire_id.Epoch.equal
                          (W.View.epoch original_repl)
                          (W.View.epoch reset)))
                 && Chatml_source.Digest.equal
                      (W.View.capture_fingerprint original_repl)
                      (W.View.capture_fingerprint reset))
                "Reset on selection B did not retain the original A console and capture";
              apply (Close (repl_instance repl));
              apply (Create (repl_selection newer));
              F.require
                (Run_capture.Summary.equal
                   (Run_capture.summary newer)
                   (Repl.Instance.captured (repl_instance repl)))
                "Explicit Close did not allow Create on selected B";
              let before_revoke = console_access () in
              let retiring_instance = repl_instance repl in
              drop_repl_submit := true;
              F.require
                (Result.is_error
                   (console_action
                      (Submit { instance = repl_instance repl; source = "40 + 2" })))
                "The original Submit receipt was not interrupted";
              let key = Option.value_exn !retired_key in
              let closes = !original_closes in
              F.require
                (Option.is_none (Console.retirement console))
                "An ordinary uncertain reply exposed permanent release";
              Runtime.with_borrowed
                ~authority
                ~connect:(fun () -> Ok (F.open_connection host))
                ~f:(fun other_runtime ->
                  Console.revoke console other_runtime;
                  F.require
                    (Option.is_none (Console.retirement console))
                    "Another approval retired the original console";
                  Console.revoke console runtime;
                  let retired = Console.retirement console |> Option.value_exn in
                  F.require
                    ((not (before_revoke.current ()))
                     && Console.can_release console retired
                     && Result.is_error
                          (Console.Access.perform before_revoke (Close retiring_instance))
                     && List.equal
                          P.Idempotency_key.equal
                          (Repl.unresolved_keys repl)
                          [ key ])
                    "Retirement permitted old dispatch or lost the original unresolved \
                     key";
                  F.require
                    (Console.release console retired
                     && (not (Console.release console retired))
                     && List.equal
                          P.Idempotency_key.equal
                          (Console.retained_keys console retired)
                          [ key ]
                     && Int.equal closes !original_closes)
                    "Local release changed original custody, dispatched Close, or could \
                     replay";
                  F.with_connection ~repl:true host (fun connection ->
                    ignore
                      (with_installed_observation ~clock connection (fun binding ->
                         let capture = prepare_saved ~env ~root binding in
                         let replacement = Services.repl binding |> Option.value_exn in
                         let binding =
                           { Console.scope
                           ; host_name = "Replacement runtime"
                           ; services = binding
                           ; current = (fun () -> true)
                           ; verify = (fun () -> Ok ())
                           }
                         in
                         let selection =
                           { Console.binding
                           ; origin =
                               { origin with
                                 runtime = other_runtime
                               ; resolve = (fun () -> Some binding)
                               }
                           ; capture = Some capture
                           ; capture_reason = ""
                           ; verify_capture = (fun () -> Ok ())
                           ; trace_source = (fun _ -> None)
                           }
                         in
                         let fresh =
                           Console.access console ~selected:(Ok selection)
                           |> Result.ok_or_failwith
                         in
                         ignore
                           (Console.Access.perform fresh (Create (repl_selection capture))
                            |> F.ok
                            : Repl.acknowledgement);
                         F.require
                           (phys_equal fresh.service replacement
                            && (not (phys_equal fresh.service repl))
                            && Option.is_none (Console.retirement console))
                           "A new approved capture could not acquire independent console \
                            ownership";
                         let original = repl_instance replacement in
                         F.require
                           (not (Console.release console retired))
                           "The old confirmation released the replacement console";
                         (match
                            Console.Access.perform before_revoke (Close retiring_instance)
                          with
                          | Error { P.Error.code = Interrupted; _ } -> ()
                          | _ ->
                            failwith "A stale Close was not interrupted after replacement");
                         let current =
                           Console.access console ~selected:(Ok selection)
                           |> Result.ok_or_failwith
                         in
                         let instance = repl_instance current.service in
                         let before = Repl.Instance.wire original in
                         let after = Repl.Instance.wire instance in
                         F.require
                           (phys_equal current.service replacement
                            && W.Wire_id.Instance.equal
                                 (W.View.instance before)
                                 (W.View.instance after)
                            && W.Wire_id.Epoch.equal
                                 (W.View.epoch before)
                                 (W.View.epoch after)
                            && W.Wire_id.Revision.equal
                                 (Repl.Instance.revision original)
                                 (Repl.Instance.revision instance)
                            && Run_capture.Summary.equal
                                 (Repl.Instance.captured original)
                                 (Repl.Instance.captured instance)
                            && List.is_empty (Repl.unresolved_keys replacement)
                            && List.equal
                                 P.Idempotency_key.equal
                                 (Console.retained_keys console retired)
                                 [ key ]
                            && Int.equal closes !original_closes)
                           "Stale retirement changed the replacement or its original \
                            custody";
                         Console.Access.perform current (Close instance) |> F.ok |> ignore;
                         Run_capture.close capture |> F.ok)
                       : Services.t * unit)));
              printf
                "OCH-872 verified same-receipt service repair and A-console continuity \
                 across B plus approval-specific local REPL release\n\
                 %!"))))
;;

let verify ~root =
  verify_open_requests ();
  Eio_main.run (fun env ->
    let clock = Eio.Stdenv.clock env in
    Eio.Switch.run (fun sw ->
      let granted = Filename.concat root "granted" in
      let denied = Filename.concat root "denied" in
      List.iter [ granted; denied ] ~f:(fun path ->
        Eio.Path.mkdir ~perm:0o700 Eio.Path.(Eio.Stdenv.fs env / path));
      F.with_host
        ~sw
        ~env
        ~root:granted
        ~live:true
        ~repl:true
        ~bundle:true
        ~uploaded_testing:true
        (fun host ->
           verify_shared_observation ~env ~root:granted ~clock host;
           verify_held_repl_reply ~env ~root:granted ~clock host;
           F.with_connection host (fun connection ->
             let _, (service, capture) =
               with_installed_observation ~clock connection (fun binding ->
                 let service = Services.testing binding |> Option.value_exn in
                 let capture = prepare_saved ~env ~root:granted binding in
                 verify_saved ~clock connection service capture;
                 let saved =
                   Eio.Path.(Eio.Stdenv.fs env / granted / "project" / "src/main.chatml")
                 in
                 verify_cancel
                   ~while_active:(with_saved_edit saved)
                   ~clock
                   service
                   capture;
                 service, capture)
             in
             Run_capture.close capture |> F.ok;
             F.with_host ~sw ~env ~root:denied ~live:false ~repl:true (fun other ->
               verify_independent_repl ~env ~root:denied ~clock other;
               F.with_connection other (fun foreign ->
                 F.require
                   (Result.is_error (Service.reconnect service ~connection:foreign))
                   "An unrelated Embedded host acquired Testing custody";
                 let denied = Service.create foreign |> F.ok in
                 let saved = F.open_capture denied foreign in
                 let model =
                   Model.select_capture
                     (Model.create (Service.snapshot denied))
                     (F.admission foreign saved)
                 in
                 let model, _ = Model.update model (Select_mode Live) in
                 let model, command = Model.update model Run_selected in
                 F.require
                   (Option.is_none command && Option.is_none (Model.review model))
                   "A host without Live scope opened Live review";
                 Run_capture.close saved |> F.ok)));
           verify_lost_reply ~clock host;
           verify_publication_custody ~env ~root:granted ~clock host)));
  printf
    "OCH-808 passed saved Check, Fixture/trace, granted/denied Live, stale review, \
     duplicate intent, first wake, cancellation followed by fresh Live, same-key lost \
     reply after observer retirement, production input/target, one-shot opener and host \
     fence, plus exact published Testing custody and truthful inspector status\n\
     %!"
;;

let dock_insets width =
  if Float.(width >= 1200.)
  then 410., 218.
  else if Float.(width >= 700.)
  then 328., 0.
  else 0., 0.
;;

let viewport ~resources ~width ~height ~expanded ~on_toggle ~testing =
  let open Gpuio in
  let px = Length.px_exn in
  let style = Style.create_exn in
  let surface color = Style.Property.Background (Background.solid color) in
  let left, right = dock_insets width in
  let content_width = width -. left -. right in
  let editor =
    View.column
      ~style:
        (style
           [ Grow 1.
           ; Padding (px 14.)
           ; Border_bottom_width 1.
           ; Border_color Desktop_theme.line
           ])
      [ Desktop_theme.text ~size:13. ~weight:620 "src/main.chatml"
      ; Desktop_theme.mono ~size:13. F.dirty
      ]
  in
  let dock =
    Dock.render
      ~selected:Testing
      ~expanded
      ~width:content_width
      ~window_height:height
      ~available:(Dock.Panel.equal Testing)
      ~content:testing
      ~resources
      ~on_select:(fun _ -> Effect.Ignore)
      ~on_toggle
  in
  let spacer width =
    View.column
      ~style:(style [ Width (px width); Shrink 0.; surface Desktop_theme.panel ])
      []
  in
  let middle =
    View.column ~style:(style [ Grow 1.; Min_width (px 0.) ]) [ editor; dock ]
  in
  let surface_row =
    View.row
      ~style:(style [ Grow 1.; Align_items Stretch ])
      [ spacer left; middle; spacer right ]
  in
  let footer =
    View.row ~style:(style [ Height (px 28.); Shrink 0.; surface Desktop_theme.panel ]) []
  in
  View.column
    ~style:
      (style
         [ Width (Length.percent_exn 100.)
         ; Height (Length.percent_exn 100.)
         ; surface Desktop_theme.canvas
         ])
    [ surface_row; footer ]
;;

let native ~root ~width ~height ~resources scenario =
  (match Desktop_theme.configure_mono ~resource_directory:resources with
   | IBM_plex_mono ->
     printf "OCH-808 native registered IBM Plex Mono Regular and Medium\n%!"
   | System_mono ->
     failwith "Testing acceptance could not register the supplied IBM Plex Mono faces");
  let live = not (String.equal scenario "denied") in
  App.run (fun env app ->
    let directory = resources in
    let resources = Resources.load Eio.Path.(Eio.Stdenv.fs env / directory) in
    let scope = App.scope app in
    let start producer on_result =
      ignore (Scope.start scope ~f:producer ~on_result |> Or_error.ok_exn : Scope.Task.t)
    in
    let clock = Eio.Stdenv.clock env in
    start
      (fun () ->
         Eio.Switch.run (fun sw ->
           F.with_host ~sw ~env ~root ~live (fun host ->
             F.with_connection host (fun connection ->
               let service = Service.create connection |> F.ok in
               let capture = F.open_capture service connection in
               let admission =
                 if String.equal scenario "failed"
                 then F.admission ~input:(`String "test exact failure") connection capture
                 else F.admission connection capture
               in
               let initial =
                 Model.select_capture (Model.create (Service.snapshot service)) admission
               in
               let initial =
                 match scenario with
                 | "fixture" | "failed" ->
                   fst (Model.update initial (Select_mode Fixture))
                 | "live" | "denied" | "cancelled" ->
                   fst (Model.update initial (Select_mode Live))
                 | _ -> failwith "Unknown Testing native scenario"
               in
               let state = Bonsai.Expert.Var.create (initial, true) in
               let update_model f =
                 Bonsai.Expert.Var.update state ~f:(fun (previous, expanded) ->
                   f previous, expanded)
               in
               let rec observe previous =
                 start
                   (fun () -> Service.await_after service previous)
                   (fun result ->
                      Or_error.ok_exn result;
                      Effect.of_thunk (fun () ->
                        let current = Service.snapshot service in
                        update_model (fun model -> Model.refresh model current);
                        observe current))
               in
               let log_trace link () =
                 F.verify_trace connection link;
                 printf "OCH-808 native exact trace opened\n%!"
               in
               let report result =
                 let result = Or_error.ok_exn result in
                 Effect.of_thunk (fun () ->
                   match result with
                   | Ok () -> ()
                   | Error error ->
                     update_model (fun model -> Model.report_error model error))
               in
               let on_action action =
                 Effect.of_thunk (fun () ->
                   let model, expanded = Bonsai.Expert.Var.get state in
                   let model, command = Model.update model action in
                   Bonsai.Expert.Var.set state (model, expanded);
                   match command with
                   | None -> ()
                   | Some (Submit submission) ->
                     start
                       (fun () -> Model.Submission.send submission service)
                       (fun result ->
                          let result = Or_error.ok_exn result in
                          Effect.of_thunk (fun () ->
                            let snapshot = Service.snapshot service in
                            update_model (fun model ->
                              Model.finish_submission model submission ~result ~snapshot);
                            printf "OCH-808 native Submit response delivered\n%!"))
                   | Some (Cancel_command lookup) ->
                     start (fun () -> Service.cancel service lookup) report
                   | Some (Read_original_submit lookup) ->
                     start (fun () -> Service.read_original service lookup) report
                   | Some (Retry_original_submit lookup) ->
                     start (fun () -> Service.retry_original service lookup) report
                   | Some (Show_receipt link) ->
                     (match Service.Attempt.kind (Service.Receipt_link.attempt link) with
                      | Check -> printf "OCH-808 native exact Check receipt selected\n%!"
                      | Fixture_run | Live_run ->
                        start (log_trace link) (fun result ->
                          Or_error.ok_exn result;
                          Effect.Ignore)))
               in
               let on_toggle () =
                 Effect.of_thunk (fun () ->
                   Bonsai.Expert.Var.update state ~f:(fun (model, expanded) ->
                     fst (Model.update model Dismiss_live), not expanded))
               in
               let host_name id =
                 let expected = (Run_capture.summary capture).host in
                 Option.some_if (P.Id.Server.equal id expected) "This Mac"
               in
               let left, right = dock_insets width in
               let component window graph =
                 let open Bonsai.Let_syntax in
                 let registered, publish = Bonsai.state Resources.empty graph in
                 let on_activate =
                   let%arr publish = publish in
                   let open Effect.Let_syntax in
                   let%bind icons =
                     Resources.register resources ~app ~scope:(App.Window.scope window)
                   in
                   publish icons
                 in
                 Bonsai.Edge.lifecycle ~on_activate graph;
                 let%arr model, expanded = Bonsai.Expert.Var.value state
                 and resources = registered in
                 let receipt_action link : Testing.Receipt_action.t =
                   match Service.Attempt.kind (Service.Receipt_link.attempt link) with
                   | Check -> Receipt
                   | Fixture_run | Live_run -> Trace
                 in
                 let testing =
                   Testing.render
                     model
                     ~resources
                     ~compact:Float.(width - left - right <= 570.)
                     ~host_name
                     ~receipt_action
                     ~on_action
                 in
                 viewport ~resources ~width ~height ~expanded ~on_toggle ~testing
               in
               F.with_observation ~clock connection service (fun () ->
                 (match scenario with
                  | "failed" ->
                    let capture, plan =
                      Model.Admission.plan admission Fixture |> Option.value_exn
                    in
                    Service.submit service ~capture plan |> F.ok;
                    let _, receipt = F.await_receipt ~clock service Fixture_run in
                    (match P.Developer_receipt.value receipt with
                     | Fixture (Completed { outcome = Failed _; _ }) -> ()
                     | _ -> failwith "Host did not return a failed Fixture receipt")
                  | "cancelled" ->
                    ignore
                      (cancel_admitted ~clock service capture : P.Developer_command_id.t)
                  | _ -> ());
                 update_model (fun model ->
                   Model.refresh model (Service.snapshot service));
                 observe (Service.snapshot service);
                 let window =
                   App.open_window
                     app
                     ~title:"OChat Testing acceptance"
                     ~resizable:false
                     ~width
                     ~height
                     component
                   |> Or_error.ok_exn
                 in
                 App.Window.on_change window (fun snapshot ->
                   Effect.of_thunk (fun () ->
                     Eio.traceln
                       "OCH-808 actual native content %.0fx%.0f"
                       snapshot.content_width
                       snapshot.content_height));
                 Eio.traceln
                   "OCH-808 native Testing opened (%s, %.0fx%.0f)"
                   scenario
                   width
                   height;
                 Eio.Fiber.await_cancel ())))))
      (fun result ->
         Or_error.ok_exn result;
         Effect.Ignore))
;;

let () =
  match Array.to_list (Sys.get_argv ()) with
  | [ _; "--verify"; root ] -> verify ~root
  | [ _; "--verify-cancel"; root ] -> verify_cancel_shutdown ~root
  | [ _; scenario; root; width; height; resources ] ->
    native
      ~root
      ~width:(Float.of_string width)
      ~height:(Float.of_string height)
      ~resources
      scenario
  | _ ->
    failwith
      "Usage: testing_dock_acceptance <--verify|--verify-cancel> <empty-root> | \
       <fixture|live|denied|failed|cancelled> <empty-root> <width> <height> \
       <resources-directory>"
;;
