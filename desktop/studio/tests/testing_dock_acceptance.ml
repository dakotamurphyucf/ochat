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

let with_installed_observation ~clock connection service f =
  let module C = Agent_client.Connection in
  let lease = C.claim_notifications connection |> F.ok in
  let retired, retire = Eio.Promise.create () in
  let changes = ref 0 in
  F.require
    (Result.is_error (C.claim_notifications connection))
    "A second physical Testing reader was permitted";
  Eio.Fiber.both
    (fun () ->
       Studio_testing_observer.run
         service
         ~connection
         ~lease
         ~clock
         ~changed:(fun () -> Int.incr changes)
         ~until:retired
       |> F.ok)
    (fun () -> Exn.protect ~finally:(fun () -> Eio.Promise.resolve retire ()) ~f);
  F.require (!changes > 0) "Testing observer did not publish a snapshot wake";
  F.require
    (not (Service.Snapshot.online (Service.snapshot service)))
    "Retired Testing owner remained available";
  C.claim_notifications connection |> F.ok |> C.release_notifications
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

let prepare_saved ~env ~root service connection =
  let module Saved = Studio_saved_project.Saved in
  let module A = Agent_client.Authoring in
  let project = Eio.Path.(Eio.Stdenv.fs env / root / "project") in
  let host_root = (A.roots (A.create connection |> F.ok) |> F.ok).roots |> List.hd_exn in
  let saved =
    with_local_project ~env ~root (fun files declaration ->
      Saved.capture files declaration ~entry:(Some "main") ~environment:None
      |> Result.ok_or_failwith)
  in
  with_saved_edit
    Eio.Path.(project / "src" / "main.chatml")
    (fun () ->
       match Studio_saved_project.prepare service ~root:host_root saved with
       | Error { code = Conflict; _ } -> ()
       | Error error -> raise_s [%sexp (error : P.Error.t)]
       | Ok capture ->
         Run_capture.close capture |> F.ok;
         failwith "Testing accepted changed saved bytes under the previous capture");
  Studio_saved_project.prepare service ~root:host_root saved |> F.ok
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
    let service = Service.create original |> F.ok in
    let capture = F.open_capture service original in
    with_installed_observation ~clock original service (fun () ->
      let result = Service.submit service ~capture Check in
      F.require
        ((not !drop) && Result.is_error result)
        "The real Submit reply was not dropped");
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
      Service.reconnect service ~connection:fresh |> F.ok;
      with_installed_observation ~clock fresh service (fun () ->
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
          "Old capture unexpectedly survived the physical connection fence"));
    Run_capture.close capture |> F.ok)
;;

let verify_publication_custody ~env ~root ~clock host =
  let module Owner = Studio_publication_owner in
  let module Runtime = Owner.Runtime in
  let module A = Agent_client.Authoring in
  let module C = Agent_client.Connection in
  let module Inbox = Gpuio_eio.Inbox in
  let drop = ref false in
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
  F.with_connection ~bundle:true host (fun original ->
    let authoring = A.create original |> F.ok in
    let context = A.open_context authoring (F.open_request authoring) |> F.ok in
    let parent = P.Authoring.Context.Expected.of_view context in
    let authority =
      Runtime.Authority.of_initialized (C.initialization original |> Option.value_exn)
    in
    Runtime.with_borrowed
      ~authority
      ~connect:(fun () -> Ok (F.open_connection ~lose_first_submit:drop host))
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
              let publish saved ~verify_saved =
                Effect.Expert.handle
                  (Owner.publish owner saved ~independent:false ~current ~verify_saved);
                wait_until (fun () -> not (view ()).busy);
                view ()
              in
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
                match Owner.testing owner ~approval_epoch with
                | Some opened -> opened
                | None ->
                  failwith
                    (Option.value
                       (view ()).message
                       ~default:"No Testing binding after bundle open")
              in
              let _, service, capture =
                ignore
                  (publish published ~verify_saved:(fun () -> Ok ()) |> published_id
                   : P.Id.Authoring_bundle.t);
                open_bundle ()
              in
              let summary = Run_capture.summary capture in
              let submit_fixture connection capture =
                let plan =
                  IO.fixture connection {|{"input":"published fixture"}|} |> F.ok
                in
                Service.submit service ~capture plan
              in
              let connection, _, _ =
                Owner.testing owner ~approval_epoch |> Option.value_exn
              in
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
              let recover connection =
                let lookup =
                  match Service.Snapshot.activity (Service.snapshot service) with
                  | Submission_unknown { attempt; _ } -> Service.Attempt.lookup attempt
                  | _ -> failwith "Missing original publication Submit custody"
                in
                C.close connection;
                wait_until (fun () ->
                  not (Service.Snapshot.online (Service.snapshot service)));
                let next, owner_service, rebound = open_bundle () in
                F.require
                  (phys_equal service owner_service
                   && Run_capture.Summary.equal summary (Run_capture.summary rebound))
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
                (Owner.can_review owner ~independent:false)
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
                 && not (Owner.can_review owner ~independent:false))
                "Review eligibility let a newer source replace a Testing operation \
                 admitted during verification";
              let connection, rebound = recover connection in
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
              ignore (recover connection : C.t * Run_capture.t);
              let _, _, newer = open_bundle () in
              F.require
                (Run_capture.Source.equal
                   (Run_capture.summary newer).source
                   (Published candidate_id))
                "The newer bundle could not open after the older Testing operation \
                 settled"))))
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
        ~bundle:true
        ~uploaded_testing:true
        (fun host ->
           F.with_connection host (fun connection ->
             let service = Service.create connection |> F.ok in
             let saved_capture = prepare_saved ~env ~root:granted service connection in
             let capture = F.open_capture ~saved_capture service connection in
             with_installed_observation ~clock connection service (fun () ->
               verify_saved ~clock connection service capture;
               let saved =
                 Eio.Path.(Eio.Stdenv.fs env / granted / "project" / "src/main.chatml")
               in
               verify_cancel ~while_active:(with_saved_edit saved) ~clock service capture);
             Run_capture.close capture |> F.ok;
             F.with_host ~sw ~env ~root:denied ~live:false (fun other ->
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
