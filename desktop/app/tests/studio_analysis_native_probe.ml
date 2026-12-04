open! Core
module App = Gpuio_eio.App
module Effect = Bonsai.Effect
module Cont = Bonsai.Cont
module Var = Cont.Expert.Var
module Analysis = Studio_analysis
module Docs = Analysis.Documents
module Native = Docs.Native
module Value = Gpuio.Editor_document
module P = Agent_protocol
module A = P.Authoring

let await request =
  let result, reply = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map request ~f:(Eio.Promise.resolve reply));
  Eio.Promise.await result
;;

let native_ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : Native.Error.t)]
;;

let replace document contents =
  let snapshot = await (Native.read document) |> native_ok in
  let previous =
    Value.Snapshot.contents (Native.Snapshot.value snapshot) |> Value.Contents.text
  in
  let replacement = Value.Contents.of_string contents |> Or_error.ok_exn in
  let edit =
    Value.Edit.create ~byte_start:0 ~byte_end:(String.length previous) ~replacement
    |> Or_error.ok_exn
  in
  let edits = Value.Edit_batch.create [ edit ] |> Or_error.ok_exn in
  let selection =
    Gpuio.Text_input.Selection.create ~anchor:0 ~head:0 |> Or_error.ok_exn
  in
  let snapshot =
    await (Native.apply_edits document ~if_current:snapshot ~edits ~selection)
    |> native_ok
  in
  Value.Snapshot.guard (Native.Snapshot.value snapshot)
;;

let file_open files docs =
  let member = Source.Portable_path.create "src/main.chatml" |> Or_error.ok_exn in
  let observation =
    match Docs.Files.observe files member with
    | Ok observation -> observation
    | Error error -> raise_s [%sexp (error : Docs.Files.Error.t)]
  in
  Docs.select_copy docs (Some 1);
  await
    (Docs.open_local
       docs
       ~copy:1
       observation
       ~authorized:(fun () -> true)
       ~still_current:(fun () -> true)
       ~on_selected:(fun () -> Effect.Ignore));
  Docs.current docs |> Option.value_exn
;;

let verify app ~domain_mgr ~clock ~mono ~workspace ~scope ~environment_scope =
  let delay, install_delay = Eio.Promise.create () in
  let release_old, release = Eio.Promise.create () in
  let old_resumed, resume_old = Eio.Promise.create () in
  let withdrawn, withdraw = Eio.Promise.create () in
  let release_retired, retire = Eio.Promise.create () in
  let blocked = ref 0 in
  let after_response (response : Analysis.Service.t) =
    match response.evidence with
    | Checked (Failed _, _) ->
      Int.incr blocked;
      if !blocked = 1
      then (
        Eio.Promise.resolve install_delay response;
        Eio.Promise.await release_old;
        Eio.Promise.resolve resume_old ())
      else if !blocked = 2
      then (
        Eio.Promise.resolve withdraw response;
        Eio.Promise.await release_retired)
    | _ -> ()
  in
  let analysis = Analysis.For_testing.create app ~clock:mono ~after_response in
  let docs = Docs.create app ~clock:mono ~domain_mgr in
  let current = Var.create (Some scope, 1) in
  let show_source = Var.create true in
  let read_request () =
    let selected, authority_epoch = Var.get current in
    Option.bind selected ~f:(fun scope ->
      Analysis.request docs ~scope ~authority_epoch ~authority_current:(fun () ->
        Int.equal authority_epoch (snd (Var.get current))))
  in
  let retained =
    App.open_window
      app
      ~title:"Studio analysis reply fence"
      ~focus:false
      ~width:500.
      ~height:360.
      (fun window graph ->
         let open Cont.Let_syntax in
         let views =
           let%arr _documents = Docs.changes docs
           and visible = Var.value show_source in
           if visible
           then
             Docs.mountable_tabs docs
             |> List.map ~f:(fun tab -> Docs.Tab.id tab, Docs.Tab.document tab)
             |> Map.of_alist_exn (module Int)
           else Int.Map.empty
         in
         let config =
           Gpuio.Text_input.Config.create ~mode:Source_code ~label:"Analysis source" ()
           |> Or_error.ok_exn
         in
         let editors =
           Cont.assoc
             (module Int)
             views
             ~f:(fun _ document graph ->
               Native.View.create window ~document ~config:(Cont.return config) graph)
             graph
         in
         let input =
           let%arr _documents = Docs.changes docs
           and _current = Var.value current in
           read_request ()
         in
         Cont.Edge.on_change
           input
           ~equal:(Option.equal Analysis.equal_request)
           ~callback:(Cont.return (Analysis.submit analysis))
           graph;
         let%arr editors = editors in
         Gpuio.View.column
           (Map.data editors
            |> List.map ~f:(fun result -> Or_error.ok_exn result |> Native.View.view)))
    |> Or_error.ok_exn
  in
  let rec until f =
    match f () with
    | Some value -> value
    | None ->
      Eio.Time.Mono.sleep mono 0.005;
      until f
  in
  Eio.Time.with_timeout_exn clock 25. (fun () ->
    ignore (until (fun () -> await (App.Window.command retained Observe) |> Result.ok));
    Eio.Path.with_open_dir workspace (fun directory ->
      let files =
        Docs.Files.create directory ~max_bytes:262_144
        |> Result.map_error ~f:(fun error ->
          Error.create_s [%sexp (error : Docs.Files.Error.t)])
        |> Or_error.ok_exn
      in
      let tab = file_open files docs in
      let doc = Docs.Tab.document tab in
      let latest () = Analysis.state analysis (read_request ()) in
      let ready () =
        match latest () with
        | Analysis.Ready receipt -> Some receipt
        | Idle | Updating | Refreshing -> None
        | Unavailable error -> raise_s [%sexp (error : P.Error.t)]
      in
      ignore (until ready : Analysis.receipt);
      let invalid =
        "(* é 😀 *)\r\nlet main input = Task.pure(`String(Helpers.missing))\r\n"
      in
      let clean = "(* é 😀 *)\r\nlet main input = Task.pure(`String(Helpers.label))\r\n" in
      ignore (replace doc invalid : Value.Guard.t);
      let old = Eio.Promise.await delay in
      (match latest () with
       | Refreshing -> ()
       | _ -> failwith "last checked evidence survived an unpublished revision");
      let newest_guard = replace doc clean in
      let newest =
        until (fun () ->
          let%bind.Option receipt = ready () in
          let revision = Analysis.result receipt in
          match revision.evidence, Analysis.editor receipt revision.source with
          | Checked (Complete _, []), Some editor
            when Value.Guard.equal editor.guard newest_guard -> Some revision
          | _ -> None)
      in
      assert (not (A.Context.Expected.equal old.context newest.context));
      Eio.Promise.resolve release ();
      Eio.Promise.await old_resumed;
      Eio.Fiber.yield ();
      let still_newest = until ready |> Analysis.result in
      assert (A.Context.Expected.equal still_newest.context newest.context);
      ignore (replace doc invalid : Value.Guard.t);
      let retired = Eio.Promise.await withdrawn in
      Var.set current (Some environment_scope, 2);
      let changed =
        until (fun () ->
          let%bind.Option receipt = ready () in
          let revision = Analysis.result receipt in
          let module Analyze = A.Analysis.Analyze in
          match revision.evidence with
          | Checked (Failed { capture; _ }, _)
            when String.equal (A.Analysis.Capture.environment capture) "alternate" ->
            Some revision
          | _ -> None)
      in
      assert (not (A.Context.Expected.equal retired.context changed.context));
      Docs.select_copy docs None;
      Var.set current (None, 3);
      Eio.Promise.resolve retire ();
      Eio.Fiber.yield ();
      (match latest () with
       | Idle -> ()
       | _ -> failwith "retired editor resumed stale analysis");
      assert (
        String.equal
          (Eio.Path.load Eio.Path.(directory / "src/main.chatml"))
          "let main input = Task.pure(`String(Helpers.label))\n");
      Docs.select_copy docs (Some 1);
      Var.set show_source false;
      let detached =
        until (fun () ->
          let snapshot = await (Native.read doc) |> native_ok in
          Option.some_if
            (Option.is_none (Value.Snapshot.attachment (Native.Snapshot.value snapshot)))
            snapshot)
      in
      let contents = Value.Contents.of_string clean |> Or_error.ok_exn in
      let reloaded =
        await
          (Native.reload
             doc
             ~if_unchanged:(Native.Snapshot.guard detached)
             ~policy:Discard_local
             ~contents
             ~backing:(Option.value_exn (Docs.Tab.local tab) |> Docs.backing))
        |> native_ok
      in
      let value = Native.Snapshot.value reloaded in
      let revision = Value.Guard.revision (Value.Snapshot.guard value) in
      assert (Option.is_none (Value.Snapshot.attachment value));
      ignore
        (until (fun () ->
           Option.filter
             (Docs.Tab.pending_lexical tab)
             ~f:(Gpuio.Text_input.Revision.equal revision))
         : Gpuio.Text_input.Revision.t);
      await (Docs.refresh_lexical docs retained (Some tab) ~current:(fun () -> true));
      (* Hold this mount beyond the previous half-second retry cutoff. The
         source journal must remain unchanged while the selected view waits. *)
      Eio.Time.sleep clock 0.65;
      let still_detached =
        await (Native.read doc) |> native_ok |> Native.Snapshot.value
      in
      assert (Option.is_none (Value.Snapshot.attachment still_detached));
      assert (Option.is_some (Docs.Tab.pending_lexical tab));
      Var.set show_source true;
      let remounted =
        until (fun () ->
          let snapshot = await (Native.read doc) |> native_ok |> Native.Snapshot.value in
          Option.some_if
            (Option.is_some (Value.Snapshot.attachment snapshot)
             && Option.is_none (Docs.Tab.pending_lexical tab))
            snapshot)
      in
      assert (
        Gpuio.Text_input.Revision.equal
          revision
          (Value.Guard.revision (Value.Snapshot.guard remounted)));
      assert (String.equal clean (Value.Contents.text (Value.Snapshot.contents remounted)))));
  printf
    "Mounted GPUIO editor delivered a new exact reply before the old one, changed \
     environment, withdrew retired evidence and painted the exact detached reload on \
     remount.\n\
     %!"
;;
