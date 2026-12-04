open! Core
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Edits = Studio_file_edit
module Docs = Edits.Documents
module Native = Docs.Native
module Files = Docs.Files
module Value = Gpuio.Editor_document
module Cont = Bonsai.Cont
module Var = Cont.Expert.Var

let await request =
  let result, reply = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map request ~f:(Eio.Promise.resolve reply));
  Eio.Promise.await result
;;

let files_ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : Files.Error.t)]
;;

let native_ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : Native.Error.t)]
;;

let text snapshot =
  Value.Snapshot.contents (Native.Snapshot.value snapshot) |> Value.Contents.text
;;

let replace_draft document contents =
  let snapshot = await (Native.read document) |> native_ok in
  let replacement = Value.Contents.of_string contents |> Or_error.ok_exn in
  let edit =
    Value.Edit.create ~byte_start:0 ~byte_end:(String.length (text snapshot)) ~replacement
    |> Or_error.ok_exn
  in
  let edits = Value.Edit_batch.create [ edit ] |> Or_error.ok_exn in
  let caret = String.length contents in
  let selection =
    Gpuio.Text_input.Selection.create ~anchor:caret ~head:caret |> Or_error.ok_exn
  in
  await (Native.apply_edits document ~if_current:snapshot ~edits ~selection)
  |> native_ok
  |> ignore
;;

let mount app documents =
  let document = Var.create Int.Map.empty in
  let config =
    Gpuio.Text_input.Config.create ~mode:Source_code ~label:"Late-save source" ()
    |> Or_error.ok_exn
  in
  let window =
    App.open_window
      app
      ~focus:false
      ~title:"Studio late-save acceptance"
      ~width:540.
      ~height:320.
      (fun window graph ->
         let open Cont.Let_syntax in
         let editors =
           Cont.assoc
             (module Int)
             (Var.value document)
             ~f:(fun _ owned graph ->
               Native.View.create
                 window
                 ~document:owned
                 ~config:(Cont.return config)
                 graph)
             graph
         in
         let%arr editors = editors in
         Gpuio.View.column
           (Map.data editors
            |> List.map ~f:(fun editor -> Native.View.view (Or_error.ok_exn editor))))
    |> Or_error.ok_exn
  in
  let rec ready clock =
    match await (App.Window.command window Observe) with
    | Ok _ -> ()
    | Error _ ->
      Eio.Time.Mono.sleep clock 0.01;
      ready clock
  in
  let attach clock native =
    Var.set document (Int.Map.singleton 0 native);
    let rec wait () =
      let snapshot = await (Native.read native) |> native_ok in
      if Option.is_none (Value.Snapshot.attachment (Native.Snapshot.value snapshot))
      then (
        Eio.Time.Mono.sleep clock 0.01;
        wait ())
    in
    wait ();
    assert (Option.is_some (Docs.current documents))
  in
  ready, attach
;;

let verify env app folder =
  let directory = Eio.Path.(Eio.Stdenv.fs env / folder) in
  Eio.Path.with_open_dir directory (fun root ->
    let file = Eio.Path.(root / "draft.chatmd") in
    Eio.Path.save ~create:(`Exclusive 0o640) file "Saved before editing.\n";
    let files = Files.create root ~max_bytes:4096 |> files_ok in
    let member = Source.Portable_path.create "draft.chatmd" |> Or_error.ok_exn in
    let observe () = Files.observe files member |> files_ok in
    let docs = Docs.create app ~clock:env#mono_clock ~domain_mgr:env#domain_mgr in
    let ready, attach = mount app docs in
    ready env#mono_clock;
    Docs.select_copy docs (Some 0);
    let opened, signal_opened = Eio.Promise.create () in
    await
      (Docs.open_local
         docs
         ~copy:0
         (observe ())
         ~still_current:(fun () -> true)
         ~authorized:(fun () -> true)
         ~on_selected:(fun () ->
           Effect.of_thunk (fun () -> Eio.Promise.resolve signal_opened ())));
    if not (Eio.Promise.is_resolved opened)
    then
      failwith (Option.value (Docs.error docs) ~default:"The local document did not open");
    let tab = Docs.current docs |> Option.value_exn in
    let document = Docs.Tab.document tab in
    attach env#mono_clock document;
    let draft = "The captured save.\n" in
    let newer = "A newer edit in the same retained document.\n" in
    replace_draft document draft;
    let saved, notify = Eio.Promise.create () in
    let next_notice = ref notify in
    let edits =
      Edits.create docs ~changed:(fun () ->
        ignore (Eio.Promise.try_resolve !next_notice () : bool))
    in
    let selected = ref false in
    let admissions = ref 0 in
    let target () =
      Edits.target
        ~copy:0
        ~scope:(App.scope app)
        ~files
        tab
        ~still_current:(fun () -> !selected)
        ~on_admit:(fun () -> Int.incr admissions)
      |> Option.value_exn
    in
    let initial_target = target () in
    let must_not_write _ ~expected:_ ~contents:_ = failwith "An unadmitted save wrote" in
    await (Edits.For_testing.save_using edits initial_target ~replace:must_not_write);
    assert (Int.equal !admissions 0);
    selected := true;
    let frozen, release_frozen = Eio.Promise.create () in
    let ready, release_write = Eio.Promise.create () in
    let replace files ~expected ~contents =
      Eio.Promise.resolve release_frozen contents;
      Eio.Promise.await ready;
      Files.replace files ~expected ~contents
    in
    await (Edits.For_testing.save_using edits initial_target ~replace);
    assert (String.equal draft (Eio.Promise.await frozen));
    assert (Int.equal !admissions 1);
    await (Edits.For_testing.save_using edits initial_target ~replace:must_not_write);
    assert (Int.equal !admissions 1);
    replace_draft document newer;
    Eio.Promise.resolve release_write ();
    Eio.Promise.await saved;
    assert (String.equal draft (Eio.Path.load file));
    let editor = await (Native.read document) |> native_ok in
    assert (String.equal newer (text editor));
    assert (
      Value.Status.equal (Value.Snapshot.status (Native.Snapshot.value editor)) Dirty);
    assert (
      Option.equal
        String.equal
        (Edits.notice edits (target ()))
        (Some "Saved the earlier revision. Newer edits remain unsaved."));
    let failed, notify_failure = Eio.Promise.create () in
    next_notice := notify_failure;
    let missing = Source.Portable_path.create "missing.chatmd" |> Or_error.ok_exn in
    let replace files ~expected:_ ~contents:_ = Files.observe files missing in
    await (Edits.For_testing.save_using edits (target ()) ~replace);
    Eio.Promise.await failed;
    assert (Int.equal !admissions 2);
    assert (
      Option.equal
        String.equal
        (Edits.notice edits (target ()))
        (Some "This file or folder is no longer available."));
    assert (String.equal draft (Eio.Path.load file));
    assert (List.equal String.equal (Eio.Path.read_dir root) [ "draft.chatmd" ]))
;;

let () =
  let folder =
    match Sys.get_argv () with
    | [| _; folder |] when Filename.is_absolute folder -> folder
    | _ -> failwith "usage: studio_save_acceptance.exe ABSOLUTE_PRIVATE_EMPTY_DIRECTORY"
  in
  App.run ~exit_on_last_window:false (fun env app ->
    Scope.start
      (App.scope app)
      ~f:(fun () ->
        Eio.Time.with_timeout_exn env#clock 15. (fun () -> verify env app folder))
      ~on_result:(fun result ->
        Effect.of_thunk (fun () ->
          App.shutdown app;
          Or_error.ok_exn result;
          printf
            "Saved_earlier kept the newer retained draft dirty and wrote the exact \
             earlier bytes.\n\
             %!"))
    |> Or_error.ok_exn
    |> ignore)
;;
