open! Core
module Effect = Bonsai.Effect
module A = Agent_protocol.Authoring.Analysis
module Source = Agent_protocol.Authoring.Source
module Locations = Studio_analysis_backend.Analysis_locations
module Analysis = Studio_analysis
module Docs = Analysis.Documents
module Tab = Docs.Tab
module Native = Docs.Native
module Value = Gpuio.Editor_document
module Scope = Gpuio_eio.Scope

type t =
  { analysis : Analysis.t
  ; documents : Docs.t
  ; window : Gpuio_eio.App.Window.t
  ; pause : unit -> unit
  ; editors : Studio_editor_view.t
  }

let create analysis ~documents ~window ~clock ~editors =
  { analysis
  ; documents
  ; window
  ; pause = (fun () -> Eio.Time.Mono.sleep clock 0.025)
  ; editors
  }
;;

let await request =
  let promise, resolve = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map request ~f:(Eio.Promise.resolve resolve));
  Eio.Promise.await promise
;;

let schedule t f () =
  Effect.of_thunk (fun () ->
    Scope.start (Gpuio_eio.App.Window.scope t.window) ~f ~on_result:(fun _ ->
      Effect.Ignore)
    |> ignore)
;;

let active t tab = Option.exists (Docs.current t.documents) ~f:(phys_equal tab)

let read (editor : Analysis.editor) =
  let result = await (Native.read (Tab.document editor.tab)) |> Result.ok in
  Option.filter result ~f:(fun snapshot ->
    let observed = Native.Snapshot.value snapshot in
    Value.Guard.equal editor.guard (Value.Snapshot.guard observed)
    && Option.exists
         (Value.Snapshot.attachment observed)
         ~f:(Value.Attachment.equal editor.attachment)
    && Option.is_none (Value.Snapshot.composition observed))
;;

let endpoints (location : Locations.exact) =
  let span = Chatml_source.Location.span location.bytes in
  span.left.offset, span.right.offset
;;

let target t receipt (location : Locations.exact) =
  let open Option.Let_syntax in
  let%bind editor = Analysis.editor receipt location.source in
  let%map view = Studio_editor_view.editor t.editors editor.tab in
  editor, view
;;

let focus view snapshot =
  await (Native.View.command view ~if_attached:snapshot Focus) |> ignore
;;

let reveal t receipt location =
  let open Option.Let_syntax in
  let%bind editor, view = target t receipt location in
  let anchor, head = endpoints location in
  let%map selection = Gpuio.Text_input.Selection.create ~anchor ~head |> Result.ok in
  schedule t (fun () ->
    let still_admitted () = Analysis.is_current t.analysis receipt in
    match read editor with
    | None -> ()
    | Some snapshot when still_admitted () ->
      let document = Tab.document editor.tab in
      let rec reveal_current remaining ~eligible =
        if eligible ()
        then (
          match read editor with
          | Some snapshot when eligible () ->
            (match
               await (Native.navigate document ~if_current:snapshot Reveal ~selection)
             with
             | Ok snapshot when eligible () -> focus view snapshot
             | Error View_hidden when remaining > 0 ->
               t.pause ();
               reveal_current (remaining - 1) ~eligible
             | _ -> ())
          | _ -> ())
      in
      if active t editor.tab
      then reveal_current 0 ~eligible:(fun () -> still_admitted () && active t editor.tab)
      else (
        let before = Docs.selection_revision t.documents in
        match await (Native.navigate document ~if_current:snapshot Select ~selection) with
        | Ok _ when still_admitted () ->
          await (Docs.select t.documents editor.tab);
          let eligible () =
            active t editor.tab
            && Docs.selection_revision t.documents = before + 1
            && Analysis.authority_current receipt
          in
          reveal_current 20 ~eligible
        | _ -> ())
    | Some _ -> ())
;;

let repair t receipt location (repair : A.Diagnostic.Repair.t) =
  let open Option.Let_syntax in
  let%bind editor, view = target t receipt location in
  let%bind () =
    match Tab.origin editor.tab with
    | Working_copy when active t editor.tab -> Some ()
    | Working_copy | Captured _ | Script_capture _ -> None
  in
  let range = A.Diagnostic.Repair.range repair in
  let start, stop = endpoints location in
  let%bind () =
    Option.some_if
      (Source.equal (A.Byte_range.source range) location.source
       && Int.equal start (A.Byte_range.start_byte range)
       && Int.equal stop (A.Byte_range.end_byte range))
      ()
  in
  let replacement = A.Diagnostic.Repair.replacement repair in
  let%bind contents = Value.Contents.of_string replacement |> Result.ok in
  let%bind edit =
    Value.Edit.create ~byte_start:start ~byte_end:stop ~replacement:contents |> Result.ok
  in
  let%bind edits = Value.Edit_batch.create [ edit ] |> Result.ok in
  let%map selection =
    Gpuio.Text_input.Selection.create
      ~anchor:start
      ~head:(start + String.length replacement)
    |> Result.ok
  in
  schedule t (fun () ->
    match read editor with
    | Some snapshot when active t editor.tab && Analysis.is_current t.analysis receipt ->
      (match
         await
           (Native.apply_edits
              (Tab.document editor.tab)
              ~if_current:snapshot
              ~edits
              ~selection)
       with
       | Ok snapshot when active t editor.tab && Analysis.authority_current receipt ->
         focus view snapshot
       | _ -> ())
    | _ -> ())
;;
