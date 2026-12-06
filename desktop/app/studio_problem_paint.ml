open! Core
module Effect = Bonsai.Effect
module Scope = Gpuio_eio.Scope
module A = Agent_protocol.Authoring
module Analysis = Studio_analysis
module Service = Analysis.Service
module Locations = Studio_analysis_backend.Analysis_locations
module Tab = Analysis.Documents.Tab
module Native = Analysis.Documents.Native
module Value = Gpuio.Editor_document
module Assistance = Gpuio.Editor_assistance
module Diagnostic = Gpuio.Editor_diagnostic

type t =
  { window : Gpuio_eio.App.Window.t
  ; analysis : Analysis.t
  ; mutable pending : Scope.Task.t option
  ; mutable previous : Analysis.editor option
  ; mutable serial : int64
  }

let create ~window analysis =
  { window; analysis; pending = None; previous = None; serial = 0L }
;;

let await request =
  let promise, resolve = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map request ~f:(Eio.Promise.resolve resolve));
  Eio.Promise.await promise
;;

let document (editor : Analysis.editor) = Tab.document editor.tab

let read (editor : Analysis.editor) =
  Result.ok (await (Native.read (document editor)))
  |> Option.filter ~f:(fun snapshot ->
    let value = Native.Snapshot.value snapshot in
    Option.exists
      (Value.Snapshot.attachment value)
      ~f:(Value.Attachment.equal editor.attachment)
    && Value.Guard.equal (Value.Snapshot.guard value) editor.guard
    && Option.is_none (Value.Snapshot.composition value))
;;

let replace_layer editor snapshot ~layer ~spans =
  ignore
    (await (Native.set_highlights (document editor) ~if_current:snapshot ~layer ~spans)
     : (_, _) result)
;;

let same_placement (a : Analysis.editor) (b : Analysis.editor) =
  Value.Attachment.equal a.attachment b.attachment && Value.Guard.equal a.guard b.guard
;;

let clear_semantic editor ~current =
  match read editor with
  | Some snapshot when current () ->
    replace_layer editor snapshot ~layer:Semantic ~spans:Value.Highlight.Spans.empty
  | _ -> ()
;;

let diagnostic_batch (result : Service.t) =
  let entries =
    match result.evidence with
    | Checked (Failed _, diagnostics) ->
      List.filter_map diagnostics ~f:(fun item ->
        let open Option.Let_syntax in
        let%bind site = item.primary in
        let%bind loc =
          match site.attribution with
          | Exact exact when A.Source.equal exact.source result.source -> Some exact
          | _ -> None
        in
        let span = Chatml_source.Location.span loc.bytes in
        let%bind range =
          Assistance.Range.create ~byte_start:span.left.offset ~byte_end:span.right.offset
          |> Result.ok
        in
        Diagnostic.Entry.create
          ~severity:Error
          ~range
          ~message:(A.Analysis.Diagnostic.message item.value)
        |> Result.ok)
    | Checked ((Complete _ | Unavailable _), _) | Scanned _ -> []
  in
  (* Prioritize the leading diagnostics within both native batch budgets. The
     complete bounded service list remains the Problems evidence. *)
  let rec fit count bytes reversed = function
    | [] -> List.rev reversed
    | item :: rest ->
      let size = Diagnostic.Entry.message item |> String.length in
      if count >= Diagnostic.Batch.max_entries || size > bytes
      then List.rev reversed
      else fit (count + 1) (bytes - size) (item :: reversed) rest
  in
  fit 0 Diagnostic.Batch.max_message_bytes [] entries
  |> Diagnostic.Batch.create
  |> Result.ok
  |> Option.value ~default:Diagnostic.Batch.empty
;;

let paint t receipt editor ~current =
  let current () = current () && Analysis.is_current t.analysis receipt in
  match read editor with
  | Some snapshot when current () ->
    (match Analysis.highlights receipt with
     | Colored { spans; _ } ->
       Analysis.Documents.paint_checked_lexical editor.tab snapshot ~current ~spans
     | Plain_at_limit | Unavailable -> ());
    if current ()
    then (
      match Analysis.classified_highlights receipt with
      | Some (Colored { spans; _ }) ->
        (* Track the write before it can yield. A superseding update owns cleanup. *)
        t.previous <- Some editor;
        replace_layer editor snapshot ~layer:Semantic ~spans
      | Some (Unavailable | Plain_at_limit) | None ->
        if Option.is_some t.previous
        then (
          replace_layer editor snapshot ~layer:Semantic ~spans:Value.Highlight.Spans.empty;
          if current () then t.previous <- None))
  | _ -> ()
;;

let update t wanted =
  Effect.of_thunk (fun () ->
    Option.iter t.pending ~f:Scope.Task.cancel;
    t.serial <- Int64.succ t.serial;
    let serial = t.serial in
    let current () = Int64.equal serial t.serial in
    let f () =
      let next =
        Option.bind wanted ~f:(fun receipt ->
          Option.map
            (Analysis.editor receipt (Analysis.result receipt).source)
            ~f:(fun editor -> receipt, editor))
      in
      (match t.previous, next with
       | Some old, Some (_, editor) when same_placement old editor -> ()
       | Some old, _ ->
         clear_semantic old ~current;
         if current () then t.previous <- None
       | None, _ -> ());
      if current ()
      then Option.iter next ~f:(fun (receipt, editor) -> paint t receipt editor ~current)
    in
    t.pending
    <- Scope.start (Gpuio_eio.App.Window.scope t.window) ~f ~on_result:(fun _ ->
         Effect.Ignore)
       |> Result.ok)
;;
