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

let read (editor : Analysis.editor) ~exact =
  Result.ok (await (Native.read (document editor)))
  |> Option.filter ~f:(fun snapshot ->
    let value = Native.Snapshot.value snapshot in
    Option.exists
      (Value.Snapshot.attachment value)
      ~f:(Value.Attachment.equal editor.attachment)
    && ((not exact) || Value.Guard.equal (Value.Snapshot.guard value) editor.guard)
    && Option.is_none (Value.Snapshot.composition value))
;;

let replace_layer editor snapshot ~layer ~spans =
  ignore
    (await (Native.set_highlights (document editor) ~if_current:snapshot ~layer ~spans)
     : (_, _) result)
;;

let clear editor ~current =
  match read editor ~exact:false with
  | Some snapshot when current () ->
    if current ()
    then replace_layer editor snapshot ~layer:Lexical ~spans:Value.Highlight.Spans.empty;
    if current ()
    then replace_layer editor snapshot ~layer:Semantic ~spans:Value.Highlight.Spans.empty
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

let paint t receipt ~current =
  let result = Analysis.result receipt in
  let current () = current () && Analysis.is_current t.analysis receipt in
  match Analysis.editor receipt result.source with
  | Some editor when current () ->
    (match read editor ~exact:true with
     | Some snapshot when current () ->
       t.previous <- Some editor;
       let paint layer = function
         | Analysis.Highlights.Colored { spans; _ } when current () ->
           replace_layer editor snapshot ~layer ~spans
         | Colored _ | Unavailable | Plain_at_limit -> ()
       in
       (match Analysis.highlights receipt with
        | Plain_at_limit -> ()
        | (Colored _ | Unavailable) as lexical ->
          paint Lexical lexical;
          Option.iter (Analysis.classified_highlights receipt) ~f:(paint Semantic))
     | _ -> ())
  | _ -> ()
;;

let update t wanted =
  Effect.of_thunk (fun () ->
    Option.iter t.pending ~f:Scope.Task.cancel;
    t.serial <- Int64.succ t.serial;
    let serial = t.serial in
    let current () = Int64.equal serial t.serial in
    let f () =
      Option.iter t.previous ~f:(fun editor -> clear editor ~current);
      if current ()
      then (
        t.previous <- None;
        Option.iter wanted ~f:(fun receipt -> paint t receipt ~current))
    in
    t.pending
    <- Scope.start (Gpuio_eio.App.Window.scope t.window) ~f ~on_result:(fun _ ->
         Effect.Ignore)
       |> Result.ok)
;;
