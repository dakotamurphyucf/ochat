open! Core
module A = Agent_protocol.Authoring
module Lexical = A.Assistance.Lexical
module Native = Gpuio.Editor_document
module Rgba = Gpuio.Color_value.Rgba
module Classification = Studio_analysis_backend.Analysis_service.Classification

type t =
  | Unavailable
  | Plain_at_limit
  | Colored of
      { spans : Native.Highlight.Spans.t
      ; partial : bool
      }

open Source_ink

let bundled spans =
  let color : Bundled_textmate.Ink.t -> Rgba.t = function
    | Keyword | Tag -> keyword
    | String_literal -> string_literal
    | Number_literal -> number_literal
    | Constant -> variant
    | Type_name -> type_label
    | Function_name -> module_name
    | Comment -> comment
    | Operator -> operator
    | Attribute -> member
  in
  List.map spans ~f:(fun (span : Bundled_textmate.Span.t) ->
    { start = span.byte_start; stop = span.byte_end; foreground = color span.ink })
  |> native_spans
  |> Result.ok
;;

let classified_color : Classification.role -> Rgba.t = function
  | Module -> module_name
  | Member -> member
  | Type -> type_label
  | Variant -> variant
;;

module Display = Language_highlighting.Highlight_snapshot

let hover_limit = A.Analysis.Limits.max_display_bytes
let hover_span_limit = Gpuio.Editor_information.Hover.max_spans

let display_source =
  Chatml_source.Id.create ~package_namespace:"studio-display" ~relative_path:"type.chatml"
  |> Or_error.ok_exn
;;

let display_limits =
  Display.Limits.create
    ~max_source_bytes:hover_limit
    ~max_identity_bytes:64
    ~max_spans:hover_span_limit
    ~max_issues:8
    ~max_work_units:(hover_limit * 16)
    ~max_nesting:32
  |> Or_error.ok_exn
;;

let hover_content ~type_text ~provenance =
  let text = type_text ^ "\n" ^ provenance in
  let open Result.Let_syntax in
  (* The scanner supplies paint hints for the rendered type. Its artificial identity
     never enters analysis, assistance or source navigation. *)
  let%bind source =
    Chatml_source.create
      display_source
      ~contents:type_text
      ~expected_digest:None
      ~max_bytes:(Some hover_limit)
      ~checkpoint:ignore
  in
  let%bind display =
    Display.scan_chatml source ~limits:display_limits ~checkpoint:ignore
    |> Result.map_error ~f:(fun error ->
      Error.create "Could not highlight the displayed type" error Display.Error.sexp_of_t)
  in
  let bounds span =
    let range = Display.Span.range span in
    Display.Range.start_byte range, Display.Range.end_byte range
  in
  let spelling span =
    let start, stop = bounds span in
    String.sub type_text ~pos:start ~len:(stop - start)
  in
  let rec paint reversed = function
    | [] -> Ok (List.rev reversed)
    | span :: rest ->
      let foreground =
        match Display.Span.role span with
        | Identifier when String.equal (spelling span) "mu" -> Some keyword
        | Identifier
          when List.hd rest
               |> Option.exists ~f:(fun span -> String.equal (spelling span) ":") ->
          Some member
        | Identifier | Type_variable -> Some type_label
        | Keyword -> Some keyword
        | Variant_tag | Boolean_literal -> Some variant
        | Punctuation -> Some punctuation
        | Operator -> Some operator
        | _ -> None
      in
      (match foreground with
       | None -> paint reversed rest
       | Some foreground ->
         let start_byte, end_byte = bounds span in
         let%bind colored =
           Gpuio.Text_content.Span.create
             ~start_byte
             ~end_byte
             ~foreground:(Rgba.to_color foreground)
         in
         paint (colored :: reversed) rest)
  in
  let%bind spans = paint [] (Display.spans display) in
  Gpuio.Text_content.create ~spans text
;;

let paint spans ~partial =
  match native_spans spans with
  | Ok spans -> Colored { spans; partial }
  | Error _ -> Unavailable
;;

let lexical result ~source =
  let exact =
    match Lexical.Result.owner result with
    | Chatml observed | Chatmd { captured_source = observed; view = Authored; _ } ->
      A.Source.equal source observed
    | Chatmd { view = Effective; _ } -> false
  in
  if not exact
  then Unavailable
  else (
    let get item =
      Option.map
        (color (Lexical.Span.role item))
        ~f:(fun foreground ->
          let range = Lexical.Span.range item in
          { start = Lexical.Range.start_byte range
          ; stop = Lexical.Range.end_byte range
          ; foreground
          })
    in
    match
      coalesce
        (Lexical.Result.spans result)
        ~get
        ~limit:Native.Limits.max_highlight_spans_per_layer
    with
    | None -> Plain_at_limit
    | Some spans ->
      let partial =
        match Lexical.Result.status result with
        | Reached_eof -> false
        | Truncated _ -> true
      in
      paint spans ~partial)
;;

let classified (classification : Classification.t) =
  let module Range = A.Analysis.Byte_range in
  let spans =
    List.filter_map classification.spans ~f:(fun (bytes, classification) ->
      let start = Range.start_byte bytes in
      let stop = Range.end_byte bytes in
      Option.some_if
        (start < stop)
        { start; stop; foreground = classified_color classification })
    |> List.dedup_and_sort ~compare:(fun a b ->
      match Int.compare a.start b.start with
      | 0 ->
        (match Int.compare a.stop b.stop with
         | 0 -> Rgba.compare a.foreground b.foreground
         | order -> order)
      | order -> order)
  in
  let rec partition ~partial reversed = function
    | [] -> List.rev reversed, partial
    | span :: rest ->
      (match reversed with
       | prior :: _ when span.start < prior.stop -> partition ~partial:true reversed rest
       | _ -> partition ~partial (span :: reversed) rest)
  in
  let spans, partial = partition ~partial:classification.partial [] spans in
  match
    coalesce spans ~get:Option.some ~limit:Native.Limits.max_highlight_spans_per_layer
  with
  | None -> Plain_at_limit
  | Some spans -> paint spans ~partial
;;

let%test_unit "a dense single line coalesces or declines foreground at the native limit" =
  let limit = Native.Limits.max_highlight_spans_per_layer in
  let row ~color =
    List.init (2 * limit) ~f:(fun start ->
      { start; stop = start + 1; foreground = color start })
  in
  let coalesced = coalesce (row ~color:(fun _ -> keyword)) ~get:Option.some ~limit in
  (match coalesced with
   | Some [ { start = 0; stop; foreground = _ } ] -> assert (stop = 2 * limit)
   | _ -> assert false);
  assert (
    Option.is_none
      (coalesce
         (row ~color:(fun i -> if i mod 2 = 0 then keyword else operator))
         ~get:Option.some
         ~limit));
  assert (
    Option.is_some
      (coalesce
         (List.take
            (row ~color:(fun i -> if i mod 2 = 0 then keyword else operator))
            limit)
         ~get:Option.some
         ~limit))
;;
