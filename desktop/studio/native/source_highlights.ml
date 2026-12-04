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

let rgba hex = Rgba.of_hex hex |> Or_error.ok_exn
let keyword = rgba "#cbb5fa"
let string_literal = rgba "#b6d49b"
let number_literal = rgba "#efbb8d"
let type_label = rgba "#a3c4ff"
let variant = rgba "#f0add6"
let punctuation = rgba "#939db1"
let comment = rgba "#9099b1"
let operator = rgba "#e4a7c9"
let module_name = rgba "#8bdccc"
let member = rgba "#abc7fb"

let color : Lexical.Role.t -> Rgba.t option = function
  | Keyword | Tag_name -> Some keyword
  | String_literal | Attribute_value -> Some string_literal
  | Number_literal -> Some number_literal
  | Type_variable | Attribute_name -> Some type_label
  | Boolean_literal | Variant_tag -> Some variant
  | Raw_delimiter | Punctuation -> Some punctuation
  | Comment -> Some comment
  | Operator -> Some operator
  | Identifier | Raw_text | Script_body -> None
;;

let classified_color : Classification.role -> Rgba.t = function
  | Module -> module_name
  | Member -> member
  | Type -> type_label
  | Variant -> variant
;;

module Display = Language_highlighting.Highlight_snapshot

let hover_limit = Gpuio.Editor_information.Hover.max_text_bytes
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

type span =
  { start : int
  ; stop : int
  ; foreground : Rgba.t
  }

let coalesce input ~get ~limit =
  let rec collect count reversed = function
    | [] -> Some (List.rev reversed)
    | item :: rest ->
      (match get item, reversed with
       | None, _ -> collect count reversed rest
       | Some span, prior :: tail
         when span.start = prior.stop && Rgba.equal span.foreground prior.foreground ->
         collect count ({ prior with stop = span.stop } :: tail) rest
       | Some _, _ when count = limit -> None
       | Some span, _ -> collect (count + 1) (span :: reversed) rest)
  in
  collect 0 [] input
;;

let paint spans ~partial =
  let make { start; stop; foreground } =
    Native.Highlight.Span.create ~byte_start:start ~byte_end:stop ~foreground
  in
  match
    List.map spans ~f:make
    |> Or_error.combine_errors
    |> Result.bind ~f:Native.Highlight.Spans.create
  with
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
