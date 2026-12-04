open! Core
module Lexical = Agent_protocol.Authoring.Assistance.Lexical
module Native = Gpuio.Editor_document
module Rgba = Gpuio.Color_value.Rgba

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

let native_spans spans =
  let make { start; stop; foreground } =
    Native.Highlight.Span.create ~byte_start:start ~byte_end:stop ~foreground
  in
  List.map spans ~f:make
  |> Or_error.combine_errors
  |> Result.bind ~f:Native.Highlight.Spans.create
;;
