open! Core
open Source_ink
module Native = Gpuio.Editor_document
module Tokens = Language_highlighting

type scanner =
  expected_digest:Chatml_source.Digest.t option
  -> contents:string
  -> Native.Highlight.Spans.t option

let ranges iter foreground ~expected_digest ~contents =
  let admitted =
    String.length contents <= Native.Limits.max_source_bytes
    && Option.for_all expected_digest ~f:(fun expected ->
      Chatml_source.Digest.equal
        expected
        (Chatml_source.Digest.of_contents contents ~checkpoint:ignore))
  in
  if not admitted
  then None
  else (
    let spans = ref [] in
    iter contents ~max_bytes:65_536 ~max_tokens:1024 ~f:(fun role ~start ~stop ->
      Option.iter (foreground role) ~f:(fun foreground ->
        spans := { start; stop; foreground } :: !spans));
    Some (List.rev !spans))
;;

let json_ink : Tokens.Json_tokens.role -> _ = function
  | Key -> Some type_label
  | String_literal -> Some string_literal
  | Number -> Some number_literal
  | Literal -> Some variant
  | Punctuation -> Some punctuation
  | Plain -> None
;;

let sexp_ink : Tokens.Sexp_tokens.role -> _ = function
  | Field -> Some type_label
  | Atom -> Some module_name
  | String_literal -> Some string_literal
  | Number -> Some number_literal
  | Boolean -> Some variant
  | Delimiter -> Some punctuation
  | Comment -> Some comment
;;

let markdown_ink : Tokens.Markdown_tokens.role -> _ = function
  | Heading -> Some keyword
  | Metadata_key | Link -> Some type_label
  | Metadata_value | Inline_code -> Some string_literal
  | Fence | Front_matter -> Some punctuation
  | List_marker -> Some number_literal
  | Code_block -> Some member
;;

let native iter foreground ~expected_digest ~contents =
  Option.bind (ranges iter foreground ~expected_digest ~contents) ~f:(fun spans ->
    Result.ok (native_spans spans))
;;

let json = native Tokens.Json_tokens.iter json_ink
let sexp = native Tokens.Sexp_tokens.iter sexp_ink
let markdown = native Tokens.Markdown_tokens.iter markdown_ink

let markdown_text ~contents =
  let open Option.Let_syntax in
  let%bind spans =
    ranges Tokens.Markdown_tokens.iter markdown_ink ~expected_digest:None ~contents
  in
  let%bind spans =
    List.map spans ~f:(fun { start; stop; foreground } ->
      Gpuio.Text_content.Span.create
        ~start_byte:start
        ~end_byte:stop
        ~foreground:(Rgba.to_color foreground))
    |> Or_error.combine_errors
    |> Result.ok
  in
  Gpuio.Text_content.create ~spans contents |> Result.ok
;;
