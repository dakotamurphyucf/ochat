open! Core
open Source_ink
module Native = Gpuio.Editor_document
module Tokens = Language_highlighting

type scanner =
  expected_digest:Chatml_source.Digest.t option
  -> contents:string
  -> Native.Highlight.Spans.t option

let preview iter foreground ~expected_digest ~contents =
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
    Result.ok (native_spans (List.rev !spans)))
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

let json = preview Tokens.Json_tokens.iter json_ink
let sexp = preview Tokens.Sexp_tokens.iter sexp_ink
