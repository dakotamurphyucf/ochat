open! Core
open Source_ink
module Display = Language_highlighting.Highlight_snapshot
module Native = Gpuio.Editor_document
module Lexical = Agent_protocol.Authoring.Assistance.Lexical

(* Initial paint is bounded independently of analysis. Use the entire immutable
   source for token boundaries; the scanner stops at the last complete token
   when its work or span budget runs out. *)
let preview_limits =
  Display.Limits.create
    ~max_source_bytes:Native.Limits.max_source_bytes
    ~max_identity_bytes:8192
    ~max_spans:1024
    ~max_issues:8
    ~max_work_units:65_536
    ~max_nesting:64
  |> Or_error.ok_exn
;;

let wire_role : Display.Role.t -> Lexical.Role.t = function
  | Tag_name -> Tag_name
  | Attribute_name -> Attribute_name
  | Attribute_value -> Attribute_value
  | Keyword -> Keyword
  | Identifier -> Identifier
  | Type_variable -> Type_variable
  | Variant_tag -> Variant_tag
  | String_literal -> String_literal
  | Number_literal -> Number_literal
  | Boolean_literal -> Boolean_literal
  | Comment -> Comment
  | Raw_delimiter -> Raw_delimiter
  | Raw_text -> Raw_text
  | Script_body -> Script_body
  | Operator -> Operator
  | Punctuation -> Punctuation
;;

let scan id ~expected_digest ~contents =
  let path = Chatml_source.Id.relative_path id in
  let max_bytes = Native.Limits.max_source_bytes in
  let open Option.Let_syntax in
  let%bind snapshot =
    if String.is_suffix path ~suffix:".chatmd"
    then (
      let%bind input =
        Chatmd_parser_input.create
          ~role:Root
          ~path
          ~authored:contents
          ~effective:contents
          ~max_input_bytes:max_bytes
          ~checkpoint:ignore
        |> Result.ok
      in
      let%bind () =
        Option.some_if
          (Option.for_all expected_digest ~f:(fun digest ->
             String.equal
               (Chatml_source.Digest.to_hex digest)
               (Chatmd_parser_input.authored_sha256 input)))
          ()
      in
      Display.scan_chatmd input ~view:Authored ~limits:preview_limits ~checkpoint:ignore
      |> Result.ok)
    else if
      String.is_suffix path ~suffix:".chatml" || String.is_suffix path ~suffix:".chatmli"
    then (
      let%bind source =
        Chatml_source.create
          id
          ~contents
          ~expected_digest
          ~max_bytes:(Some max_bytes)
          ~checkpoint:ignore
        |> Result.ok
      in
      Display.scan_chatml source ~limits:preview_limits ~checkpoint:ignore |> Result.ok)
    else None
  in
  (* The lexical layer uses byte offsets. The editor additionally requires a
     Unicode scalar boundary and treats CRLF as one cursor step. *)
  let boundary byte =
    byte = 0
    || byte = String.length contents
    || (Char.to_int contents.[byte] land 0xc0 <> 0x80
        && not (Char.equal contents.[byte - 1] '\r' && Char.equal contents.[byte] '\n'))
  in
  let get span =
    let range = Display.Span.range span in
    let start = Display.Range.start_byte range
    and stop = Display.Range.end_byte range in
    if boundary start && boundary stop
    then
      Option.map
        (color (wire_role (Display.Span.role span)))
        ~f:(fun foreground -> { start; stop; foreground })
    else None
  in
  let%bind spans =
    coalesce
      (Display.spans snapshot)
      ~get
      ~limit:Native.Limits.max_highlight_spans_per_layer
  in
  Result.ok (native_spans spans)
;;
