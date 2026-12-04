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

let scan_chat_source id ~expected_digest ~contents =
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

let json_preview id ~expected_digest ~contents =
  let open Option.Let_syntax in
  let%bind _source =
    Chatml_source.create
      id
      ~contents
      ~expected_digest
      ~max_bytes:(Some Native.Limits.max_source_bytes)
      ~checkpoint:ignore
    |> Result.ok
  in
  let spans = ref [] in
  Language_highlighting.Json_tokens.iter
    contents
    ~max_bytes:65_536
    ~max_tokens:1024
    ~f:(fun role ~start ~stop ->
      let lexical : Lexical.Role.t option =
        match role with
        | Key -> Some Attribute_name
        | String_literal -> Some String_literal
        | Number -> Some Number_literal
        | Literal -> Some Boolean_literal
        | Punctuation -> Some Punctuation
        | Plain -> None
      in
      Option.iter (Option.bind lexical ~f:color) ~f:(fun foreground ->
        spans := { start; stop; foreground } :: !spans));
  Result.ok (native_spans (List.rev !spans))
;;

let scan id ~expected_digest ~contents =
  if String.is_suffix (Chatml_source.Id.relative_path id) ~suffix:".json"
  then json_preview id ~expected_digest ~contents
  else scan_chat_source id ~expected_digest ~contents
;;

let%test_unit "paint stays bound to these bytes and survives a dense ChatMD body" =
  let id path =
    Chatml_source.Id.create ~package_namespace:"studio" ~relative_path:path
    |> Or_error.ok_exn
  in
  let text = "let title = \"é🌿\"\r\n" in
  let digest = Chatml_source.Digest.of_contents text ~checkpoint:ignore in
  let has_color spans ~word ~rgb ~text =
    Native.Expert.highlight_spans_to_wire spans
    |> List.exists ~f:(fun (span : Native.Expert.Wire.Highlight.Span.t) ->
      let start = Int64.to_int_exn span.start in
      let stop = Int64.to_int_exn span.end_ in
      Int64.equal span.foreground rgb
      && String.equal word (String.sub text ~pos:start ~len:(stop - start)))
  in
  let json = "{\r\n  \"é🌿\" : [true, null, -1.5e2, \"text\"]}" in
  let spans =
    scan (id "chatml.project.json") ~expected_digest:None ~contents:json
    |> Option.value_exn
  in
  List.iter
    [ "\"é🌿\"", 0xa3c4ffL
    ; "true", 0xf0add6L
    ; "null", 0xf0add6L
    ; "-1.5e2", 0xefbb8dL
    ; "\"text\"", 0xb6d49bL
    ]
    ~f:(fun (word, rgb) -> assert (has_color spans ~word ~rgb ~text:json));
  List.iter [ "review.chatml"; "review.chatmli" ] ~f:(fun path ->
    let scan contents = scan (id path) ~expected_digest:(Some digest) ~contents in
    let spans = scan text |> Option.value_exn in
    assert (has_color spans ~word:"let" ~rgb:0xcbb5faL ~text);
    assert (has_color spans ~word:"\"é🌿\"" ~rgb:0xb6d49bL ~text);
    assert (Option.is_none (scan (text ^ " "))));
  let text =
    "<script language=\"chatml\" kind=\"tool\">\r\nlet dense = "
    ^ String.concat ~sep:"+" (List.init 1900 ~f:(fun _ -> "1"))
    ^ "\r\n</script>"
  in
  let spans =
    scan (id "agent.chatmd") ~expected_digest:None ~contents:text |> Option.value_exn
  in
  assert (has_color spans ~word:"1" ~rgb:0xefbb8dL ~text);
  assert (
    Option.is_none
      (scan (id "agent.chatmd") ~expected_digest:(Some digest) ~contents:text))
;;
