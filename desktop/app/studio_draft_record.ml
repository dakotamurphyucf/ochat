open! Core
module Value = Gpuio.Editor_document
module Selection = Gpuio.Text_input.Selection
module Json = Document_schema.Json
module Fields = Agent_protocol.Json_codec

type t =
  { backing : string
  ; saved : string
  ; draft : Value.Contents.t
  ; selection : Selection.t
  }

let backing t = t.backing
let saved t = t.saved
let draft t = t.draft
let selection t = t.selection
let invalid = "The retained Studio draft is invalid."
let error result = Result.map_error result ~f:(fun _ -> invalid)

let valid_selection selection text =
  let splits_crlf index =
    index > 0
    && index < String.length text
    && Char.equal text.[index - 1] '\r'
    && Char.equal text.[index] '\n'
  in
  Result.is_ok (Selection.validate selection ~text)
  && not
       (splits_crlf (Selection.anchor selection) || splits_crlf (Selection.head selection))
;;

let create ~backing ~saved ~draft ~selection =
  if
    String.is_empty backing
    || String.length backing > 256
    || (not (String.is_prefix backing ~prefix:"local-v1:"))
    || Result.is_error (Value.Contents.of_string saved)
    || not (valid_selection selection (Value.Contents.text draft))
  then Error invalid
  else Ok { backing; saved; draft; selection }
;;

let encode t =
  Jsonaf.to_string
    (`Array
        [ `String "studio-draft-v1"
        ; `String t.backing
        ; `String (Base64.encode_exn t.saved)
        ; `String (Base64.encode_exn (Value.Contents.text t.draft))
        ; `Number (Int.to_string (Selection.anchor t.selection))
        ; `Number (Int.to_string (Selection.head t.selection))
        ])
;;

let limits =
  (* Two maximum editor texts in base64, plus bounded checkpoint metadata. *)
  let maximum_text = Value.Limits.max_source_bytes in
  Document_schema.Limits.create
    ~max_bytes:((8 * ((maximum_text + 2) / 3)) + 1024)
    ~max_depth:2
    ~max_fields:1
    ~max_nodes:7
  |> Result.ok
  |> Option.value_exn
;;

let decode_bytes data =
  match Base64.decode data with
  | Ok bytes
    when String.length bytes <= Value.Limits.max_source_bytes
         && String.equal data (Base64.encode_exn bytes) -> Ok bytes
  | Ok _ | Error _ -> Error invalid
;;

let decode encoded =
  let open Result.Let_syntax in
  let%bind json = Json.decode ~limits encoded |> error in
  match json with
  | `Array
      [ `String "studio-draft-v1"
      ; `String backing
      ; `String saved
      ; `String draft
      ; anchor
      ; head
      ] ->
    let offset = Fields.bounded_int ~min:0 ~max:Value.Limits.max_source_bytes in
    let%bind anchor = offset anchor |> error in
    let%bind head = offset head |> error in
    let%bind selection = Selection.create ~anchor ~head |> error in
    let%bind saved = decode_bytes saved in
    let%bind draft = decode_bytes draft in
    let%bind draft = Value.Contents.of_string draft |> error in
    create ~backing ~saved ~draft ~selection
  | _ -> Error invalid
;;
