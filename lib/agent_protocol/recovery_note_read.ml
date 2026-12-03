open! Core
module Share = Recovery_note_share_control
module J = Json_codec
module Wire = Recovery_wire

let feature = "recovery.note_read"
let list_method = "session.recovery.notes.list_owned"
let read_method = "session.recovery.notes.read_owned"
let max_notes = 128
let max_note_bytes = 64 * 1024
let max_envelope_bytes = (6 * max_note_bytes) + 4096
let invalid message = Error (Protocol_error.invalid_request message)

let validate_text text =
  if String.length text > max_note_bytes
  then invalid "recovery note exceeds 64 KiB"
  else if (not (Stdlib.String.is_valid_utf_8 text)) || String.mem text '\000'
  then invalid "recovery note requires valid UTF-8 without NUL"
  else Ok ()
;;

module Request = struct
  type t =
    | List of Share.Source.t
    | Read of Share.Source.t * Share.Selection.t

  let source = function
    | List source | Read (source, _) -> source
  ;;

  let methods = [ list_method; read_method ]

  let method_name = function
    | List _ -> list_method
    | Read _ -> read_method
  ;;

  let to_json request =
    let extra =
      match request with
      | List _ -> []
      | Read (_, selection) -> [ "selection", Share.Selection.to_json selection ]
    in
    `Object (Share.Source.fields (source request) @ extra)
  ;;

  let of_method_and_params ~method_ json =
    let open Result.Let_syntax in
    let%bind _ =
      Wire.measure ~limits:(Wire.limits ~max_bytes:4096 ~max_fields:32 ~max_nodes:64) json
    in
    if String.equal method_ list_method
    then (
      let%bind fields = Wire.fields json Share.Source.names in
      let%map source = Share.Source.of_fields fields in
      List source)
    else if String.equal method_ read_method
    then (
      let%bind fields = Wire.fields json ("selection" :: Share.Source.names) in
      let%bind source = Share.Source.of_fields fields in
      let%map selection = J.required_as fields "selection" Share.Selection.of_json in
      Read (source, selection))
    else invalid "unknown owned recovery note method"
  ;;
end

module Metadata = struct
  type t =
    { selection : Share.Selection.t
    ; path : Share.Path.t
    ; byte_length : int
    }

  let create selection ~path ~byte_length =
    if byte_length >= 0 && byte_length <= max_note_bytes
    then Ok { selection; path; byte_length }
    else invalid "invalid recovery note byte length"
  ;;

  let to_json t =
    `Object
      [ "selection", Share.Selection.to_json t.selection
      ; "path", Share.Path.to_json t.path
      ; "byte_length", `Number (Int.to_string t.byte_length)
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = Wire.fields json [ "selection"; "path"; "byte_length" ] in
    let%bind selection = J.required_as fields "selection" Share.Selection.of_json in
    let%bind path = J.required_as fields "path" Share.Path.of_json in
    let%bind byte_length =
      J.required_as fields "byte_length" (J.bounded_int ~min:0 ~max:max_note_bytes)
    in
    create selection ~path ~byte_length
  ;;
end

module Response = struct
  type t =
    | Listed of
        { catalog_revision : int64
        ; notes : Metadata.t list
        }
    | Contents of
        { selection : Share.Selection.t
        ; text : string
        }

  let listed ~catalog_revision (notes : Metadata.t list) =
    if
      Int64.(catalog_revision < 0L)
      || List.length notes > max_notes
      || (not
            (List.is_sorted_strictly notes ~compare:(fun a b ->
               Share.Path.compare a.path b.path)))
      || List.contains_dup notes ~compare:(fun a b ->
        Int64.compare a.selection.id b.selection.id)
    then invalid "invalid owned recovery note catalog"
    else Ok (Listed { catalog_revision; notes })
  ;;

  let contents selection text =
    let%map.Result () = validate_text text in
    Contents { selection; text }
  ;;

  let method_name = function
    | Listed _ -> list_method
    | Contents _ -> read_method
  ;;

  let to_json = function
    | Listed { catalog_revision; notes } ->
      `Object
        [ "catalog_revision", Wire.revision_to_json catalog_revision
        ; "notes", `Array (List.map notes ~f:Metadata.to_json)
        ]
    | Contents { selection; text } ->
      `Object [ "selection", Share.Selection.to_json selection; "text", `String text ]
  ;;

  let of_method_and_json ~method_ json =
    let open Result.Let_syntax in
    let%bind _ =
      Wire.measure
        ~limits:
          (Wire.limits ~max_bytes:max_envelope_bytes ~max_fields:1024 ~max_nodes:1536)
        json
    in
    if String.equal method_ list_method
    then (
      let%bind fields = Wire.fields json [ "catalog_revision"; "notes" ] in
      let%bind catalog_revision =
        J.required_as fields "catalog_revision" Wire.revision_of_json
      in
      let%bind notes = J.required_as fields "notes" (J.list Metadata.of_json) in
      listed ~catalog_revision notes)
    else if String.equal method_ read_method
    then (
      let%bind fields = Wire.fields json [ "selection"; "text" ] in
      let%bind selection = J.required_as fields "selection" Share.Selection.of_json in
      let%bind text = J.required_as fields "text" J.string in
      contents selection text)
    else invalid "unknown owned recovery note method"
  ;;

  let validate t ~request =
    match t, request with
    | Listed _, Request.List _ -> Ok ()
    | Contents { selection; _ }, Request.Read (_, expected)
      when Int64.equal selection.id expected.id
           && Int64.equal selection.revision expected.revision -> Ok ()
    | _ -> invalid "owned recovery note result does not match request"
  ;;
end
