open! Core

let feature = "sessions.bounded_history.v1"

type t =
  { max_entries : int
  ; max_bytes : int
  }
[@@deriving equal, sexp]

let create ~max_entries ~max_bytes =
  if max_entries < 1 || max_entries > 256 || max_bytes < 512 || max_bytes > 8_388_608
  then Error (Protocol_error.invalid_request "invalid subscribed history budget")
  else Ok { max_entries; max_bytes }
;;

let t_of_sexp sexp =
  let { max_entries; max_bytes } = t_of_sexp sexp in
  match create ~max_entries ~max_bytes with
  | Ok budget -> budget
  | Error failure -> Sexplib.Conv.of_sexp_error failure.Protocol_error.message sexp
;;

let to_json t =
  `Object
    [ "max_entries", `Number (Int.to_string t.max_entries)
    ; "max_bytes", `Number (Int.to_string t.max_bytes)
    ]
;;

let of_json json =
  let open Result.Let_syntax in
  let%bind fields = Json_codec.fields json in
  let%bind max_entries =
    Json_codec.required_as
      fields
      "max_entries"
      (Json_codec.bounded_int ~min:1 ~max:Int.max_value)
  in
  let%bind max_bytes =
    Json_codec.required_as
      fields
      "max_bytes"
      (Json_codec.bounded_int ~min:1 ~max:Int.max_value)
  in
  create ~max_entries ~max_bytes
;;
