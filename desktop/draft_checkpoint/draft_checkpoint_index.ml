open! Core

type entry =
  { key : string
  ; slot : int
  ; revision : string
  ; digest : string
  }
[@@deriving sexp]

type t = entry list
type wire = V1 of entry list [@@deriving sexp]

let capacity = 32
let slots = capacity * 2
let digest s = Digestif.SHA256.(digest_string s |> to_hex)
let encode entries = Bytes.of_string (Sexp.to_string (sexp_of_wire (V1 entries)))
let find entries key = List.find entries ~f:(fun entry -> String.equal key entry.key)

let is_digest s =
  String.length s = 64
  && String.for_all s ~f:(function
    | '0' .. '9' | 'a' .. 'f' -> true
    | _ -> false)
;;

let decode bytes =
  match
    Or_error.try_with (fun () -> wire_of_sexp (Sexp.of_string (Bytes.to_string bytes)))
  with
  | Error _ -> None
  | Ok (V1 entries) ->
    let valid e =
      is_digest e.key
      && is_digest e.digest
      && e.slot >= 0
      && e.slot < slots
      && is_digest e.revision
    in
    Option.some_if
      (List.length entries <= capacity
       && List.for_all entries ~f:valid
       && (not
             (List.contains_dup entries ~compare:(fun a b -> String.compare a.key b.key)))
       && (not
             (List.contains_dup entries ~compare:(fun a b -> Int.compare a.slot b.slot)))
       && not
            (List.contains_dup entries ~compare:(fun a b ->
               String.compare a.revision b.revision)))
      entries
;;
