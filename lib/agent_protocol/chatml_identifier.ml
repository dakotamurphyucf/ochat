open! Core

let has_identifier_spelling name ~max_bytes =
  let start = function
    | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
    | _ -> false
  in
  let continue c = start c || Char.is_digit c in
  String.length name > 0
  && String.length name <= max_bytes
  && start name.[0]
  && String.for_all name ~f:continue
;;

let is_member name ~max_bytes =
  has_identifier_spelling name ~max_bytes
  &&
  match name with
  | "_"
  | "fun"
  | "if"
  | "then"
  | "else"
  | "while"
  | "do"
  | "done"
  | "let"
  | "in"
  | "match"
  | "with"
  | "module"
  | "struct"
  | "end"
  | "open"
  | "ref"
  | "rec"
  | "and"
  | "type"
  | "sig"
  | "val"
  | "where"
  | "true"
  | "false" -> false
  | _ -> true
;;
