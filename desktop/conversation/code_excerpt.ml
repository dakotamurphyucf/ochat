open! Core
open Gpuio

type syntax =
  | Ocaml
  | Json
[@@deriving equal]

let syntax = function
  | "ocaml" | "ml" | "mli" -> Some Ocaml
  | "json" -> Some Json
  | _ -> None
;;

let ocaml_keywords =
  String.Set.of_list
    [ "and"
    ; "as"
    ; "assert"
    ; "begin"
    ; "class"
    ; "constraint"
    ; "do"
    ; "done"
    ; "downto"
    ; "else"
    ; "end"
    ; "exception"
    ; "external"
    ; "for"
    ; "fun"
    ; "function"
    ; "functor"
    ; "if"
    ; "in"
    ; "include"
    ; "inherit"
    ; "initializer"
    ; "lazy"
    ; "let"
    ; "match"
    ; "method"
    ; "module"
    ; "mutable"
    ; "new"
    ; "nonrec"
    ; "object"
    ; "of"
    ; "open"
    ; "or"
    ; "private"
    ; "rec"
    ; "sig"
    ; "struct"
    ; "then"
    ; "to"
    ; "try"
    ; "type"
    ; "val"
    ; "virtual"
    ; "when"
    ; "while"
    ; "with"
    ]
;;

let accent = Color.rgb_exn 0xc7b4f6
let teal = Color.rgb_exn 0x86d6c8
let amber = Color.rgb_exn 0xe9b88e
let muted = Color.rgb_exn 0xa9adbd

let spans syntax source =
  let len = String.length source in
  let rec take index ~f =
    if index < len && f source.[index] then take (index + 1) ~f else index
  in
  let rec string_end i =
    if i >= len
    then len
    else (
      match source.[i] with
      | '\\' -> string_end (i + 2)
      | '"' -> i + 1
      | _ -> string_end (i + 1))
  in
  let rec comment_end i depth =
    if i + 1 >= len
    then len
    else (
      match source.[i], source.[i + 1] with
      | '(', '*' -> comment_end (i + 2) (depth + 1)
      | '*', ')' when depth = 1 -> i + 2
      | '*', ')' -> comment_end (i + 2) (depth - 1)
      | _ -> comment_end (i + 1) depth)
  in
  let token start =
    match source.[start] with
    | '"' ->
      let stop = string_end (start + 1) in
      let color =
        match syntax with
        | Ocaml -> teal
        | Json ->
          let next = take stop ~f:Char.is_whitespace in
          if next < len && Char.equal source.[next] ':' then accent else teal
      in
      stop, Some color
    | '('
      when equal_syntax syntax Ocaml
           && start + 1 < len
           && Char.equal source.[start + 1] '*' -> comment_end (start + 2) 1, Some muted
    | c when Char.is_digit c ->
      ( take (start + 1) ~f:(fun c ->
          Char.is_alphanum c || Char.equal c '_' || Char.equal c '.')
      , Some amber )
    | c when Char.is_alpha c || Char.equal c '_' ->
      let stop =
        take (start + 1) ~f:(fun c ->
          Char.is_alphanum c || Char.equal c '_' || Char.equal c '\'')
      in
      let word = String.sub source ~pos:start ~len:(stop - start) in
      let color =
        match syntax with
        | Json ->
          if List.mem [ "true"; "false"; "null" ] word ~equal:String.equal
          then Some accent
          else None
        | Ocaml when Set.mem ocaml_keywords word -> Some accent
        | Ocaml when Char.is_uppercase c -> Some amber
        | Ocaml -> None
      in
      stop, color
    | _ -> start + 1, None
  in
  let rec scan start count acc =
    if start >= len || count = 256
    then List.rev acc
    else (
      let end_byte, color = token start in
      match color with
      | None -> scan end_byte count acc
      | Some foreground ->
        let span = Text_content.Span.create ~start_byte:start ~end_byte ~foreground in
        scan end_byte (count + 1) (Or_error.ok_exn span :: acc))
  in
  scan 0 0 []
;;

let view ~style ~language source =
  match Option.bind language ~f:(fun lang -> syntax (String.lowercase lang)) with
  | None -> View.text ~style source
  | Some syntax ->
    (match Text_content.create ~spans:(spans syntax source) source with
     | Ok text -> View.styled_text ~style text
     | Error _ -> View.text ~style source)
;;
