open! Core
open Gpuio
module Token = Chatml.Chatml_tokens

let rgb = Color.rgb_exn

let color = function
  | Token.INT _ | FLOAT _ | BOOL _ -> Some (rgb 0xe6a96d)
  | UIDENT _ | TICKIDENT _ -> Some (rgb 0x86cdb9)
  | TYPEVAR _ -> Some (rgb 0xa9c7ff)
  | LET
  | LETPLUS
  | LETSTAR
  | REC
  | AND
  | FUN
  | IF
  | THEN
  | ELSE
  | MATCH
  | WITH
  | IN
  | MODULE
  | OPEN
  | TYPE
  | VAL -> Some (rgb 0xc7b2f6)
  | _ -> None
;;

let expression text =
  let source = Lexing.from_string text in
  let rec read spans =
    let token = Chatml.Chatml_lexer.token source in
    match token with
    | EOF -> List.rev spans
    | _ ->
      let spans =
        match color token with
        | None -> spans
        | Some foreground ->
          let start_byte = Lexing.lexeme_start source in
          let end_byte = Lexing.lexeme_end source in
          (match Text_content.Span.create ~start_byte ~end_byte ~foreground with
           | Ok span -> span :: spans
           | Error _ -> spans)
      in
      read spans
  in
  let spans =
    try read [] with
    | Failure _ | Chatml.Chatml_lexer.Incomplete _ -> []
  in
  Text_content.create ~spans text
;;

let result ~typ ~value ~suffix =
  let lead = if Option.is_some typ then "– : " else "" in
  let separator = if Option.is_some typ && Option.is_some value then " = " else "" in
  let type_text = Option.value typ ~default:"" in
  let value_text =
    Option.value value ~default:(if Option.is_some typ then "" else "Statement completed")
  in
  let type_offset = String.length lead in
  let value_offset = type_offset + String.length type_text + String.length separator in
  let span offset text color =
    Option.bind text ~f:(fun text ->
      Text_content.Span.create
        ~start_byte:offset
        ~end_byte:(offset + String.length text)
        ~foreground:(rgb color)
      |> Result.ok)
  in
  let value_ink =
    if String.is_prefix value_text ~prefix:"<Task" then 0x9ed0b9 else 0xe6a96d
  in
  let spans =
    List.filter_opt [ span type_offset typ 0xa9c7ff; span value_offset value value_ink ]
  in
  Text_content.create ~spans (lead ^ type_text ^ separator ^ value_text ^ suffix)
;;
