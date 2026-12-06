open! Core

type role =
  | Key
  | String_literal
  | Number
  | Literal
  | Punctuation
  | Plain

let punctuation = function
  | '{' | '}' | '[' | ']' | ':' | ',' -> true
  | _ -> false
;;

let number_start c = Char.is_digit c || Char.equal c '-'

let number_char = function
  | '-' | '+' | '.' | 'e' | 'E' -> true
  | c -> Char.is_digit c
;;

let plain c = not (Char.equal c '"' || punctuation c || number_start c || Char.is_alpha c)

let iter text ~max_bytes ~max_tokens ~f =
  let length = String.length text in
  let limit = Int.min max_bytes length in
  let rec take pos ~while_ =
    if pos < limit && while_ text.[pos] then take (pos + 1) ~while_ else pos
  in
  let rec quoted pos ~escaped =
    if pos >= limit
    then pos, false
    else (
      match text.[pos] with
      | '\r' | '\n' -> pos, false
      | '"' when not escaped -> pos + 1, true
      | c -> quoted (pos + 1) ~escaped:((not escaped) && Char.equal c '\\'))
  in
  let rec loop start remaining =
    if start < limit && remaining > 0
    then (
      let emit role stop =
        f role ~start ~stop;
        loop stop (remaining - 1)
      in
      let bounded stop = stop < limit || limit = length in
      match text.[start] with
      | '"' ->
        let stop, closed = quoted (start + 1) ~escaped:false in
        let next = if closed then take stop ~while_:Char.is_whitespace else stop in
        if bounded next
        then
          emit
            (if closed && next < limit && Char.equal text.[next] ':'
             then Key
             else String_literal)
            stop
      | c when punctuation c -> emit Punctuation (start + 1)
      | c when number_start c ->
        let stop = take start ~while_:number_char in
        if bounded stop then emit Number stop
      | c when Char.is_alpha c ->
        let stop = take start ~while_:Char.is_alpha in
        if bounded stop
        then (
          let role =
            match String.sub text ~pos:start ~len:(stop - start) with
            | "true" | "false" | "null" -> Literal
            | _ -> Plain
          in
          emit role stop)
      | _ ->
        let stop = take start ~while_:plain in
        if bounded stop then emit Plain stop)
  in
  loop 0 max_tokens
;;
