open! Core

type role =
  | Field
  | Atom
  | String_literal
  | Number
  | Boolean
  | Delimiter
  | Comment

(* The concrete reader identifies complete quoted atoms, nested block comments
   and the exact expression skipped by #;, including intervening comments.
   Stop after the first item; later source can still be an unfinished draft. *)
let item_end text ~start ~limit =
  let module Parser = Parsexp.Eager_cst in
  let exception Complete of int in
  let state =
    Parser.State.create ~reraise_notrace:true (fun state _ ->
      raise_notrace (Complete (start + Parser.State.Read_only.offset state)))
  in
  match
    let stack =
      Parser.feed_substring state text ~pos:start ~len:(limit - start) Parser.Stack.empty
    in
    Parser.feed_eoi state stack
  with
  | () | (exception Parsexp.Parse_error _) -> limit
  | exception Complete stop -> stop
;;

let atom_char = function
  | '(' | ')' | '"' | ';' -> false
  | c -> not (Char.is_whitespace c)
;;

let atom_role text ~start ~stop ~field =
  if field
  then Field
  else (
    let atom = String.sub text ~pos:start ~len:(stop - start) in
    match atom with
    | "true" | "false" -> Boolean
    | _ ->
      if
        Option.is_some (Int.of_string_opt atom)
        || Option.is_some (Float.of_string_opt atom)
      then Number
      else Atom)
;;

let iter text ~max_bytes ~max_tokens ~f =
  let length = String.length text in
  let limit = Int.min length max_bytes in
  let rec take pos ~while_ =
    if pos < limit && while_ text.[pos] then take (pos + 1) ~while_ else pos
  in
  let rec scan start ~field ~remaining =
    if start < limit && remaining > 0
    then (
      let emit role stop ~next_field =
        (* A truncated token can split a scalar. Parsexp also stops a line
           comment at LF, which can leave its endpoint between a CR and LF. *)
        if stop > start && (stop < limit || limit = length)
        then (
          let paint_stop =
            if
              stop < length
              && Char.equal text.[stop] '\n'
              && Char.equal text.[stop - 1] '\r'
            then stop - 1
            else stop
          in
          if paint_stop > start then f role ~start ~stop:paint_stop;
          scan stop ~field:next_field ~remaining:(remaining - 1))
      in
      match text.[start] with
      | '(' -> emit Delimiter (start + 1) ~next_field:true
      | ')' -> emit Delimiter (start + 1) ~next_field:false
      | c when Char.is_whitespace c ->
        scan (take start ~while_:Char.is_whitespace) ~field ~remaining
      | ';' ->
        emit
          Comment
          (take start ~while_:(function
             | '\r' | '\n' -> false
             | _ -> true))
          ~next_field:field
      | '#'
        when start + 1 < limit
             && (Char.equal text.[start + 1] ';' || Char.equal text.[start + 1] '|') ->
        emit Comment (item_end text ~start ~limit) ~next_field:field
      | '"' -> emit String_literal (item_end text ~start ~limit) ~next_field:false
      | _ ->
        let stop = take start ~while_:atom_char in
        emit (atom_role text ~start ~stop ~field) stop ~next_field:false)
  in
  scan 0 ~field:false ~remaining:max_tokens
;;
