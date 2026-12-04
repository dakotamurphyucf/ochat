open! Core

type role =
  | Heading
  | List_marker
  | Inline_code
  | Link
  | Fence
  | Code_block
  | Front_matter
  | Metadata_key
  | Metadata_value
[@@deriving equal]

type line =
  { start : int
  ; stop : int
  ; next : int
  }

let rec take text pos stop ~while_ =
  if pos < stop && while_ text.[pos] then take text (pos + 1) stop ~while_ else pos
;;

let horizontal_space = function
  | ' ' | '\t' -> true
  | _ -> false
;;

let line_end = function
  | '\r' | '\n' -> true
  | _ -> false
;;

let line_at text ~limit start =
  let eof = limit = String.length text in
  if start >= limit
  then None
  else (
    let stop = take text start limit ~while_:(fun c -> not (line_end c)) in
    if stop = limit
    then Option.some_if eof { start; stop; next = stop }
    else if Char.equal text.[stop] '\n'
    then Some { start; stop; next = stop + 1 }
    else if stop + 1 < limit && Char.equal text.[stop + 1] '\n'
    then Some { start; stop; next = stop + 2 }
    else Option.some_if (stop + 1 < limit || eof) { start; stop; next = stop + 1 })
;;

let blank_to text start stop = take text start stop ~while_:horizontal_space = stop

let exact_line text line marker =
  line.stop - line.start = String.length marker
  && String.is_substring_at text ~pos:line.start ~substring:marker
;;

let metadata_key text row =
  let start = take text row.start row.stop ~while_:horizontal_space in
  let key c = Char.is_alphanum c || Char.equal c '_' || Char.equal c '-' in
  let colon = take text start row.stop ~while_:key in
  if
    colon > start
    && colon < row.stop
    && Char.equal text.[colon] ':'
    && (colon + 1 = row.stop || horizontal_space text.[colon + 1])
  then Some (start, colon)
  else None
;;

let front_matter text first ~line =
  let rec closing pos =
    match line pos with
    | None -> None
    | Some row when exact_line text row "---" || exact_line text row "..." -> Some row
    | Some row -> closing row.next
  in
  let rec first_key pos =
    match line pos with
    | Some row when blank_to text row.start row.stop -> first_key row.next
    | Some row when Option.is_some (metadata_key text row) -> closing row.next
    | Some _ | None -> None
  in
  if exact_line text first "---" then first_key first.next else None
;;

let marker_end text { stop; _ } pos = pos = stop || horizontal_space text.[pos]

let heading text row start =
  let stop = take text start row.stop ~while_:(Char.equal '#') in
  stop > start && stop - start <= 6 && marker_end text row stop
;;

let list_marker text row start =
  let stop = take text start (Int.min row.stop (start + 10)) ~while_:Char.is_digit in
  if stop = start
  then (
    match text.[start] with
    | ('-' | '+' | '*') when marker_end text row (start + 1) -> Some (start + 1)
    | _ -> None)
  else if
    stop < row.stop
    && stop - start <= 9
    && (Char.equal text.[stop] '.' || Char.equal text.[stop] ')')
    && marker_end text row (stop + 1)
  then Some (stop + 1)
  else None
;;

let thematic_break text row start =
  match text.[start] with
  | ('-' | '*' | '_') as marker ->
    let rec loop pos count =
      if pos = row.stop
      then count >= 3
      else if Char.equal text.[pos] marker
      then loop (pos + 1) (count + 1)
      else horizontal_space text.[pos] && loop (pos + 1) count
    in
    loop start 0
  | _ -> false
;;

let setext text row =
  let start =
    take text row.start (Int.min row.stop (row.start + 3)) ~while_:(Char.equal ' ')
  in
  let stop = row.stop in
  if start = stop
  then false
  else (
    match text.[start] with
    | ('=' | '-') as marker ->
      let after = take text start stop ~while_:(Char.equal marker) in
      blank_to text after stop
    | _ -> false)
;;

let fence text row start =
  let marker = text.[start] in
  if Char.equal marker '`' || Char.equal marker '~'
  then (
    let stop = take text start row.stop ~while_:(Char.equal marker) in
    if
      stop - start < 3
      || (Char.equal marker '`'
          && take text stop row.stop ~while_:(fun c -> not (Char.equal c '`')) < row.stop
         )
    then None
    else Some (marker, stop - start))
  else None
;;

let fence_closes text row marker width =
  let start =
    take text row.start (Int.min row.stop (row.start + 3)) ~while_:(Char.equal ' ')
  in
  let stop = take text start row.stop ~while_:(Char.equal marker) in
  stop - start >= width && blank_to text stop row.stop
;;

let escaped text pos stop =
  pos + 1 < stop
  && Char.equal text.[pos] '\\'
  &&
  match text.[pos + 1] with
  | '\\' | '`' | '[' | ']' | '(' | ')' | '!' -> true
  | _ -> false
;;

(* Backticks match runs of exactly the same length. Pair candidate delimiters
   in two linear passes per interesting line, including unmatched runs and
   brackets. This avoids rescanning an incomplete link for each opening '['. *)
let inline text ~start ~stop ~emit =
  let interesting c = Char.equal c '`' || Char.equal c '[' in
  if take text start stop ~while_:(fun c -> not (interesting c)) < stop
  then (
    let ends = Array.create ~len:(stop - start) (-1) in
    let close pos = ends.(pos - start) in
    let pair pos end_ = ends.(pos - start) <- end_ in
    let tick_at_width = Int.Table.create () in
    let rec backticks pos =
      if pos >= start
      then
        if Char.equal text.[pos] '`'
        then (
          let rec beginning i =
            if i > start && Char.equal text.[i - 1] '`' then beginning (i - 1) else i
          in
          let run = beginning pos in
          let width = pos + 1 - run in
          Option.iter (Hashtbl.find tick_at_width width) ~f:(pair run);
          Hashtbl.set tick_at_width ~key:width ~data:(pos + 1);
          backticks (run - 1))
        else backticks (pos - 1)
    in
    backticks (stop - 1);
    let code_end pos = if Char.equal text.[pos] '`' then close pos else -1 in
    let rec delimiters pos brackets parentheses =
      let close_pair openings =
        match openings with
        | [] -> []
        | open_ :: rest ->
          pair open_ (pos + 1);
          rest
      in
      if pos < stop
      then
        if escaped text pos stop
        then delimiters (pos + 2) brackets parentheses
        else if code_end pos > pos
        then delimiters (code_end pos) brackets parentheses
        else (
          match text.[pos] with
          | '[' -> delimiters (pos + 1) (pos :: brackets) parentheses
          | ']' -> delimiters (pos + 1) (close_pair brackets) parentheses
          | '(' -> delimiters (pos + 1) brackets (pos :: parentheses)
          | ')' -> delimiters (pos + 1) brackets (close_pair parentheses)
          | _ -> delimiters (pos + 1) brackets parentheses)
    in
    delimiters start [] [];
    let link_end pos =
      let after_label = close pos in
      if after_label > pos && after_label < stop
      then (
        match text.[after_label] with
        | '(' | '[' -> close after_label
        | _ -> -1)
      else -1
    in
    let rec visit pos =
      if pos < stop
      then
        if escaped text pos stop
        then visit (pos + 2)
        else if code_end pos > pos
        then (
          let end_ = code_end pos in
          emit Inline_code ~start:pos ~stop:end_;
          visit end_)
        else (
          let label =
            if
              Char.equal text.[pos] '!' && pos + 1 < stop && Char.equal text.[pos + 1] '['
            then pos + 1
            else pos
          in
          let end_ = if Char.equal text.[label] '[' then link_end label else -1 in
          if end_ > label
          then (
            emit Link ~start:pos ~stop:end_;
            visit end_)
          else visit (pos + 1))
    in
    visit start)
;;

let iter text ~max_bytes ~max_tokens ~f =
  let limit = Int.min max_bytes (String.length text) in
  let line = line_at text ~limit in
  let remaining = ref max_tokens in
  let emit role ~start ~stop =
    if !remaining > 0 && start < stop
    then (
      Int.decr remaining;
      f role ~start ~stop)
  in
  let rec visit pos = if !remaining > 0 then Option.iter (line pos) ~f:visit_line
  and visit_line row =
    let start =
      take text row.start (Int.min row.stop (row.start + 3)) ~while_:(Char.equal ' ')
    in
    let advance () = visit row.next in
    if start = row.stop || horizontal_space text.[start]
    then advance ()
    else (
      match fence text row start with
      | Some (marker, width) ->
        emit Fence ~start ~stop:row.stop;
        if !remaining > 0 then fenced ~body:row.next ~marker ~width row.next
      | None when heading text row start ->
        emit Heading ~start ~stop:row.stop;
        advance ()
      | None when thematic_break text row start -> advance ()
      | None ->
        (match list_marker text row start with
         | Some after ->
           emit List_marker ~start ~stop:after;
           if !remaining > 0 then inline text ~start:after ~stop:row.stop ~emit;
           advance ()
         | None ->
           (match line row.next with
            | Some underline when setext text underline ->
              emit Heading ~start ~stop:underline.stop;
              visit underline.next
            | _ ->
              inline text ~start ~stop:row.stop ~emit;
              advance ())))
  and fenced ~body ~marker ~width pos =
    match line pos with
    | Some row when fence_closes text row marker width ->
      emit Code_block ~start:body ~stop:row.start;
      emit Fence ~start:row.start ~stop:row.stop;
      visit row.next
    | Some row -> fenced ~body ~marker ~width row.next
    | None -> emit Code_block ~start:body ~stop:pos
  in
  let rec metadata pos last =
    if !remaining > 0 && pos < last
    then
      Option.iter (line pos) ~f:(fun row ->
        Option.iter (metadata_key text row) ~f:(fun (start, colon) ->
          emit Metadata_key ~start ~stop:colon;
          let value = take text (colon + 1) row.stop ~while_:horizontal_space in
          emit Metadata_value ~start:value ~stop:row.stop);
        metadata row.next last)
  in
  if max_tokens > 0
  then (
    match line 0 with
    | None -> ()
    | Some first ->
      (match front_matter text first ~line with
       | Some closing ->
         emit Front_matter ~start:first.start ~stop:first.stop;
         metadata first.next closing.start;
         emit Front_matter ~start:closing.start ~stop:closing.stop;
         visit closing.next
       | None -> visit 0))
;;
