open! Core
open Bundled_textmate

let check_ranges contents ~scanned_bytes spans =
  ignore
    (List.fold spans ~init:0 ~f:(fun previous { Span.byte_start; byte_end; _ } ->
       assert (
         previous <= byte_start && byte_start < byte_end && byte_end <= scanned_bytes);
       let spelling = String.sub contents ~pos:byte_start ~len:(byte_end - byte_start) in
       assert (Stdlib.String.is_valid_utf_8 spelling);
       assert (not (String.mem spelling '\r' || String.mem spelling '\n'));
       byte_end)
     : int)
;;

let check_ink contents spans ink spelling =
  let start = String.substr_index_exn contents ~pattern:spelling in
  let stop = start + String.length spelling in
  if
    not
      (List.exists spans ~f:(fun span ->
         Ink.equal ink span.Span.ink && span.byte_start <= start && stop <= span.byte_end))
  then raise_s [%message "No matching TextMate span" (spelling : string) (ink : Ink.t)]
;;

let%test_unit "bundled grammars paint original Unicode and CRLF ranges" =
  let cache = Cache.create () in
  let fixtures : (Kind.t * string * (Ink.t * string) list) list =
    [ ( Python
      , "# note\r\ndef greet(name):\r\n    return f\"hello {name} 😀\" + str(42)"
      , [ Comment, "note"
        ; Keyword, "def"
        ; Function_name, "greet"
        ; String_literal, "😀"
        ; Number_literal, "42"
        ] )
    ; ( Ocaml
      , "(* comment é\r\n\
        \   continues 😀 *)\r\n\
         let greet x = \"hello\" ^ string_of_int 42\r\n"
      , [ Comment, "continues 😀"
        ; Keyword, "let"
        ; Function_name, "greet"
        ; String_literal, "hello"
        ; Number_literal, "42"
        ] )
    ; ( Javascript
      , "/* comment é\r\n\
         continues 😀 */\r\n\
         export function greet(name) { return `hi ${name}` + 42; }"
      , [ Comment, "continues 😀"
        ; Keyword, "function"
        ; String_literal, "hi "
        ; Number_literal, "42"
        ] )
    ; ( Jsx
      , "// note\r\n\
         export const greeting = <strong className=\"é\">{`hi 😀 ${42}`}</strong>;"
      , [ Keyword, "const"
        ; Tag, "<strong"
        ; Attribute, "className"
        ; String_literal, "é"
        ; Number_literal, "42"
        ] )
    ; ( Typescript
      , "/* comment é\r\n\
         continues 😀 */\r\n\
         export function greet(input: string): number { return 42; }"
      , [ Comment, "continues 😀"
        ; Keyword, "function"
        ; Type_name, "string"
        ; Number_literal, "42"
        ] )
    ; ( Tsx
      , "const item: string = \"hello 😀\";\r\n\
         export const greeting = <strong className=\"é\">{item}</strong>;"
      , [ Type_name, "string"
        ; String_literal, "hello 😀"
        ; Tag, "<strong"
        ; Attribute, "className"
        ] )
    ; ( Rust
      , "/* comment é\r\n\
         continues 😀 */\r\n\
         fn greet(name: &str) -> usize { println!(\"hello\"); 42 }"
      , [ Comment, "continues 😀"
        ; Keyword, "fn"
        ; Type_name, "usize"
        ; Function_name, "println!"
        ; String_literal, "hello"
        ] )
    ]
  in
  List.iter fixtures ~f:(fun (kind, contents, expected) ->
    match highlight cache kind ~contents ~should_stop:(fun () -> false) with
    | Complete spans ->
      check_ranges contents ~scanned_bytes:(String.length contents) spans;
      List.iter expected ~f:(fun (ink, spelling) -> check_ink contents spans ink spelling)
    | otherwise -> raise_s [%message (kind : Kind.t) (otherwise : outcome)])
;;

let%test_unit "bounded TextMate work retains exact leading paint and fences cancellation" =
  let cache = Cache.create () in
  let highlight contents = highlight cache Ocaml ~contents in
  let ready = "let greeting = \"à 😀\"\r\n" in
  let draft = ready ^ "(* in progress\r\ncontinues 😀" in
  (match highlight draft ~should_stop:(fun () -> false) with
   | Complete spans ->
     check_ranges draft ~scanned_bytes:(String.length draft) spans;
     check_ink draft spans Comment "continues 😀"
   | otherwise -> raise_s [%message (otherwise : outcome)]);
  List.iter
    [ ready ^ String.make 30_000 'x' ^ "\nlet untouched = 2"
    ; ready ^ "(* invalid: \xff *)\nlet untouched = 2"
    ]
    ~f:(fun contents ->
      match highlight contents ~should_stop:(fun () -> false) with
      | Prefix { scanned_bytes; spans } ->
        [%test_eq: int] scanned_bytes (String.length ready);
        check_ranges contents ~scanned_bytes spans;
        check_ink contents spans String_literal "à 😀"
      | otherwise -> raise_s [%message (otherwise : outcome)]);
  let checkpoints = ref 0 in
  let should_stop () =
    Int.incr checkpoints;
    !checkpoints >= 4
  in
  match highlight draft ~should_stop with
  | Cancelled -> ()
  | otherwise -> raise_s [%message (otherwise : outcome)]
;;

let%test_unit "Python triple quotes retain their own delimiter across lines" =
  let contents =
    "greeting = \"\"\"first 😀\r\nkeeps ''' as text\r\nlast line\"\"\"\r\nafter = 42\r\n"
  in
  match highlight (Cache.create ()) Python ~contents ~should_stop:(fun () -> false) with
  | Complete spans ->
    check_ranges contents ~scanned_bytes:(String.length contents) spans;
    check_ink contents spans String_literal "keeps ''' as text";
    check_ink contents spans String_literal "last line";
    check_ink contents spans Number_literal "42";
    let start = String.substr_index_exn contents ~pattern:"after" in
    let stop = start + String.length "after" in
    assert (
      not
        (List.exists spans ~f:(fun span ->
           span.Span.byte_start < stop && start < span.byte_end)))
  | otherwise -> raise_s [%message (otherwise : outcome)]
;;

let%test_unit "dense unfinished expressions release the worker for the next snapshot" =
  let cache = Cache.create () in
  let ready = "const title = `hello 😀`;\r\n" in
  let highlight contents =
    highlight cache Typescript ~contents ~should_stop:(fun () -> false)
  in
  let draft = ready ^ "const broken = " ^ String.make 180 '(' in
  (match highlight draft with
   | Prefix { scanned_bytes; spans } ->
     [%test_eq: int] scanned_bytes (String.length ready);
     check_ranges draft ~scanned_bytes spans;
     check_ink draft spans String_literal "hello 😀"
   | otherwise -> raise_s [%message (otherwise : outcome)]);
  let fixed = ready ^ "const fixed = Math.max(42, 4);" in
  match highlight fixed with
  | Complete spans ->
    check_ranges fixed ~scanned_bytes:(String.length fixed) spans;
    check_ink fixed spans Number_literal "42"
  | otherwise -> raise_s [%message (otherwise : outcome)]
;;
