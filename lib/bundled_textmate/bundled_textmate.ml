open! Core
module Registry = Registry
module Grammars = Grammars

module Kind = struct
  type t =
    | Python
    | Ocaml
    | Javascript
    | Jsx
    | Typescript
    | Tsx
    | Rust
  [@@deriving compare, equal, hash, sexp_of]

  let grammar = function
    | Python -> "source.python", Grammars.add_python_preview
    | Ocaml -> "source.ocaml", Grammars.add_ocaml
    | Javascript -> "source.js", Grammars.add_javascript
    | Jsx -> "source.js.jsx", Grammars.add_jsx
    | Typescript -> "source.ts", Grammars.add_typescript
    | Tsx -> "source.tsx", Grammars.add_tsx
    | Rust -> "source.rust", Grammars.add_rust
  ;;
end

module Ink = struct
  type t =
    | Keyword
    | String_literal
    | Number_literal
    | Constant
    | Type_name
    | Function_name
    | Comment
    | Operator
    | Tag
    | Attribute
  [@@deriving compare, equal, sexp_of]

  let rec of_scopes = function
    | [] -> None
    | scope :: rest ->
      let matches prefix =
        String.is_prefix scope ~prefix
        && (String.length scope = String.length prefix
            || Char.equal scope.[String.length prefix] '.')
      in
      let matches_any = List.exists ~f:matches in
      if matches "comment"
      then Some Comment
      else if matches "constant.numeric"
      then Some Number_literal
      else if matches_any [ "constant.language"; "constant.other.symbol" ]
      then Some Constant
      else if matches_any [ "keyword.operator"; "punctuation.accessor" ]
      then Some Operator
      else if matches_any [ "keyword"; "storage" ]
      then Some Keyword
      else if matches_any [ "entity.name.tag"; "punctuation.definition.tag" ]
      then Some Tag
      else if matches "entity.other.attribute-name"
      then Some Attribute
      else if matches_any [ "entity.name.type"; "support.type"; "support.class" ]
      then Some Type_name
      else if
        matches_any [ "entity.name.function"; "support.function"; "variable.function" ]
      then Some Function_name
      else if matches_any [ "string"; "constant.character.escape" ]
      then Some String_literal
      else if matches_any [ "source"; "meta.embedded"; "meta.interpolation" ]
      then None
      else of_scopes rest
  ;;
end

module Span = struct
  type t =
    { byte_start : int
    ; byte_end : int
    ; ink : Ink.t
    }
  [@@deriving compare, equal, sexp_of]
end

module Cache = struct
  type t = (Kind.t, (TmLanguage.t * TmLanguage.grammar) option) Hashtbl.t

  let create () = Hashtbl.create (module Kind)

  let grammar t kind =
    Hashtbl.find_or_add t kind ~default:(fun () ->
      let registry = Registry.create_registry () in
      let scope, add = Kind.grammar kind in
      match add registry with
      | Ok () ->
        TmLanguage.find_by_scope_name registry scope
        |> Option.map ~f:(Tuple2.create registry)
      | Error _ -> None)
  ;;
end

type outcome =
  | Complete of Span.t list
  | Prefix of
      { scanned_bytes : int
      ; spans : Span.t list
      }
  | Unavailable
  | Cancelled
[@@deriving sexp_of]

let max_bytes = 32 * 1024
let max_line_bytes = 1024
let max_line_delimiters = 96
let max_lines = 256
let max_spans = 2048
let max_scan_time = Mtime.Span.( * ) 120 Mtime.Span.ms

let line_end contents ~start ~length =
  let limit = Int.min (start + max_line_bytes) max_bytes in
  let rec seek i budget =
    if i = length
    then Some i
    else if i = limit
    then None
    else (
      match contents.[i] with
      | '\n' -> Some (i + 1)
      | '(' | ')' | '[' | ']' | '{' | '}' | '<' | '>' | '`' ->
        (* Nested generated and incomplete expressions can keep TextMate inside
           one synchronous regex call, beyond the cooperative scan deadline. *)
        if budget = 0 then None else seek (i + 1) (budget - 1)
      | _ -> seek (i + 1) budget)
  in
  seek start max_line_delimiters
;;

let line_input contents ~start ~stop =
  let has_lf = Char.equal contents.[stop - 1] '\n' in
  let content_end =
    if not has_lf
    then stop
    else if stop - start >= 2 && Char.equal contents.[stop - 2] '\r'
    then stop - 2
    else stop - 1
  in
  let content_length = content_end - start in
  let source_line = String.sub contents ~pos:start ~len:content_length in
  source_line ^ "\n", content_length
;;

let line_spans line ~byte_start ~content_length tokens ~count ~reversed =
  let tokenizer_length = String.length line in
  let valid_boundary pos =
    pos = content_length || Char.to_int line.[pos] land 0xc0 <> 0x80
  in
  let rec collect start count reversed = function
    | [] -> Option.some_if (start = tokenizer_length) (count, reversed)
    | token :: rest ->
      let ending = TmLanguage.ending token in
      if ending < 0 || ending > tokenizer_length
      then None
      else if ending <= start
      then
        (* Lookaround captures can emit a token ending behind the consumed prefix.
           Preserve the original terminal loader's forward-only range projection. *)
        collect start count reversed rest
      else (
        let stop = Int.min ending content_length in
        match
          ( start < stop && valid_boundary start && valid_boundary stop
          , Ink.of_scopes (TmLanguage.scopes token) )
        with
        | true, Some ink ->
          let start = byte_start + start in
          let stop = byte_start + stop in
          (match reversed with
           | previous :: earlier
             when previous.Span.byte_end = start && Ink.equal previous.Span.ink ink ->
             collect ending count ({ previous with Span.byte_end = stop } :: earlier) rest
           | _ when count = max_spans -> None
           | _ ->
             let span = { Span.byte_start = start; byte_end = stop; ink } in
             collect ending (count + 1) (span :: reversed) rest)
        | _ -> collect ending count reversed rest)
  in
  collect 0 count reversed tokens
;;

let highlight cache kind ~contents ~should_stop =
  let length = String.length contents in
  let prefix scanned_bytes reversed =
    Prefix { scanned_bytes; spans = List.rev reversed }
  in
  if should_stop ()
  then Cancelled
  else if length = 0
  then Complete []
  else (
    let grammar = Cache.grammar cache kind in
    if should_stop ()
    then Cancelled
    else (
      match grammar with
      | None -> Unavailable
      | Some (registry, grammar) ->
        let started = Mtime_clock.counter () in
        let rec scan stack start lines count reversed =
          if should_stop ()
          then Cancelled
          else if start = length
          then Complete (List.rev reversed)
          else if
            lines = max_lines
            || Mtime.Span.compare (Mtime_clock.count started) max_scan_time >= 0
          then prefix start reversed
          else (
            match line_end contents ~start ~length with
            | None -> prefix start reversed
            | Some stop ->
              let line, content_length = line_input contents ~start ~stop in
              if not (Stdlib.String.is_valid_utf_8 line)
              then prefix start reversed
              else (
                match TmLanguage.tokenize_exn registry grammar stack line with
                | exception (TmLanguage.Error _ | Assert_failure _ | Invalid_argument _)
                  -> prefix start reversed
                | tokens, stack ->
                  (match
                     line_spans
                       line
                       ~byte_start:start
                       ~content_length
                       tokens
                       ~count
                       ~reversed
                   with
                   | None -> prefix start reversed
                   | Some (count, reversed) -> scan stack stop (lines + 1) count reversed)))
        in
        scan TmLanguage.empty 0 0 0 []))
;;
