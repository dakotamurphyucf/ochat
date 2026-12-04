open! Core

let ocaml = [%blob "../terminal_highlighting/grammars/ocaml.json"]
let python = [%blob "../terminal_highlighting/grammars/vscode/python.json"]
let python_regexp = [%blob "../terminal_highlighting/grammars/vscode/python-regexp.json"]
let rust = [%blob "../terminal_highlighting/grammars/vscode/rust.json"]
let javascript = [%blob "../terminal_highlighting/grammars/vscode/javascript.json"]
let jsx = [%blob "../terminal_highlighting/grammars/vscode/javascript-react.json"]
let typescript = [%blob "../terminal_highlighting/grammars/vscode/typescript.json"]
let tsx = [%blob "../terminal_highlighting/grammars/vscode/typescript-react.json"]

let add ?(adjust = Fn.id) registry contents =
  let open Or_error.Let_syntax in
  let%bind json = Jsonaf.parse contents in
  Registry.add_grammar_jsonaf registry (adjust json)
;;

let add_ocaml registry = add registry ocaml

let add_python_with ~adjust registry =
  let open Or_error.Let_syntax in
  let%bind () = add registry python_regexp in
  add ~adjust registry python
;;

let add_python = add_python_with ~adjust:Fn.id

let map_field field value ~f =
  match value with
  | `Object fields ->
    `Object
      (List.map fields ~f:(fun (key, value) ->
         key, if String.equal key field then f value else value))
  | value -> value
;;

let retain_python_triple_quotes =
  (* TextMate 964d53b drops a dynamic end backreference to the final begin capture.
     The extra empty capture preserves the stock match and indices. Remove this once
     the pinned engine accepts the final capture. Limit it to the exact shipped rule. *)
  map_field
    "repository"
    ~f:
      (map_field "string-quoted-multi-line" ~f:(function
         | `Object fields as rule ->
           let get key = List.Assoc.find fields key ~equal:String.equal in
           let begin_pattern = {|(?:\b([rR])(?=[uU]))?([uU])?('''|""")|} in
           (match get "begin", get "end" with
            | Some (`String start), Some (`String {|(\3)|})
              when String.equal start begin_pattern ->
              map_field "begin" rule ~f:(fun _ -> `String (start ^ "()"))
            | _ -> rule)
         | rule -> rule))
;;

let add_python_preview = add_python_with ~adjust:retain_python_triple_quotes
let add_rust registry = add registry rust
let add_javascript registry = add registry javascript
let add_jsx registry = add registry jsx
let add_typescript registry = add registry typescript
let add_tsx registry = add registry tsx
