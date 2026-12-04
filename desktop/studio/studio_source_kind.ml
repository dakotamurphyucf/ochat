open! Core

type t =
  | Chatmd
  | Chatml
  | Chatmli
  | Project_json
  | Json
  | Json_lines
  | Sexp
  | Markdown
  | Common of Bundled_textmate.Kind.t
  | Plain_text
[@@deriving equal, sexp_of]

let of_member member =
  let name = Filename.basename member in
  let suffix suffix = String.is_suffix name ~suffix in
  if suffix ".chatmd"
  then Chatmd
  else if suffix ".chatml"
  then Chatml
  else if suffix ".chatmli"
  then Chatmli
  else if suffix ".project.json"
  then Project_json
  else if suffix ".json" || String.equal name "authoring.lock"
  then Json
  else if suffix ".jsonl" || suffix ".ndjson"
  then Json_lines
  else if suffix ".sexp"
  then Sexp
  else (
    let _, extension = Filename.split_extension name in
    match Option.value_map extension ~default:"" ~f:String.lowercase with
    | "md" | "markdown" -> Markdown
    | "ml" | "mli" -> Common Ocaml
    | "py" | "pyi" | "pyw" -> Common Python
    | "js" | "cjs" | "mjs" -> Common Javascript
    | "jsx" -> Common Jsx
    | "ts" | "cts" | "mts" -> Common Typescript
    | "tsx" -> Common Tsx
    | "rs" -> Common Rust
    | _ -> Plain_text)
;;

(* Document_schema emits the format marker as the first JSON field. A bounded
   prefix distinguishes those documents without parsing or trusting a payload. *)
let has_document_marker text =
  let limit = Int.min 128 (String.length text) in
  let rec skip_space pos =
    if
      pos < limit
      &&
      match text.[pos] with
      | ' ' | '\t' | '\r' | '\n' -> true
      | _ -> false
    then skip_space (pos + 1)
    else pos
  in
  let token cursor literal =
    Option.bind cursor ~f:(fun pos ->
      let pos = skip_space pos in
      let length = String.length literal in
      Option.some_if
        (pos + length <= limit && String.equal (String.sub text ~pos ~len:length) literal)
        (pos + length))
  in
  token (Some 0) "{"
  |> (fun pos -> token pos "\"format\"")
  |> (fun pos -> token pos ":")
  |> (fun pos -> token pos "\"ochat.document\"")
  |> Option.is_some
;;

let of_source ~member ~text =
  match of_member member with
  | (Sexp | Plain_text) when has_document_marker text -> Json
  | kind -> kind
;;

let label = function
  | Chatmd -> "ChatMD"
  | Chatml -> "ChatML"
  | Chatmli -> "ChatML interface"
  | Project_json -> "Project JSON"
  | Json -> "JSON"
  | Json_lines -> "JSON Lines"
  | Sexp -> "S-expression"
  | Markdown -> "Markdown"
  | Common Python -> "Python"
  | Common Ocaml -> "OCaml"
  | Common Javascript -> "JavaScript"
  | Common Jsx -> "JSX"
  | Common Typescript -> "TypeScript"
  | Common Tsx -> "TSX"
  | Common Rust -> "Rust"
  | Plain_text -> "Plain text"
;;

let%test_unit "member syntax follows authoring examples and exact generated names" =
  List.iter
    [ "agents/reviewer.chatmd", Chatmd
    ; "src/main.chatml", Chatml
    ; "src/common.chatmli", Chatmli
    ; "packages/tools/chatml.project.json", Project_json
    ; "schemas/output.json", Json
    ; "capture/authoring.lock", Json
    ; "capture/snapshot.bin.lock", Plain_text
    ; "wire/discover.ndjson", Json_lines
    ; "reports/records.jsonl", Json_lines
    ; "server.sexp", Sexp
    ; "guidance/AGENTS.md", Markdown
    ; "guidance/review/SKILL.md", Markdown
    ; "prompts/review.chat.md", Markdown
    ; "guidance/README.MD", Markdown
    ; "guidance/Notes.MarkDown", Markdown
    ; "app/review.MLI", Common Ocaml
    ; "checks/runner.pyi", Common Python
    ; "scripts/start.cjs", Common Javascript
    ; "ui/app.jsx", Common Jsx
    ; "tools/types.mts", Common Typescript
    ; "ui/app.tsx", Common Tsx
    ; "src/main.rs", Common Rust
    ; "instructions", Plain_text
    ]
    ~f:(fun (member, expected) -> assert (equal (of_member member) expected))
;;

let%test_unit "legacy envelope names take the grammar of their authorized text" =
  let text = {| { "format" : "ochat.document", "kind": "store.schema" } |} in
  assert (equal (of_source ~member:"schema.sexp" ~text) Json);
  assert (equal (of_source ~member:"ARCHIVED" ~text) Json);
  assert (equal (of_source ~member:"server.sexp" ~text:{|(format "ochat.document")|}) Sexp);
  assert (equal (of_source ~member:"notes.md" ~text) Markdown);
  assert (equal (of_source ~member:"schema.sexp" ~text:(String.make 128 ' ' ^ text)) Sexp)
;;
