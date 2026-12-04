open! Core

(** Grammar for a source already admitted by the workspace. A path alone does
    not establish entry type, authority or an executable authoring role. *)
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

val of_member : string -> t

(** Recognizes a leading OChat document marker in already admitted text under
    a legacy name. This selects editor syntax only. *)
val of_source : member:string -> text:string -> t

val label : t -> string
