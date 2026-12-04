(** Candidate declarations in the current authored ChatMD bytes. The parser's
    native input ranges are retained. A candidate becomes a checked selection
    only when the current host capture confirms the same declaration. *)
module A = Agent_protocol.Authoring

type t
type declaration

type selection =
  | At_caret of int
  | Named of string
  | External_at of int
  | External_named of string

type unavailable =
  | Unavailable_inventory
  | No_declaration
  | Ambiguous_declaration
  | No_external_source

val parse : path:string -> contents:string -> (t, unavailable) result
val declarations : t -> declaration list
val sole_declaration : t -> declaration option
val select : t -> selection -> (declaration, unavailable) result
val script_id : declaration -> string
val target : declaration -> A.Analysis.Target.selector
val is_external : declaration -> bool
val admits : declaration -> document:A.Source.t -> A.Analysis.Target.script_stamp -> bool
val message : unavailable -> string
val unavailable_error : unavailable -> Agent_protocol.Error.t
val unavailable_message : Agent_protocol.Error.t -> string option
