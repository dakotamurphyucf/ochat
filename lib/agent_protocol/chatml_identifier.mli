(** Common byte shape for the ChatML lexer's lower- and upper-case identifiers. *)
val has_identifier_spelling : string -> max_bytes:int -> bool

(** A complete field name, excluding reserved keywords, literals and the
    wildcard. Modules can be uppercase; a variant tag is not a member name. *)
val is_member : string -> max_bytes:int -> bool
