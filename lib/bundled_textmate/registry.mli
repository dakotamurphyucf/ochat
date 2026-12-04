(** Shared in-memory TextMate loader. The caller owns its registry and all mutation. *)

type registry = TmLanguage.t

val create_registry : unit -> registry
val add_grammar_jsonaf : registry -> Jsonaf.t -> unit Core.Or_error.t
val find_grammar_by_lang_tag : registry -> string -> TmLanguage.grammar option
val find_grammar_for_info_string : registry -> string option -> TmLanguage.grammar option
