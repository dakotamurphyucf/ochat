(** Ranges for editing OChat S-expression configuration. Parsing quoted atoms
    and comments follows the same Parsexp reader used by the configuration
    codecs. A preview never reads past its byte limit. *)
type role =
  | Field
  | Atom
  | String_literal
  | Number
  | Boolean
  | Delimiter
  | Comment

val iter
  :  string
  -> max_bytes:int
  -> max_tokens:int
  -> f:(role -> start:int -> stop:int -> unit)
  -> unit
