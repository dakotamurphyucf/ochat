(** Lexical byte ranges for complete or still-being-edited JSON. No parsing or
    semantic validation is implied. *)
type role =
  | Key
  | String_literal
  | Number
  | Literal
  | Punctuation
  | Plain

(** Visit consecutive tokens, including whitespace, until either budget is
    exhausted. Omit a token whose boundary or classification needs bytes past
    the byte budget. A complete scan reconstructs the input exactly. *)
val iter
  :  string
  -> max_bytes:int
  -> max_tokens:int
  -> f:(role -> start:int -> stop:int -> unit)
  -> unit
