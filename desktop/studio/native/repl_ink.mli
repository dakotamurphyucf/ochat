(** Foreground runs from the production ChatML lexer. Incomplete or unfamiliar
    text keeps its original bytes and falls back to the ordinary foreground. *)
val expression : string -> Gpuio.Text_content.t Core.Or_error.t

(** Compose the exact type and value previews supplied by the host. *)
val result
  :  typ:string option
  -> value:string option
  -> suffix:string
  -> Gpuio.Text_content.t Core.Or_error.t
