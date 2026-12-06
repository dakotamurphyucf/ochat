(** Native substring-policy matching for command labels and aliases when the
    palette also displays externally supplied session results. Preserves command
    order. The command identity never participates in the text match. *)
val commands
  :  (Gpuio.Command.Id.t * string list) list
  -> query:string
  -> Gpuio.Command.Id.t list
