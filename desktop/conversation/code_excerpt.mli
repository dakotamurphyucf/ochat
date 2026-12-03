(** Bounded lexical color for selectable excerpts. Does not parse or execute
    source, expand links, or change the displayed bytes. *)
val view : style:Gpuio.Style.t -> language:string option -> string -> 'action Gpuio.View.t
