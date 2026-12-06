(** Native single-line selection and exact edit guard for accepted completions. *)
module Native = Gpuio.Text_input

type t

val site : Native.Snapshot.t -> t option
val path : t -> string list
val prefix : t -> string
val unchanged : t -> Native.Snapshot.t -> bool

val apply
  :  t
  -> input:Gpuio_eio.Text_input.t
  -> name:string
  -> (Native.Snapshot.t, Native.Command_error.t) result Bonsai.Effect.t
