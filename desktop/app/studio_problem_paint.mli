type t

val create : window:Gpuio_eio.App.Window.t -> Studio_analysis.t -> t

(** Retire the previous attachment's paint and assistance reader before routing
    the latest receipt to its active placement. [None] only retires. This owns
    the placement's sole native assistance reader. Its observation is consumed
    by diagnostic replacement. *)
val update : t -> Studio_analysis.receipt option -> unit Bonsai.Effect.t
