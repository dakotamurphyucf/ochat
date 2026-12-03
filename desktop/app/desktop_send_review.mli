open Ochat_desktop_ui

(** Mount-scoped decisions in the Recovery inspector and composer. The original
    request remains owned by the session even when this sheet retires. *)
type t

val create : unit -> t
val dismiss : t -> unit

val set_aside
  :  t
  -> current:(unit -> bool)
  -> confirm:(unit -> Workbench.action)
  -> changed:(unit -> unit)
  -> unit

val separate
  :  t
  -> current:(unit -> bool)
  -> confirm:(unit -> Workbench.action)
  -> changed:(unit -> unit)
  -> unit

val sheet
  :  t
  -> changed:(unit -> unit)
  -> compact:bool
  -> Workbench.action Gpuio.View.t option
