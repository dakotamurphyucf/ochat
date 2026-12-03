(** The owner of one possible Pair or Forget, from its cancellable probe to the
    irreversible write and readback. Only the app scheduling domain uses it. *)
type t

val create : unit -> t
val admit : t -> bool
val is_admitted : t -> bool

type retirement =
  | Cancel_pending
  | Await_readback

(** Escape and route changes retire the view. Once admitted, the write remains
    owned and returns its authoritative readback independently of the view. *)
val retire : t -> retirement
