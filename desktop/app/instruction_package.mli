open! Core
module W = Agent_protocol.Instruction_control

type t =
  | Skill of W.Member.t
  | Project of W.Source_request.t

(** An authorized current host observation may present a new digest for the same
    qualified identity. Keep the old pin distinct from the offered source. *)
val same_identity : t -> t -> bool

val same_source : W.Source_request.t -> W.Source_request.t -> bool
val equal : t -> t -> bool
val selected : W.View.t -> t list
val members : t -> W.Member.t list

(** The original source disclosure never includes unrelated skills. *)
val source : t -> (W.Source_request.t, Agent_protocol.Error.t) result

(** Preserve the other current selected skills when reviewing a complete
    replacement. A project activation changes only project guidance. *)
val activation : t -> W.View.t -> (W.Source_request.t, Agent_protocol.Error.t) result

val removal : t -> W.Request.Remove.change
val name : t -> string
val key : t -> string
