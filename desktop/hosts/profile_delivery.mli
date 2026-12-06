(** Resolve a delayed desktop result against the view that requested it and the
    current durable rows. Name equality alone never restores authorization. *)

type t =
  | Retired
  | Current of Runtime_profile.t
  | Replaced of Runtime_profile.t
  | Forgotten

val resolve : Runtime_profile.t list -> still_current:bool -> Runtime_profile.t -> t

(** Run the mailbox delivery task’s non-suspending model update using current
    rows. This keeps the durable view observation and its installation in the
    same short shared lease. The saved write receipt is owned by the caller. *)
val reconcile
  :  (Runtime_profiles.t, Agent_protocol.Error.t) result
  -> env:Eio_unix.Stdenv.base
  -> allowed:(unit -> bool)
  -> apply:((Runtime_profile.t list, Agent_protocol.Error.t) result -> unit)
  -> unit
