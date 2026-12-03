(** Original recurrence intent in the exact session owner. A pending request
    survives inspector retirement and remains unconfirmed across a denied
    recheck. A new intent can begin only after the original is settled. *)
module P = Agent_protocol

module Control = P.Recurrence_control

type t
type original

type status =
  | Clear
  | Sending
  | Unconfirmed

val create : unit -> t
val status : t -> status

val begin_request
  :  t
  -> P.Recurrence_query.Basis.t
  -> Control.Action.t
  -> (original, P.Error.t) result

val begin_recheck : t -> original option
val intent : original -> Control.Intent.t
val unconfirmed : original -> bool
val record : t -> original -> (Control.Receipt.t, P.Error.t) result -> unit
