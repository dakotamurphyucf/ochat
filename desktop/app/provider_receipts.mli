module P = Agent_protocol
module Connection = Agent_client.Connection

(** Application-lifetime, bounded custody for dispatched originals. Retains
    only the closed nonsecret commands already owned by the typed client. *)
type t

(** Window-local marker used to decide whether a recovered Login can expose
    its short-lived challenge in this same window. *)
type owner

val owner : unit -> owner
val same_owner : owner -> owner -> bool

type operation =
  | Login of owner * P.Provider_operator.Login_mode.t
  | Cancel
  | Logout
  | Select

val create : unit -> t
val occupied : t -> Provider_endpoint.t -> bool

val submit
  :  t
  -> Provider_endpoint.t
  -> Connection.t
  -> operation
  -> f:(unit -> ('a, P.Error.t) result)
  -> ('a, P.Error.t) result

(** Reconcile the same request for the currently verified original authority.
    An unresolved result stays in custody across view and window retirement.
    A current client can never use these values to perform a new effect. *)
val reconcile
  :  t
  -> Provider_endpoint.t
  -> Connection.t
  -> ((operation * P.Command_receipt.t) option, P.Error.t) result
