module P = Agent_protocol
module Connection = Agent_client.Connection

(** The inspected runtime and its approved account. Borrowed selections never
    offer browser login, whose callback is local to the runtime host. *)
type t

val selected
  :  hosts:Desktop_hosts.t
  -> local:(unit -> Local_host.t option)
  -> selected_local:Local_host.t option
  -> t option

val equal : t -> t -> bool
val current : t -> bool
val name : t -> string
val local : t -> bool
val authority : t -> Desktop_hosts.Profile.Authority.t

(** Exceptional exits and rejected Initialize results close the owned client.
    The exact live proof and saved approval are checked on every reuse. *)
val with_client
  :  t
  -> f:(Connection.t -> P.Initialize.Response.t -> ('a, P.Error.t) result)
  -> ('a, P.Error.t) result

val validate : t -> (unit, P.Error.t) result
