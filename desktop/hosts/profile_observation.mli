type update =
  | Current
  | Changed of Runtime_profile.t option
  | Unavailable of Agent_protocol.Error.t
  | Monitoring_failed of Agent_protocol.Error.t

type t

val create
  :  profile:Runtime_profile.t
  -> still_visible:(unit -> bool)
  -> notify:(update -> unit)
  -> t

val visible : t -> bool

(** Publish only meaningful changes while the exact subscription is visible.
    Replacement, removal and monitor failure end the subscription. *)
val checked : t -> (Runtime_profile.t list, Agent_protocol.Error.t) result -> unit

val failed : t -> Agent_protocol.Error.t -> unit
