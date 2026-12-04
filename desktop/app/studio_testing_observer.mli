(** Drive Testing on one already claimed physical Studio connection. The
    caller owns the connection and joins this call before replacing it. *)

val run
  :  Studio_testing.Testing_service.t
  -> connection:Agent_client.Connection.t
  -> lease:Agent_client.Connection.notification_lease
  -> clock:_ Eio.Time.clock
  -> changed:(unit -> unit)
  -> until:unit Eio.Promise.t
  -> (unit, Agent_protocol.Error.t) result
