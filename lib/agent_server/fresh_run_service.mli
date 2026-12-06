(** One negotiated operator command. Durable creation and Run receipts stay with
    their original stores, while this service owns current protocol authority. *)

type t

val create
  :  factory:Session_factory.t
  -> registry:Session_registry.t
  -> store:Agent_store.Session_store.t
  -> t

val query
  :  t
  -> actor:Operator_authorization.t
  -> on_release:((unit -> (unit, Agent_protocol.Error.t) result) -> unit)
  -> Connection_context.t
  -> Agent_protocol.Fresh_run.Query.t
  -> (Agent_protocol.Fresh_run.Observation.t, Agent_protocol.Error.t) result

val start
  :  t
  -> actor:Operator_authorization.t
  -> on_release:((unit -> (unit, Agent_protocol.Error.t) result) -> unit)
  -> Connection_context.t
  -> Agent_protocol.Fresh_run.Start_request.t
  -> (Agent_protocol.Fresh_run.Outcome.t, Agent_protocol.Error.t) result
