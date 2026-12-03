(** Private selected-session owned note reads, bound to original authority through release. *)

val dispatch
  :  Session_factory.t option
  -> context:Connection_context.t
  -> actor:Operator_authorization.t
  -> registry:Session_registry.t
  -> server_id:Agent_protocol.Id.Server.t
  -> on_release:((unit -> (unit, Agent_protocol.Error.t) result) -> unit)
  -> Agent_protocol.Recovery_note_read.Request.t
  -> (Agent_protocol.Recovery_note_read.Response.t, Agent_protocol.Error.t) result
