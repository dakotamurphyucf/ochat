(** Exact original physical attachment and a recheckable operator witness for
    one negotiated recovery-note surface. Operation-specific authority is
    checked by the caller and remains required at publication. *)
type t =
  { factory : Session_factory.t
  ; entry : Session_registry.entry
  ; access : Agent_session.Recovery_note_access.t
  ; principal : Agent_protocol.Principal.t
  ; current : unit -> bool
  }

val admit
  :  Session_factory.t option
  -> context:Connection_context.t
  -> actor:Operator_authorization.t
  -> registry:Session_registry.t
  -> server_id:Agent_protocol.Id.Server.t
  -> feature:string
  -> not_negotiated:string
  -> unavailable:(unit -> Agent_protocol.Error.t)
  -> scopes:Agent_protocol.Scope.t list
  -> Agent_protocol.Recovery_note_share_control.Source.t
  -> (t, Agent_protocol.Error.t) result
