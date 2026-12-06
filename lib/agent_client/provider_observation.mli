(** Pure request, response and receipt affinity for negotiated provider operations.
    Connection supplies the initialization observed under its request lock. *)

val admit
  :  Agent_protocol.Initialize.Response.t option
  -> Agent_protocol.Provider_operator.Observed_request.t
  -> (unit, Agent_protocol.Error.t) result

val response_matches
  :  initialized:Agent_protocol.Initialize.Response.t option
  -> Agent_protocol.Provider_operator.Observed_request.t
  -> Agent_protocol.Public.Result.t
  -> bool

val receipt_matches
  :  Agent_protocol.Provider_operator.Observed_request.t
  -> Agent_protocol.Command_receipt.committed
  -> bool
