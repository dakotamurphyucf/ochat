(** Construct bounded responses from an exact actor observation. The caller
    supplies the authenticated principal, owns attachment authorization, and
    admits attach responses before committing the attachment. *)

type admitted_attach =
  { replay : Agent_protocol.Method_result.Attach.replay
  ; budget : Agent_protocol.History_budget.t
  ; deferred : Principal_projection.bounded_deferred
  }

val attach
  :  Agent_protocol.Principal.t
  -> frame:int
  -> requested:Agent_protocol.History_budget.t
  -> Agent_protocol.Session.Attachment.t
  -> Agent_protocol.Snapshot.t
  -> reclaim_token:string option
  -> (admitted_attach, Agent_protocol.Error.t) result

val page
  :  Pagination.t
  -> Agent_protocol.Principal.t
  -> Agent_protocol.History.Window_request.subscribed
  -> Agent_protocol.Snapshot.t
  -> (Agent_protocol.Public.Snapshot.t, Agent_protocol.Error.t) result

(** Compact JSON-RPC envelope size, excluding the transport's framing. *)
val fits_envelope : frame:int -> Agent_protocol.Envelope.t -> bool
