open! Core

(** Project a genuine, installed authored binding as a sanitized offer. Capture
    uses the parent's existing source lease and does not construct a runtime. *)
val capture
  :  Authored_resources.t
  -> parent:Agent_protocol.Fresh_run.Parent.t
  -> state:Agent_session.Session_state.t
  -> public:Chat_response.Tool_capability.t
  -> worker:string
  -> mode:Agent_protocol.Run.Mode.t
  -> checkpoint:(unit -> unit)
  -> ( Agent_protocol.Fresh_run.Offer.t * Agent_session.Recurrence_target.t
       , Agent_protocol.Error.t )
       result

(** The disjoint lower creation key belongs to the full outer intent. The
    original caller, parent generation and host are bound by the ledger key. *)
val delegation_key
  :  Agent_protocol.Fresh_run.Receipt_query.t
  -> principal:Agent_protocol.Id.Principal.t
  -> (Agent_store.Delegation_store.Key.t, Agent_protocol.Error.t) result
