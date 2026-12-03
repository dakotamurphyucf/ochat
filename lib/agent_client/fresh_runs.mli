(** Host-owned manual authored worker startup for one selected parent. Used
    independently of the existing-session Runs and recurrence controls. *)
type t

val create
  :  Connection.t
  -> session:Agent_protocol.Session_ref.t
  -> attachment:(unit -> Agent_protocol.Id.Attachment.t)
  -> t

val create_selected
  :  Connection.Selected_session.t
  -> session:Agent_protocol.Session_ref.t
  -> attachment:(unit -> Agent_protocol.Id.Attachment.t)
  -> t

val offers
  :  t
  -> parent:Agent_protocol.Fresh_run.Parent.t
  -> (Agent_protocol.Fresh_run.Offer.t list, Agent_protocol.Error.t) result

(** Retain this original across transport loss and use [receipt] on the next
    verified connection before deciding whether any other action is appropriate. *)
val start
  :  t
  -> Agent_protocol.Fresh_run.Intent.t
  -> (Agent_protocol.Fresh_run.Outcome.t, Agent_protocol.Error.t) result

val receipt
  :  t
  -> Agent_protocol.Fresh_run.Receipt_query.t
  -> (Agent_protocol.Fresh_run.Receipt.t option, Agent_protocol.Error.t) result
