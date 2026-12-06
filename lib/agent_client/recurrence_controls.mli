(** A headless view of the host-owned recurrence catalog, scheduler and command
    receipts. A view may omit an attachment. Commands use the caller's current
    writer attachment on the same connection and session. *)

type t

val create
  :  Connection.t
  -> session:Agent_protocol.Session_ref.t
  -> ?attachment:(unit -> Agent_protocol.Id.Attachment.t)
  -> unit
  -> t

val create_selected
  :  Connection.Selected_session.t
  -> session:Agent_protocol.Session_ref.t
  -> attachment:(unit -> Agent_protocol.Id.Attachment.t)
  -> t

(** The initialized connection selected the recurrence inspection feature. *)
val supports_inspection : t -> bool

(** The host negotiated both mutation and explicit receipt uncertainty. Writer,
    source and target authority are still checked on each command. *)
val supports_recoverable_control : t -> bool

val list
  :  t
  -> ( Agent_protocol.Recurrence_query.Definition.t list
         Agent_protocol.Recurrence_query.Result.outcome
       , Agent_protocol.Error.t )
       result

val get
  :  t
  -> Agent_protocol.Id.Recurrence.t
  -> ( Agent_protocol.Recurrence_query.Definition.t
         Agent_protocol.Recurrence_query.Result.outcome
       , Agent_protocol.Error.t )
       result

val status
  :  t
  -> Agent_protocol.Id.Recurrence.t
  -> ( Agent_protocol.Recurrence_query.Status.t
         Agent_protocol.Recurrence_query.Result.outcome
       , Agent_protocol.Error.t )
       result

val history
  :  t
  -> Agent_protocol.Id.Recurrence.t
  -> ( Agent_protocol.Recurrence_query.History.t
         Agent_protocol.Recurrence_query.Result.outcome
       , Agent_protocol.Error.t )
       result

(** With a selected client, recheck the current occurrence and attempt before
    reading its exact Run. The host verifies target and receipt access
    independently. Returns [None] if there is no selected controller or the
    Run is no longer resolved and readable. *)
val occurrence_run
  :  t
  -> Agent_protocol.Recurrence_query.Occurrence_id.t
  -> attempt:int
  -> target:Agent_protocol.Recurrence_query.Target.t
  -> (Agent_protocol.Run_query.View.t option, Agent_protocol.Error.t) result

(** After an ambiguous reply or reconnect, resubmit the original intent and key
    with the current writer attachment. The client never resubmits a command
    automatically. A receipt confirms only metadata commitment. *)
val command
  :  t
  -> Agent_protocol.Recurrence_control.Intent.t
  -> (Agent_protocol.Recurrence_control.Receipt.t, Agent_protocol.Error.t) result
