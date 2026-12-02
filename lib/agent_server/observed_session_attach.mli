open! Core

type t

val create
  :  store:Agent_store.Session_store.t
  -> principal:Agent_protocol.Principal.t
  -> Agent_protocol.Session_lifecycle.Observed_attach.t
  -> (t, Agent_protocol.Error.t) result

val session_id : t -> Agent_protocol.Id.Session.t

(** The reserved indexed projection, before opening a recovery handle. *)
val check_indexed
  :  t
  -> Agent_store.Session_index.Entry.t
  -> (unit, Agent_protocol.Error.t) result

(** The locked durable Handle and committed journal, before recovery writes. *)
val before_recovery : t -> Session_registry.recovery_admission

(** The retained lifecycle authority on the loaded tuple. The caller holds
    the same ID's reservation through the subsequent actor check. *)
val check_loaded : t -> Session_registry.entry -> (unit, Agent_protocol.Error.t) result

(** Authorize immutable session visibility against the healthy durable index.
    This is deliberately independent of generation and lifecycle. *)
val authorize_visible : t -> (unit, Agent_protocol.Error.t) result

(** Check the serialized actor candidate and stamp the current lifecycle
    observation before installing its subscriber. *)
val prepare_snapshot
  :  t
  -> Agent_protocol.Snapshot.t
  -> (Agent_protocol.Snapshot.t, Agent_protocol.Error.t) result
