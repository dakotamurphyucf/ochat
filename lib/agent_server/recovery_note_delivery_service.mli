module W = Agent_protocol.Recovery_note_delivery_control

type 'a checked =
  ('a * (unit -> (unit, Agent_protocol.Error.t) result), Agent_protocol.Error.t) result

(** One service per live Factory, under its actual registry and Store lock.
    [check_registered_owner] must validate the original physical actors and
    be nonyielding at result release. *)
type t

val create
  :  env:Eio_unix.Stdenv.base
  -> store:Agent_store.Session_store.t
  -> registry:Session_registry.t
  -> now:(unit -> Agent_protocol.Timestamp.t)
  -> recover_target:Session_registry.recovery_loader
  -> read_indexed:
       (Agent_store.Session_index.Entry.t
        -> (Agent_session.Session_state.t, Agent_protocol.Error.t) result)
  -> check_registered_owner:
       (Session_registry.entry
        -> session:Agent_protocol.Session_ref.t
        -> unit
        -> (unit, Agent_protocol.Error.t) result)
  -> t

val observe
  :  t
  -> source:Session_registry.entry
  -> access:Agent_session.Recovery_note_access.t
  -> principal:Agent_protocol.Principal.t
  -> current:(unit -> bool)
  -> Agent_protocol.Session_lifecycle.Expected.t
  -> W.Recipient.t checked

val deliver
  :  t
  -> source:Session_registry.entry
  -> access:Agent_session.Recovery_note_access.t
  -> principal:Agent_protocol.Principal.t
  -> current:(unit -> bool)
  -> recipient:W.Recipient.t
  -> key:Agent_protocol.Idempotency_key.t
  -> Agent_session.Recovery_note_share.create
  -> Agent_session.Recovery_note_share.Receipt.t checked

val issued
  :  t
  -> source:Session_registry.entry
  -> access:Agent_session.Recovery_note_access.t
  -> W.Issued.t list checked

val received
  :  t
  -> recipient:Session_registry.entry
  -> access:Agent_session.Recovery_note_access.t
  -> W.Received.t list checked
