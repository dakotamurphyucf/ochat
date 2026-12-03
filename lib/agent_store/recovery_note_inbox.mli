(** Private note references in the retained recipient's own session directory.
    Reads and writes borrow the exact Store handle. A staged reference supplies
    no grant authority; the source ledger must attest delivery on every list. *)
module Wire = Agent_protocol.Recovery_note_delivery_control

type stage_error =
  | Unavailable
  | Rejected of Agent_protocol.Error.t

(** Stage before committing the source grant. A repeated reference replaces
    its earlier precommit route. [discard] checks whether a predecessor no
    longer needs its bounded slot. *)
val stage
  :  Session_store.t
  -> handle:Session_store.Handle.t
  -> recipient:Wire.Recipient.t
  -> now:Agent_protocol.Timestamp.t
  -> discard:(Wire.Received.t -> bool)
  -> Wire.Received.t
  -> (unit, stage_error) result

(** Returns unexpired routes for this incarnation only. Bodies never enter
    this file. The caller must independently authorize any disclosure. *)
val list
  :  Session_store.t
  -> handle:Session_store.Handle.t
  -> recipient:Wire.Recipient.t
  -> now:Agent_protocol.Timestamp.t
  -> (Wire.Received.t list, Store_error.t) result
