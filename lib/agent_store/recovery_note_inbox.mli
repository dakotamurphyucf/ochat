(** A bounded private routing file in the retained recipient's own session
    directory. A staged reference supplies no grant authority: its source
    ledger must independently attest intentional delivery on every list. *)
open! Core

module Wire = Agent_protocol.Recovery_note_delivery_control

(** Caller retains the recipient's original Store Handle and serializes access
    to the file through that Handle. Stage before committing the source grant.
    A repeated reference replaces its earlier precommit routing attempt. *)
val stage
  :  env:Eio_unix.Stdenv.base
  -> directory:string
  -> recipient:Wire.Recipient.t
  -> now:Agent_protocol.Timestamp.t
  -> discard:(Wire.Received.t -> bool)
  -> Wire.Received.t
  -> (unit, Agent_protocol.Error.t) result

(** Exact current incarnation only. Limits are checked before decoding and
    note bodies never enter this file. Expired staging is already invisible. *)
val list
  :  env:Eio_unix.Stdenv.base
  -> directory:string
  -> recipient:Wire.Recipient.t
  -> now:Agent_protocol.Timestamp.t
  -> (Wire.Received.t list, Store_error.t) result
