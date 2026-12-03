open! Core
module P = Agent_protocol
module Share = P.Recovery_note_share_control
module Delivery = P.Recovery_note_delivery_control
module Client = Agent_client.Recovery_windows.Selected

type management =
  { basis : Share.Basis.t
  ; issued : Delivery.Issued.t list
  }

(** Bracket the issued list with the exact share head. *)
val management : Client.t -> Share.Source.t -> (management, P.Error.t) result

val list_received
  :  Client.t
  -> Share.Source.t
  -> (Delivery.Received.t list, P.Error.t) result

val observe_recipient
  :  Client.t
  -> Share.Source.t
  -> P.Session_catalog.t
  -> (Delivery.Recipient.t, P.Error.t) result

type intent =
  | Deliver of Delivery.Request.create
  | Revoke of
      { source : Share.Source.t
      ; basis : Share.Basis.t
      ; reference : Share.Reference.t
      ; key : P.Idempotency_key.t
      }

(** Replace only the physical attachment after reattachment. Never change the
    source generation, recipient, reviewed basis, expiry, reference or key. *)
val send
  :  intent
  -> Client.t
  -> source:Share.Source.t
  -> (Share.Receipt.t, P.Error.t) result

val same_incarnation : Share.Source.t -> Share.Source.t -> bool
val source : intent -> Share.Source.t
