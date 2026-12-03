open! Core
module P = Agent_protocol
module Controller = Ochat_desktop_session.Session_controller
module Offer = Ochat_desktop_conversation.History_edit_offer
module Id = Unique_id.Int ()

type status =
  | Review
  | Saving
  | Conflict of string
  | Rejected of string
  | Uncertain of Controller.Pending.t

type t =
  { id : Id.t
  ; offer : Offer.t
  ; mutable text : string
  ; mutable status : status
  }

let create offer =
  { id = Id.create (); offer; text = Offer.original offer; status = Review }
;;

let editable t =
  match t.status with
  | Review | Rejected _ -> true
  | Saving | Conflict _ | Uncertain _ -> false
;;

let can_save t = editable t && not (String.equal t.text (Offer.original t.offer))

let consequence t =
  match Offer.later_entries t.offer with
  | Some 0 -> "Saving replaces this saved message."
  | Some 1 -> "Saving retires 1 later entry from the active conversation."
  | Some count ->
    sprintf "Saving retires %d later entries from the active conversation." count
  | None -> "Saving retires all later entries from the active conversation."
;;
