open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module Id = Unique_id.Int ()

type kind =
  | Edit
  | Remove
[@@deriving equal]

type status =
  | Review
  | Issuing
  | Conflict of string
  | Rejected of string
  | Uncertain of Controller.Pending.t
  | Unconfirmed
  | Check_committed_item
  | Adopted of P.History.Window_request.anchor option
  | Gone of string

type t =
  { id : Id.t
  ; kind : kind
  ; target : C.Reconnect.Selected.pending_target
  ; original : string option
  ; mutable text : string option
  ; mutable status : status
  }

let id t = t.id
let kind t = t.kind
let text t = t.text
let original t = t.original

let working t =
  match t.status with
  | Issuing -> true
  | _ -> false
;;

let editable t =
  match t.kind, t.status with
  | Edit, (Review | Rejected _) -> true
  | _ -> false
;;

let can_submit t =
  match t.status with
  | Review | Rejected _ ->
    (match t.kind with
     | Edit ->
       Option.exists t.text ~f:(fun text -> not (String.is_empty (String.strip text)))
     | Remove -> true)
  | _ -> false
;;

let can_check_receipt t =
  match t.status with
  | Uncertain _ -> true
  | _ -> false
;;

let can_reveal t =
  match t.status with
  | Adopted (Some _) -> true
  | _ -> false
;;

let issue t =
  match t.status with
  | Review | Issuing -> None
  | Conflict message | Rejected message | Gone message -> Some message
  | Uncertain _ ->
    Some "The reply was interrupted. Check the original receipt before trying again."
  | Unconfirmed ->
    Some "The host has not confirmed the original change. Review the current item."
  | Check_committed_item ->
    Some "The host confirmed the original request. Review the current item."
  | Adopted (Some _) ->
    Some
      "The host already admitted this message. Open the saved message to review what was \
       admitted."
  | Adopted None ->
    Some
      "The host already admitted this message. Its current history entry is unavailable."
;;

let create ~kind ~target ~original ~text =
  { id = Id.create (); kind; target; original; text; status = Review }
;;

let has_edit t =
  equal_kind t.kind Edit && not (Option.equal String.equal t.original t.text)
;;

let keep_on_close t =
  match t.status with
  | Issuing | Uncertain _ | Unconfirmed | Check_committed_item -> true
  | Review | Conflict _ | Rejected _ | Adopted _ | Gone _ -> false
;;

let is_edit t = equal_kind t Edit

let can_review_queue t =
  match t.status with
  | Conflict _ -> true
  | _ -> false
;;

let can_check_item t =
  match t.status with
  | Unconfirmed | Check_committed_item -> true
  | _ -> false
;;

let has_committed_receipt t =
  match t.status with
  | Check_committed_item -> true
  | _ -> false
;;
