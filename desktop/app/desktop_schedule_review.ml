open! Core
module P = Agent_protocol
module Q = P.Recurrence_query
module Control = P.Recurrence_control
module Form = Desktop_schedule_form
module Id = Unique_id.Int ()

module Collection = struct
  type t =
    { draft : Form.t
    ; basis : Q.Basis.t
    ; mutable composing : bool
    }
end

type t =
  { id : Id.t
  ; mutable basis : Q.Basis.t
  ; mutable definition : Q.Definition.t option
  ; mutable draft : Form.t
  ; mutable collection : Collection.t option
  ; mutable busy : bool
  ; mutable needs_refresh : bool
  ; mutable error : string option
  }

type capture_error =
  | Invalid_draft
  | Stale_collection
  | Review_unavailable of string

let create ~basis definition =
  { id = Id.create ()
  ; basis
  ; definition
  ; draft = Form.create definition
  ; collection = None
  ; busy = false
  ; needs_refresh = false
  ; error = None
  }
;;

let id t = t.id
let replacement t = Option.map t.definition ~f:(fun entry -> entry.id)

let definition_revision t =
  Option.map t.definition ~f:(fun entry -> entry.definition_revision)
;;

let source t = t.basis.source
let draft t = t.draft
let busy t = t.busy
let needs_refresh t = t.needs_refresh
let error t = t.error

let can_edit (entry : Q.Definition.t) =
  match entry.control with
  | Paused _ -> List.mem entry.actions Edit ~equal:Control.Verb.equal
  | Enabled | Retired _ -> false
;;

let can_refresh t = (not t.busy) && Option.is_none t.collection
let can_submit t = can_refresh t && (not t.needs_refresh) && Option.is_some t.basis.source

let begin_collection t ~expected =
  if can_submit t && phys_equal t.draft expected
  then (
    let collection = { Collection.draft = t.draft; basis = t.basis; composing = false } in
    t.collection <- Some collection;
    Some collection)
  else None
;;

let mark_composing t =
  Option.iter t.collection ~f:(fun collection -> collection.composing <- true)
;;

let capture t collection ~reference latest =
  let open Result.Let_syntax in
  if not (Option.exists t.collection ~f:(phys_equal collection))
  then Error Stale_collection
  else (
    t.collection <- None;
    let%bind latest =
      if
        not
          (phys_equal t.basis collection.basis
           && phys_equal t.draft collection.draft
           && not collection.composing)
      then
        Error
          (Review_unavailable
             "Schedule changed while preparing to save. Review your edits and save again.")
      else if not (can_submit t)
      then Error (Review_unavailable "Refresh the current schedule before saving.")
      else Result.map_error latest ~f:(fun error -> Review_unavailable error)
    in
    t.draft <- latest;
    let%bind capture =
      Form.capture latest ~reference |> Result.map_error ~f:(fun _ -> Invalid_draft)
    in
    let%map source =
      Result.of_option
        t.basis.source
        ~error:
          (Review_unavailable
             "The current controller has no authorized source. Refresh to review it.")
    in
    let basis =
      Control.Source_basis.
        { source; expected_lifecycle_revision = t.basis.lifecycle_revision }
    in
    let action =
      match t.definition with
      | None -> Control.Action.Create { id = P.Id.Recurrence.create (); basis; capture }
      | Some row ->
        Edit
          { id = row.id
          ; expected_control_revision = row.control_revision
          ; basis
          ; capture
          }
    in
    t.basis, action)
;;

let update t f = if not t.busy then t.draft <- f t.draft

let start t =
  t.busy <- true;
  t.error <- None
;;

let form_error t error = t.error <- Some error

let reject t (error : P.Error.t) ~message =
  t.busy <- false;
  t.needs_refresh
  <- (match error.code with
      | Conflict | Idempotency_conflict -> true
      | _ -> false);
  form_error t message
;;

let refresh t observed =
  t.busy <- false;
  t.needs_refresh <- true;
  let current basis notice =
    t.basis <- basis;
    t.needs_refresh <- false;
    form_error t notice
  in
  match observed, replacement t with
  | Some { Q.Result.can_create = true; basis; _ }, None ->
    current basis "Current controller verified. Review your input before saving."
  | Some view, Some replacement ->
    let candidate =
      List.find view.value ~f:(fun (row : Q.Definition.t) ->
        P.Id.Recurrence.equal row.id replacement && can_edit row)
    in
    (match candidate with
     | Some row ->
       t.definition <- Some row;
       current
         view.basis
         "Current paused definition verified. Review your replacement before saving."
     | None -> form_error t "This schedule can no longer be edited here.")
  | Some _, None -> form_error t "This controller no longer allows creating a schedule."
  | None, _ -> form_error t "The current schedule could not be verified."
;;
