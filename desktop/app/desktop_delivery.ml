open! Core
open Ochat_desktop_ui
module Controller = Desktop_session.Controller
module Send_recovery = Desktop_send_recovery
module Attempt = Send_recovery.Attempt
module P = Agent_protocol
module C = Agent_client
module Effect = Bonsai.Effect

type t =
  { send_review : Desktop_send_review.t
  ; mutable expanded_send : Attempt.t option
  ; mutable reviewed_history :
      (Send_recovery.original * C.Session_handle.history_page) option
  }

type access =
  { state : unit -> Controller.State.t option
  ; host : string
  ; recovery : Send_recovery.t
  ; last_settled : unit -> (Attempt.t * Send_recovery.settlement) option
  ; history_status :
      C.Session_handle.history_page -> C.Session_handle.history_page_status option
  ; read_latest :
      current:(unit -> bool)
      -> on_read:(C.Session_handle.history_page -> unit)
      -> Workbench.action
  ; read_at : P.History.Window_request.anchor -> Workbench.action
  ; reveal_latest : unit -> unit
  ; publish_read : apply:((unit, P.Error.t) result -> unit) -> unit
  ; reconcile : Send_recovery.original -> Workbench.action
  ; after_aside : unit -> unit
  ; changed : unit -> unit
  }

let create () =
  { send_review = Desktop_send_review.create ()
  ; expanded_send = None
  ; reviewed_history = None
  }
;;

let suspend t =
  t.expanded_send <- None;
  t.reviewed_history <- None
;;

let separate t = Desktop_send_review.separate t.send_review

let receipt_token access original =
  Option.bind (access.state ()) ~f:(fun state ->
    List.find
      (Controller.State.pending state)
      ~f:(Attempt.matches (Send_recovery.attempt original)))
;;

let needs_review original =
  (not (Send_recovery.is_aside original))
  &&
  match Send_recovery.observation original with
  | Missing | Unavailable -> true
  | Processing | Unknown -> false
;;

let history_consent t access original page =
  needs_review original
  && Option.is_some (receipt_token access original)
  && Option.exists t.reviewed_history ~f:(fun (reviewed, seen) ->
    phys_equal reviewed original && phys_equal page seen)
  &&
  match access.history_status page with
  | Some Current -> true
  | _ -> false
;;

let review_send_history t access original =
  access.read_latest
    ~current:(fun () ->
      needs_review original && Option.is_some (receipt_token access original))
    ~on_read:(fun page ->
      if
        needs_review original
        && Option.is_some (receipt_token access original)
        && page.window.reached_end
      then (
        t.reviewed_history <- Some (original, page);
        access.reveal_latest ()))
;;

let offer_aside t access original page () =
  Effect.of_thunk (fun () ->
    let current () = history_consent t access original page in
    Desktop_send_review.set_aside
      t.send_review
      ~current
      ~changed:access.changed
      ~confirm:(fun () ->
        Effect.of_thunk (fun () ->
          access.publish_read ~apply:(fun verified ->
            if
              Result.is_ok verified
              && current ()
              && Send_recovery.set_aside access.recovery original
            then (
              t.reviewed_history <- None;
              access.after_aside ())))))
;;

let sheet t ~compact ~changed = Desktop_send_review.sheet t.send_review ~compact ~changed

let original_actions t access original =
  let check =
    Option.map (receipt_token access original) ~f:(fun _ ->
      "Check receipt", fun () -> access.reconcile original)
  in
  let review =
    Option.some_if
      (needs_review original && Option.is_some check)
      ("Review latest history", fun () -> review_send_history t access original)
  in
  let aside =
    Option.bind t.reviewed_history ~f:(fun (_, page) ->
      Option.some_if
        (history_consent t access original page)
        ("Set original aside…", offer_aside t access original page))
  in
  List.filter_opt [ review; check; aside ]
;;

let shelf_actions t access =
  Option.value_map (access.state ()) ~default:[] ~f:(fun _ ->
    Option.value_map
      (List.hd (Send_recovery.originals access.recovery))
      ~default:[]
      ~f:(original_actions t access))
;;

let rows t access =
  let%map.Option state = access.state () in
  let card attempt ~title ~actions =
    let request = Option.map (Attempt.key attempt) ~f:P.Idempotency_key.to_string in
    let key = "send-recovery-" ^ Option.value request ~default:"unverified" in
    ( Gpuio.Key.of_string_exn key
    , Desktop_send_card.view
        ~title
        ~host:access.host
        ~request
        ~text:(Attempt.text attempt)
        ~expanded:(Option.exists t.expanded_send ~f:(phys_equal attempt))
        ~toggle:(fun () ->
          Effect.of_thunk (fun () ->
            if Option.is_some (access.state ())
            then (
              t.expanded_send
              <- (if Option.exists t.expanded_send ~f:(phys_equal attempt)
                  then None
                  else Some attempt);
              access.changed ())))
        ~actions )
  in
  let outstanding =
    List.map (Send_recovery.originals access.recovery) ~f:(fun original ->
      let title =
        if Send_recovery.is_aside original
        then "Original message set aside"
        else (
          match Send_recovery.observation original with
          | Unknown -> "Send outcome unknown"
          | Processing -> "Host is processing the message"
          | Missing -> "No receipt found"
          | Unavailable -> "Receipt currently unavailable")
      in
      card
        (Send_recovery.attempt original)
        ~title
        ~actions:(original_actions t access original))
  in
  let confirmed =
    Option.map (access.last_settled ()) ~f:(fun (attempt, settlement) ->
      match settlement with
      | Send_recovery.Rejected message ->
        card attempt ~title:("Message rejected · " ^ message) ~actions:[]
      | Accepted id ->
        let anchor =
          match Controller.State.view state with
          | Ready { projection; _ } ->
            let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
            List.find_map fields.canonical_history.entries ~f:(fun entry ->
              Option.some_if
                (P.History.Id.equal entry.id id)
                P.History.Window_request.
                  { id
                  ; content_revision = entry.content_revision
                  ; generation = fields.session.generation
                  })
          | _ -> None
        in
        let actions =
          Option.to_list
            (Option.map anchor ~f:(fun target ->
               "Show message", fun () -> access.read_at target))
        in
        card attempt ~title:"Message accepted" ~actions)
  in
  outstanding @ Option.to_list confirmed
;;
