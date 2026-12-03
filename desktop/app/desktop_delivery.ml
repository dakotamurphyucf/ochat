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
  ; new_session : (unit -> Workbench.action) option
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
  Desktop_send_review.dismiss t.send_review;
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

let uncertain_receipt original =
  match Send_recovery.observation original with
  | Missing | Unavailable -> true
  | Processing | Unknown -> false
;;

let needs_review original =
  (not (Send_recovery.is_aside original)) && uncertain_receipt original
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
  let create =
    if uncertain_receipt original && Option.is_some check
    then
      Option.map access.new_session ~f:(fun open_chooser ->
        ( "New session…"
        , fun () ->
            Effect.bind
              (Effect.of_thunk (fun () ->
                 uncertain_receipt original
                 && Option.is_some (receipt_token access original)))
              ~f:(function
                | true -> open_chooser ()
                | false -> Effect.Ignore) ))
    else None
  in
  List.filter_opt [ review; check; aside; create ]
;;

let confirmed_anchor state id =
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
;;

let confirmed_actions access state attempt id =
  Option.to_list
    (Option.map (confirmed_anchor state id) ~f:(fun offered ->
       ( "Show message"
       , fun () ->
           Effect.bind
             (Effect.of_thunk (fun () ->
                match access.last_settled (), access.state () with
                | Some (current, Send_recovery.Accepted settled), Some state
                  when phys_equal current attempt && P.History.Id.equal id settled ->
                  (match confirmed_anchor state id with
                   | Some current
                     when Int.equal current.generation offered.generation
                          && P.History.Content_revision.equal
                               current.content_revision
                               offered.content_revision -> access.read_at offered
                   | _ -> Effect.Ignore)
                | _ -> Effect.Ignore))
             ~f:Fn.id )))
;;

let shelf_actions t access =
  Option.value_map (access.state ()) ~default:[] ~f:(fun state ->
    match List.hd (Send_recovery.originals access.recovery), access.last_settled () with
    | Some original, _ -> original_actions t access original
    | None, Some (attempt, Accepted id) -> confirmed_actions access state attempt id
    | None, (Some (_, Rejected _) | None) -> [])
;;

let rows t access =
  let%map.Option state = access.state () in
  let card attempt ~status ~actions =
    let request = Option.map (Attempt.key attempt) ~f:P.Idempotency_key.to_string in
    let key = "send-recovery-" ^ Option.value request ~default:"unverified" in
    ( Gpuio.Key.of_string_exn key
    , Desktop_send_card.view
        ~status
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
      let status : Desktop_send_card.status =
        if Send_recovery.is_aside original
        then Set_aside
        else (
          match Send_recovery.observation original with
          | Unknown -> Unknown
          | Processing -> Processing
          | Missing -> Missing
          | Unavailable -> Unavailable)
      in
      card
        (Send_recovery.attempt original)
        ~status
        ~actions:(original_actions t access original))
  in
  let confirmed =
    Option.map (access.last_settled ()) ~f:(fun (attempt, settlement) ->
      match settlement with
      | Send_recovery.Rejected message ->
        card attempt ~status:(Rejected message) ~actions:[]
      | Accepted id ->
        card attempt ~status:Accepted ~actions:(confirmed_actions access state attempt id))
  in
  outstanding @ Option.to_list confirmed
;;
