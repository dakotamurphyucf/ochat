open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller

type t =
  { controller : Controller.t
  ; binding : Controller.Binding.t
  ; guarded : bool
  ; mutable first_message_may_start : bool
  ; mutable accepted_revision : int64
  ; mutable accepted_sequence : int64
  }

let controller t = t.controller
let binding t = t.binding
let state t = Controller.Binding.read t.binding

let open_ runtime ~clock ~selection ~mode ?can_dispatch () =
  let open Result.Let_syntax in
  let first_message_may_start =
    match selection with
    | Controller.Selection.Create _ | Create_verified _ -> true
    | Attach _
    | Attach_verified _
    | Attach_verified_writer _
    | Select_retained _
    | Select_retained_writer _ -> false
  in
  let%bind controller =
    Controller.open_session ~clock ~runtime ~selection ~mode ?can_dispatch ()
  in
  match Controller.bind controller with
  | Ok binding ->
    Ok
      { controller
      ; binding
      ; guarded = Ochat_desktop_session.Session_runtime.guarded_attachment runtime
      ; first_message_may_start
      ; accepted_revision = 0L
      ; accepted_sequence = 0L
      }
  | Error failure ->
    Controller.close controller;
    Error failure
;;

let close t =
  Controller.Binding.close t.binding;
  Controller.close t.controller
;;

let current t =
  let open Option.Let_syntax in
  let%bind state = state t in
  match Controller.State.view state with
  | Ready { projection; mode } ->
    let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
    Some (fields.session, mode)
  | Opening
  | Unattached _
  | Created_unattached _
  | Recovering _
  | Failed _
  | Access_fenced _
  | Detached -> None
;;

let current_writable t =
  Option.bind (current t) ~f:(function
    | session, (Owner_read_write | Read_write) -> Some session
    | _, Read_only -> None)
;;

let note_session t (session : P.Session.t) =
  t.accepted_revision <- Int64.max t.accepted_revision session.revision
;;

let note_run_admission t (receipt : P.Run_receipt.t) =
  t.accepted_revision <- Int64.max t.accepted_revision receipt.session_revision
;;

let note_mutation t (mutation : P.Mutation_result.t) =
  t.accepted_revision <- Int64.max t.accepted_revision mutation.revision;
  t.accepted_sequence <- Int64.max t.accepted_sequence mutation.latest_event_sequence
;;

let observed_accepted_work t projection =
  let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
  Int64.(
    fields.revision >= t.accepted_revision
    && fields.latest_event_sequence >= t.accepted_sequence)
;;

let awaits_receipt_projection t projection =
  if observed_accepted_work t projection
  then (
    t.accepted_revision <- 0L;
    t.accepted_sequence <- 0L;
    false)
  else true
;;

let awaiting_work t =
  match state t with
  | Some state ->
    (match Controller.State.view state with
     | Ready { projection; _ } -> awaits_receipt_projection t projection
     | _ -> true)
  | None -> false
;;

let may_start t =
  (not (awaiting_work t || t.first_message_may_start))
  && Option.exists (current_writable t) ~f:(fun session ->
    match session.observed_state with
    | Stopped -> true
    | _ -> false)
;;

let has_unsettled_send t =
  Option.exists (state t) ~f:(fun state ->
    Controller.State.fenced_command state
    || List.exists (Controller.State.pending state) ~f:Controller.Pending.is_send)
;;

let sendable_lifecycle t =
  (not (awaiting_work t))
  && Option.exists (current_writable t) ~f:(fun session ->
    match session.observed_state with
    | Idle -> P.Session.equal_desired_state session.desired_state Running
    | Stopped -> t.first_message_may_start
    | Running_turn _ | Compacting _ | Waiting_for_permission _ ->
      P.Session.equal_desired_state session.desired_state Running
    | Queued_for_slot | Starting | Recovering | Stopping | Failed _ -> false)
;;

let may_send t = sendable_lifecycle t && not (has_unsettled_send t)

let may_send_separately t ~reviewed =
  sendable_lifecycle t
  && (not (List.is_empty reviewed))
  && Option.exists (state t) ~f:(fun state ->
    let outstanding =
      List.filter (Controller.State.pending state) ~f:Controller.Pending.is_send
    in
    (not (Controller.State.fenced_command state))
    && List.for_all reviewed ~f:(List.mem outstanding ~equal:phys_equal)
    && List.for_all outstanding ~f:(List.mem reviewed ~equal:phys_equal))
;;

let may_own_work t =
  Option.exists (state t) ~f:(fun state ->
    Controller.State.observed_work state
    || Controller.State.fenced_command state
    || (not (List.is_empty (Controller.State.pending state)))
    ||
    match Controller.State.view state with
    | Ready { projection; _ } -> awaits_receipt_projection t projection
    | Opening | Recovering (_, (Connected | Disconnected | Reconnecting _)) -> true
    | Unattached _ | Created_unattached _
    | Recovering (_, Failed _)
    | Failed _ | Access_fenced _ | Detached ->
      Int64.(t.accepted_revision > 0L || t.accepted_sequence > 0L))
;;

let carry_work t ~from =
  t.first_message_may_start <- from.first_message_may_start;
  t.accepted_revision <- from.accepted_revision;
  t.accepted_sequence <- from.accepted_sequence
;;

let needs_reopen t =
  Option.exists (state t) ~f:(fun state ->
    match Controller.State.view state with
    | Access_fenced _ -> (not t.guarded) || Controller.State.can_reconnect_verified state
    | Detached | Failed _ | Recovering (_, Failed _) ->
      List.is_empty (Controller.State.pending state)
    | _ -> false)
;;

type submit_result =
  | Submitted of P.Method_result.Send_message.t Controller.Outcome.t
  | Start_failed of P.Error.t
  | Start_uncertain of Controller.Pending.t
  | Send_unverified
  | Retired

let selected t ~view ?on_accept command =
  let open Result.Let_syntax in
  let%bind selected = Controller.Selected.acquire t.controller ~binding:view in
  Controller.Selected.write selected ~receipt_binding:t.binding ?on_accept command
;;

let can_select t ~view command =
  Result.bind (Controller.Selected.acquire t.controller ~binding:view) ~f:(fun selected ->
    Controller.Selected.can_write selected command)
  |> Result.is_ok
;;

let await t = function
  | Ok request -> Controller.Request.await request ~for_binding:t.binding
  | Error failure -> Some (Controller.Outcome.Rejected failure)
;;

let rec await_started view (started : P.Session.t) state =
  let next () =
    Option.bind
      (Controller.Binding.await_after view (Controller.State.revision state))
      ~f:(await_started view started)
  in
  let failure message = Some (Error (P.Error.invalid_request message)) in
  match Controller.State.view state with
  | Ready { projection; _ } ->
    let current = (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session in
    if
      (not (P.Id.Session.equal current.id started.id))
      || current.generation > started.generation
    then failure "The session changed while becoming ready. Review it before sending."
    else if current.generation < started.generation
    then next ()
    else (
      match current.observed_state with
      | Idle -> Some (Ok ())
      | Failed failure -> Some (Error failure)
      | Stopped when Int64.(current.revision >= started.revision) ->
        failure "The session stopped before the first message was sent."
      | Stopped
      | Starting
      | Queued_for_slot
      | Recovering
      | Running_turn _
      | Compacting _
      | Waiting_for_permission _
      | Stopping -> next ())
  | Failed error | Access_fenced error -> Some (Error error)
  | Opening | Recovering _ -> next ()
  | Unattached _ | Created_unattached _ | Detached -> None
;;

let submit t ~view ~timing ?separate ?on_prepare ~on_sent text =
  let send () =
    let content =
      P.Session.Message_content.{ kind = Plain_text; text; attachments = [] }
    in
    let on_accept (result : P.Method_result.Send_message.t) =
      note_mutation t result.mutation;
      on_sent ()
    in
    let request =
      let%bind.Result selected = Controller.Selected.acquire t.controller ~binding:view in
      match separate with
      | None ->
        Controller.Selected.write
          selected
          ~receipt_binding:t.binding
          ?on_prepare
          ~on_accept
          (C.Reconnect.Selected.Send (timing, content))
      | Some (reviewed, still_confirmed) ->
        Controller.Selected.send_separately
          selected
          ~reviewed
          ~still_confirmed
          ?on_prepare
          ~receipt_binding:t.binding
          ~on_accept
          timing
          content
    in
    match request with
    | Error failure -> Submitted (Rejected failure)
    | Ok request ->
      (match Controller.Request.await request ~for_binding:t.binding with
       | Some outcome -> Submitted outcome
       | None -> Send_unverified)
  in
  match current_writable t with
  | Some { P.Session.observed_state = Stopped; _ } when t.first_message_may_start ->
    (match
       await
         t
         (selected t ~view (C.Reconnect.Selected.Start { queue_if_limited = false }))
     with
     | Some (Accepted started) ->
       note_session t started;
       t.first_message_may_start <- false;
       (match
          Option.bind (Controller.Binding.read view) ~f:(await_started view started)
        with
        | Some (Ok ()) -> send ()
        | Some (Error failure) -> Start_failed failure
        | None -> Retired)
     | Some (Rejected failure) -> Start_failed failure
     | Some (Uncertain pending) ->
       t.first_message_may_start <- false;
       Start_uncertain pending
     | None -> Retired)
  | _ -> send ()
;;

let history_page_status t page =
  Option.bind (state t) ~f:(fun state ->
    match Controller.State.view state with
    | Ready { projection; _ } ->
      Some (C.Session_handle.history_page_status page ~projection)
    | Access_fenced _ | Detached -> Some Stale
    | Opening | Unattached _ | Created_unattached _ | Recovering _ | Failed _ -> None)
;;

let older_position t page =
  let open Option.Let_syntax in
  let%bind state = state t in
  match Controller.State.view state with
  | Ready { projection; _ } ->
    let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
    let%bind window =
      match page with
      | None -> Some fields.canonical_history
      | Some (page : C.Session_handle.history_page) ->
        (match C.Session_handle.history_page_status page ~projection with
         | Current -> Some page.window
         | Stale -> Some fields.canonical_history
         | Awaiting_projection -> None)
    in
    if window.reached_start
    then None
    else (
      let%map entry = List.hd window.entries in
      P.History.Window_request.Older
        { id = entry.id
        ; content_revision = entry.content_revision
        ; generation = fields.session.generation
        })
  | Opening
  | Unattached _
  | Created_unattached _
  | Recovering _
  | Failed _
  | Access_fenced _
  | Detached -> None
;;
