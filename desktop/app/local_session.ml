open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller

type t =
  { controller : Controller.t
  ; binding : Controller.Binding.t
  ; mutable first_message_may_start : bool
  ; mutable accepted_revision : int64
  ; mutable accepted_sequence : int64
  }

let controller t = t.controller
let binding t = t.binding
let state t = Controller.Binding.read t.binding

let open_ ~clock host ~selection =
  let open Result.Let_syntax in
  let first_message_may_start =
    match selection with
    | Controller.Selection.Create _ -> true
    | Attach _ | Select_retained _ -> false
  in
  let%bind controller =
    Controller.open_session
      ~clock
      ~runtime:(Local_host.runtime host)
      ~selection
      ~mode:Owner_read_write
      ()
  in
  match Controller.bind controller with
  | Ok binding ->
    Ok
      { controller
      ; binding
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

let note_mutation t (mutation : P.Mutation_result.t) =
  t.accepted_revision <- Int64.max t.accepted_revision mutation.revision;
  t.accepted_sequence <- Int64.max t.accepted_sequence mutation.latest_event_sequence
;;

let crossed_accepted_work t projection =
  let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
  Int64.(
    fields.revision >= t.accepted_revision
    && fields.latest_event_sequence >= t.accepted_sequence)
;;

let awaiting_work t =
  match state t with
  | Some state ->
    (match Controller.State.view state with
     | Ready { projection; _ } -> not (crossed_accepted_work t projection)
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

let may_send t =
  (not (awaiting_work t))
  && Option.exists (current_writable t) ~f:(fun session ->
    match session.observed_state with
    | Idle -> P.Session.equal_desired_state session.desired_state Running
    | Stopped -> t.first_message_may_start
    | Queued_for_slot
    | Starting
    | Recovering
    | Running_turn _
    | Compacting _
    | Waiting_for_permission _
    | Stopping
    | Failed _ -> false)
;;

let may_own_work t =
  Option.exists (state t) ~f:(fun state ->
    (not (List.is_empty (Controller.State.pending state)))
    ||
    let work (session : P.Session.t) =
      Option.is_some session.active_operation
      ||
      match session.observed_state with
      | Queued_for_slot
      | Starting
      | Recovering
      | Waiting_for_permission _
      | Stopping
      | Running_turn _
      | Compacting _ -> true
      | Stopped | Idle | Failed _ -> false
    in
    match Controller.State.view state with
    | Ready { projection; _ } ->
      let snapshot = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
      (not (crossed_accepted_work t projection)) || work snapshot.session
    | Opening | Recovering _ -> true
    | Unattached _ | Created_unattached _ | Failed _ | Access_fenced _ | Detached -> false)
;;

type submit_result =
  | Submitted of P.Method_result.Send_message.t Controller.Outcome.t * (unit -> bool)
  | Start_failed of P.Error.t
  | Start_uncertain of Controller.Pending.t
  | Retired

let selected t ~view command =
  let open Result.Let_syntax in
  let%bind selected = Controller.Selected.acquire t.controller ~binding:view in
  Controller.Selected.write selected ~receipt_binding:t.binding command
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

let submit t ~view text =
  let send () =
    let content =
      P.Session.Message_content.{ kind = Plain_text; text; attachments = [] }
    in
    match selected t ~view (C.Reconnect.Selected.Send (Safe_boundary, content)) with
    | Error failure -> Submitted (Rejected failure, fun () -> true)
    | Ok request ->
      (match Controller.Request.await request ~for_binding:t.binding with
       | Some outcome ->
         (match outcome with
          | Accepted result -> note_mutation t result.mutation
          | Rejected _ | Uncertain _ -> ());
         Submitted
           ( outcome
           , fun () -> Controller.Request.is_current request ~for_binding:t.binding )
       | None -> Retired)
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
