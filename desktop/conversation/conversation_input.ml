open! Core
module P = Agent_protocol
module C = Agent_client

module Timing = struct
  let for_session (session : P.Session.t) =
    P.Session.equal_desired_state session.desired_state Running
    &&
    match session.observed_state with
    | Running_turn _ | Waiting_for_permission _ | Compacting _ -> true
    | Stopped | Queued_for_slot | Starting | Idle | Recovering | Stopping | Failed _ ->
      false
  ;;

  let label = function
    | P.Pending_input.Timing.Safe_boundary -> "At safe boundary"
    | After_current_operation -> "After current"
  ;;

  let pending_label = function
    | P.Pending_input.Binding.Safe_boundary -> "At the next safe boundary"
    | Await_idle | After_root _ -> "After current operation"
  ;;
end

module Approval = struct
  type t = P.Permission.t

  let current (fields : P.Public.Snapshot.Fields.t) =
    List.filter fields.permissions ~f:(fun permission ->
      P.Id.Session.equal permission.session_id fields.session.id
      && Int.equal permission.generation fields.session.generation)
  ;;

  let same_offer (t : t) (other : t) =
    P.Id.Permission.equal t.id other.id
    && P.Id.Session.equal t.session_id other.session_id
    && Int.equal t.generation other.generation
    && P.Permission.equal_owner t.owner other.owner
    && String.equal t.call_id other.call_id
    && String.equal t.tool_name other.tool_name
    && String.equal t.invocation_display other.invocation_display
    && Option.equal String.equal t.runtime_identity other.runtime_identity
    && List.equal P.Permission.equal_choice t.choices other.choices
  ;;

  let offers (t : t) choice =
    P.Permission.equal_state t.state Pending
    && List.mem t.choices choice ~equal:P.Permission.equal_choice
  ;;

  let label = function
    | P.Permission.Approve_once -> "Allow once"
    | Approve_session -> "Allow for this session"
    | Approve_prefix -> "Allow this prefix for this session"
    | Durable_exact -> "Always allow this exact invocation"
    | Deny -> "Deny"
  ;;

  let terminal_label = function
    | P.Permission.Pending -> None
    | Approved -> Some "Tool permission approved"
    | Denied -> Some "Tool permission denied"
    | Expired -> Some "Tool permission expired"
    | Cancelled -> Some "Tool permission cancelled"
  ;;
end

module Pending = struct
  let target (view : P.Pending_query.View.t) (item : P.Pending_query.Item.t)
    : C.Reconnect.Selected.pending_target
    =
    { expected_generation = item.generation
    ; expected_pending_revision = view.pending_revision
    ; history_id = item.history.id
    ; expected_content_revision = item.history.content_revision
    }
  ;;

  let editable_text (item : P.Pending_query.Item.t) =
    let module Payload = History_entry.Payload in
    match item.history.provenance, P.Public.History.full_payload item.history with
    | Canonical, Some payload ->
      (match Payload.Semantic.view (Payload.semantic payload) with
       | Message
           { form = Input; role = User; content = _ :: _ as content; phase = Absent } ->
         let rec collect acc = function
           | [] -> Some (String.concat (List.rev acc))
           | Payload.Content.Text { text; annotations = []; logprobs = Absent } :: rest ->
             collect (text :: acc) rest
           | _ :: _ -> None
         in
         collect [] content
       | _ -> None)
    | _ -> None
  ;;

  let excerpt (item : P.Pending_query.Item.t) =
    let text =
      match editable_text item with
      | Some text -> text
      | None ->
        (match item.history.body with
         | Oversized _ -> "Queued message exceeds the display limit."
         | Visible (Message { form = Input; role = User; content; _ }) ->
           List.map content ~f:(function
             | Text value -> value
             | Refusal _ | Image _ | Redacted_part _ -> "[…]")
           |> String.concat
         | Full _ | Visible _ | Redacted _ ->
           "Queued content is unavailable in this view.")
    in
    let text, clipped = Conversation_rows.preview text ~bytes:115 in
    if clipped then text ^ "…" else text
  ;;
end
