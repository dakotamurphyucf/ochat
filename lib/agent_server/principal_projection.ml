open! Core
module P = Agent_protocol
module H = P.Public.History
module D = P.Public.Durable

let has = P.Principal.has_scope

let history_entry ?budget principal (entry : P.History.entry) =
  let open Result.Let_syntax in
  let%bind payload =
    History_entry.Payload.of_json entry.payload
    |> Result.map_error ~f:P.Error.invalid_request
  in
  if entry.redacted
  then Error (P.Error.invalid_request "internal history contains a projected placeholder")
  else if has principal View_security_state
  then
    H.full
      ?budget
      (History_entry.create_with_id ~id:entry.id payload)
      ~content_revision:entry.content_revision
      ~provenance:entry.provenance
  else (
    match H.Visible.of_semantic (History_entry.Payload.semantic payload) with
    | Some view ->
      H.visible
        ?budget
        entry.id
        ~content_revision:entry.content_revision
        ~provenance:entry.provenance
        view
    | None ->
      H.redacted
        ?budget
        entry.id
        ~content_revision:entry.content_revision
        ~provenance:entry.provenance
        (H.Redaction.create
           ~disclosed_header:
             (Some
                (Transcript.Header.of_semantic (History_entry.Payload.semantic payload)))))
;;

let read_history_entry ?budget principal entry =
  if has principal View_session_transcript
  then history_entry ?budget principal entry
  else
    Error
      (P.Error.create
         Permission_denied
         ~message:"reading history requires transcript access"
         ~retryable:false
         ())
;;

let readable_history_entry principal = read_history_entry principal
let bounded_readable_history_entry principal budget = read_history_entry ~budget principal
let pending_history_entry = readable_history_entry

let history principal (window : P.History.Window.t) =
  let open Result.Let_syntax in
  if not (has principal View_session_transcript)
  then
    Ok
      H.Window.
        { entries = []
        ; previous_cursor = None
        ; next_cursor = None
        ; reached_start = false
        ; reached_end = false
        ; structurally_complete = false
        }
  else (
    let%map entries = Result.all (List.map window.entries ~f:(history_entry principal)) in
    H.Window.
      { entries
      ; previous_cursor = window.previous_cursor
      ; next_cursor = window.next_cursor
      ; reached_start = window.reached_start
      ; reached_end = window.reached_end
      ; structurally_complete = window.structurally_complete
      })
;;

let snapshot_with principal ~project_history ~project_deferred (snapshot : P.Snapshot.t) =
  let open Result.Let_syntax in
  let security = has principal View_security_state in
  let transcript = has principal View_session_transcript in
  let writer = has principal Send_messages in
  let%bind canonical_history = project_history snapshot.canonical_history in
  let%bind effective_history =
    match transcript, snapshot.effective_history with
    | true, Some window -> Result.map (project_history window) ~f:Option.some
    | false, _ | true, None -> Ok None
  in
  let%bind deferred_entries =
    if transcript then project_deferred snapshot.deferred_entries else Ok []
  in
  let%bind active_tool_calls =
    if security && transcript
    then
      Result.all (List.map snapshot.active_tool_calls ~f:P.Activity.Tool.summary_of_json)
    else Ok []
  in
  let%bind active_agent_calls =
    if security && transcript
    then
      Result.all (List.map snapshot.active_agent_calls ~f:P.Activity.Tool.summary_of_json)
    else Ok []
  in
  P.Public.Snapshot.create
    { session = snapshot.session
    ; lifecycle = snapshot.lifecycle
    ; canonical_history
    ; effective_history
    ; deferred_entries
    ; archived_revisions = (if transcript then snapshot.archived_revisions else [])
    ; permissions = (if security then snapshot.permissions else [])
    ; grants = (if has principal Manage_grants then snapshot.grants else [])
    ; jobs = (if writer then snapshot.jobs else [])
    ; instruction_status = (if transcript then snapshot.instruction_status else None)
    ; extension_status = (if security then snapshot.extension_status else [])
    ; schedules = (if writer then snapshot.schedules else [])
    ; goals = (if transcript then snapshot.goals else [])
    ; active_tool_calls
    ; active_agent_calls
    ; halted = snapshot.halted
    ; halt_reason = snapshot.halt_reason
    ; failure = snapshot.failure
    ; revision = snapshot.revision
    ; latest_event_sequence = snapshot.latest_event_sequence
    }
;;

let snapshot principal snapshot =
  snapshot_with
    principal
    ~project_history:(history principal)
    ~project_deferred:(fun entries ->
      Result.all (List.map entries ~f:(history_entry principal)))
    snapshot
;;

let bounded_entries principal budget entries =
  let excluded = Int.max 0 (List.length entries - budget.P.History_budget.max_entries) in
  let candidates = List.drop entries excluded |> List.rev in
  let%map.Result entries, clipped =
    P.Bounded_history.take_tail
      budget
      candidates
      ~project:(history_entry ~budget principal)
  in
  entries, clipped || excluded > 0
;;

let bounded_window principal budget (window : P.History.Window.t) =
  if not (has principal View_session_transcript)
  then history principal window
  else (
    let%map.Result entries, clipped = bounded_entries principal budget window.entries in
    H.Window.
      { entries
      ; previous_cursor = None
      ; next_cursor = None
      ; reached_start = window.reached_start && not clipped
      ; reached_end = window.reached_end
      ; structurally_complete = window.structurally_complete && not clipped
      })
;;

type bounded_deferred =
  { entries : H.t list
  ; clipped : bool
  }

let bounded_deferred principal budget entries =
  if not (has principal View_session_transcript)
  then Ok { entries = []; clipped = false }
  else (
    let%map.Result entries, clipped = bounded_entries principal budget entries in
    { entries; clipped })
;;

let bounded_snapshot principal budget (snapshot : P.Snapshot.t) =
  let open Result.Let_syntax in
  let%bind deferred = bounded_deferred principal budget snapshot.deferred_entries in
  let%map snapshot =
    snapshot_with
      principal
      ~project_history:(bounded_window principal budget)
      ~project_deferred:(fun _ -> Ok deferred.entries)
      snapshot
  in
  snapshot, deferred
;;

let page_snapshot principal (snapshot : P.Snapshot.t) window =
  snapshot_with
    principal
    ~project_history:(fun _ -> Ok window)
    ~project_deferred:(fun _ -> Ok [])
    { snapshot with effective_history = None }
;;

let visible principal = function
  | P.Event.Durable.Permission_requested | Permission_resolved ->
    has principal View_security_state
  | Grant_created | Grant_revoked -> has principal Manage_grants
  | Job_state_changed | Schedule_created | Schedule_state_changed | Schedule_cancelled ->
    has principal Send_messages
  | Moderator_notification -> has principal View_security_state
  | History_message_deferred | History_appended | History_replaced ->
    has principal View_session_transcript
  | Session_created
  | Session_state_changed
  | Session_updated
  | Attachment_owner_changed
  | Moderator_overlay_changed
  | Operation_started
  | Operation_completed
  | Operation_failed
  | Operation_cancelled
  | Operation_interrupted
  | Prompt_upgraded
  | Workspace_state_changed
  | Session_error -> true
;;

let overlay principal ~project_history json =
  let open Result.Let_syntax in
  let%bind fields = P.Json_codec.fields json in
  let%bind original =
    P.Json_codec.optional_as fields "effective_history" P.History.Window.of_json
  in
  let%bind effective_history =
    match has principal View_session_transcript, original with
    | true, Some window -> Result.map (project_history window) ~f:Option.some
    | false, _ | true, None -> Ok None
  in
  let%bind halted = P.Json_codec.required_as fields "halted" P.Json_codec.bool in
  let%map halt_reason =
    P.Json_codec.optional_as fields "halt_reason" P.Json_codec.string
  in
  D.{ effective_history; halted; halt_reason }
;;

let remove_adopted deferred appended =
  if List.is_empty deferred.entries
  then deferred, false
  else (
    let adopted = Hash_set.create (module History_entry.Id) in
    List.iter appended ~f:(fun (entry : P.History.entry) -> Hash_set.add adopted entry.id);
    let entries =
      List.filter deferred.entries ~f:(fun (entry : H.t) ->
        not (Hash_set.mem adopted entry.id))
    in
    let needs_refill =
      deferred.clipped && List.length entries < List.length deferred.entries
    in
    { deferred with entries }, needs_refill)
;;

let durable_with principal bounded (event : P.Event.Durable.t) =
  let project_history =
    match bounded with
    | None -> history principal
    | Some (budget, _) -> bounded_window principal budget
  in
  let project_snapshot =
    match bounded with
    | None -> snapshot principal
    | Some (budget, _) ->
      fun snapshot -> Result.map (bounded_snapshot principal budget snapshot) ~f:fst
  in
  let open Result.Let_syntax in
  if
    (not (visible principal event.kind))
    || P.Event.Durable.equal_visibility event.visibility Hidden
  then
    D.of_internal_envelope
      event
      ~body:Hidden
      ~instruction_status:None
      ~extension_status:None
      ~replacement_snapshot:None
  else (
    let%bind original = P.Event.Durable.Payload.of_json ~kind:event.kind event.payload in
    let%bind replacement = P.Event.Durable.replacement_snapshot event in
    let%bind payload =
      match original with
      | History_message_deferred entry ->
        let budget = Option.map bounded ~f:fst in
        let%map entry = history_entry ?budget principal entry in
        D.History_message_deferred entry
      | History_appended appended ->
        (match bounded with
         | None ->
           let%map entries =
             Result.all (List.map appended ~f:(history_entry principal))
           in
           D.History_appended entries
         | Some (budget, deferred) ->
           let%bind entries, discard_previous =
             bounded_entries principal budget appended
           in
           let deferred, needs_refill = remove_adopted deferred appended in
           if needs_refill && Option.is_none replacement
           then
             Error
               (P.Error.create
                  Snapshot_required
                  ~message:"a bounded pending input window requires refresh"
                  ~retryable:true
                  ())
           else
             Ok
               (D.Bounded_append
                  { entries; discard_previous; deferred_entries = deferred.entries }))
      | History_replaced window ->
        let%map window = project_history window in
        D.History_replaced window
      | Moderator_overlay_changed json ->
        let%map view = overlay principal ~project_history json in
        D.Moderator_overlay_changed view
      | shared ->
        let%map shared = D.Shared_payload.of_internal shared in
        D.Shared shared
    in
    let%bind replacement_snapshot =
      match replacement with
      | None -> Ok None
      | Some value -> Result.map (project_snapshot value) ~f:Option.some
    in
    let%bind extension_status =
      if has principal View_security_state
      then P.Event.Durable.extension_status event
      else Ok None
    in
    let%bind instruction_status =
      if has principal View_session_transcript
      then P.Event.Durable.instruction_status event
      else Ok None
    in
    let body =
      if has principal View_security_state && has principal View_session_transcript
      then D.Full payload
      else D.Filtered payload
    in
    D.of_internal_envelope
      event
      ~body
      ~instruction_status
      ~extension_status
      ~replacement_snapshot)
;;

let durable principal = durable_with principal None

let bounded_durable principal budget ~deferred (event : P.Event.Durable.t) =
  let open Result.Let_syntax in
  let%bind projected = durable_with principal (Some (budget, deferred)) event in
  let%bind deferred =
    match projected.body with
    | Hidden -> Ok deferred
    | Full payload | Filtered payload ->
      let%bind replacement = P.Event.Durable.replacement_snapshot event in
      (match replacement, payload with
       | Some snapshot, _ -> bounded_deferred principal budget snapshot.deferred_entries
       | None, History_message_deferred entry ->
         let%map entries, clipped =
           P.Bounded_history.take_tail
             budget
             (entry :: List.rev deferred.entries)
             ~project:Result.return
         in
         { entries; clipped = deferred.clipped || clipped }
       | None, Bounded_append { deferred_entries; _ } ->
         Ok { deferred with entries = deferred_entries }
       | None, _ -> Ok deferred)
  in
  Ok (projected, deferred)
;;

let recoverable principal event =
  if has principal View_security_state && has principal View_session_transcript
  then Some event
  else None
;;

let attach principal (attached : P.Method_result.Attach.t) =
  let open Result.Let_syntax in
  let%map replay =
    match attached.replay with
    | Current -> Ok P.Public.Result.Attach.Current
    | Bounded_snapshot value ->
      (match P.Public.Result.Attach.replay_of_json value with
       | Ok (Bounded_snapshot _ as replay) -> Ok replay
       | Ok (Current | Events _ | Snapshot _) ->
         Error
           (P.Error.invalid_request "bounded attachment receipt has wrong disposition")
       | Error _ as error -> error)
    | Snapshot value ->
      Result.map (snapshot principal value) ~f:(fun value ->
        P.Public.Result.Attach.Snapshot value)
    | Events values ->
      Result.map
        (Result.all (List.map values ~f:(durable principal)))
        ~f:(fun values -> P.Public.Result.Attach.Events values)
  in
  P.Public.Result.Attach.
    { attachment = attached.attachment
    ; replay
    ; latest_event_sequence = attached.latest_event_sequence
    ; reclaim_token = attached.reclaim_token
    }
;;

let operator_result value ~has_required_scope =
  if has_required_scope
  then
    Result.map (P.Public.Result.Non_history.of_internal value) ~f:(fun value ->
      P.Public.Result.Non_history value)
  else
    Error
      (P.Error.create
         Permission_denied
         ~message:"Operator result scope is unavailable"
         ~retryable:false
         ())
;;

let project_result principal = function
  | P.Method_result.Provider_login_challenge value ->
    if P.Principal.has_scope principal Provider_manage
    then Ok (P.Public.Result.Private_provider_challenge value)
    else
      Error
        (P.Error.create
           Permission_denied
           ~message:"private provider challenge requires provider.manage"
           ~retryable:false
           ())
  | P.Method_result.Session_get value ->
    Result.map (snapshot principal value) ~f:(fun value ->
      P.Public.Result.Session_get value)
  | Session_attach value ->
    Result.map (attach principal value) ~f:(fun value ->
      P.Public.Result.Session_attach value)
  | Session_attach_observed value ->
    Result.map (attach principal value) ~f:(fun value ->
      P.Public.Result.Session_attach_observed value)
  | Session_create value ->
    let open Result.Let_syntax in
    let%map attachment =
      match value.attachment with
      | None -> Ok None
      | Some value -> Result.map (attach principal value) ~f:Option.some
    in
    P.Public.Result.Session_create
      { session = value.session; mutation = value.mutation; attachment }
  | (Session_configuration_get configuration | Session_configuration_update configuration)
    as value ->
    let open Result.Let_syntax in
    let%bind configuration =
      if has principal Diagnostics
      then Ok configuration
      else Agent_session.Configuration_transition.redact_identity configuration
    in
    let value =
      match value with
      | Session_configuration_get _ ->
        P.Method_result.Session_configuration_get configuration
      | _ -> P.Method_result.Session_configuration_update configuration
    in
    Result.map (P.Public.Result.Non_history.of_internal value) ~f:(fun value ->
      P.Public.Result.Non_history value)
  | Instructions result as value ->
    let scope =
      match result with
      | P.Instruction_control.Result.Inspect _ | Refresh _ | Capture _ | Preview _ ->
        P.Scope.View_session_transcript
      | Activate _ | Remove _ -> Send_messages
    in
    if has principal scope
    then
      Result.map (P.Public.Result.Non_history.of_internal value) ~f:(fun value ->
        P.Public.Result.Non_history value)
    else
      Error
        (P.Error.create
           Permission_denied
           ~message:"instruction result scope is unavailable"
           ~retryable:false
           ())
  | ( Recovery_windows _
    | Recovery_context_facts _
    | Recovery_status _
    | Recovery_history _
    | Recovery_owned_notes _
    | Recovery_range _
    | Recovery_asset_read _
    | Goal_query _
    | Recurrence_query _ ) as value ->
    operator_result value ~has_required_scope:(has principal View_session_transcript)
  | Recovery_note_shared_read _ as value ->
    if has principal View_session_transcript
    then operator_result value ~has_required_scope:true
    else Error (P.Recovery_note_shared_read.unavailable ())
  | Recovery_note_delivery response as value ->
    let has_required_scope =
      has principal View_session_transcript
      &&
      match response with
      | Received _ -> true
      | Observed_recipient _ | Delivered _ | Issued _ -> has principal Manage_grants
    in
    operator_result value ~has_required_scope
  | Recovery_note_shares _ as value ->
    operator_result
      value
      ~has_required_scope:
        (has principal View_session_transcript && has principal Manage_grants)
  | ( Recovery_enable _
    | Recovery_rollover _
    | Recovery_checkpoint_rollover _
    | Recovery_followup _
    | Goal_control _
    | Recurrence_control _ ) as value ->
    operator_result
      value
      ~has_required_scope:
        (has principal View_session_transcript && has principal Send_messages)
  | Session_pending_inputs value ->
    let%bind.Result value = Pending_projection.view principal value in
    P.Public.Result.Non_history.of_internal (P.Method_result.Session_pending_inputs value)
    |> Result.map ~f:(fun value -> P.Public.Result.Non_history value)
  | Session_pending_input value ->
    let%bind.Result value = Pending_projection.outcome principal value in
    P.Public.Result.Non_history.of_internal (P.Method_result.Session_pending_input value)
    |> Result.map ~f:(fun value -> P.Public.Result.Non_history value)
  | Session_cancel_pending_input value ->
    let%bind.Result value = Pending_projection.control principal value in
    P.Public.Result.Non_history.of_internal
      (P.Method_result.Session_cancel_pending_input value)
    |> Result.map ~f:(fun value -> P.Public.Result.Non_history value)
  | Session_replace_pending_input value ->
    let%bind.Result value = Pending_projection.control principal value in
    P.Public.Result.Non_history.of_internal
      (P.Method_result.Session_replace_pending_input value)
    |> Result.map ~f:(fun value -> P.Public.Result.Non_history value)
  | value ->
    Result.map (P.Public.Result.Non_history.of_internal value) ~f:(fun value ->
      P.Public.Result.Non_history value)
;;

let result principal value =
  let open Result.Let_syntax in
  let%bind result = project_result principal value in
  let%map () = P.Public.Result.validate result in
  result
;;

let scope_identity principal =
  Agent_protocol.Principal.to_json principal
  |> Jsonaf.to_string
  |> Digestif.SHA256.digest_string
  |> Digestif.SHA256.to_hex
;;

let export_use principal = "session_export:" ^ scope_identity principal

let can_read_blob principal (metadata : Agent_store.Blob_store.Metadata.t) =
  if Agent_store.Blob_metadata.Recovery_use.is_reserved metadata.allowed_use
  then false
  else if String.is_prefix metadata.allowed_use ~prefix:"job_result:"
  then has principal Send_messages
  else if String.is_prefix metadata.allowed_use ~prefix:"session_export:"
  then String.equal metadata.allowed_use (export_use principal)
  else if String.equal metadata.allowed_use "session_export"
  then
    has principal View_security_state
    && has principal Manage_grants
    && has principal Send_messages
  else true
;;
