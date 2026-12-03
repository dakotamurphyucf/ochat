open! Core
module P = Agent_protocol

(* Mirror the requirements of the selected routes. The host reauthorizes
   visibility, ownership and all revision/attachment preconditions. *)
type attachment_requirement =
  | Attached
  | Writer
  | Owner_writer

type access =
  { scopes : P.Scope.t list
  ; feature : string option
  ; attachment : attachment_requirement
  ; writes : bool
  }

let read ?feature () =
  { scopes = [ View_session_transcript ]; feature; attachment = Attached; writes = false }
;;

let write ?feature ?(attachment = Writer) () =
  { scopes = [ Send_messages ]; feature; attachment; writes = true }
;;

let organize =
  { scopes = [ Send_messages; Manage_organization ]
  ; feature = None
  ; attachment = Writer
  ; writes = true
  }
;;

let stop =
  { scopes = [ Stop_sessions ]; feature = None; attachment = Writer; writes = true }
;;

let permission =
  { scopes = [ Answer_approvals ]; feature = None; attachment = Writer; writes = true }
;;

let fresh_run ~writes =
  { scopes = [ View_session_transcript; Send_messages; Create_sessions ]
  ; feature = Some P.Fresh_run.feature
  ; attachment = Writer
  ; writes
  }
;;

let prompt_catalog =
  { scopes = [ List_prompts ]
  ; feature = Some P.Session.Upgrade_prompt_request.current_catalog_feature
  ; attachment = Attached
  ; writes = false
  }
;;

let prompt_upgrade =
  { prompt_catalog with
    scopes = [ List_prompts; Own_sessions ]
  ; attachment = Writer
  ; writes = true
  }
;;

let note_delivery_management ~writes =
  { scopes = [ Manage_grants ]
  ; feature = Some P.Recovery_note_delivery_control.feature
  ; attachment = Owner_writer
  ; writes
  }
;;

let check access (initialized : P.Initialize.Response.t) mode =
  let has_attachment =
    match access.attachment, (mode : P.Session.attachment_mode) with
    | Attached, _
    | Writer, (Read_write | Owner_read_write)
    | Owner_writer, Owner_read_write -> true
    | Writer, Read_only | Owner_writer, (Read_write | Read_only) -> false
  in
  if
    (not (List.for_all access.scopes ~f:(P.Principal.has_scope initialized.principal)))
    || not has_attachment
  then
    Error
      (P.Error.create
         Permission_denied
         ~message:"the current attachment and scopes do not permit this session action"
         ~retryable:false
         ())
  else if
    Option.exists access.feature ~f:(fun feature ->
      not (List.mem initialized.enabled_features feature ~equal:String.equal))
  then
    Error
      (P.Error.create
         Incompatible_protocol
         ~message:"the required session feature was not negotiated on this connection"
         ~retryable:false
         ())
  else Ok ()
;;

let for_command ~session ~attachment_id command =
  let same_session = P.Id.Session.equal (P.Session_ref.session_id session) in
  let same_reference = P.Session_ref.equal session in
  let same_attachment = P.Id.Attachment.equal attachment_id in
  let optional_attachment = Option.for_all ~f:same_attachment in
  let select access matches =
    if matches
    then Ok access
    else Error (P.Error.invalid_request "request belongs to a different selected session")
  in
  let session_read id = select (read ()) (same_session id) in
  let attachment_write ~session_id ~attachment_id =
    select (write ()) (same_session session_id && same_attachment attachment_id)
  in
  match command with
  | P.Command.Prompt_get _ -> Ok prompt_catalog
  | Session_list query
    when query.page.limit <= 24
         && P.Session_catalog_query.Archive_filter.equal query.archive Active ->
    let access = note_delivery_management ~writes:false in
    Ok { access with scopes = [ View_session_transcript; Manage_grants ] }
  | Session_upgrade_prompt request when request.require_current_catalog ->
    select
      prompt_upgrade
      (same_session request.session_id && same_attachment request.attachment_id)
  | Session_pending_input request -> session_read request.session_id
  | Session_pending_inputs request -> session_read request.session_id
  | Session_configuration_get request -> session_read request.session_id
  | Session_configuration_options request ->
    select
      (read ~feature:P.Session_configuration_options.feature ())
      (same_session request.session_id && same_attachment request.attachment_id)
  | Session_runs request -> select (read ()) (same_reference request.session)
  | Session_run request -> select (read ()) (same_reference request.session)
  | Session_run_fresh_query (Offers parent) ->
    select (fresh_run ~writes:false) (same_reference parent.session)
  | Session_run_fresh_query (Receipt original) ->
    select (read ~feature:P.Fresh_run.feature ()) (same_reference original.parent.session)
  | Session_run_fresh_start request ->
    select
      (fresh_run ~writes:true)
      (same_reference request.intent.offer.parent.session
       && same_attachment request.attachment_id)
  | Session_detach { session_id; attachment_id; _ }
  | Session_start { session_id; attachment_id; _ }
  | Session_cancel_operation { session_id; attachment_id; _ }
  | Session_send_message { session_id; attachment_id; _ }
  | Session_cancel_pending_input { session_id; attachment_id; _ }
  | Session_replace_pending_input { target = { session_id; attachment_id; _ }; _ }
  | Session_edit_history { session_id; attachment_id; _ }
  | Session_continue_history { session_id; attachment_id; _ }
  | Session_configuration_update { session_id; attachment_id; _ }
  | Session_update_metadata { session_id; attachment_id; _ }
  | Session_run_start { session_id; attachment_id; _ } ->
    attachment_write ~session_id ~attachment_id
  | Session_delete ({ policy = Archive; _ } as request) ->
    select
      { scopes = [ Delete_sessions ]; feature = None; attachment = Writer; writes = true }
      (same_session request.session_id && same_attachment request.attachment_id)
  | Session_stop request ->
    select stop (same_session request.session_id && same_attachment request.attachment_id)
  | Session_update_organization request ->
    select
      organize
      (same_session request.session_id
       && same_attachment request.attachment_id
       && P.Id.Server.equal request.host_id (P.Session_ref.server_id session))
  | Permission_respond request ->
    select
      permission
      (same_session request.session_id && same_attachment request.attachment_id)
  | Goal_query request ->
    select
      (read ~feature:P.Goal_query.Features.inspect ())
      (same_reference request.session && optional_attachment request.attachment_id)
  | Goal_control request ->
    let access =
      match request with
      | Input_query _ | Submit_input _ ->
        { scopes = [ Send_messages; View_session_transcript ]
        ; feature = Some P.Goal_operator_input.feature
        ; attachment = Writer
        ; writes =
            (match request with
             | Submit_input _ -> true
             | _ -> false)
        }
      | Command _ | Start _ | Resume _ ->
        write ~feature:P.Goal_control.Features.control ()
    in
    select
      access
      (same_reference (P.Goal_control.Request.session request)
       && same_attachment (P.Goal_control.Request.attachment_id request))
  | Recurrence_query request ->
    select
      (read ~feature:P.Recurrence_query.Features.inspect ())
      (same_reference request.session && optional_attachment request.attachment_id)
  | Recurrence_control request ->
    select
      (write ~feature:P.Recurrence_control.Features.control ())
      (same_reference request.session && same_attachment request.attachment_id)
  | Instructions (Inspect request) ->
    select
      (read ())
      (same_session request.session_id && optional_attachment request.attachment_id)
  | Instructions (Preview request) ->
    select
      (read ())
      (same_session request.session_id && same_attachment request.attachment_id)
  | Instructions (Refresh request) -> session_read request.session_id
  | Instructions (Capture request) -> session_read request.session_id
  | Instructions
      (Activate { session_id; attachment_id; _ } | Remove { session_id; attachment_id; _ })
    -> attachment_write ~session_id ~attachment_id
  | Recovery_windows request ->
    select
      (read ~feature:P.Recovery_query.Features.windows ())
      (same_reference request.session)
  | Recovery_enable request ->
    select
      (write ~feature:P.Recovery_query.Features.windows ~attachment:Owner_writer ())
      (same_reference request.session && same_attachment request.attachment_id)
  | Recovery_history request ->
    select
      (read ~feature:P.Recovery_history_request.feature ())
      (same_reference request.session)
  | Recovery_range request ->
    select
      (read ~feature:P.Recovery_text_range.feature ())
      (same_reference (P.Recovery_text_range.session request))
  | Recovery_asset_read request ->
    select
      (read ~feature:P.Recovery_asset_read.feature ())
      (same_reference (P.Recovery_asset_read.session request))
  | Recovery_context_facts request ->
    select
      (read ~feature:P.Recovery_context_facts.feature ())
      (same_reference request.session)
  | Recovery_status request ->
    select
      (read ~feature:P.Recovery_rollover_control.feature ())
      (same_reference request.session && optional_attachment request.attachment_id)
  | Recovery_rollover request ->
    let scopes : P.Scope.t list =
      if request.force
      then [ Send_messages; Administer_configuration ]
      else [ Send_messages ]
    in
    select
      { scopes
      ; feature = Some P.Recovery_rollover_control.feature
      ; attachment = Owner_writer
      ; writes = true
      }
      (same_reference (P.Recovery_rollover_control.Request.session request)
       && same_attachment request.attachment_id)
  | Recovery_checkpoint_rollover request ->
    select
      { scopes = [ Send_messages; View_session_transcript ]
      ; feature = Some P.Recovery_rollover_control.checkpoint_feature
      ; attachment = Owner_writer
      ; writes = true
      }
      (same_reference (P.Recovery_rollover_control.Checkpoint_request.session request)
       && same_attachment request.attachment_id)
  | Recovery_followup request ->
    let writes =
      match request.selection with
      | Inspect _ -> false
      | Apply _ -> true
    in
    select
      { scopes = [ Send_messages ]
      ; feature = Some P.Recovery_followup.feature
      ; attachment = Owner_writer
      ; writes
      }
      (same_reference (P.Recovery_followup.session request)
       && same_attachment request.attachment_id)
  | Recovery_owned_notes request ->
    let source = P.Recovery_note_read.Request.source request in
    select
      (read ~feature:P.Recovery_note_read.feature ())
      (same_reference source.session && same_attachment source.attachment_id)
  | Recovery_note_shared_read { recipient; _ } ->
    select
      (read ~feature:P.Recovery_note_shared_read.feature ())
      (same_reference recipient.session && same_attachment recipient.attachment_id)
  | Recovery_note_delivery request ->
    let module W = P.Recovery_note_delivery_control in
    let source = W.Request.selected request in
    let access =
      match request with
      | List_received _ -> read ~feature:W.feature ()
      | Observe_recipient _ | List_issued _ -> note_delivery_management ~writes:false
      | Share_and_deliver _ -> note_delivery_management ~writes:true
    in
    select access (same_reference source.session && same_attachment source.attachment_id)
  | Recovery_note_shares request ->
    let source = P.Recovery_note_share_control.Request.source request in
    let writes =
      match request with
      | P.Recovery_note_share_control.Request.Inspect _ -> false
      | Share _ | Revoke _ -> true
    in
    select
      { scopes = [ Manage_grants ]
      ; feature = Some P.Recovery_note_share_control.feature
      ; attachment = Owner_writer
      ; writes
      }
      (same_reference source.session && same_attachment source.attachment_id)
  | _ -> Error (P.Error.invalid_request "expected a selected session request")
;;
