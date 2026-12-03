open Core

let required_scope = function
  | Agent_protocol.Command.Prompt_dependencies_status | Prompt_dependencies_update _ ->
    Some Agent_protocol.Scope.Administer_configuration
  | Agent_protocol.Command.Provider_status _ | Provider_observed (Status _) ->
    Some Agent_protocol.Scope.Provider_view
  | Provider_select _ -> Some Agent_protocol.Scope.Provider_select
  | Provider_setup _
  | Provider_login_begin _
  | Provider_login_challenge _
  | Provider_login_cancel _
  | Provider_logout _
  | Provider_observed (Login _ | Logout _)
  | Provider_configure_environment _ -> Some Agent_protocol.Scope.Provider_manage
  | Agent_protocol.Command.Protocol_initialize _
  | Authoring _
  | Command_receipt _
  | Protocol_ping _
  | Server_info
  | Server_health _
  | Recovery_note_shared_read _ -> None
  | Instructions request ->
    Some
      (match request with
       | Agent_protocol.Instruction_control.Request.Inspect _
       | Refresh _
       | Capture _
       | Preview _ -> Agent_protocol.Scope.View_session_transcript
       | Activate _ | Remove _ -> Send_messages)
  | Session_configuration_get _ | Session_configuration_options _ ->
    Some Agent_protocol.Scope.View_session_transcript
  | Session_configuration_update _ -> Some Agent_protocol.Scope.Send_messages
  | Session_inference_summary _ -> None
  | Session_inference_observations _ -> Some Agent_protocol.Scope.View_session_transcript
  | Prompt_list _ | Prompt_get _ -> Some Agent_protocol.Scope.List_prompts
  | Workspace_list _ | Workspace_get _ -> Some List_workspaces
  | Blob_read _ -> Some View_session_transcript
  | Session_create _ | Session_seed _ | Session_run_fresh_start _ -> Some Create_sessions
  | Activity_list _
  | Session_work _
  | Session_search _
  | Session_search_navigate _
  | Session_runs _
  | Session_run _
  | Session_run_fresh_query _
  | Recurrence_query _
  | Recovery_windows _
  | Recovery_context_facts _
  | Recovery_status _
  | Recovery_history _
  | Recovery_range _
  | Recovery_asset_read _
  | Goal_query _
  | Session_pending_inputs _
  | Session_pending_input _
  | Session_list _
  | Session_get _
  | Session_attach _
  | Recovery_owned_notes _
  | Session_attach_observed _
  | Session_detach _
  | Session_renew_owner _
  | Session_export _ -> Some View_session_transcript
  | Project_get _ | Project_list _ | Collection_get _ | Collection_list _ ->
    Some Agent_protocol.Scope.View_organization
  | Project_create _
  | Project_update _
  | Project_delete _
  | Collection_create _
  | Collection_update _
  | Collection_delete _ -> Some Agent_protocol.Scope.Manage_organization
  | Session_update_organization _
  | Session_update_metadata _
  | Session_start _
  | Session_resume _
  | Session_run_start _
  | Recurrence_control _
  | Recovery_enable _
  | Recovery_rollover _
  | Recovery_checkpoint_rollover _
  | Recovery_followup _
  | Goal_control _
  | Session_send_message _
  | Session_cancel_pending_input _
  | Session_replace_pending_input _
  | Session_compact _
  | Session_edit_history _
  | Session_continue_history _
  | Session_delete_history _
  | Session_cancel_operation _ -> Some Send_messages
  | Session_stop _ -> Some Stop_sessions
  | Session_reset _ | Session_rebuild _ | Session_upgrade_prompt _ -> Some Own_sessions
  | Session_delete _ | Session_retained_delete _ | Session_restore _ ->
    Some Delete_sessions
  | Permission_list _ -> Some View_security_state
  | Permission_respond _ -> Some Answer_approvals
  | Recovery_note_delivery (List_received _) -> Some View_session_transcript
  | Recovery_note_delivery (Observe_recipient _ | Share_and_deliver _ | List_issued _) ->
    Some Manage_grants
  | Grant_list _ | Grant_revoke _ | Recovery_note_shares _ -> Some Manage_grants
  | Audit_read _ -> Some Read_audit
  | Ingress_submit _ -> Some Submit_ingress
  | Job_list _
  | Job_get _
  | Job_cancel _
  | Schedule_list _
  | Schedule_get _
  | Schedule_create _
  | Schedule_cancel _ -> Some Send_messages
;;

let authorize_attachment_mode principal mode =
  if not (Agent_protocol.Principal.has_scope principal View_session_transcript)
  then
    Error
      (Agent_protocol.Error.create
         Permission_denied
         ~message:"attachment requires transcript scope"
         ~retryable:false
         ())
  else (
    match mode with
    | Agent_protocol.Session.Read_only -> Ok ()
    | Read_write ->
      if Agent_protocol.Principal.has_scope principal Send_messages
      then Ok ()
      else
        Error
          (Agent_protocol.Error.create
             Permission_denied
             ~message:"read/write attachment requires send_messages"
             ~retryable:false
             ())
    | Owner_read_write ->
      if
        Agent_protocol.Principal.has_scope principal Send_messages
        && Agent_protocol.Principal.has_scope principal Own_sessions
      then Ok ()
      else
        Error
          (Agent_protocol.Error.create
             Permission_denied
             ~message:"owner attachment requires send_messages and own_sessions"
             ~retryable:false
             ()))
;;

let authorize ?(installed_authoring = false) principal command =
  let open Result.Let_syntax in
  let%bind () =
    match required_scope command with
    | None -> Ok ()
    | Some scope when Agent_protocol.Principal.has_scope principal scope -> Ok ()
    | Some scope ->
      Error
        (Agent_protocol.Error.create
           Permission_denied
           ~message:("missing scope " ^ Agent_protocol.Scope.to_string scope)
           ~retryable:false
           ())
  in
  match command with
  | Agent_protocol.Command.Authoring _ when not installed_authoring ->
    Error
      (Agent_protocol.Error.create
         Method_not_found
         ~message:"authoring handler is not installed"
         ~retryable:false
         ())
  | Agent_protocol.Command.Authoring _ -> Ok ()
  | Agent_protocol.Command.Session_seed request
    when match Agent_protocol.Session_seed.Request.code request with
         | Catalog _ -> false
         | Retained _ ->
           not (Agent_protocol.Principal.has_scope principal View_session_transcript) ->
    Error
      (Agent_protocol.Error.create
         Permission_denied
         ~message:"retained seed requires transcript visibility"
         ~retryable:false
         ())
  | Agent_protocol.Command.Session_cancel_pending_input _
  | Session_replace_pending_input _
    when not (Agent_protocol.Principal.has_scope principal View_session_transcript) ->
    Error
      (Agent_protocol.Error.create
         Permission_denied
         ~message:"pending controls require transcript visibility"
         ~retryable:false
         ())
  | Agent_protocol.Command.Recovery_enable _
  | Agent_protocol.Command.Recovery_rollover _
  | Agent_protocol.Command.Recovery_checkpoint_rollover _
  | Agent_protocol.Command.Recovery_followup _
  | Agent_protocol.Command.Recurrence_control _
  | Agent_protocol.Command.Goal_control _
    when not (Agent_protocol.Principal.has_scope principal View_session_transcript) ->
    Error
      (Agent_protocol.Error.create
         Permission_denied
         ~message:"Operator controls require transcript visibility"
         ~retryable:false
         ())
  | Agent_protocol.Command.Activity_list _
  | Session_work _
  | Session_runs _
  | Session_run _
    when not (Agent_protocol.Principal.has_scope principal View_security_state) ->
    Error
      (Agent_protocol.Error.create
         Permission_denied
         ~message:"activity requires security visibility"
         ~retryable:false
         ())
  | Agent_protocol.Command.Session_create { requested_mode = Some mode; _ } ->
    authorize_attachment_mode principal mode
  | Session_attach request -> authorize_attachment_mode principal request.requested_mode
  | Session_attach_observed request ->
    authorize_attachment_mode
      principal
      (Agent_protocol.Session_lifecycle.Observed_attach.Mode.attachment_mode request.mode)
  | Session_update_organization _
    when not (Agent_protocol.Principal.has_scope principal Manage_organization) ->
    Error
      (Agent_protocol.Error.create
         Permission_denied
         ~message:"membership mutation requires organization.manage"
         ~retryable:false
         ())
  | Session_configuration_update request
    when Option.is_some (Agent_protocol.Session_configuration.Patch.profile request.patch)
         && not (Agent_protocol.Principal.has_scope principal Provider_select) ->
    Error
      (Agent_protocol.Error.create
         Permission_denied
         ~message:"profile selection requires provider.select"
         ~retryable:false
         ())
  | Session_inference_observations request
    when (request.include_configuration || request.include_diagnostics)
         && not (Agent_protocol.Principal.has_scope principal Diagnostics) ->
    Error
      (Agent_protocol.Error.create
         Permission_denied
         ~message:"detailed inference observations require diagnostics scope"
         ~retryable:false
         ())
  | _ -> Ok ()
;;

let session_creator_visible_to principal ~creator =
  Agent_protocol.Principal.has_scope principal Administer_configuration
  || Option.exists creator ~f:(fun creator ->
    Agent_protocol.Id.Principal.equal creator principal.Agent_protocol.Principal.id)
;;

let session_visible_to principal (session : Agent_protocol.Session.t) =
  session_creator_visible_to principal ~creator:session.creator
;;
