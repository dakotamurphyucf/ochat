open Core

let optional_field name value encode =
  Option.map value ~f:(fun value -> name, encode value)
;;

let nonnegative_int64 = Json_codec.bounded_int64 ~min:Int64.zero ~max:Int64.max_value
let int64_to_json value = `Number (Int64.to_string value)

module Server_info = struct
  type t =
    { server_id : Id.Server.t
    ; implementation : Initialize.Implementation.t
    ; protocol_version : Version.t
    ; features : string list
    ; transports : string list
    ; limits : Initialize.Limits.t
    ; unsafe_development_auth : bool
    }
  [@@deriving sexp]

  let to_json t =
    `Object
      [ "server_id", Id.Server.to_json t.server_id
      ; "implementation", Initialize.Implementation.to_json t.implementation
      ; "protocol_version", Version.to_json t.protocol_version
      ; "features", `Array (List.map t.features ~f:(fun value -> `String value))
      ; "transports", `Array (List.map t.transports ~f:(fun value -> `String value))
      ; "limits", Initialize.Limits.to_json t.limits
      ; ("unsafe_development_auth", if t.unsafe_development_auth then `True else `False)
      ]
  ;;

  let decode_lists fields =
    let open Result.Let_syntax in
    let%bind features =
      Json_codec.required_as fields "features" (Json_codec.list Json_codec.string)
    in
    let%map transports =
      Json_codec.required_as fields "transports" (Json_codec.list Json_codec.string)
    in
    features, transports
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = Json_codec.fields json in
    let%bind server_id = Json_codec.required_as fields "server_id" Id.Server.of_json in
    let%bind implementation =
      Json_codec.required_as fields "implementation" Initialize.Implementation.of_json
    in
    let%bind protocol_version =
      Json_codec.required_as fields "protocol_version" Version.of_json
    in
    let%bind features, transports = decode_lists fields in
    let%bind limits = Json_codec.required_as fields "limits" Initialize.Limits.of_json in
    let%map unsafe_development_auth =
      Json_codec.required_as fields "unsafe_development_auth" Json_codec.bool
    in
    { server_id
    ; implementation
    ; protocol_version
    ; features
    ; transports
    ; limits
    ; unsafe_development_auth
    }
  ;;
end

module Session_mutation = struct
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    }
  [@@deriving sexp]

  let to_json t =
    `Object
      (("session", Session.to_json t.session) :: Mutation_result.to_fields t.mutation)
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = Json_codec.fields json in
    let%bind session = Json_codec.required_as fields "session" Session.of_json in
    let%map mutation = Mutation_result.of_fields fields in
    { session; mutation }
  ;;
end

module History_continue = struct
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    ; continuation : History_edit.Continuation.t
    }
  [@@deriving sexp]

  let to_json t =
    `Object
      ([ "session", Session.to_json t.session
       ; "continuation", History_edit.Continuation.to_json t.continuation
       ]
       @ Mutation_result.to_fields t.mutation)
  ;;

  let of_fields fields =
    let open Result.Let_syntax in
    let%bind session = Json_codec.required_as fields "session" Session.of_json in
    let%bind mutation = Mutation_result.of_fields fields in
    let%map continuation =
      Json_codec.required_as fields "continuation" History_edit.Continuation.of_json
    in
    { session; mutation; continuation }
  ;;

  let of_json json =
    let%bind.Result fields = Json_codec.fields json in
    of_fields fields
  ;;
end

module History_edit = struct
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    ; history_id : History.Id.t
    ; content_revision : History.Content_revision.t
    ; archived_revision : int64
    ; continuation : History_edit.Continuation.t
    }
  [@@deriving sexp]

  let to_json t =
    let common : History_continue.t =
      { session = t.session; mutation = t.mutation; continuation = t.continuation }
    in
    match History_continue.to_json common with
    | `Object fields ->
      `Object
        (fields
         @ [ "history_id", History.Id.to_json t.history_id
           ; "content_revision", History.Content_revision.to_json t.content_revision
           ; "archived_revision", `Number (Int64.to_string t.archived_revision)
           ])
    | _ -> assert false
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = Json_codec.fields json in
    let%bind common = History_continue.of_fields fields in
    let%bind history_id = Json_codec.required_as fields "history_id" History.Id.of_json in
    let%bind content_revision =
      Json_codec.required_as fields "content_revision" History.Content_revision.of_json
    in
    let%map archived_revision =
      Json_codec.required_as
        fields
        "archived_revision"
        (Json_codec.bounded_int64 ~min:0L ~max:Int64.max_value)
    in
    { session = common.session
    ; mutation = common.mutation
    ; continuation = common.continuation
    ; history_id
    ; content_revision
    ; archived_revision
    }
  ;;
end

module Attach = struct
  type replay =
    | Current
    | Events of Event.Durable.t list
    | Snapshot of Snapshot.t
    | Bounded_snapshot of Jsonaf.t
  [@@deriving sexp]

  type t =
    { attachment : Session.Attachment.t
    ; replay : replay
    ; latest_event_sequence : int64
    ; reclaim_token : string option
    }
  [@@deriving sexp]

  let replay_to_json = function
    | Current -> `Object [ "type", `String "current" ]
    | Events events ->
      `Object
        [ "type", `String "events"
        ; "events", `Array (List.map events ~f:Event.Durable.to_json)
        ]
    | Bounded_snapshot value -> value
    | Snapshot snapshot ->
      `Object [ "type", `String "snapshot"; "snapshot", Snapshot.to_json snapshot ]
  ;;

  let replay_of_json json =
    let open Result.Let_syntax in
    let%bind fields = Json_codec.fields json in
    let%bind encoded = Json_codec.required_as fields "type" Json_codec.string in
    match encoded with
    | "current" -> Ok Current
    | "events" ->
      Result.map
        (Json_codec.required_as fields "events" (Json_codec.list Event.Durable.of_json))
        ~f:(fun events -> Events events)
    | "snapshot" ->
      Result.map (Json_codec.required_as fields "snapshot" Snapshot.of_json) ~f:(fun x ->
        Snapshot x)
    | "bounded_snapshot" -> Ok (Bounded_snapshot json)
    | _ -> Error (Protocol_error.invalid_request "unknown attach replay disposition")
  ;;

  let to_json t =
    let fields =
      [ Some ("attachment", Session.Attachment.to_json t.attachment)
      ; Some ("replay", replay_to_json t.replay)
      ; Some ("latest_event_sequence", int64_to_json t.latest_event_sequence)
      ; Option.map t.reclaim_token ~f:(fun value -> "reclaim_token", `String value)
      ]
      |> List.filter_opt
    in
    `Object fields
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = Json_codec.fields json in
    let%bind attachment =
      Json_codec.required_as fields "attachment" Session.Attachment.of_json
    in
    let%bind replay = Json_codec.required_as fields "replay" replay_of_json in
    let%bind latest_event_sequence =
      Json_codec.required_as fields "latest_event_sequence" nonnegative_int64
    in
    let%map reclaim_token =
      Json_codec.optional_as fields "reclaim_token" Json_codec.string
    in
    { attachment; replay; latest_event_sequence; reclaim_token }
  ;;
end

module Create = struct
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    ; attachment : Attach.t option
    }
  [@@deriving sexp]

  let to_json t =
    let fields =
      ("session", Session.to_json t.session) :: Mutation_result.to_fields t.mutation
    in
    match t.attachment with
    | None -> `Object fields
    | Some attachment -> `Object (fields @ [ "attachment", Attach.to_json attachment ])
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = Json_codec.fields json in
    let%bind session = Json_codec.required_as fields "session" Session.of_json in
    let%bind mutation = Mutation_result.of_fields fields in
    let%map attachment = Json_codec.optional_as fields "attachment" Attach.of_json in
    { session; mutation; attachment }
  ;;
end

module Send_message = struct
  type disposition =
    | Started
    | Deferred
  [@@deriving compare, equal, sexp]

  type t =
    { history_id : History.Id.t
    ; disposition : disposition
    ; operation_id : Id.Operation.t option
    ; mutation : Mutation_result.t
    }
  [@@deriving sexp]

  let disposition_to_string = function
    | Started -> "started"
    | Deferred -> "deferred"
  ;;

  let disposition_of_json =
    Json_codec.enum
      ~name:"message disposition"
      [ "started", Started; "deferred", Deferred ]
  ;;

  let to_json t =
    let fields =
      [ Some ("history_id", History.Id.to_json t.history_id)
      ; Some ("disposition", `String (disposition_to_string t.disposition))
      ; optional_field "operation_id" t.operation_id Id.Operation.to_json
      ]
      |> List.filter_opt
    in
    `Object (fields @ Mutation_result.to_fields t.mutation)
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = Json_codec.fields json in
    let%bind history_id = Json_codec.required_as fields "history_id" History.Id.of_json in
    let%bind disposition =
      Json_codec.required_as fields "disposition" disposition_of_json
    in
    let%bind operation_id =
      Json_codec.optional_as fields "operation_id" Id.Operation.of_json
    in
    let%bind mutation = Mutation_result.of_fields fields in
    match disposition, operation_id with
    | Started, None ->
      Error (Protocol_error.invalid_request "started message lacks an operation ID")
    | Deferred, Some _ ->
      Error (Protocol_error.invalid_request "deferred message has an operation ID")
    | _ -> Ok { history_id; disposition; operation_id; mutation }
  ;;
end

module Export = struct
  type t =
    { blob : Blob.Metadata.t
    ; session_revision : int64
    ; latest_event_sequence : int64
    }
  [@@deriving sexp]

  let to_json t =
    `Object
      [ "blob", Blob.Metadata.to_json t.blob
      ; "session_revision", int64_to_json t.session_revision
      ; "latest_event_sequence", int64_to_json t.latest_event_sequence
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = Json_codec.fields json in
    let%bind blob = Json_codec.required_as fields "blob" Blob.Metadata.of_json in
    let%bind session_revision =
      Json_codec.required_as fields "session_revision" nonnegative_int64
    in
    let%map latest_event_sequence =
      Json_codec.required_as fields "latest_event_sequence" nonnegative_int64
    in
    { blob; session_revision; latest_event_sequence }
  ;;
end

module Delete = struct
  type t =
    { session_id : Id.Session.t
    ; deleted_at : Timestamp.t
    ; archive : Blob.Metadata.t option
    }
  [@@deriving sexp]

  let to_json t =
    let fields =
      [ Some ("session_id", Id.Session.to_json t.session_id)
      ; Some ("deleted_at", Timestamp.to_json t.deleted_at)
      ; optional_field "archive" t.archive Blob.Metadata.to_json
      ]
      |> List.filter_opt
    in
    `Object fields
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = Json_codec.fields json in
    let%bind session_id = Json_codec.required_as fields "session_id" Id.Session.of_json in
    let%bind deleted_at = Json_codec.required_as fields "deleted_at" Timestamp.of_json in
    let%map archive = Json_codec.optional_as fields "archive" Blob.Metadata.of_json in
    { session_id; deleted_at; archive }
  ;;
end

type t =
  | Provider_setup of Provider_operator.Setup_result.t
  | Provider_status of Provider_operator.Status_result.t
  | Provider_login_begin of Provider_operator.Flow_ref.t
  | Provider_login_challenge of Provider_operator.Private_challenge.t
  | Provider_login_cancel of Provider_operator.Flow_result.t
  | Provider_logout of Provider_operator.Logout_result.t
  | Provider_select of Provider_operator.Selection_result.t
  | Provider_configure_environment of Provider_operator.Configuration_result.t
  | Protocol_initialize of Initialize.Response.t
  | Command_receipt of Command_receipt.t
  | Protocol_ping of Ping.Response.t
  | Server_info of Server_info.t
  | Server_health of Health.Response.t
  | Prompt_list of Prompt.t Page.t
  | Prompt_get of Prompt.t
  | Prompt_dependencies_status of Prompt_dependency_selection.Status.t
  | Prompt_dependencies_update of Prompt_dependency_selection.Update_result.t
  | Workspace_list of Workspace.t Page.t
  | Workspace_get of Workspace.t
  | Blob_read of Blob.Chunk.t
  | Session_create of Create.t
  | Session_seed of Session_seed.Result.t
  | Session_list of Session_catalog.t Page.t
  | Session_search of Search_page.t
  | Session_search_navigate of Search_navigation.Response.t
  | Activity_list of Session_activity.t Page.t
  | Session_work of Session_work.t Page.t
  | Session_configuration_get of Session_configuration.t
  | Session_configuration_options of Session_configuration_options.t
  | Session_configuration_update of Session_configuration.t
  | Instructions of (Instruction_control.Result.t[@sexp.opaque])
  | Recovery_enable of (Recovery_window.Scope.t[@sexp.opaque])
  | Recovery_windows of (Recovery_query.Summary.t Page.t[@sexp.opaque])
  | Recovery_history of (Recovery_history_page.t[@sexp.opaque])
  | Recovery_range of (Recovery_text_range.Reply.t[@sexp.opaque])
  | Recovery_asset_read of (Recovery_asset_read.Reply.t[@sexp.opaque])
  | Recovery_context_facts of (Recovery_context_facts.Reply.t[@sexp.opaque])
  | Recovery_status of (Recovery_rollover_control.Status.t[@sexp.opaque])
  | Recovery_rollover of (Recovery_rollover_control.Receipt.t[@sexp.opaque])
  | Recovery_checkpoint_rollover of (Recovery_rollover_control.Receipt.t[@sexp.opaque])
  | Recovery_followup of (Recovery_followup.Reply.t[@sexp.opaque])
  | Recovery_note_shared_read of (Recovery_note_shared_read.Reply.t[@sexp.opaque])
  | Recovery_note_shares of (Recovery_note_share_control.Response.t[@sexp.opaque])
  | Recovery_owned_notes of (Recovery_note_read.Response.t[@sexp.opaque])
  | Recovery_note_delivery of (Recovery_note_delivery_control.Response.t[@sexp.opaque])
  | Goal_query of (Goal_query.Result.t[@sexp.opaque])
  | Goal_control of (Goal_control.Result.t[@sexp.opaque])
  | Recurrence_query of (Recurrence_query.Result.t[@sexp.opaque])
  | Recurrence_control of (Recurrence_control.Result.t[@sexp.opaque])
  | Session_get of Snapshot.t
  | Session_inference_summary of Inference_query.Summary.t
  | Session_inference_observations of Inference_query.Response.t
  | Session_attach of Attach.t
  | Session_attach_observed of Attach.t
  | Session_detach of Mutation_result.t
  | Session_renew_owner of Session.Owner_lease.t * Mutation_result.t
  | Session_start of Session_mutation.t
  | Project_create of Organization_group.Project.t
  | Project_get of Organization_group.Project.t
  | Project_list of Organization_group.Project.t Page.t
  | Project_update of Organization_group.Project.t
  | Project_delete of Organization_result.Project_deleted.t
  | Collection_create of Organization_group.Collection.t
  | Collection_get of Organization_group.Collection.t
  | Collection_list of Organization_group.Collection.t Page.t
  | Collection_update of Organization_group.Collection.t
  | Collection_delete of Organization_result.Collection_deleted.t
  | Session_update_metadata of Session_mutation.t
  | Session_update_organization of Session_mutation.t
  | Session_stop of Session_mutation.t
  | Session_cancel_operation of Session_mutation.t
  | Session_run_start of Run_receipt.t
  | Session_send_message of Send_message.t
  | Session_runs of Run_query.View.t Page.t
  | Session_run of Run_query.Outcome.t
  | Session_run_fresh_query of (Fresh_run.Observation.t[@sexp.opaque])
  | Session_run_fresh_start of (Fresh_run.Outcome.t[@sexp.opaque])
  | Session_pending_inputs of Pending_query.View.t
  | Session_pending_input of Pending_query.Outcome.t
  | Session_cancel_pending_input of Pending_control.Result.t
  | Session_replace_pending_input of Pending_control.Result.t
  | Session_compact of Session_mutation.t
  | Session_edit_history of History_edit.t
  | Session_continue_history of History_continue.t
  | Session_delete_history of Session_mutation.t
  | Session_export of Export.t
  | Session_reset of Session_mutation.t
  | Session_rebuild of Session_mutation.t
  | Session_upgrade_prompt of Session_mutation.t
  | Session_delete of Delete.t
  | Session_retained_delete of Session_lifecycle.Result.t
  | Session_restore of Session_lifecycle.Result.t
  | Session_resume of Session_lifecycle.Result.t
  | Permission_list of Permission.t Page.t
  | Permission_respond of Permission.Respond_result.t
  | Grant_list of Grant.t Page.t
  | Grant_revoke of Grant.Revoke_result.t
  | Audit_read of Audit.t Page.t
  | Job_list of Job.t Page.t
  | Job_get of Job.t
  | Job_cancel of Job.Cancel_result.t
  | Schedule_list of Schedule.t Page.t
  | Schedule_get of Schedule.t
  | Schedule_create of Schedule.Mutation_response.t
  | Schedule_cancel of Schedule.Mutation_response.t
  | Ingress_submit of Ingress.Acknowledgement.t
  | Authoring of (Authoring_wire.Response.t[@sexp.opaque])
[@@deriving sexp]

let method_name = function
  | Provider_setup _ -> "provider.setup"
  | Provider_status _ -> "provider.status"
  | Provider_login_begin _ -> "provider.login.begin"
  | Provider_login_challenge _ -> "provider.login.challenge"
  | Provider_login_cancel _ -> "provider.login.cancel"
  | Provider_logout _ -> "provider.logout"
  | Provider_select _ -> "provider.select"
  | Provider_configure_environment _ -> "provider.configure_environment"
  | Protocol_initialize _ -> "protocol.initialize"
  | Command_receipt _ -> "command.receipt"
  | Protocol_ping _ -> "protocol.ping"
  | Server_info _ -> "server.info"
  | Server_health _ -> "server.health"
  | Prompt_list _ -> "prompt.list"
  | Prompt_get _ -> "prompt.get"
  | Prompt_dependencies_status _ -> "prompt.dependencies.status"
  | Prompt_dependencies_update _ -> "prompt.dependencies.update"
  | Workspace_list _ -> "workspace.list"
  | Workspace_get _ -> "workspace.get"
  | Blob_read _ -> "blob.read"
  | Session_create _ -> "session.create"
  | Session_seed _ -> "session.seed"
  | Session_list _ -> "session.list"
  | Session_search _ -> "session.search"
  | Session_search_navigate _ -> "session.search.navigate"
  | Activity_list _ -> "activity.list"
  | Session_work _ -> "session.work"
  | Session_configuration_get _ -> "session.configuration_get"
  | Session_configuration_options _ -> "session.configuration_options"
  | Instructions result -> Instruction_control.Result.method_name result
  | Recovery_enable _ -> Recovery_query.Enable.method_name
  | Recovery_windows _ -> Recovery_query.List_windows.method_name
  | Recovery_history _ -> Recovery_history_request.method_name
  | Recovery_range _ -> Recovery_text_range.method_name
  | Recovery_asset_read _ -> Recovery_asset_read.method_name
  | Recovery_context_facts _ -> Recovery_context_facts.method_name
  | Recovery_status _ -> Recovery_rollover_control.Inspect.method_name
  | Recovery_rollover _ -> Recovery_rollover_control.Request.method_name
  | Recovery_checkpoint_rollover _ ->
    Recovery_rollover_control.Checkpoint_request.method_name
  | Recovery_followup _ -> Recovery_followup.method_name
  | Recovery_note_shared_read _ -> Recovery_note_shared_read.method_name
  | Recovery_note_shares v -> Recovery_note_share_control.Response.method_name v
  | Recovery_owned_notes v -> Recovery_note_read.Response.method_name v
  | Recovery_note_delivery v -> Recovery_note_delivery_control.Response.method_name v
  | Goal_query result -> Goal_query.Result.method_name result
  | Goal_control result -> Goal_control.Result.method_name result
  | Recurrence_query result -> Recurrence_query.Result.method_name result
  | Recurrence_control result -> Recurrence_control.Result.method_name result
  | Session_configuration_update _ -> "session.configuration_update"
  | Session_get _ -> "session.get"
  | Session_inference_summary _ -> "session.inference_summary"
  | Session_inference_observations _ -> "session.inference_observations"
  | Session_attach _ -> "session.attach"
  | Session_attach_observed _ -> "session.attach_observed"
  | Session_detach _ -> "session.detach"
  | Session_renew_owner _ -> "session.renew_owner"
  | Session_start _ -> "session.start"
  | Project_create _ -> "project.create"
  | Project_get _ -> "project.get"
  | Project_list _ -> "project.list"
  | Project_update _ -> "project.update"
  | Project_delete _ -> "project.delete"
  | Collection_create _ -> "collection.create"
  | Collection_get _ -> "collection.get"
  | Collection_list _ -> "collection.list"
  | Collection_update _ -> "collection.update"
  | Collection_delete _ -> "collection.delete"
  | Session_update_metadata _ -> "session.update_metadata"
  | Session_update_organization _ -> "session.update_organization"
  | Session_stop _ -> "session.stop"
  | Session_cancel_operation _ -> "session.cancel_operation"
  | Session_run_start _ -> "session.run.start"
  | Session_send_message _ -> "session.send_message"
  | Session_runs _ -> "session.runs"
  | Session_run _ -> "session.run"
  | Session_run_fresh_query _ -> "session.run.fresh_query"
  | Session_run_fresh_start _ -> "session.run.start_fresh"
  | Session_pending_inputs _ -> "session.pending_inputs"
  | Session_pending_input _ -> "session.pending_input"
  | Session_cancel_pending_input _ -> "session.cancel_pending_input"
  | Session_replace_pending_input _ -> "session.replace_pending_input"
  | Session_compact _ -> "session.compact"
  | Session_edit_history _ -> "session.edit_history"
  | Session_continue_history _ -> "session.continue_history"
  | Session_delete_history _ -> "session.delete_history"
  | Session_export _ -> "session.export"
  | Session_reset _ -> "session.reset"
  | Session_rebuild _ -> "session.rebuild"
  | Session_upgrade_prompt _ -> "session.upgrade_prompt"
  | Session_delete _ -> "session.delete"
  | Session_retained_delete _ -> Session_lifecycle.Retained_delete.method_name
  | Session_restore _ -> "session.restore"
  | Session_resume _ -> "session.resume"
  | Permission_list _ -> "permission.list"
  | Permission_respond _ -> "permission.respond"
  | Grant_list _ -> "grant.list"
  | Grant_revoke _ -> "grant.revoke"
  | Audit_read _ -> "audit.read"
  | Job_list _ -> "job.list"
  | Job_get _ -> "job.get"
  | Job_cancel _ -> "job.cancel"
  | Schedule_list _ -> "schedule.list"
  | Schedule_get _ -> "schedule.get"
  | Schedule_create _ -> "schedule.create"
  | Schedule_cancel _ -> "schedule.cancel"
  | Ingress_submit _ -> "ingress.submit"
  | Authoring response -> Authoring_wire.Response.method_name response
;;

let to_json = function
  | Provider_setup value -> Provider_operator.Setup_result.to_json value
  | Provider_status value -> Provider_operator.Status_result.to_json value
  | Provider_login_begin value -> Provider_operator.Flow_ref.to_json value
  | Provider_login_challenge _ ->
    invalid_arg "private provider challenge requires authorized transport projection"
  | Provider_login_cancel value -> Provider_operator.Flow_result.to_json value
  | Provider_logout value -> Provider_operator.Logout_result.to_json value
  | Provider_select value -> Provider_operator.Selection_result.to_json value
  | Provider_configure_environment value ->
    Provider_operator.Configuration_result.to_json value
  | Protocol_initialize value -> Initialize.Response.to_json value
  | Command_receipt value -> Command_receipt.to_json value
  | Protocol_ping value -> Ping.Response.to_json value
  | Server_info value -> Server_info.to_json value
  | Server_health value -> Health.Response.to_json value
  | Prompt_list value -> Page.to_json Prompt.to_json value
  | Prompt_get value -> Prompt.to_json value
  | Prompt_dependencies_status value -> Prompt_dependency_selection.Status.to_json value
  | Prompt_dependencies_update value ->
    Prompt_dependency_selection.Update_result.to_json value
  | Workspace_list value -> Page.to_json Workspace.to_json value
  | Workspace_get value -> Workspace.to_json value
  | Blob_read value -> Blob.Chunk.to_json value
  | Session_create value -> Create.to_json value
  | Session_seed value -> Session_seed.Result.to_json value
  | Session_list value -> Page.to_json Session_catalog.to_json value
  | Session_search value -> Search_page.to_json value
  | Session_search_navigate value -> Search_navigation.Response.to_json value
  | Activity_list value -> Page.to_json Session_activity.to_json value
  | Session_work value -> Page.to_json Session_work.to_json value
  | Instructions result -> Instruction_control.Result.payload result
  | Recovery_enable v -> Recovery_window.Scope.to_json v
  | Recovery_windows v -> Recovery_query.Summary.page_to_json v
  | Recovery_history v -> Recovery_history_page.to_json v
  | Recovery_range v -> Recovery_text_range.Reply.to_json v
  | Recovery_asset_read v -> Recovery_asset_read.Reply.to_json v
  | Recovery_context_facts v -> Recovery_context_facts.Reply.to_json v
  | Recovery_status v -> Recovery_rollover_control.Status.to_json v
  | Recovery_rollover v -> Recovery_rollover_control.Receipt.to_json v
  | Recovery_checkpoint_rollover v -> Recovery_rollover_control.Receipt.to_json v
  | Recovery_followup v -> Recovery_followup.Reply.to_json v
  | Recovery_note_shared_read v -> Recovery_note_shared_read.Reply.to_json v
  | Recovery_note_shares v -> Recovery_note_share_control.Response.to_json v
  | Recovery_owned_notes v -> Recovery_note_read.Response.to_json v
  | Recovery_note_delivery v -> Recovery_note_delivery_control.Response.to_json v
  | Goal_query result -> Goal_query.Result.payload result
  | Goal_control result -> Goal_control.Result.payload result
  | Recurrence_query result -> Recurrence_query.Result.payload result
  | Recurrence_control result -> Recurrence_control.Result.payload result
  | Session_configuration_options value -> Session_configuration_options.to_json value
  | Session_configuration_get value | Session_configuration_update value ->
    Session_configuration.to_json value
  | Session_get value -> Snapshot.to_json value
  | Session_inference_summary value -> Inference_query.Summary.to_json value
  | Session_inference_observations value -> Inference_query.Response.to_json value
  | Session_attach value | Session_attach_observed value -> Attach.to_json value
  | Session_detach value -> Mutation_result.to_json value
  | Session_renew_owner (lease, mutation) ->
    `Object
      (("owner_lease", Session.Owner_lease.to_json lease)
       :: Mutation_result.to_fields mutation)
  | Project_create value -> Organization_group.Project.to_json value
  | Project_get value -> Organization_group.Project.to_json value
  | Project_list value -> Page.to_json Organization_group.Project.to_json value
  | Project_update value -> Organization_group.Project.to_json value
  | Project_delete value -> Organization_result.Project_deleted.to_json value
  | Collection_create value -> Organization_group.Collection.to_json value
  | Collection_get value -> Organization_group.Collection.to_json value
  | Collection_list value -> Page.to_json Organization_group.Collection.to_json value
  | Collection_update value -> Organization_group.Collection.to_json value
  | Collection_delete value -> Organization_result.Collection_deleted.to_json value
  | Session_edit_history value -> History_edit.to_json value
  | Session_continue_history value -> History_continue.to_json value
  | Session_start value
  | Session_update_metadata value
  | Session_update_organization value
  | Session_stop value
  | Session_cancel_operation value
  | Session_compact value
  | Session_delete_history value
  | Session_reset value
  | Session_rebuild value
  | Session_upgrade_prompt value -> Session_mutation.to_json value
  | Session_run_start value -> Run_receipt.to_json value
  | Session_send_message value -> Send_message.to_json value
  | Session_runs value -> Page.to_json Run_query.View.to_json value
  | Session_run value -> Run_query.Outcome.to_json value
  | Session_run_fresh_query value -> Fresh_run.Observation.to_json value
  | Session_run_fresh_start value -> Fresh_run.Outcome.to_json value
  | Session_pending_inputs value -> Pending_query.View.to_json value
  | Session_pending_input value -> Pending_query.Outcome.to_json value
  | Session_cancel_pending_input value -> Pending_control.Result.to_json value
  | Session_replace_pending_input value -> Pending_control.Result.to_json value
  | Session_export value -> Export.to_json value
  | Session_delete value -> Delete.to_json value
  | Session_retained_delete value | Session_restore value | Session_resume value ->
    Session_lifecycle.Result.to_json value
  | Permission_list value -> Page.to_json Permission.to_json value
  | Permission_respond value -> Permission.Respond_result.to_json value
  | Grant_list value -> Page.to_json Grant.to_json value
  | Grant_revoke value -> Grant.Revoke_result.to_json value
  | Audit_read value -> Page.to_json Audit.to_json value
  | Job_list value -> Page.to_json Job.to_json value
  | Job_get value -> Job.to_json value
  | Job_cancel value -> Job.Cancel_result.to_json value
  | Schedule_list value -> Page.to_json Schedule.to_json value
  | Schedule_get value -> Schedule.to_json value
  | Ingress_submit value -> Ingress.Acknowledgement.to_json value
  | Authoring response -> Authoring_wire.Response.to_json response
  | Schedule_create value | Schedule_cancel value ->
    Schedule.Mutation_response.to_json value
;;

let renew_owner_of_json json =
  let open Result.Let_syntax in
  let%bind fields = Json_codec.fields json in
  let%bind lease =
    Json_codec.required_as fields "owner_lease" Session.Owner_lease.of_json
  in
  let%map mutation = Mutation_result.of_fields fields in
  Session_renew_owner (lease, mutation)
;;

let map decode wrap json = Result.map (decode json) ~f:wrap

let decoders =
  [ ( "provider.setup"
    , map Provider_operator.Setup_result.of_json (fun x -> Provider_setup x) )
  ; ( "provider.status"
    , map Provider_operator.Status_result.of_json (fun x -> Provider_status x) )
  ; ( "provider.login.begin"
    , map Provider_operator.Flow_ref.of_json (fun x -> Provider_login_begin x) )
  ; ( "provider.login.challenge"
    , fun _ ->
        Error
          (Protocol_error.invalid_request
             "private provider challenge requires authorized transport decoder") )
  ; ( "provider.login.cancel"
    , map Provider_operator.Flow_result.of_json (fun x -> Provider_login_cancel x) )
  ; ( "provider.logout"
    , map Provider_operator.Logout_result.of_json (fun x -> Provider_logout x) )
  ; ( "provider.select"
    , map Provider_operator.Selection_result.of_json (fun x -> Provider_select x) )
  ; ( "provider.configure_environment"
    , map Provider_operator.Configuration_result.of_json (fun x ->
        Provider_configure_environment x) )
  ; ( "protocol.initialize"
    , map Initialize.Response.of_json (fun x -> Protocol_initialize x) )
  ; "command.receipt", map Command_receipt.of_json (fun x -> Command_receipt x)
  ; "protocol.ping", map Ping.Response.of_json (fun x -> Protocol_ping x)
  ; "server.info", map Server_info.of_json (fun x -> Server_info x)
  ; "server.health", map Health.Response.of_json (fun x -> Server_health x)
  ; "prompt.list", map (Page.of_json Prompt.of_json) (fun x -> Prompt_list x)
  ; "prompt.get", map Prompt.of_json (fun x -> Prompt_get x)
  ; ( "prompt.dependencies.status"
    , map Prompt_dependency_selection.Status.of_json (fun x ->
        Prompt_dependencies_status x) )
  ; ( "prompt.dependencies.update"
    , map Prompt_dependency_selection.Update_result.of_json (fun x ->
        Prompt_dependencies_update x) )
  ; "workspace.list", map (Page.of_json Workspace.of_json) (fun x -> Workspace_list x)
  ; "workspace.get", map Workspace.of_json (fun x -> Workspace_get x)
  ; "blob.read", map Blob.Chunk.of_json (fun x -> Blob_read x)
  ; "session.create", map Create.of_json (fun x -> Session_create x)
  ; "session.seed", map Session_seed.Result.of_json (fun x -> Session_seed x)
  ; "session.list", map (Page.of_json Session_catalog.of_json) (fun x -> Session_list x)
  ; "session.search", map Search_page.of_json (fun x -> Session_search x)
  ; ( "session.search.navigate"
    , map Search_navigation.Response.of_json (fun x -> Session_search_navigate x) )
  ; ( "activity.list"
    , map (Page.of_json Session_activity.of_json) (fun x -> Activity_list x) )
  ; "session.work", map (Page.of_json Session_work.of_json) (fun x -> Session_work x)
  ; ( "session.configuration_get"
    , map Session_configuration.of_json (fun x -> Session_configuration_get x) )
  ; ( "session.configuration_options"
    , map Session_configuration_options.of_json (fun x -> Session_configuration_options x)
    )
  ; ( "session.configuration_update"
    , map Session_configuration.of_json (fun x -> Session_configuration_update x) )
  ; "session.get", map Snapshot.of_json (fun x -> Session_get x)
  ; ( "session.inference_summary"
    , map Inference_query.Summary.of_json (fun x -> Session_inference_summary x) )
  ; ( "session.inference_observations"
    , map
        (fun json -> Inference_query.Response.of_json json ~max_bytes:(16 * 1024 * 1024))
        (fun x -> Session_inference_observations x) )
  ; "session.attach", map Attach.of_json (fun x -> Session_attach x)
  ; "session.attach_observed", map Attach.of_json (fun x -> Session_attach_observed x)
  ; "session.detach", map Mutation_result.of_json (fun x -> Session_detach x)
  ; "session.renew_owner", renew_owner_of_json
  ; ( "project.create"
    , map Organization_group.Project.of_json (fun value -> Project_create value) )
  ; "project.get", map Organization_group.Project.of_json (fun value -> Project_get value)
  ; ( "project.list"
    , map (Page.of_json Organization_group.Project.of_json) (fun value ->
        Project_list value) )
  ; ( "project.update"
    , map Organization_group.Project.of_json (fun value -> Project_update value) )
  ; ( "project.delete"
    , map Organization_result.Project_deleted.of_json (fun value -> Project_delete value)
    )
  ; ( "collection.create"
    , map Organization_group.Collection.of_json (fun value -> Collection_create value) )
  ; ( "collection.get"
    , map Organization_group.Collection.of_json (fun value -> Collection_get value) )
  ; ( "collection.list"
    , map (Page.of_json Organization_group.Collection.of_json) (fun value ->
        Collection_list value) )
  ; ( "collection.update"
    , map Organization_group.Collection.of_json (fun value -> Collection_update value) )
  ; ( "collection.delete"
    , map Organization_result.Collection_deleted.of_json (fun value ->
        Collection_delete value) )
  ; "session.start", map Session_mutation.of_json (fun x -> Session_start x)
  ; ( "session.update_organization"
    , map Session_mutation.of_json (fun x -> Session_update_organization x) )
  ; ( "session.update_metadata"
    , map Session_mutation.of_json (fun x -> Session_update_metadata x) )
  ; "session.stop", map Session_mutation.of_json (fun x -> Session_stop x)
  ; ( "session.cancel_operation"
    , map Session_mutation.of_json (fun x -> Session_cancel_operation x) )
  ; ( Recovery_query.Enable.method_name
    , map Recovery_window.Scope.of_json (fun x -> Recovery_enable x) )
  ; ( Recovery_query.List_windows.method_name
    , map Recovery_query.Summary.page_of_json (fun x -> Recovery_windows x) )
  ; ( Recovery_history_request.method_name
    , map Recovery_history_page.of_json (fun x -> Recovery_history x) )
  ; ( Recovery_text_range.method_name
    , map Recovery_text_range.Reply.of_json (fun x -> Recovery_range x) )
  ; ( Recovery_asset_read.method_name
    , map Recovery_asset_read.Reply.of_json (fun x -> Recovery_asset_read x) )
  ; ( Recovery_context_facts.method_name
    , map Recovery_context_facts.Reply.of_json (fun x -> Recovery_context_facts x) )
  ; ( Recovery_rollover_control.Inspect.method_name
    , map Recovery_rollover_control.Status.of_json (fun x -> Recovery_status x) )
  ; ( Recovery_rollover_control.Request.method_name
    , map Recovery_rollover_control.Receipt.of_json (fun x -> Recovery_rollover x) )
  ; ( Recovery_rollover_control.Checkpoint_request.method_name
    , map Recovery_rollover_control.Receipt.of_json (fun x ->
        Recovery_checkpoint_rollover x) )
  ; ( Recovery_followup.method_name
    , map Recovery_followup.Reply.of_json (fun x -> Recovery_followup x) )
  ; "session.runs", map (Page.of_json Run_query.View.of_json) (fun x -> Session_runs x)
  ; "session.run", map Run_query.Outcome.of_json (fun x -> Session_run x)
  ; ( "session.run.fresh_query"
    , map Fresh_run.Observation.of_json (fun v -> Session_run_fresh_query v) )
  ; ( "session.run.start_fresh"
    , map Fresh_run.Outcome.of_json (fun v -> Session_run_fresh_start v) )
  ; ( "session.pending_inputs"
    , map Pending_query.View.of_json (fun x -> Session_pending_inputs x) )
  ; ( "session.pending_input"
    , map Pending_query.Outcome.of_json (fun x -> Session_pending_input x) )
  ; ( "session.cancel_pending_input"
    , map Pending_control.Result.of_json (fun x -> Session_cancel_pending_input x) )
  ; ( "session.replace_pending_input"
    , map Pending_control.Result.of_json (fun x -> Session_replace_pending_input x) )
  ; "session.run.start", map Run_receipt.of_json (fun x -> Session_run_start x)
  ; "session.send_message", map Send_message.of_json (fun x -> Session_send_message x)
  ; "session.compact", map Session_mutation.of_json (fun x -> Session_compact x)
  ; "session.edit_history", map History_edit.of_json (fun x -> Session_edit_history x)
  ; ( "session.continue_history"
    , map History_continue.of_json (fun x -> Session_continue_history x) )
  ; ( "session.delete_history"
    , map Session_mutation.of_json (fun x -> Session_delete_history x) )
  ; "session.export", map Export.of_json (fun x -> Session_export x)
  ; "session.reset", map Session_mutation.of_json (fun x -> Session_reset x)
  ; "session.rebuild", map Session_mutation.of_json (fun x -> Session_rebuild x)
  ; ( "session.upgrade_prompt"
    , map Session_mutation.of_json (fun x -> Session_upgrade_prompt x) )
  ; "session.delete", map Delete.of_json (fun x -> Session_delete x)
  ; ( Session_lifecycle.Retained_delete.method_name
    , map Session_lifecycle.Result.of_json (fun x -> Session_retained_delete x) )
  ; "session.restore", map Session_lifecycle.Result.of_json (fun x -> Session_restore x)
  ; "session.resume", map Session_lifecycle.Result.of_json (fun x -> Session_resume x)
  ; "permission.list", map (Page.of_json Permission.of_json) (fun x -> Permission_list x)
  ; ( "permission.respond"
    , map Permission.Respond_result.of_json (fun x -> Permission_respond x) )
  ; "grant.list", map (Page.of_json Grant.of_json) (fun x -> Grant_list x)
  ; "grant.revoke", map Grant.Revoke_result.of_json (fun x -> Grant_revoke x)
  ; "audit.read", map (Page.of_json Audit.of_json) (fun x -> Audit_read x)
  ; "job.list", map (Page.of_json Job.of_json) (fun x -> Job_list x)
  ; "job.get", map Job.of_json (fun x -> Job_get x)
  ; "job.cancel", map Job.Cancel_result.of_json (fun x -> Job_cancel x)
  ; "schedule.list", map (Page.of_json Schedule.of_json) (fun x -> Schedule_list x)
  ; "schedule.get", map Schedule.of_json (fun x -> Schedule_get x)
  ; "schedule.create", map Schedule.Mutation_response.of_json (fun x -> Schedule_create x)
  ; "schedule.cancel", map Schedule.Mutation_response.of_json (fun x -> Schedule_cancel x)
  ; "ingress.submit", map Ingress.Acknowledgement.of_json (fun x -> Ingress_submit x)
  ]
  @ List.map Instruction_control.Request.methods ~f:(fun method_ ->
    ( method_
    , fun result ->
        Instruction_control.Result.of_method_and_result ~method_ ~result
        |> Result.map ~f:(fun response -> Instructions response) ))
  @ List.map Goal_query.Request.methods ~f:(fun method_ ->
    ( method_
    , fun result ->
        Goal_query.Result.of_method_and_result ~method_ ~result
        |> Result.map ~f:(fun result -> Goal_query result) ))
  @ List.map Goal_control.Request.methods ~f:(fun method_ ->
    ( method_
    , fun result ->
        Goal_control.Result.of_method_and_result ~method_ ~result
        |> Result.map ~f:(fun result -> Goal_control result) ))
  @ List.map Recurrence_query.Request.methods ~f:(fun method_ ->
    ( method_
    , fun result ->
        Recurrence_query.Result.of_method_and_result ~method_ ~result
        |> Result.map ~f:(fun result -> Recurrence_query result) ))
  @ [ ( Recovery_note_shared_read.method_name
      , fun result ->
          Recovery_note_shared_read.Reply.of_json result
          |> Result.map ~f:(fun value -> Recovery_note_shared_read value) )
    ]
  @ List.map Recovery_note_share_control.Request.methods ~f:(fun method_ ->
    ( method_
    , fun result ->
        Recovery_note_share_control.Response.of_method_and_json ~method_ result
        |> Result.map ~f:(fun response -> Recovery_note_shares response) ))
  @ List.map Recovery_note_read.Request.methods ~f:(fun method_ ->
    ( method_
    , fun result ->
        Recovery_note_read.Response.of_method_and_json ~method_ result
        |> Result.map ~f:(fun response -> Recovery_owned_notes response) ))
  @ List.map Recovery_note_delivery_control.Request.methods ~f:(fun method_ ->
    ( method_
    , fun result ->
        Recovery_note_delivery_control.Response.of_method_and_json ~method_ result
        |> Result.map ~f:(fun response -> Recovery_note_delivery response) ))
  @ List.map Recurrence_control.Request.methods ~f:(fun method_ ->
    ( method_
    , fun result ->
        Recurrence_control.Result.of_method_and_result ~method_ ~result
        |> Result.map ~f:(fun result -> Recurrence_control result) ))
  @ List.map Authoring_wire.Response.supported_methods ~f:(fun method_ ->
    ( method_
    , fun json ->
        map
          (Authoring_wire.Response.of_method_and_json ~method_)
          (fun response -> Authoring response)
          json ))
;;

let of_json ~method_ json =
  match List.Assoc.find decoders method_ ~equal:String.equal with
  | Some decode -> decode json
  | None ->
    Error
      (Protocol_error.create
         Protocol_error.Method_not_found
         ~message:("unknown protocol method result: " ^ method_)
         ~retryable:false
         ())
;;

let supported_methods = List.map decoders ~f:fst
