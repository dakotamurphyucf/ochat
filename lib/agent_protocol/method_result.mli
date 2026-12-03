(** Typed successful results for every Protocol 1.0 method. *)

module Server_info : sig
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

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Session_mutation : sig
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module History_continue : sig
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    ; continuation : History_edit.Continuation.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module History_edit : sig
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    ; history_id : History.Id.t
    ; content_revision : History.Content_revision.t
    ; archived_revision : int64
    ; continuation : History_edit.Continuation.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Attach : sig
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

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Create : sig
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    ; attachment : Attach.t option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Send_message : sig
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

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Export : sig
  type t =
    { blob : Blob.Metadata.t
    ; session_revision : int64
    ; latest_event_sequence : int64
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Delete : sig
  type t =
    { session_id : Id.Session.t
    ; deleted_at : Timestamp.t
    ; archive : Blob.Metadata.t option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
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

(** [method_name t] returns the request method associated with [t]. *)
val method_name : t -> string

(** [to_json t] encodes the method-specific result object.
    Private provider challenges require Public.Result authorized projection;
    generic internal encoding raises Invalid_argument without challenge content. *)
val to_json : t -> Jsonaf.t

(** [of_json ~method_ json] decodes the successful result for [method_]. *)
val of_json : method_:string -> Jsonaf.t -> (t, Error.t) result

(** [supported_methods] is the typed success-codec inventory, not a host
    capability or installed handler list. *)
val supported_methods : string list
