(** Validated immutable daemon configuration. *)

module Diagnostic : sig
  type t =
    { code : string
    ; config_path : string
    ; source_file : string
    ; message : string
    ; remediation : string
    }
  [@@deriving compare, equal, sexp]
end

module Server : sig
  type reverse_proxy =
    { trusted_addresses : string list
    ; principal_header : string
    ; scopes_header : string
    }
  [@@deriving compare, equal, sexp]

  type journal_flush =
    | Each
    | Interval
    | Unsafe_buffered
  [@@deriving compare, equal, sexp]

  type http =
    { enabled : bool
    ; address : string
    ; port : int
    ; require_auth : bool
    ; static_tokens_file : string option
    ; oauth_validator : string option
    ; reverse_proxy : reverse_proxy option
    ; max_connections : int
    ; idle_connection_timeout_ms : int
    }
  [@@deriving compare, equal, sexp]

  type durability =
    { journal_flush : journal_flush
    ; journal_flush_ms : int
    ; snapshot_every_events : int
    ; snapshot_every_ms : int
    }
  [@@deriving compare, equal, sexp]

  type event_retention =
    { completed_stream_ms : int
    ; response_artifact_ms : int
    ; max_events_per_session : int
    }
  [@@deriving compare, equal, sexp]

  type job_limits =
    { daemon_total : int
    ; per_principal : int
    ; per_prompt : int
    ; per_workspace : int
    ; per_session : int
    ; per_kind : int
    ; max_nested_depth : int
    }
  [@@deriving compare, equal, sexp]

  type t =
    { data_dir : string
    ; recovery_capacity : Recovery_capacity_configuration.t option [@sexp.option]
      (** Startup-owned capacity ceiling. Sessions opt in through their own
          durable recovery window. Absence leaves capacity off. *)
    ; recurrence_automation : Recurrence_automation_configuration.t option [@sexp.option]
      (** Explicit restart-bound planning principal/controller grants and optional
          finite no-follow timezone directory. Absence disables automatic due
          publication while metadata and safety controls remain usable. This
          grants no target visibility, child creation or Run admission. *)
    ; recurrence_execution : Recurrence_execution_configuration.t option [@sexp.option]
      (** Explicit restart-bound local controller/target and captured-child execution
          grants, independent of planning. Absence disables the execution host.
          Configuration is DATA; startup binds proofs to actual Factory entries. *)
    ; project_sources : Project_source_configuration.t option [@sexp.option]
    ; authoring_project_access : Authoring_project_access_configuration.t option
          [@sexp.option]
      (** Explicit principal/root read grants and Project target selections.
          Requires configured external roots; no authoring permission follows
          from root presence. Startup binds it to the actual opened source host.
          Like other Server fields, changes require daemon restart: the config
          watcher rejects a changed Server record before publication. *)
    ; authoring_upload_access : Authoring_upload_access_configuration.t option
          [@sexp.option]
      (** Explicit independent upload-write, durable-publication, bundle-read,
          and rebind grants. A configured target is only a comparison after
          actual authentication; it grants no native source read. Changed
          access requires daemon restart through the existing Server snapshot
          guard. *)
    ; developer : Developer_startup_configuration.t option [@sexp.option]
      (** Opt-in finite Developer selection/capacity profile, bound by Daemon to
          the same installed Authoring/source owners and shared Standard cache.
          It does not grant source reads, native effects or provider credentials.
          Conflicts with an embedding-supplied Daemon.options.developer rather
          than silently combining them. Changes require daemon restart. *)
    ; session_helpers : Session_helper_policy.t list [@sexp.list]
      (** Explicit operator grants for optional external helpers. Changes require
          restart. The helpers still require declared shell tools and normal
          execution authorization. *)
    ; authoring_packages : Chat_response.Authoring_package_file.t list [@sexp.list]
      (** Captured host conventions loaded during configuration validation.
          Changes require restart; package presence never enables extensions. *)
    ; authoring_budget : Chat_response.Authoring_validation.context_budget option
          [@sexp.option]
      (** Explicit query/default/preload estimates; changes require restart. *)
    ; configuration_choices : Configuration_choices.t option [@sexp.option]
    ; unix_socket : string
    ; http : http
    ; shutdown_grace_ms : int
    ; max_attachments_per_session : int
    ; subscriber_queue_capacity : int
    ; event_retention : event_retention
    ; durability : durability
    ; job_limits : job_limits
    ; unsafe_allow_unauthenticated_remote_http : bool
    }
  [@@deriving compare, equal, sexp]
end

module Workspace : sig
  type temporary_location =
    | System_tmp
    | Session_dir
  [@@deriving compare, equal, sexp]

  type cleanup =
    | On_session_stop
    | On_session_delete
    | Retain
  [@@deriving compare, equal, sexp]

  type source =
    | Physical of string
    | Temporary of
        { location : temporary_location
        ; cleanup : cleanup
        ; managed_root : string option
        }
  [@@deriving compare, equal, sexp]

  type access =
    | Read_only
    | Shared_write
    | Exclusive
  [@@deriving compare, equal, sexp]

  type overflow =
    | Reject
    | Queue
  [@@deriving compare, equal, sexp]

  type prompt_limit =
    { prompt : string
    ; max_root_agents : int
    ; overflow : overflow
    }
  [@@deriving compare, equal, sexp]

  type t =
    { id : string
    ; source : source
    ; access : access
    ; conflict_domain : string option
    ; prompt_limits : prompt_limit list
    }
  [@@deriving compare, equal, sexp]
end

module Prompt : sig
  type document_originals =
    | Rendered_only
    | Retain
  [@@deriving compare, equal, sexp]

  type t =
    { id : string
    ; path : string
    ; description : string option
    ; allowed_workspaces : string list
    ; permission_profile : string
    ; runtime_policy : string option
    ; tool_contract : Chatml_compilation.Tool_contract.t
      (** Explicit compiler ABI for scripts in this published Prompt revision.
          The config atom is [standard] or [developer_model_spawn]; absence
          defaults to Standard. An unknown atom is a configuration error, never
          a fallback. This is not execution permission or provider selection. *)
    ; document_originals : document_originals
      (** An administrator may select [retain] for private original custody of
          the installed root's actual local captures. Defaults to [rendered_only].
          This setting is not carried by a public prompt definition. *)
    ; enabled : bool
    }
  [@@deriving compare, equal, sexp]
end

module Permission_profile : sig
  type tool_default =
    | Ask
    | Policy
    | Allow
    | Deny
  [@@deriving compare, equal, sexp]

  type approval_fallback =
    | Deny
    | Allow
    | Allow_if_policy
    | Model_reviewer of string
    | External_reviewer of string
  [@@deriving compare, equal, sexp]

  type manifest_authorization =
    | Require_grant
    | Assume_authorized
    | Deny
  [@@deriving compare, equal, sexp]

  type t =
    { id : string
    ; tool_default : tool_default
    ; approval_timeout_ms : int option
    ; approval_fallback : approval_fallback
    ; manifest_authorization : manifest_authorization
    }
  [@@deriving compare, equal, sexp]
end

module Manifest_grant : sig
  type t =
    { id : string
    ; prompt : string
    ; workspaces : string list
    ; manifest_sha256 : string
    ; source_sha256 : string
    ; principals : string list
    }
  [@@deriving compare, equal, sexp]
end

type t =
  { version : int
  ; source_file : string
  ; server : Server.t
  ; workspaces : Workspace.t list
  ; prompts : Prompt.t list
  ; permission_profiles : Permission_profile.t list
  ; manifest_grants : Manifest_grant.t list
  }
[@@deriving compare, equal, sexp]

val current_version : int
val find_workspace : t -> string -> Workspace.t option
val find_prompt : t -> string -> Prompt.t option
val find_permission_profile : t -> string -> Permission_profile.t option
val find_manifest_grant : t -> string -> Manifest_grant.t option
