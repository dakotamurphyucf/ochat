open! Core
module Catalogs = Session_factory_catalogs
module For_testing = Runtime_resource_testing

module Constructor_owner = struct
  type selection =
    | Initial of Agent_session.Run_preparation.t
    | Runtime_construction of Agent_session.Session_actor.Runtime_construction.t

  type t =
    | Ordinary of Agent_session.Run_preparation.t option ref
    | Admitted of Agent_session.Session_actor.Runtime_construction.t option ref
    | Installed_resume of
        { construction : Agent_session.Session_actor.Runtime_construction.t option ref
        ; preparation : Agent_session.Run_preparation.t option ref
        }
    | Shared of (unit -> selection option)

  let current = function
    | Shared current -> current ()
    | Ordinary preparation -> Option.map !preparation ~f:(fun value -> Initial value)
    | Admitted construction | Installed_resume { construction; _ } ->
      Option.map !construction ~f:(fun value -> Runtime_construction value)
  ;;

  let clear = function
    | Shared _ -> () (* Non-owning routing; its lexical bracket clears it. *)
    | Ordinary preparation -> preparation := None
    | Admitted construction -> construction := None
    | Installed_resume { construction; preparation } ->
      construction := None;
      preparation := None
  ;;
end

module Native_constructor_routing = struct
  module Active = struct
    type t =
      { selection : Constructor_owner.selection option
      ; initialization : Agent_session.Session_actor.Initialization_scope.t option
      ; mutable shell : Session.Shell_state.t ref option
      }
  end

  type phase =
    | Idle
    | Active of Active.t

  type t =
    { domain : int
    ; mutable phase : phase
    }

  let create () = { domain = (Stdlib.Domain.self () :> int); phase = Idle }

  let current t =
    match t.phase with
    | Idle -> None
    | Active value -> value.selection
  ;;

  let constructor t = Constructor_owner.Shared (fun () -> current t)

  let initialization_scope t =
    match t.phase with
    | Idle -> None
    | Active value -> value.initialization
  ;;

  let check_domain t =
    if Int.equal t.domain (Stdlib.Domain.self () :> int)
    then Ok ()
    else
      Error
        (Agent_protocol.Error.invalid_request
           "native constructor routing belongs to another domain")
  ;;

  let with_constructor t ~owner ~initialization ~f =
    let open Result.Let_syntax in
    let%bind () = check_domain t in
    let%bind selection =
      match owner with
      | Constructor_owner.Shared _ ->
        Error
          (Agent_protocol.Error.invalid_request
             "native constructor routing requires original ownership")
      | Ordinary preparation ->
        Ok (Option.map !preparation ~f:(fun value -> Constructor_owner.Initial value))
      | Admitted construction | Installed_resume { construction; _ } ->
        Result.of_option
          !construction
          ~error:
            (Agent_protocol.Error.create
               Conflict
               ~message:"native constructor lost its scoped owner"
               ~retryable:true
               ())
        |> Result.map ~f:(fun value ->
          Some (Constructor_owner.Runtime_construction value))
    in
    match t.phase with
    | Active _ ->
      Error
        (Agent_protocol.Error.create
           Conflict
           ~message:"native constructor routing is already selected"
           ~retryable:true
           ())
    | Idle ->
      (* Ordinary None preserves the existing direct Init-scope-only route as
         well as Ready/no-Init. A missing admitted constructor never uses it. *)
      t.phase <- Active { selection; initialization; shell = None };
      Exn.protect ~f ~finally:(fun () -> Eio.Cancel.protect (fun () -> t.phase <- Idle))
  ;;

  let bind_shell t shell =
    let open Result.Let_syntax in
    let%bind () = check_domain t in
    match t.phase with
    | Idle ->
      Error
        (Agent_protocol.Error.create
           Conflict
           ~message:"native constructor shell projection has no selected owner"
           ~retryable:true
           ())
    | Active active ->
      (match active.shell with
       | None ->
         active.shell <- Some shell;
         Ok ()
       | Some actual when phys_equal actual shell -> Ok ()
       | Some _ ->
         Error
           (Agent_protocol.Error.create
              Conflict
              ~message:"native constructor shell projection is already selected"
              ~retryable:true
              ()))
  ;;

  let shell_projection t =
    match t.phase with
    | Idle -> None
    | Active value -> value.shell
  ;;
end

type recovery_purpose =
  | Ordinary_recovery
  | Metadata_target_recovery

type recovery_selection =
  | Explicit_recovery of recovery_purpose
  | Registered_recovery
  | Ordinary_entry_recovery

type generated_lifetime =
  | Owned
  | Independent
[@@deriving equal, sexp_of]

type limits =
  { max_journal_payload : int
  ; max_segment_bytes : int64
  ; max_segment_frames : int
  ; commit_queue_capacity : int
  ; mailbox_capacity : int
  ; snapshot_payload_limit : int
  ; snapshot_every_events : int
  ; snapshot_every_ms : int
  ; moderator_reservation_size : int
  ; history_block_size : int
  ; owner_lease_duration_ms : int
  ; event_replay_capacity : int
  ; max_attachments_per_session : int
  ; subscriber_queue_capacity : int
  ; job_result_inline_bytes : int
  ; job_result_max_bytes : int
  ; job_result_recovery_max_count : int
  ; job_result_recovery_max_bytes : int
  ; delegation_recovery_max_count : int
  ; delegation_recovery_max_bytes : int
  ; delegation_artifact_max_entries : int
  ; delegation_artifact_max_bytes : int
  ; delegation_max_depth : int
  ; managed_submission_max_count : int option
  ; managed_stop_max_count : int option
  ; managed_message_max_bytes : int option
  ; managed_output_page_max_bytes : int
  ; job_result_collection : Agent_store.Job_result_store.Publisher.collection_limits
  ; subscriptions : Agent_session.Staged_subscriptions.limits
  ; schedules : Agent_session.Staged_schedules.limits
  ; notifications : Agent_session.Staged_notifications.limits
  ; ingress : Agent_session.Staged_ingress.limits
  }

type runtime_inference_ports = Graph_tracking.Upstream.t

type inference_policy =
  { capture_inference_target :
      prompt_revision_id:Agent_protocol.Id.Prompt_revision.t
      -> config:Chat_response.Config.t
      -> (Inference.Request.Target.t, Inference_runtime.Preparation_error.t) Result.t
  ; capture_developer_default_target :
      unit -> (Inference.Request.Target.t, Inference_runtime.Preparation_error.t) Result.t
  ; select_inference_profile :
      current:Inference.Request.Target.t
      -> profile:string
      -> (Inference.Request.Target.t, Inference_runtime.Preparation_error.t) Result.t
  ; recapture_inference_target :
      current:Inference.Request.Target.t
      -> prompt_revision_id:Agent_protocol.Id.Prompt_revision.t
      -> config:Chat_response.Config.t
      -> (Inference.Request.Target.t, Inference_runtime.Preparation_error.t) Result.t
  ; migrate_inference_target :
      (Agent_session.Session_state.Spec.t
       -> (Inference.Request.Target.t, Inference_runtime.Preparation_error.t) Result.t)
        option
  ; migrate_model_job_target :
      (Agent_session.Session_state.Spec.t
       -> Agent_protocol.Job.t
       -> (Inference.Request.Target.t, Inference_runtime.Preparation_error.t) Result.t)
        option
  ; approve_inference_target_change :
      current:Inference.Request.Target.t
      -> proposed:Inference.Request.Target.t
      -> (unit, Inference_runtime.Preparation_error.t) Result.t
  ; resolve_inference_context : Inference_runtime.resolver
  ; runtime_inference_ports :
      Agent_session.Session_actor.t
      -> (runtime_inference_ports, Inference_runtime.Preparation_error.t) Result.t
  }

let capture_prompt_inference_target policy revision =
  let module Revision = Agent_session.Prompt_revision in
  policy.capture_inference_target
    ~prompt_revision_id:(Revision.id revision)
    ~config:(Chat_response.Config.of_elements (Revision.elements revision))
;;

type model_job_inference =
  { context : Inference_runtime.Context.t
  ; capture_recipe_target :
      Inference.Request.Target.t -> (unit, Agent_protocol.Error.t) Result.t
  }

module Child_source_policy = struct
  type t =
    { source : Agent_session.Captured_agent_runner.Source.t
    ; runtime_policy_revision : Chatml_source.Digest.t
    }

  let create ~source ~runtime_policy_revision = { source; runtime_policy_revision }

  let bind
        t
        ~tool_contract
        ~active_agent_calls
        ~content_limits
        ~artifact_store
        ~source_lease
    =
    Agent_session.Captured_agent_runner.Source_binding.create
      ~source:t.source
      ~tool_contract
      ~runtime_policy_revision:t.runtime_policy_revision
      ~active_agent_calls
      ~content_limits
      ~artifact_store
      ~source_lease
  ;;
end

type t =
  { sw : Eio.Switch.t
  ; env : Eio_unix.Stdenv.base
  ; store : Agent_store.Session_store.t
  ; registry : Session_registry.t
  ; runtime_source_owner : Agent_session.Runtime_source_owner.t
  ; authored_resources : Authored_resources.t
  ; native_metadata_target :
      Agent_protocol.Id.Session.t
      -> ( Session_registry.entry * Agent_session.Session_state.t
           , Agent_protocol.Error.t )
           result
  ; authored_services :
      Agent_session.Runtime_builder.authored_resources
      -> Agent_session.Native_tool_invocation.borrowed
      -> ( Agent_session.Authored_agent_call.host * Agent_session.Managed_session_service.t
           , Agent_protocol.Invocation.tool_error )
           result
  ; recurrence_service :
      Agent_session.Permission_policy.t
      -> Agent_session.Session_actor.t option ref
      -> Agent_session.Recurrence_service.t
  ; goal_metadata_service :
      Agent_session.Permission_policy.t
      -> Agent_session.Session_actor.t option ref
      -> Agent_session.Goal_native_metadata_service.t
  ; successor_guidance :
      Agent_session.Session_actor.t option ref
      -> Agent_session.Script_tool_calls.successor_guidance
  ; recovery_history_service :
      Agent_session.Session_actor.t option ref
      -> Agent_session.Recovery_history_native_service.t
  ; protected_source_authority : Inference_runtime.Protected_delivery.Lease.Authority.t
  ; recovery_asset_submissions : Recovery_asset_submission.t
  ; mutable recovery_note_delivery : Recovery_note_delivery_service.t option
  ; generated_creation_mutex : Eio.Mutex.t
  ; idempotency_store : Agent_store.Idempotency_store.t
  ; blob_store : Agent_store.Blob_store.t
  ; prompts : Agent_session.Prompt_catalog.t
  ; catalogs : Catalogs.t
  ; quota_manager : Agent_session.Quota_manager.t
  ; job_capacity : Job_capacity.t
  ; tool_dir : string
  ; home : string option
  ; inference_policy : inference_policy
  ; interactive_permission_responder :
      Agent_session.Permission_policy.interactive_responder
  ; context_capacity_host : Agent_session.Session_context_capacity.Host.t
  ; local_recovery_host : Operator_authorization.Local_recovery_host.t option
  ; qualify_chatml_extensions : bool
  ; session_helpers : Agent_session.Session_management_channel.grant list
  ; independent_lifetime_policy : string option
  ; chatml_runtime_policy : Chat_response.Runtime_semantics.policy
  ; authoring_validation_host : Chat_response.Authoring_validation.host option
  ; mutable instruction_sources : Agent_session.Instruction_source_port.t option
  ; script_preparation : Agent_session.Runtime_script_preparation.t option
  ; content_limits : Chatmd_prompt_content.Limits.t option
  ; child_sources : Child_source_policy.t option
  ; recurrence_planning_host : Agent_session.Recurrence_planning_host.t option
  ; generated_creation : Agent_session.Generated_session_request.service
  ; managed_sessions : Agent_session.Managed_session_service.t
  ; managed_output_cursors : Managed_output_cursor.t
  ; durability : Agent_store.Journal_segment.durability
  ; limits : limits
  ; document_limits : Document_schema.Limits.t
  ; recovery_cpu : Agent_session.Session_recovery_cpu.t
  ; journal_document_limits : Document_schema.Limits.t
  }

(* One actual host ceiling feeds native execution, notification disclosure and
   immutable pre-resource preparation. This DATA is never selected by a Job. *)
let execution_request_policy = Chat_response.One_off_request.default_policy

module Legacy_provenance = struct
  type t =
    { version : int
    ; source_id : string
    ; source_path : string
    ; prompt_file : string
    ; local_prompt_copy : string option
    ; vfs_root : string
    ; imported_at : Agent_protocol.Timestamp.t
    ; diagnostics : string list
    }
  [@@deriving sexp]
end

type runtime_source =
  | Authored of Agent_session.Prompt_revision.t
  | Captured_delegation of Agent_session.Captured_recurrence_source.t
  | Generated_artifact of
      { artifact : Agent_store.Prompt_artifact_store.Artifact.t
      ; materialized_tree : Eio.Fs.dir_ty Eio.Path.t
      }

module Catalog_seal = Catalogs.Seal

let seal_catalogs t ~workspaces ~permission_profiles ~manifest_grants ~checkpoint =
  Catalogs.seal t.catalogs ~workspaces ~permission_profiles ~manifest_grants ~checkpoint
;;

let install_catalogs t ~workspaces ~permission_profiles ~manifest_grants =
  Catalogs.install t.catalogs ~workspaces ~permission_profiles ~manifest_grants
;;

module Developer_catalog = struct
  type t = Catalogs.t

  module Admission = struct
    module Error = struct
      type t = Catalogs.Admission.Error.t =
        | Busy
        | Publication_uncertain
        | Foreign_domain
      [@@deriving equal, sexp_of]
    end
  end

  let workspace_definitions = Catalogs.workspace_definitions
  let find_workspace = Catalogs.find_workspace
  let find_profile = Catalogs.find_profile
  let manifest_grants = Catalogs.manifest_grants
  let with_admission = Catalogs.with_admission
end

let developer_catalog t = t.catalogs

let install_instruction_sources t source =
  match t.instruction_sources with
  | Some _ ->
    Error
      (Agent_protocol.Error.invalid_request "instruction source port already installed")
  | None ->
    t.instruction_sources <- Some source;
    Ok ()
;;

let now t =
  Eio.Time.now (Eio.Stdenv.clock t.env)
  |> Time_ns.Span.of_sec
  |> Time_ns.of_span_since_epoch
  |> Agent_protocol.Timestamp.of_time_ns
;;

let protocol_of_store error =
  Agent_protocol.Error.create
    Persistence_error
    ~message:(Sexp.to_string_hum ([%sexp_of: Agent_store.Store_error.t] error))
    ~retryable:false
    ()
;;

let unavailable code message =
  Agent_protocol.Error.create code ~message ~retryable:false ()
;;

let resolve_prompt t = function
  | Agent_protocol.Session.Prompt_ref.Generated _ ->
    Error
      (unavailable
         Permission_denied
         "generated sessions require scoped delegation admission")
  | Agent_protocol.Session.Prompt_ref.Local_path _ ->
    Error (unavailable Prompt_unavailable "daemon sessions require a catalog prompt")
  | Catalog prompt_id ->
    (match Agent_session.Prompt_catalog.find t.prompts prompt_id with
     | None -> Error (unavailable Prompt_not_found "prompt is not in the catalog")
     | Some { availability = Ready revision; definition } ->
       (match Agent_session.Prompt_definition.tool_contract definition with
        | Chatml_compilation.Tool_contract.Standard -> Ok (definition, revision)
        | Chatml_compilation.Tool_contract.Developer_model_spawn ->
          Error
            (unavailable
               Prompt_unavailable
               "developer tool contract is unavailable to conversation sessions"))
     | Some { availability = Disabled; _ } ->
       Error (unavailable Prompt_unavailable "prompt is disabled")
     | Some { availability = Unavailable _; _ } ->
       Error (unavailable Prompt_unavailable "prompt revision is unavailable"))
;;

let resolve_workspace_definition t definition = function
  | Agent_protocol.Session.Workspace_request.Configured workspace_id ->
    let open Result.Let_syntax in
    let%bind workspace =
      Catalogs.find_workspace t.catalogs workspace_id
      |> Result.of_option
           ~error:(unavailable Workspace_not_found "workspace is not in the catalog")
    in
    if Agent_session.Prompt_definition.allows_workspace definition workspace_id
    then Ok workspace
    else Error (unavailable Permission_denied "prompt is not allowed in this workspace")
  | Current | Local_path _ ->
    Error
      (unavailable Workspace_unavailable "daemon sessions require a configured workspace")
;;

let permission_profile t id =
  Catalogs.find_profile t.catalogs id
  |> Result.of_option
       ~error:(unavailable Configuration_invalid "permission profile is unavailable")
;;

let permission_profile_revision t digest =
  Catalogs.find_profile_revision t.catalogs digest
  |> Result.of_option
       ~error:
         (unavailable
            Configuration_invalid
            "the session's pinned permission profile revision is unavailable. Reopen the \
             host with the original authorized permission profile or choose another \
             session.")
;;

let rewrite_session_workspace_path ~final_directory instance =
  Agent_session.Workspace_resolver.published_instance instance ~final_directory
;;

let session_identity principal request session_id now =
  Agent_session.Session_state.Identity.
    { session_id
    ; display_name = request.Agent_protocol.Session.Create_request.spec.display_name
    ; creating_principal = Some principal.Agent_protocol.Principal.id
    ; created_at = now
    ; updated_at = now
    ; labels = request.spec.labels
    ; generation = 0
    ; metadata_revision = 0L
    ; organization = Agent_protocol.Session_organization.Values.empty
    }
;;

let quota_key definition instance =
  Some
    Agent_session.Quota_key.
      { conflict_domain = instance.Agent_session.Workspace_instance.conflict_domain
      ; prompt_id = definition.Agent_session.Prompt_definition.id
      }
;;

let session_spec request definition revision instance profile ~inference_target =
  Agent_session.Session_state.Spec.
    { protocol = request.Agent_protocol.Session.Create_request.spec
    ; prompt_definition_id = Some definition.Agent_session.Prompt_definition.id
    ; delegation = None
    ; root_invocation = Agent_session.Prompt_definition.root_invocation definition
    ; prompt_revision_id = Agent_session.Prompt_revision.id revision
    ; configuration_revision = 0L
    ; inference_target
    ; workspace_instance = instance
    ; permission_profile = profile.Agent_session.Permission_policy.id
    ; permission_profile_digest = profile.revision_digest
    ; runtime_policy = definition.runtime_policy
    ; quota_key = quota_key definition instance
    }
;;

let provisional_state
      principal
      request
      session_id
      now
      definition
      revision
      instance
      profile
      ~inference_target
  =
  Agent_session.Session_state.create
    ~identity:(session_identity principal request session_id now)
    ~spec:(session_spec request definition revision instance profile ~inference_target)
    ~initial_history:[]
;;

let task_state = function
  | Session.Task.Pending -> "pending"
  | In_progress -> "in_progress"
  | Done -> "done"
;;

let task_json (task : Session.Task.t) =
  `Object
    [ "id", `String task.id
    ; "title", `String task.title
    ; "state", `String (task_state task.state)
    ]
;;

let moderator_json legacy =
  if not (List.is_empty legacy.Session.moderator_state.extensions)
  then
    Error
      (unavailable
         Migration_required
         "legacy moderator extensions cannot be imported without a registered codec")
  else (
    match
      legacy.moderator_state.identity_snapshot, legacy.moderator_state.legacy_snapshot
    with
    | Some snapshot, _ -> Ok (Some (Agent_session.Moderator_checkpoint.encode snapshot))
    | None, None -> Ok None
    | None, Some _ ->
      Error
        (unavailable
           Migration_required
           "legacy moderator state lacks an identity-safe checkpoint"))
;;

let imported_state provisional legacy =
  let open Result.Let_syntax in
  let%bind moderator = moderator_json legacy in
  let conversation =
    { provisional.Agent_session.Session_state.conversation with
      canonical_history = Agent_session.History_codec.all_to_protocol legacy.history
    ; initial_prompt_entry_count = 0
    ; next_history_sequence = Int64.of_int legacy.next_history_sequence
    ; reserved_history_through = Int64.of_int legacy.next_history_sequence
    ; tasks = List.map legacy.tasks ~f:task_json
    ; kv_store = legacy.kv_store
    }
  in
  let state = { provisional with conversation; moderator; shell = legacy.shell_state } in
  let%map () = Agent_session.Session_state.validate state in
  state
;;

let metadata = Session_projection.metadata
let index_entry = Session_projection.index_entry

let goal_descendant_profile t =
  Agent_session.Goal_descendants.Profile.create
    ~max_scopes:t.limits.delegation_max_depth
    ~max_roots:16
    ~max_branches:t.limits.delegation_recovery_max_count
    ~max_encoded_bytes:(256 * 1024)
    ~child_max_encoded_bytes:t.limits.delegation_recovery_max_bytes
;;

let initialize_child_accounting t ~goal_origin state =
  let open Result.Let_syntax in
  let%bind state =
    Agent_session.Child_accounting.initialize_new
      state
      ~max_children:t.limits.delegation_recovery_max_count
      ~max_encoded_bytes:t.limits.delegation_recovery_max_bytes
  in
  match goal_origin with
  | None -> Ok state
  | Some origin ->
    let%bind profile = goal_descendant_profile t in
    let session =
      Agent_protocol.Session_ref.create
        ~server_id:(Agent_store.Session_store.server_id t.store)
        ~session_id:state.identity.session_id
    in
    let%map accounting =
      Agent_session.Goal_descendants.create_new
        ~profile
        ~session
        ~origin
        ~ledger:state.inference_ledger
    in
    { state with goal_descendants = Some accounting }
;;

let initialize_layout
      t
      ~principal
      ~request
      ~session_id
      ~now
      ~definition
      ~revision
      ~inference_target
      ~workspace_definition
      ~profile
      ~final_directory
      ~on_state
      ~staging_directory
  =
  let open Result.Let_syntax in
  let instance_id = Agent_protocol.Id.Workspace_instance.create () in
  let%bind instance =
    Agent_session.Workspace_resolver.resolve
      ~env:t.env
      ~instance_id
      ~session_directory:staging_directory
      workspace_definition
  in
  let instance = rewrite_session_workspace_path ~final_directory instance in
  let state =
    provisional_state
      principal
      request
      session_id
      now
      definition
      revision
      instance
      profile
      ~inference_target
  in
  let%bind state =
    initialize_child_accounting
      t
      ~goal_origin:(Some Agent_store.Delegation_goal_origin.unrelated)
      state
    |> Result.map_error ~f:(fun error ->
      Agent_store.Store_error.Corrupt error.Agent_protocol.Error.message)
  in
  on_state state;
  Agent_store.Session_store.Initial_projection.create
    ~metadata:(metadata state)
    ~entry:(index_entry state)
;;

let prompt_directory revision =
  Filename.concat
    (Agent_session.Prompt_revision.materialized_tree revision |> Eio.Path.native_exn)
    (Agent_session.Prompt_revision.root_relative_path revision |> Filename.dirname)
;;

let source_prompt_directory = function
  | Authored revision -> prompt_directory revision
  | Captured_delegation source ->
    prompt_directory (Agent_session.Captured_recurrence_source.revision source)
  | Generated_artifact { artifact; materialized_tree } ->
    Filename.concat
      (Eio.Path.native_exn materialized_tree)
      (Filename.dirname artifact.root_relative_path)
;;

let validate_delegated_target
      (state : Agent_session.Session_state.t)
      (record : Agent_store.Delegation_store.record)
  =
  match record.admission.inference_target with
  | None -> Ok ()
  | Some expected ->
    (match Inference.Selection.view state.spec.inference_target with
     | Captured actual when Inference.Request.Target.equal expected actual -> Ok ()
     | Captured _ | Unresolved ->
       Error
         (unavailable Invalid_state "child inference target differs from its admission"))
;;

let lookup_state_source t (state : Agent_session.Session_state.t) =
  let open Result.Let_syntax in
  match state.spec.protocol.prompt, state.spec.delegation with
  | Generated revision_id, Some reference ->
    let%bind record =
      Agent_store.Delegation_store.resolve
        (Agent_store.Session_store.delegations t.store)
        reference
      |> Result.map_error ~f:protocol_of_store
    in
    let%bind () = validate_delegated_target state record in
    let%bind () =
      if
        Agent_protocol.Id.Session.equal
          state.identity.session_id
          record.admission.child_session_id
        && Agent_protocol.Id.Prompt_revision.equal
             revision_id
             state.spec.prompt_revision_id
        && Agent_protocol.Id.Prompt_revision.equal
             revision_id
             record.admission.revision_id
      then Ok ()
      else
        Error
          (protocol_of_store
             (Agent_store.Store_error.Corrupt
                "delegated state differs from its recorded artifact identity"))
    in
    let%bind artifact_store =
      Agent_store.Prompt_artifact_store.open_existing
        ~env:t.env
        ~root:
          (Agent_store.Data_root.prompt_artifacts_path
             (Agent_store.Session_store.data_root t.store))
      |> Result.map_error ~f:protocol_of_store
    in
    (match record.admission.captured_recurrence with
     | Some _ ->
       let%map source =
         Agent_session.Captured_recurrence_source.restore
           ~artifact_store
           ~content_limits:t.content_limits
           ~record
           ~state
           ~checkpoint:Eio.Fiber.check
       in
       Captured_delegation source
     | None ->
       let%map artifact =
         match record.admission.authored_tool with
         | Some _ ->
           Agent_session.Authored_agent_source.load_recorded_artifact
             ~artifact_store
             ~reservation:record
         | None ->
           Agent_session.Generated_definition.load_artifact
             ~artifact_store
             ~revision_id
             ~manifest_sha256:record.admission.manifest_sha256
           |> Result.map_error ~f:(fun diagnostics ->
             unavailable
               Prompt_unavailable
               (List.map diagnostics ~f:Chatmd_shell_spec.Diagnostic.to_string
                |> String.concat ~sep:"\n"))
       in
       Generated_artifact
         { artifact
         ; materialized_tree =
             Agent_store.Prompt_artifact_store.materialized_tree
               artifact_store
               revision_id
         })
  | _ ->
    (match state.spec.prompt_definition_id with
     | None ->
       Error (unavailable Prompt_unavailable "session has no catalog prompt identity")
     | Some definition_id ->
       Agent_session.Prompt_catalog.restore_revision
         t.prompts
         ~definition_id
         ~revision_id:state.spec.prompt_revision_id
       |> Result.map ~f:(fun revision -> Authored revision)
       |> Result.map_error ~f:(fun diagnostics ->
         unavailable
           Prompt_unavailable
           (List.map diagnostics ~f:(fun value -> value.message)
            |> String.concat ~sep:"\n")))
;;

let restore_state_source t state =
  let open Result.Let_syntax in
  let%bind () = Agent_session.Session_state.validate state in
  lookup_state_source t state
;;

let restore_state_profile t (state : Agent_session.Session_state.t) =
  permission_profile_revision t state.spec.permission_profile_digest
;;

(* Proof choice is structural, before any validation Error. A genuine State
   lifecycle proof stays usable during native construction. A moderated policy
   with no lifecycle pointer, even with an installed Run source, needs the
   existing SAME physical Cell Source; invalid present pointers stay State. *)
module Native_current_source = struct
  type t =
    | State
    | Installed of
        { observed : Runtime_owner.Native_source.t
        ; profile : Agent_session.Permission_policy.t
        ; window : Native_resource_authority.Source_window.t
        ; current : Agent_session.Session_state.t
        }

  let source = function
    | State -> None
    | Installed { observed; _ } -> Some (Runtime_owner.Native_source.source observed)
  ;;

  let state t ~expected =
    match t with
    | State -> expected
    | Installed { current; _ } -> current
  ;;

  let changed () =
    unavailable Conflict "native source proof kind changed during validation"
  ;;

  let check t ~expected =
    match t, Native_resource_authority.requires_installed_source expected with
    | State, false -> Ok ()
    | Installed { observed; profile; window; _ }, true ->
      let open Result.Let_syntax in
      let%bind () = Native_resource_authority.Source_window.check window ~expected in
      Runtime_owner.Native_source.check observed ~profile ~expected
    | State, true | Installed _, false -> Error (changed ())
  ;;

  let refresh t ~expected =
    let open Result.Let_syntax in
    let%bind () = check t ~expected in
    match t with
    | State -> Ok expected
    | Installed { observed; _ } ->
      let%bind current = Runtime_owner.Native_source.state observed in
      let%bind () = check t ~expected:current in
      let%map () = check t ~expected in
      current
  ;;

  let capture factory ~runtime ~handle expected =
    if not (Native_resource_authority.requires_installed_source expected)
    then Ok State
    else
      let open Result.Let_syntax in
      let%bind handle =
        Result.of_option
          handle
          ~error:
            (unavailable Permission_denied "installed native Source has no actual Handle")
      in
      let%bind profile = restore_state_profile factory expected in
      let%bind observed =
        Runtime_owner.observe_native_source runtime ~handle ~profile ~expected
      in
      match observed with
      | Some observed ->
        let%bind window =
          Native_resource_authority.Source_window.capture
            ~source:(Runtime_owner.Native_source.source observed)
            expected
        in
        let result = Installed { observed; profile; window; current = expected } in
        let%map current = refresh result ~expected in
        Installed { observed; profile; window; current }
      | None ->
        (* Empty is genuine absence, never authority. Preserve the original
           unavailable identity result; do not construct or activate evidence. *)
        (match Native_resource_authority.moderation_source expected with
         | Error error -> Error error
         | Ok _ ->
           Error (unavailable Permission_denied "installed native Source is required"))
  ;;

  let moderation t ~expected =
    let open Result.Let_syntax in
    let%bind () = check t ~expected in
    Native_resource_authority.moderation_source ?installed_source:(source t) expected
  ;;

  let fingerprint t ~expected =
    let open Result.Let_syntax in
    let%bind () = check t ~expected in
    Native_resource_authority.current_fingerprint ?installed_source:(source t) expected
  ;;
end

let native_current_source t (state : Agent_session.Session_state.t) =
  if not (Native_resource_authority.requires_installed_source state)
  then Ok Native_current_source.State
  else
    let open Result.Let_syntax in
    let%bind parent =
      Session_registry.find t.registry state.identity.session_id
      |> Result.of_option
           ~error:(unavailable Permission_denied "native source parent is not registered")
    in
    Native_current_source.capture
      t
      ~runtime:parent.runtime
      ~handle:parent.store_handle
      state
;;

let parent_moderation_source_for_state (state : Agent_session.Session_state.t) ~read =
  match state.moderator, state.lifecycle.desired with
  | None, _ -> Ok None
  | Some _, Running -> read ()
  | Some _, Stopped ->
    Error
      (unavailable
         Permission_denied
         "delegation.owner_mediation_unavailable: stopped parent policy cannot be \
          activated for a child")
;;

let parent_moderation_source t session_id =
  match Session_registry.find t.registry session_id with
  | Some parent ->
    let open Result.Let_syntax in
    let%bind state = Agent_session.Session_actor.state parent.actor in
    (match state.moderator, state.lifecycle.desired with
     | None, _ -> Ok None
     | Some _, Running -> Runtime_owner.moderation_source parent.runtime
     | Some _, Stopped -> Runtime_owner.retained_moderation_source parent.runtime)
  | None ->
    Error
      (unavailable
         Permission_denied
         "delegation.parent_missing: parent runtime is unavailable")
;;

let independent_authorization_digest t =
  Option.bind t.independent_lifetime_policy ~f:(fun revision ->
    match String.is_empty (String.strip revision) || String.length revision > 1024 with
    | true -> None
    | false ->
      Some
        (Chatmd_shell_spec.Source_ref.digest
           ([%sexp ("ochat.independent-lifetime.v1" : string), (revision : string)]
            |> Sexp.to_string_mach)))
;;

let authorize_independent t (record : Agent_store.Delegation_store.record) =
  match record.admission.lifetime with
  | Owned | Invocation_owned _ -> Ok ()
  | Independent { authorization_sha256 } ->
    (match t.qualify_chatml_extensions, independent_authorization_digest t with
     | true, Some current when String.equal current authorization_sha256 -> Ok ()
     | _ ->
       Error
         (unavailable
            Permission_denied
            "delegation.lifetime_denied: independent lifetime is not authorized by \
             current host policy"))
;;

let requested_lifetime t = function
  | Owned -> Ok Agent_store.Delegation_store.Admission.Owned
  | Independent ->
    (match t.qualify_chatml_extensions, independent_authorization_digest t with
     | true, Some authorization_sha256 ->
       Ok (Agent_store.Delegation_store.Admission.Independent { authorization_sha256 })
     | _ ->
       Error
         (unavailable
            Permission_denied
            "delegation.lifetime_denied: independent lifetime requires explicit host \
             authorization"))
;;

let native_current_moderation t record ~expected =
  let open Result.Let_syntax in
  let%bind source = native_current_source t expected in
  let current = Native_current_source.state source ~expected in
  let%bind () =
    Agent_session.Delegation_authority.check_invocation_owner record current
  in
  Native_current_source.moderation source ~expected:current
;;

let parent_authority_fingerprint t (state : Agent_session.Session_state.t) =
  let open Result.Let_syntax in
  let%bind moderator = parent_moderation_source t state.identity.session_id in
  Agent_session.Delegation_authority.fingerprint ?moderator state
;;

let generated_parent_record t (state : Agent_session.Session_state.t) =
  let open Result.Let_syntax in
  let missing_host () =
    Error
      (unavailable
         Invalid_state
         "delegation.runtime_unavailable: a qualified live parent runtime host is \
          required")
  in
  match t.qualify_chatml_extensions, state.spec.delegation with
  | true, Some reference ->
    let%bind record =
      Agent_store.Delegation_store.resolve
        (Agent_store.Session_store.delegations t.store)
        reference
      |> Result.map_error ~f:protocol_of_store
    in
    let%bind () =
      match record.stage with
      | Linked -> Ok ()
      | Reserved | Artifact_installed | Child_installed ->
        Error
          (unavailable
             Permission_denied
             "delegation.not_linked: child management relationship is not committed")
    in
    (match Session_registry.find t.registry record.key.parent_session_id with
     | None -> missing_host ()
     | Some parent -> Ok (parent, record))
  | _ -> missing_host ()
;;

let check_generated_parent_authority
      t
      ~check_stop_epoch
      ~(state : Agent_session.Session_state.t)
      ~(record : Agent_store.Delegation_store.record)
      ~(current : Agent_session.Session_state.t)
      ~fingerprint
  =
  let open Result.Let_syntax in
  let%bind () = authorize_independent t record in
  match
    ( current.lifecycle.desired
    , current.lifecycle.observed
    , current.halted
    , current.failure
    , record.revocation
    , record.admission.lifetime )
  with
  | ( Running
    , (Idle | Running_turn _ | Waiting_for_permission _)
    , false
    , None
    , None
    , (Owned | Invocation_owned _) )
    when String.equal fingerprint record.admission.authority_sha256
         && ((not check_stop_epoch)
             || Int64.equal
                  current.stop_epoch
                  (Option.value
                     state.parent_stop_epoch
                     ~default:
                       (Option.value record.admission.parent_stop_epoch ~default:0L))) ->
    Ok ()
  | _, _, _, _, None, Independent _
    when String.equal fingerprint record.admission.authority_sha256 -> Ok ()
  | _ ->
    Error
      (unavailable
         Permission_denied
         "delegation.parent_authority: parent authority or lifetime does not permit \
          execution")
;;

let check_loaded_generated_parent
      ~check_stop_epoch
      ~fingerprint
      t
      state
      ~(parent : Session_registry.entry)
      ~record
  =
  let open Result.Let_syntax in
  let%bind current = Agent_session.Session_actor.state parent.actor in
  let%bind () =
    Agent_session.Delegation_authority.check_invocation_owner record current
  in
  let%bind fingerprint = fingerprint current in
  check_generated_parent_authority
    t
    ~check_stop_epoch
    ~state
    ~record
    ~current
    ~fingerprint
;;

let generated_parent_with_fingerprint ?(check_stop_epoch = true) ~fingerprint t state =
  let open Result.Let_syntax in
  let%bind parent, record = generated_parent_record t state in
  let%map () =
    check_loaded_generated_parent ~check_stop_epoch ~fingerprint t state ~parent ~record
  in
  parent, record
;;

let generated_parent ?check_stop_epoch t state =
  generated_parent_with_fingerprint
    ?check_stop_epoch
    ~fingerprint:(parent_authority_fingerprint t)
    t
    state
;;

let generated_parent_native t state =
  let open Result.Let_syntax in
  let%bind parent, record = generated_parent_record t state in
  let%bind expected = Agent_session.Session_actor.state parent.actor in
  let%bind () =
    Agent_session.Delegation_authority.check_invocation_owner record expected
  in
  let%bind source =
    Native_current_source.capture
      t
      ~runtime:parent.runtime
      ~handle:parent.store_handle
      expected
  in
  let current = Native_current_source.state source ~expected in
  (* Only the SAME actual record's one-off invocation is relevant after the new
     installed capture wait. Unrelated invocation completion is factual progress. *)
  let%bind () =
    Agent_session.Delegation_authority.check_invocation_owner record current
  in
  let%bind fingerprint = Native_current_source.fingerprint source ~expected:current in
  let%map () =
    check_generated_parent_authority
      t
      ~check_stop_epoch:true
      ~state
      ~record
      ~current
      ~fingerprint
  in
  parent, record
;;

let check_source_for_execution t state = function
  | Authored _ -> Ok ()
  | Captured_delegation _ ->
    Error
      (unavailable
         Invalid_state
         "captured recurrence child requires reciprocal occurrence Run admission")
  | Generated_artifact _ -> Result.map (generated_parent_native t state) ~f:ignore
;;

let legacy_checkpoint_activation_blocked (state : Agent_session.Session_state.t)
  = function
  | Generated_artifact _ | Captured_delegation _ -> Ok None
  | Authored revision ->
    Agent_session.Legacy_moderator_checkpoint.classify
      revision
      ~checkpoint:state.moderator
      ~poll:Eio.Fiber.check
    |> Result.map ~f:(function
      | No_migration -> None
      | Rebuild_required ->
        Some
          (unavailable
             Migration_required
             "historical moderator identity requires Stop and an explicit Pinned rebuild"))
;;

type parent_stop_recovery =
  { reference : Agent_store.Delegation_store.Reference.t
  ; epoch : int64
  ; stop : bool
  }

type parent_recovery_policy =
  | Loaded_only
  | Retained_unselected of Recovery_parent.t

let parent_stop_recovery t ~policy (state : Agent_session.Session_state.t) =
  let module D = Agent_store.Delegation_store in
  let open Result.Let_syntax in
  match state.spec.delegation with
  | None -> Ok None
  | Some reference ->
    let%bind record =
      D.resolve (Agent_store.Session_store.delegations t.store) reference
      |> Result.map_error ~f:protocol_of_store
    in
    (match record.admission.lifetime with
     | Independent _ -> Ok None
     | Owned | Invocation_owned _ ->
       let previous =
         Option.value
           state.parent_stop_epoch
           ~default:(Option.value record.admission.parent_stop_epoch ~default:0L)
       in
       let%bind parent =
         match Session_registry.find t.registry record.key.parent_session_id with
         | None -> Ok None
         | Some entry ->
           Agent_session.Session_actor.state entry.actor |> Result.map ~f:Option.some
       in
       let epoch =
         Option.value_map parent ~default:previous ~f:(fun parent -> parent.stop_epoch)
       in
       let%bind () =
         match Int64.(epoch < previous) with
         | false -> Ok ()
         | true ->
           Error
             (protocol_of_store
                (Agent_store.Store_error.Corrupt
                   "parent stop counter moved backwards during child recovery"))
       in
       let%bind stop =
         match parent, policy with
         | None, Retained_unselected retained ->
           let%map disposition =
             Recovery_parent.inspect retained ~reference ~expected_stop_epoch:previous
           in
           (match disposition with
            | Retired -> true
            | Retained _ -> false)
         | Some _, (Loaded_only | Retained_unselected _) | None, Loaded_only ->
           Ok
             (Option.is_some record.revocation
              || Int64.(epoch > previous)
              || Option.value_map parent ~default:true ~f:(fun parent ->
                Agent_protocol.Session.equal_desired_state
                  parent.lifecycle.desired
                  Stopped
                || parent.halted
                || Option.is_some parent.failure
                || Result.is_error
                     (Agent_session.Delegation_authority.check_invocation_owner
                        record
                        parent)))
       in
       Ok (Some { reference; epoch; stop }))
;;

let runtime_paths t handle source (state : Agent_session.Session_state.t) =
  match t.home with
  | None ->
    Error
      (Agent_protocol.Error.create
         Invalid_state
         ~message:"native runtime qualification requires an explicit host home"
         ~retryable:false
         ())
  | Some home ->
    Agent_session.Runtime_paths.create
      ~env:t.env
      ~tool_dir:t.tool_dir
      ~workspace:
        state.Agent_session.Session_state.spec.workspace_instance.canonical_root
          .native_path
      ~prompt_dir:(source_prompt_directory source)
      ~session_dir:(Agent_store.Session_store.Handle.directory handle)
      ~cache_dir:(Agent_store.Session_store.Handle.cache_directory handle)
      ~home
    |> Result.map_error ~f:protocol_of_store
;;

let shell_permission_choices scopes =
  let choices =
    List.map scopes ~f:(function
      | Chatmd_shell_spec.Shell_spec.Once -> Agent_protocol.Permission.Approve_once
      | Exact_session -> Approve_session
      | Prefix_session -> Approve_prefix
      | Durable_exact -> Durable_exact)
  in
  List.dedup_and_sort
    (Agent_protocol.Permission.Deny :: choices)
    ~compare:Agent_protocol.Permission.compare_choice
;;

let permission_fallback profile choices =
  match profile.Agent_session.Permission_policy.fallback with
  | Fallback_allow
    when List.mem
           choices
           Agent_protocol.Permission.Approve_once
           ~equal:Agent_protocol.Permission.equal_choice ->
    Agent_protocol.Permission.Approve_once
  | Fallback_allow | Fallback_deny | Fallback_allow_if_policy | Fallback_reviewer _ ->
    Deny
;;

let permission_is_expired now (permission : Agent_protocol.Permission.t) =
  Agent_protocol.Permission.equal_state permission.state Pending
  && Option.value_map permission.expires_at ~default:false ~f:(fun expires_at ->
    Agent_protocol.Timestamp.compare expires_at now <= 0)
;;

let shell_permission_expiry t profile =
  Option.map profile.Agent_session.Permission_policy.approval_timeout_ms ~f:(fun value ->
    now t
    |> Agent_protocol.Timestamp.to_time_ns
    |> Fn.flip Time_ns.add (Time_ns.Span.of_ms (Float.of_int value))
    |> Agent_protocol.Timestamp.of_time_ns)
;;

let shell_permission_timeout profile =
  Option.map profile.Agent_session.Permission_policy.approval_timeout_ms ~f:(fun value ->
    Float.of_int value /. 1_000.)
;;

let interactive_responder_available t state =
  Agent_session.Permission_policy.has_interactive_responder
    t.interactive_permission_responder
    ~has_writable_attachment:(fun () ->
      Agent_session.Writer_attachment.any state ~now:(fun () -> now t))
;;

let shell_broker_response (request : Shell_runtime.Approval_broker.ui_request) resolution =
  match resolution.Agent_protocol.Permission.choice with
  | Approve_once -> Shell_runtime.Approval_broker.Approve_once
  | Approve_session -> Approve_exact_session
  | Approve_prefix -> Approve_prefix_session request.request.identity.argv
  | Durable_exact -> Approve_durable_exact
  | Deny ->
    Deny (Option.value resolution.reason ~default:"shell command approval was denied")
;;

let shell_permission_owner (state : Agent_session.Session_state.t) =
  match Agent_session.Native_tool_invocation.current_scope () with
  | Active invocation
    when Agent_protocol.Id.Session.equal
           invocation.context.session_id
           state.identity.session_id
         && invocation.context.generation = state.identity.generation ->
    Ok (Agent_protocol.Permission.Invocation invocation.context.id)
  | Active _ | Expired ->
    Error (unavailable Invalid_state "shell invocation scope is stale or foreign")
  | Unbound ->
    state.active_operation
    |> Result.of_option
         ~error:(unavailable Invalid_state "shell permission has no executing owner")
    |> Result.map ~f:(fun operation -> Agent_protocol.Permission.Operation operation.id)
;;

let resolve_shell_permission t profile actor request ~review_on_timeout =
  let open Result.Let_syntax in
  let%bind state = Agent_session.Session_actor.state actor in
  let choices = shell_permission_choices request.Shell_runtime.Approval_broker.scopes in
  let fallback = permission_fallback profile choices in
  if not (interactive_responder_available t state)
  then
    Ok
      (match fallback with
       | Approve_once -> Shell_runtime.Approval_broker.Approve_once
       | Deny -> Deny "no shell permission responder is available"
       | Approve_session | Approve_prefix | Durable_exact -> assert false)
  else (
    let%bind owner = shell_permission_owner state in
    let permission =
      Agent_protocol.Permission.
        { id = Agent_protocol.Id.Permission.create ()
        ; session_id = state.identity.session_id
        ; generation = state.identity.generation
        ; owner
        ; call_id = request.request.context.request_id
        ; tool_name = "shell:" ^ request.runtime_id
        ; runtime_identity = Some request.request.identity.command_hash
        ; invocation_display = request.request.display_command
        ; rationale = request.request.rationale
        ; effects = Shell_access.Effect.to_strings request.request.context.effects
        ; choices
        ; created_at = now t
        ; expires_at = shell_permission_expiry t profile
        ; state = Pending
        ; resolution = None
        }
    in
    (match profile.Agent_session.Permission_policy.fallback with
     | Fallback_reviewer _ ->
       Agent_session.Session_actor.request_permission_with_review_fallback
         actor
         ~permission
         ~timeout_seconds:(shell_permission_timeout profile)
         ~fallback
         ~review_on_timeout
     | Fallback_allow | Fallback_deny | Fallback_allow_if_policy ->
       Agent_session.Session_actor.request_permission
         actor
         ~permission
         ~timeout_seconds:(shell_permission_timeout profile)
         ~fallback)
    |> Result.map ~f:(shell_broker_response request))
;;

let interactive_shell_provider t profile actor_ref ~review_timeout =
  let broker_ref = ref None in
  let broker =
    Shell_runtime.Approval_broker.create
      ~on_pending:(fun request ->
        Eio.Fiber.fork ~sw:t.sw (fun () ->
          let response =
            match !actor_ref with
            | None -> Shell_runtime.Approval_broker.Deny "session actor is unavailable"
            | Some actor ->
              (match
                 resolve_shell_permission
                   t
                   profile
                   actor
                   request
                   ~review_on_timeout:(review_timeout request)
               with
               | Ok response -> response
               | Error error -> Deny error.message)
          in
          Option.iter !broker_ref ~f:(fun broker ->
            ignore
              (Shell_runtime.Approval_broker.respond broker ~id:request.id response
               : (unit, Shell_runtime.Approval_broker.error) result))))
      ()
  in
  broker_ref := Some broker;
  Shell_runtime.Approval_broker.Callback broker
;;

let shell_policy_invocation request =
  Agent_session.Permission_policy.
    { tool_name = "shell:" ^ request.Shell_runtime.Approval_broker.runtime_id
    ; identity_digest = request.request.identity.command_hash
    ; invocation_display = request.request.display_command
    ; effects = Shell_access.Effect.to_strings request.request.context.effects
    }
;;

let shell_user_id state =
  Option.map state.Agent_session.Session_state.identity.creating_principal ~f:(fun id ->
    Agent_protocol.Id.Principal.to_string id)
;;

let shell_store_error (error : Agent_protocol.Error.t) =
  Shell_runtime.Approval_store.
    { code = "shell.actor_store_failed"; message = error.message }
;;

let shell_approval_store
      ?(run_preparation = Constructor_owner.Ordinary (ref None))
      state
      actor_ref
      shell_state
  =
  let load () =
    match !actor_ref with
    | None -> Ok !shell_state.Session.Shell_state.approval_grants
    | Some actor ->
      Agent_session.Session_actor.shell_approval_grants actor
      |> Result.map_error ~f:shell_store_error
  in
  let commit approval_grants =
    match !actor_ref with
    | None ->
      shell_state := { !shell_state with approval_grants };
      Ok ()
    | Some actor ->
      (match Constructor_owner.current run_preparation with
       | None ->
         Agent_session.Session_actor.replace_shell_approval_grants actor approval_grants
       | Some (Constructor_owner.Initial preparation) ->
         Agent_session.Session_actor.Constructor_mutations.replace_shell_approval_grants
           actor
           ~preparation
           approval_grants
       | Some (Runtime_construction construction) ->
         Agent_session.Session_actor.Runtime_constructor_mutations
         .replace_shell_approval_grants
           actor
           ~construction
           approval_grants)
      |> Result.map_error ~f:shell_store_error
  in
  Shell_runtime.Approval_store.create
    ~load
    ~commit
    ~bindings:
      Shell_runtime.Approval_store.{ user_id = shell_user_id state; host_id = None }
  |> Shell_runtime.Approval_store.executor_store
;;

let manifest_store_error (error : Agent_protocol.Error.t) =
  Shell_runtime.Manifest_grant_store.
    { code = "shell.manifest_actor_store_failed"; message = error.message }
;;

let manifest_source revision =
  let artifact = Agent_session.Prompt_revision.artifact revision in
  let canonical_source_root =
    Option.value_map
      artifact.canonical_source
      ~default:(prompt_directory revision)
      ~f:Filename.dirname
  in
  Shell_runtime.Manifest_grant_store.
    { canonical_source_root
    ; source_sha256 = artifact.root_sha256
    ; repository_identity = None
    }
;;

let manifest_now_ns t () =
  now t
  |> Agent_protocol.Timestamp.to_time_ns
  |> Time_ns.to_int63_ns_since_epoch
  |> Int63.to_int64
;;

let operator_manifest_authorizer
      t
      ~manifest_sha256
      revision
      (state : Agent_session.Session_state.t)
  =
  let artifact = Agent_session.Prompt_revision.artifact revision in
  fun request ->
    let open Shell_runtime.Manifest_authorizer in
    match
      ( state.Agent_session.Session_state.spec.prompt_definition_id
      , state.spec.workspace_instance.definition_id
      , state.identity.creating_principal
      , manifest_sha256 )
    with
    | ( Some prompt_definition_id
      , Some workspace_definition_id
      , Some principal_id
      , Some hash )
      when String.equal hash (Chatmd_shell_spec.Manifest.resource_sha256 request.manifest)
      ->
      let grants = Catalogs.manifest_grants t.catalogs in
      if
        List.exists grants ~f:(fun grant ->
          Operator_manifest_grant.authorizes
            grant
            ~prompt_definition_id
            ~workspace_definition_id
            ~principal_id
            ~source_sha256:artifact.root_sha256
            ~manifest_sha256:request.manifest.sha256)
      then Authorize_once
      else Reject "no operator grant authorizes this exact shell manifest"
    | Some _, Some _, Some _, Some _ ->
      Reject "compiled shell manifest does not match the prompt artifact"
    | _ -> Reject "shell manifest cannot be bound to a complete session identity"
;;

let manifest_authorizer
      ?manifest_sha256
      ?(run_preparation = Constructor_owner.Ordinary (ref None))
      t
      profile
      revision
      state
      actor_ref
      shell_state
  =
  let load () =
    match !actor_ref with
    | None -> Ok !shell_state.Session.Shell_state.manifest_grants
    | Some actor ->
      Agent_session.Session_actor.shell_manifest_grants actor
      |> Result.map_error ~f:manifest_store_error
  in
  let remember grant =
    match !actor_ref with
    | None ->
      shell_state
      := { !shell_state with manifest_grants = grant :: !shell_state.manifest_grants };
      Ok ()
    | Some actor ->
      (match Constructor_owner.current run_preparation with
       | None -> Agent_session.Session_actor.add_shell_manifest_grant actor grant
       | Some (Constructor_owner.Initial preparation) ->
         Agent_session.Session_actor.Constructor_mutations.add_shell_manifest_grant
           actor
           ~preparation
           grant
       | Some (Runtime_construction construction) ->
         Agent_session.Session_actor.Runtime_constructor_mutations
         .add_shell_manifest_grant
           actor
           ~construction
           grant)
      |> Result.map_error ~f:manifest_store_error
  in
  let fallback =
    match profile.Agent_session.Permission_policy.manifest_authorization with
    | Require_grant ->
      let manifest_sha256 =
        match manifest_sha256 with
        | Some hash -> Some hash
        | None -> (Agent_session.Prompt_revision.artifact revision).shell_manifest_sha256
      in
      operator_manifest_authorizer t ~manifest_sha256 revision state
    | Deny_manifest -> Shell_runtime.Manifest_authorizer.deny
    | Assume_authorized -> Shell_runtime.Manifest_authorizer.assume_authorized
  in
  Shell_runtime.Manifest_grant_store.authorizer
    ~load
    ~remember
    ~now_ns:(manifest_now_ns t)
    ~session_id:
      (Agent_protocol.Id.Session.to_string
         state.Agent_session.Session_state.identity.session_id)
    ~source:(manifest_source revision)
    ~bindings:
      Shell_runtime.Manifest_grant_store.{ user_id = shell_user_id state; host_id = None }
    ~fallback
;;

type pending_schedule_operation =
  | Add of Agent_protocol.Schedule.t
  | Cancel of Agent_protocol.Id.Schedule.t

let add_bound_schedule actor_ref pending ~run_preparation schedule =
  match !actor_ref with
  | Some actor ->
    (match Constructor_owner.current run_preparation with
     | None -> Agent_session.Session_actor.add_schedule actor schedule
     | Some (Constructor_owner.Initial preparation) ->
       Agent_session.Session_actor.add_run_constructor_schedule
         actor
         ~preparation
         schedule
     | Some (Runtime_construction construction) ->
       Agent_session.Session_actor.Runtime_constructor_mutations.add_schedule
         actor
         ~construction
         schedule)
    |> Result.map ~f:(fun schedule ->
      Agent_protocol.Id.Schedule.to_string schedule.Agent_protocol.Schedule.id)
    |> Result.map_error ~f:(fun error -> error.message)
  | None ->
    pending := !pending @ [ Add schedule ];
    Ok (Agent_protocol.Id.Schedule.to_string schedule.id)
;;

let schedule_services t state actor_ref pending ~run_preparation =
  let session_id = state.Agent_session.Session_state.identity.session_id in
  let generation = state.identity.generation in
  let after_ms ~delay_ms ~payload =
    let open Result.Let_syntax in
    if delay_ms < 0
    then Error "schedule delay must be nonnegative"
    else (
      let created_at = now t in
      let%bind next_due_at =
        Agent_protocol.Timestamp.add_ms created_at delay_ms
        |> Result.map_error ~f:(fun error -> error.message)
      in
      let schedule =
        Agent_protocol.Schedule.
          { id = Agent_protocol.Id.Schedule.create ()
          ; session_id
          ; generation
          ; payload
          ; created_at
          ; next_due_at
          ; misfire = Deliver_once_immediately
          ; status = Scheduled
          ; delivery_count = 0
          ; last_delivery_at = None
          ; inference_provenance = None
          ; delivery_cancellation = None
          ; ownership = None
          }
      in
      add_bound_schedule actor_ref pending ~run_preparation schedule)
  in
  let cancel ~id =
    let open Result.Let_syntax in
    let%bind schedule_id =
      Agent_protocol.Id.Schedule.of_string id
      |> Result.map_error ~f:(fun error -> error.message)
    in
    match !actor_ref with
    | Some actor ->
      (match Constructor_owner.current run_preparation with
       | None -> Agent_session.Session_actor.cancel_schedule_internal actor ~schedule_id
       | Some (Constructor_owner.Initial preparation) ->
         Agent_session.Session_actor.cancel_run_constructor_schedule
           actor
           ~preparation
           ~schedule_id
       | Some (Runtime_construction construction) ->
         Agent_session.Session_actor.Runtime_constructor_mutations.cancel_schedule
           actor
           ~construction
           ~schedule_id)
      |> Result.map ~f:(fun _ -> ())
      |> Result.map_error ~f:(fun error -> error.message)
    | None ->
      pending := !pending @ [ Cancel schedule_id ];
      Ok ()
  in
  Agent_session.Runtime_builder.{ after_ms; cancel }
;;

let flush_pending_schedules ?run_preparation actor operations =
  let apply = function
    | Add schedule ->
      (match run_preparation with
       | None -> Agent_session.Session_actor.add_schedule actor schedule
       | Some (Constructor_owner.Initial preparation) ->
         Agent_session.Session_actor.add_run_constructor_schedule
           actor
           ~preparation
           schedule
       | Some (Runtime_construction construction) ->
         Agent_session.Session_actor.Runtime_constructor_mutations.add_schedule
           actor
           ~construction
           schedule)
      |> Result.map ~f:(fun _ -> ())
    | Cancel schedule_id ->
      (match run_preparation with
       | None -> Agent_session.Session_actor.cancel_schedule_internal actor ~schedule_id
       | Some (Constructor_owner.Initial preparation) ->
         Agent_session.Session_actor.cancel_run_constructor_schedule
           actor
           ~preparation
           ~schedule_id
       | Some (Runtime_construction construction) ->
         Agent_session.Session_actor.Runtime_constructor_mutations.cancel_schedule
           actor
           ~construction
           ~schedule_id)
      |> Result.map ~f:(fun _ -> ())
  in
  List.fold_result operations ~init:() ~f:(fun () operation -> apply operation)
;;

let model_job_payload ~recipe ~payload =
  `Object [ "recipe", `String recipe; "payload", payload ]
;;

let model_job t state ~recipe ~payload ~delivery =
  Agent_protocol.Job.
    { id = Agent_protocol.Id.Job.create ()
    ; session_id = state.Agent_session.Session_state.identity.session_id
    ; generation = state.identity.generation
    ; kind = Model_call
    ; payload = model_job_payload ~recipe ~payload
    ; status = Queued
    ; retry_policy = Never
    ; attempt = 0
    ; created_at = now t
    ; started_at = None
    ; next_run_at = None
    ; completed_at = None
    ; result = None
    ; delivery
    ; launch = None
    ; inference_origin = None
    ; progress = None
    }
;;

let review_permission t actor_ref profile invocation =
  match !actor_ref with
  | None ->
    Error
      Agent_session.Permission_reviewer.Error.
        { code = "reviewer.unavailable"; message = "session actor is unavailable" }
  | Some actor -> Permission_review_service.review ~now:(now t) ~actor ~profile invocation
;;

let expire_permissions t actor profile ~now =
  match Agent_session.Session_actor.state actor with
  | Error _ -> ()
  | Ok state ->
    List.filter state.permissions ~f:(permission_is_expired now)
    |> List.iter ~f:(fun permission ->
      ignore
        (Permission_review_service.resolve_timeout ~now ~actor ~profile permission
         : (Agent_protocol.Permission.t, Agent_protocol.Error.t) result))
;;

let shell_review_permission t actor_ref profile request =
  match !actor_ref with
  | None -> Error "session actor is unavailable"
  | Some actor ->
    let open Result.Let_syntax in
    let%bind current =
      Agent_session.Session_actor.state actor
      |> Result.map_error ~f:(fun error -> error.message)
    in
    let%bind owner =
      shell_permission_owner current
      |> Result.map_error ~f:(fun error -> error.Agent_protocol.Error.message)
    in
    let invocation = shell_policy_invocation request in
    let permission =
      Agent_protocol.Permission.
        { id = Agent_protocol.Id.Permission.create ()
        ; session_id = current.identity.session_id
        ; generation = current.identity.generation
        ; owner
        ; call_id = request.request.context.request_id
        ; tool_name = invocation.tool_name
        ; runtime_identity = Some invocation.identity_digest
        ; invocation_display = invocation.invocation_display
        ; rationale = request.request.rationale
        ; effects = invocation.effects
        ; choices = [ Approve_once; Deny ]
        ; created_at = now t
        ; expires_at = None
        ; state = Pending
        ; resolution = None
        }
    in
    Agent_session.Session_actor.request_review actor ~permission ~review:(fun () ->
      review_permission t actor_ref profile invocation)
    |> Result.map_error ~f:(fun error -> error.message)
    |> Result.map ~f:(shell_broker_response request)
;;

let shell_policy_response t actor_ref profile request =
  match
    Agent_session.Permission_policy.decide
      profile
      ~responder_available:false
      (shell_policy_invocation request)
  with
  | Allow_now -> Shell_runtime.Approval_broker.Approve_once
  | Deny_now reason -> Deny reason
  | Request_permission -> Deny "unattended shell policy requested human approval"
  | Request_review ->
    (match shell_review_permission t actor_ref profile request with
     | Ok response -> response
     | Error message -> Deny message)
;;

let policy_shell_provider t profile actor_ref =
  let broker_ref = ref None in
  let broker =
    Shell_runtime.Approval_broker.create
      ~on_pending:(fun request ->
        Eio.Fiber.fork ~sw:t.sw (fun () ->
          Option.iter !broker_ref ~f:(fun broker ->
            ignore
              (Shell_runtime.Approval_broker.respond
                 broker
                 ~id:request.id
                 (shell_policy_response t actor_ref profile request)
               : (unit, Shell_runtime.Approval_broker.error) result))))
      ()
  in
  broker_ref := Some broker;
  Shell_runtime.Approval_broker.Callback broker
;;

let shell_approval_provider t profile actor_ref =
  match profile.Agent_session.Permission_policy.tool_default, profile.fallback with
  | Allow, _ -> Shell_runtime.Approval_broker.Assume_approved
  | Deny, _ -> Auto_deny
  | Ask, _ ->
    interactive_shell_provider t profile actor_ref ~review_timeout:(fun request () ->
      review_permission t actor_ref profile (shell_policy_invocation request))
  | Policy, _ -> policy_shell_provider t profile actor_ref
;;

let extension_actor actor_ref =
  Result.of_option
    !actor_ref
    ~error:(unavailable Invalid_state "extension runtime is not installed in a session")
;;

let check_extension_native actor_ref profile invocation =
  let module A = Agent_session.Session_actor in
  let module I = Agent_protocol.Invocation in
  let module Policy = Agent_session.Permission_policy in
  let open Result.Let_syntax in
  let%bind actor = extension_actor actor_ref in
  let%bind state = A.state actor in
  let%map () =
    match Agent_session.Native_tool_invocation.current_scope () with
    | Active current
      when I.equal_context current.context invocation.I.context
           && Agent_protocol.Id.Session.equal
                current.context.session_id
                state.identity.session_id
           && current.context.generation = state.identity.generation
           && String.equal
                profile.Policy.revision_digest
                state.spec.permission_profile_digest -> Ok ()
    | Active _ | Expired | Unbound ->
      Error
        (unavailable
           Permission_denied
           "native invocation has no current scoped authority")
  in
  actor, state
;;

module Protected_approval = Agent_session.Native_tool_dispatch.Protected_approval

type extension_native_approval_input =
  | Ordinary of Jsonaf.t
  | Protected of Protected_approval.t

let extension_native_approval_input (invocation : Agent_protocol.Invocation.t) binding =
  match Chat_response.Tool_capability.result_contract binding with
  | Native_output | Invocation_v1 -> Ok (Ordinary invocation.context.input)
  | Protected_recovery_v1 ->
    Protected_approval.prepare invocation ~binding
    |> Result.map ~f:(fun stamp -> Protected stamp)
;;

let extension_native_permission_identity
      t
      (profile : Agent_session.Permission_policy.t)
      (invocation : Agent_protocol.Invocation.t)
      binding
      input
  =
  match input with
  | Ordinary input ->
    let context = invocation.context in
    let resource_fingerprint =
      Chat_response.Tool_capability.permission_fingerprint binding
    in
    String.concat
      ~sep:"\000"
      [ "ochat.native-permission.v2"
      ; profile.revision_digest
      ; context.tool_name
      ; context.implementation_revision
      ; resource_fingerprint
      ; Jsonaf.to_string input
      ]
    |> Chatmd_shell_spec.Source_ref.digest
    |> Result.return
  | Protected stamp ->
    Protected_approval.identity
      stamp
      ~store:t.store
      ~profile_revision:profile.revision_digest
;;

let authorize_extension_native t actor_ref profile native invocation binding =
  let module A = Agent_session.Session_actor in
  let module Policy = Agent_session.Permission_policy in
  let open Result.Let_syntax in
  let%bind actor, state = check_extension_native actor_ref profile invocation in
  let%bind approval_input =
    let%bind input = extension_native_approval_input invocation binding in
    let tool_name = invocation.context.tool_name in
    let%map already_authorized =
      match input with
      | Protected _ -> A.invocation_named_granted actor ~tool_name
      | Ordinary _ ->
        Ok (Set.mem native.Chat_response.Agent_runtime.shell_tool_names tool_name)
    in
    Option.some_if (not already_authorized) input
  in
  match approval_input with
  | None -> Ok ()
  | Some input ->
    let%bind identity_digest =
      extension_native_permission_identity t profile invocation binding input
    in
    let request : Policy.invocation =
      { tool_name = invocation.context.tool_name
      ; identity_digest
      ; invocation_display = invocation.context.tool_name ^ "(<redacted>)"
      ; effects = [ "tool_invocation" ]
      }
    in
    let%bind granted =
      A.invocation_granted actor ~tool_name:request.tool_name ~identity_digest
    in
    (match granted with
     | true -> Ok ()
     | false ->
       let decision =
         Policy.decide
           profile
           ~responder_available:(interactive_responder_available t state)
           request
       in
       let permission choices =
         Agent_protocol.Permission.
           { id = Agent_protocol.Id.Permission.create ()
           ; session_id = state.identity.session_id
           ; generation = state.identity.generation
           ; owner = Invocation invocation.context.id
           ; call_id =
               Option.value
                 invocation.context.provider_call_id
                 ~default:(Agent_protocol.Id.Invocation.to_string invocation.context.id)
           ; tool_name = request.tool_name
           ; runtime_identity = Some identity_digest
           ; invocation_display = request.invocation_display
           ; rationale = None
           ; effects = request.effects
           ; choices
           ; created_at = now t
           ; expires_at = shell_permission_expiry t profile
           ; state = Pending
           ; resolution = None
           }
       in
       let accept (resolution : Agent_protocol.Permission.resolution) =
         match resolution.choice with
         | Deny ->
           Error (unavailable Permission_denied "native tool invocation was denied")
         | Approve_once | Approve_session | Approve_prefix | Durable_exact -> Ok ()
       in
       (match decision with
        | Allow_now -> Ok ()
        | Deny_now reason -> Error (unavailable Permission_denied reason)
        | Request_permission ->
          let permission =
            permission
              [ Approve_once; Approve_session; Approve_prefix; Durable_exact; Deny ]
          in
          let fallback =
            match profile.fallback with
            | Fallback_allow -> Agent_protocol.Permission.Approve_once
            | Fallback_deny | Fallback_allow_if_policy | Fallback_reviewer _ -> Deny
          in
          let%bind resolution =
            match profile.fallback with
            | Fallback_reviewer _ ->
              A.request_permission_with_review_fallback
                actor
                ~permission
                ~timeout_seconds:(shell_permission_timeout profile)
                ~fallback
                ~review_on_timeout:(fun () ->
                  review_permission t actor_ref profile request)
            | Fallback_allow | Fallback_deny | Fallback_allow_if_policy ->
              A.request_permission
                actor
                ~permission
                ~timeout_seconds:(shell_permission_timeout profile)
                ~fallback
          in
          accept resolution
        | Request_review ->
          let%bind resolution =
            A.request_review
              actor
              ~permission:(permission [ Approve_once; Deny ])
              ~review:(fun () -> review_permission t actor_ref profile request)
          in
          (match resolution.choice with
           | Approve_once | Deny -> accept resolution
           | Approve_session | Approve_prefix | Durable_exact ->
             Error
               (unavailable Permission_denied "reviewer returned an invalid grant scope"))))
;;

let extension_jobs t actor_ref registry native =
  let module A = Agent_session.Session_actor in
  let module Jobs = Agent_session.Script_job_service in
  let host : Jobs.host =
    { stage =
        (fun owner request ->
          let open Result.Let_syntax in
          let%bind actor = extension_actor actor_ref in
          let%bind job = A.prepare_background_job_launch actor ~owner request in
          let%bind state = A.state actor in
          let key =
            Job_capacity.Key.create
              ~principal_id:state.identity.creating_principal
              ~prompt:
                (Option.value_map
                   state.spec.prompt_definition_id
                   ~default:"<local>"
                   ~f:Agent_protocol.Id.Prompt_definition.to_string)
              ~workspace_conflict_domain:state.spec.workspace_instance.conflict_domain
              ~session_id:job.session_id
              ~kind:job.kind
              ~nested_depth:(Option.value_exn job.launch).nested_depth
          in
          let%bind reservation = Job_capacity.reserve_job t.job_capacity key ~job in
          let%bind reservation =
            Result.of_option
              reservation
              ~error:(unavailable Resource_limit "background job capacity is exhausted")
          in
          let%map () =
            A.stage_background_job
              actor
              ~job
              ~capacity:
                { publish = (fun () -> Job_capacity.publish reservation)
                ; abort = (fun () -> Job_capacity.abort reservation)
                }
          in
          job)
    ; select =
        (fun owner ids ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.select_background_jobs actor ~owner ~ids))
    ; abort =
        (fun owner id ->
          ignore
            (Result.bind (extension_actor actor_ref) ~f:(fun actor ->
               A.abort_background_job actor ~owner ~id)
             : (unit, Agent_protocol.Error.t) result))
    ; get =
        (fun owner id ->
          let open Result.Let_syntax in
          let%bind actor = extension_actor actor_ref in
          A.read_script_job actor ~owner ~id)
    ; materialize =
        (fun owner expected ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.read_script_job_result actor ~owner ~expected))
    ; cancel =
        (fun owner id ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.cancel_script_job actor ~owner ~id))
    }
  in
  Jobs.create
    ~prepare_source:(fun ~binding ~owner ~request ~checkpoint ->
      Chat_response.Agent_runtime.prepare_agent_source
        native
        ~binding
        ~launch:(Chat_response.Source_launch.conversation owner)
        ~request
        ~max_registrations:execution_request_policy.execution.max_array_items
        ~checkpoint)
    ~env:t.env
    ~policy:execution_request_policy
    ~current_capabilities:(fun () -> registry)
    ~host
;;

let extension_subscriptions t actor_ref =
  let module A = Agent_session.Session_actor in
  let module Service = Agent_session.Script_subscription_service in
  let host : Service.host =
    { create =
        (fun owner source ~kind ~lifetime_ms ~wake ~completion_schema ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.create_script_subscription
              actor
              ~owner
              ~source
              ~kind
              ~lifetime_ms
              ~wake
              ~completion_schema))
    ; stage =
        (fun owner source ~previous ~next ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.stage_subscription_mutation actor ~owner ~source ~previous ~next))
    ; get =
        (fun owner source id ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.read_script_subscription actor ~owner ~source ~id))
    ; finish =
        (fun owner source id ~expected_epoch completion ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.finish_script_subscription
              actor
              ~owner
              ~source
              ~id
              ~expected_epoch
              completion))
    ; select =
        (fun owner source receipts ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.select_subscription_mutations actor ~owner ~source ~receipts))
    ; abort =
        (fun owner receipt ->
          ignore
            (Result.bind (extension_actor actor_ref) ~f:(fun actor ->
               A.abort_subscription_mutation actor ~owner ~receipt)
             : (unit, Agent_protocol.Error.t) result))
    ; get_job =
        (fun owner id ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.read_script_job actor ~owner ~id))
    }
  in
  Service.create ~limits:t.limits.subscriptions ~host
;;

let extension_notifications actor_ref =
  let module A = Agent_session.Session_actor in
  let module Service = Agent_session.Script_notification_service in
  let host : Service.host =
    { create =
        (fun owner source ~correlation ~completion ~wake ~disclosure_pins ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.create_script_notification
              ~disclosure_pins
              actor
              ~owner
              ~source
              ~correlation
              ~completion
              ~wake))
    ; get =
        (fun owner source id ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.read_script_notification actor ~owner ~source ~id))
    ; select =
        (fun owner source receipts ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.select_notification_mutations actor ~owner ~source ~receipts))
    ; abort =
        (fun owner receipt ->
          ignore
            (Result.bind (extension_actor actor_ref) ~f:(fun actor ->
               A.abort_notification_mutation actor ~owner ~receipt)
             : (unit, Agent_protocol.Error.t) result))
    }
  in
  Service.create ~host
;;

let extension_ingress actor_ref =
  let module A = Agent_session.Session_actor in
  let module Service = Agent_session.Script_ingress_service in
  let with_actor f = Result.bind (extension_actor actor_ref) ~f in
  let host : Service.host =
    { register =
        (fun owner source ~subscription_id ~expected_epoch ~namespace ~schema ->
          with_actor (fun actor ->
            A.create_script_ingress
              actor
              ~owner
              ~source
              ~subscription_id
              ~expected_epoch
              ~namespace
              ~schema))
    ; get =
        (fun owner source id ->
          with_actor (fun actor -> A.read_script_ingress actor ~owner ~source ~id))
    ; revoke =
        (fun owner source id ~reason ->
          with_actor (fun actor ->
            A.revoke_script_ingress actor ~owner ~source ~id ~reason))
    ; select =
        (fun owner source receipts ->
          with_actor (fun actor ->
            A.select_ingress_mutations actor ~owner ~source ~receipts))
    ; abort =
        (fun owner receipt ->
          ignore
            (with_actor (fun actor -> A.abort_ingress_mutation actor ~owner ~receipt)
             : (unit, Agent_protocol.Error.t) result))
    }
  in
  Service.create ~host
;;

let extension_schedules actor_ref =
  let module A = Agent_session.Session_actor in
  let module Service = Agent_session.Script_schedule_service in
  let host : Service.host =
    { create =
        (fun owner source ~delay_ms ~payload ~misfire ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.create_script_schedule actor ~owner ~source ~delay_ms ~payload ~misfire))
    ; stage =
        (fun owner source ~previous ~next ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.stage_schedule_mutation actor ~owner ~source ~previous ~next))
    ; get =
        (fun owner source id ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.read_script_schedule actor ~owner ~source ~id))
    ; select =
        (fun owner source receipts ->
          Result.bind (extension_actor actor_ref) ~f:(fun actor ->
            A.select_schedule_mutations actor ~owner ~source ~receipts))
    ; abort =
        (fun owner receipt ->
          ignore
            (Result.bind (extension_actor actor_ref) ~f:(fun actor ->
               A.abort_schedule_mutation actor ~owner ~receipt)
             : (unit, Agent_protocol.Error.t) result))
    }
  in
  Service.create ~host
;;

let instruction_service t actor_ref =
  let module A = Agent_session.Session_actor in
  Agent_session.Instruction_service.create
    ~state:(fun () -> Result.bind (extension_actor actor_ref) ~f:A.state)
    ~apply:(fun ~admission ~source ~request ->
      Result.bind (extension_actor actor_ref) ~f:(fun actor ->
        A.instruction_command actor ~admission ~source ~request))
    ~sources:(fun () -> t.instruction_sources)
    ~selection_current:(fun basis ->
      match extension_actor actor_ref with
      | Error _ -> false
      | Ok actor -> A.instruction_selection_current actor basis)
;;

(* A registry reservation also protects ordinary reads. Claimed Jobs retain
   their exact registered owner while such a read is in progress; the Actor's
   execution scope still enforces lifecycle retirement and cancellation. New
   admission additionally requires reservation exclusion below; an existing
   execution instead retains its actual Actor fence and Owner source stage. *)
let registered_owner_tuple t (entry : Session_registry.entry) ~session =
  let module S = Agent_store.Session_store in
  let module P = Agent_protocol in
  let valid =
    match entry.store_handle with
    | None -> false
    | Some handle ->
      let id = S.Handle.session_id handle in
      P.Session_ref.equal
        session
        (P.Session_ref.create ~server_id:(S.server_id t.store) ~session_id:id)
      && S.owns_handle t.store handle
      && Runtime_owner.belongs_to_actor entry.runtime entry.actor
      && Option.exists (Session_registry.find t.registry id) ~f:(fun actual ->
        phys_equal actual.actor entry.actor
        && phys_equal actual.runtime entry.runtime
        && Option.exists actual.store_handle ~f:(phys_equal handle))
  in
  valid
;;

let check_registered_owner t entry ~session =
  if
    registered_owner_tuple t entry ~session
    && (not (Session_registry.is_closing t.registry))
    && not
         (Session_registry.has_pending_cleanup
            t.registry
            (Agent_protocol.Session_ref.session_id session))
  then Ok ()
  else
    Error
      (unavailable
         Conflict
         "recurrence entry is not this Factory's current registered owner")
;;

let check_recovery_source_owner t entry ~session () =
  let open Result.Let_syntax in
  let%bind () = check_registered_owner t entry ~session in
  Session_registry.check_native_metadata_publication t.registry entry
;;

let recovery_source_lease t source =
  let module P = Agent_protocol in
  let module Delivery = Inference_runtime.Protected_delivery in
  let module Lease = Delivery.Lease in
  let run submit =
    if
      not
        (P.Id.Server.equal
           (Agent_store.Session_store.server_id t.store)
           (P.Session_ref.server_id source))
    then raise (Delivery.Rejected Unavailable);
    let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock t.env) 5. in
    try
      Eio.Time.Timeout.run_exn timeout (fun () ->
        let acquired =
          Session_registry.with_loaded_read
            t.registry
            (P.Session_ref.session_id source)
            (fun (entry : Session_registry.entry) ->
               Agent_session.Session_actor.Recovery_note_shares.with_source_custody
                 entry.actor
                 ~check_owner:(check_recovery_source_owner t entry ~session:source)
                 ~f:submit)
        in
        match acquired with
        | Ok value -> value
        | Error _ -> raise (Delivery.Rejected Unavailable))
    with
    | Eio.Time.Timeout -> raise Delivery.Lease_timeout
  in
  let source =
    Lease.Source.create
      ~host:(P.Session_ref.server_id source |> P.Id.Server.to_string)
      ~session:(P.Session_ref.session_id source |> P.Id.Session.to_string)
  in
  Lease.create t.protected_source_authority ~source ~scope:{ run }
;;

let recovery_note_source_custody t source =
  Inference_runtime.Protected_delivery.Source (recovery_source_lease t source)
;;

let recovery_share_session t (entry : Session_registry.entry) =
  let module P = Agent_protocol in
  let module S = Agent_store.Session_store in
  match entry.store_handle with
  | None -> Error (Agent_session.Recovery_note_share.unavailable ())
  | Some handle ->
    Ok
      (P.Session_ref.create
         ~server_id:(S.server_id t.store)
         ~session_id:(S.Handle.session_id handle))
;;

let with_recovery_note_source t ~source ~reader reference ~f =
  let module Actor = Agent_session.Session_actor.Recovery_note_shares in
  let open Result.Let_syntax in
  Session_registry.with_loaded_read
    t.registry
    (Agent_protocol.Session_ref.session_id source)
    (fun (entry : Session_registry.entry) ->
       let lease_live = ref true in
       let check_owner () =
         if !lease_live
         then check_recovery_source_owner t entry ~session:source ()
         else Error (Agent_session.Recovery_note_share.unavailable ())
       in
       Exn.protect
         ~finally:(fun () -> lease_live := false)
         ~f:(fun () ->
           let%bind disclosure =
             Actor.select entry.actor ~check_owner ~reader reference
           in
           f disclosure))
;;

let with_recovery_note_operation_selection t ~recipient ~operation_id reference ~prepare =
  let module P = Agent_protocol in
  let module A = Agent_session in
  let module Actor = A.Session_actor.Recovery_note_shares in
  let module Share = A.Recovery_note_share in
  let open Result.Let_syntax in
  let unavailable () = Error (Share.unavailable ()) in
  let hide_denial result = Result.map_error result ~f:(fun _ -> Share.unavailable ()) in
  let source = Share.Reference.source reference in
  let%bind recipient_session = recovery_share_session t recipient |> hide_denial in
  if
    (not
       (P.Id.Server.equal
          (Agent_store.Session_store.server_id t.store)
          (P.Session_ref.server_id source)))
    || P.Session_ref.equal source recipient_session
  then unavailable ()
  else (
    let%bind reader =
      Actor.reader_for_delivery
        recipient.actor
        ~operation_id
        ~check_owner:(check_recovery_source_owner t recipient ~session:recipient_session)
      |> hide_denial
    in
    let select ~f =
      let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock t.env) 5. in
      try
        Eio.Time.Timeout.run_exn timeout (fun () ->
          with_recovery_note_source t ~source ~reader reference ~f:(fun disclosure ->
            let%bind content = Actor.materialize disclosure in
            f content))
        |> hide_denial
      with
      | Eio.Time.Timeout -> unavailable ()
    in
    let recheck () =
      let selected =
        let%bind entry =
          Session_registry.find t.registry (P.Session_ref.session_id source)
          |> Result.of_option ~error:(Share.unavailable ())
        in
        Actor.select_for_delivery
          entry.actor
          ~check_owner:(check_recovery_source_owner t entry ~session:source)
          ~reader
          reference
      in
      fun () -> Result.bind selected ~f:Actor.materialize |> Result.is_ok
    in
    prepare ~get:(fun () -> select ~f:Result.return) ~recheck)
;;

let prepare_recovery_note_operation_delivery
      t
      ~recipient
      ~operation_id
      reference
      ~admit
      ~render
  =
  let module Delivery = Inference_runtime.Protected_delivery in
  with_recovery_note_operation_selection
    t
    ~recipient
    ~operation_id
    reference
    ~prepare:(fun ~get ~recheck ->
      let open Result.Let_syntax in
      let%map () = Result.bind (get ()) ~f:admit in
      let materialize () =
        Result.bind (get ()) ~f:render
        |> Result.map_error ~f:(fun _ -> Delivery.Unavailable)
      in
      Agent_session.Recovery_note_native_service.
        { custody =
            recovery_note_source_custody
              t
              (Agent_session.Recovery_note_share.Reference.source reference)
        ; materialize
        ; refresh = (fun ~scope:_ -> recheck ())
        })
;;

let recovery_note_native_service t actor_ref =
  let module A = Agent_session.Session_actor in
  let module Share = Agent_session.Recovery_note_share in
  let module P = Agent_protocol in
  let module Delivery = Inference_runtime.Protected_delivery in
  let open Result.Let_syntax in
  let output value =
    History_entry.Payload.Output.Text
      (Jsonaf.to_string (P.Invocation.outcome_to_json (Complete value)))
  in
  let prepare ~access query =
    let%bind actor = extension_actor actor_ref in
    let%map selected = A.prepare_recovery_note_query actor ~access query in
    let source = selected.source in
    let check_owner () =
      match Session_registry.find t.registry (P.Session_ref.session_id source) with
      | Some entry when phys_equal entry.actor actor ->
        check_recovery_source_owner t entry ~session:source () |> Result.is_ok
      | Some _ | None -> false
    in
    let materialize () =
      if not (check_owner ())
      then Error Delivery.Unavailable
      else (
        match selected.materialize () with
        | Ok value -> Ok (output value)
        | Error _ -> Error Delivery.Unavailable)
    in
    let refresh ~scope:_ () = check_owner () && selected.check_current () in
    Agent_session.Recovery_note_native_service.
      { custody = recovery_note_source_custody t source; materialize; refresh }
  in
  let prepare_shared ~access reference range =
    let%bind actor = extension_actor actor_ref in
    let%bind recipient, operation_id = A.shared_recovery_note_operation actor ~access in
    match Session_registry.find t.registry (P.Session_ref.session_id recipient) with
    | Some entry when phys_equal entry.actor actor ->
      let read = Agent_session.Recovery_note_query.Range.read range in
      prepare_recovery_note_operation_delivery
        t
        ~recipient:entry
        ~operation_id
        reference
        ~admit:(fun content -> Result.map (read content) ~f:ignore)
        ~render:(fun content -> Result.map (read content) ~f:output)
    | Some _ | None -> Error (Share.unavailable ())
  in
  let mutate ~access operation =
    let%bind actor = extension_actor actor_ref in
    A.mutate_recovery_note_native actor ~access operation
  in
  Agent_session.Recovery_note_native_service.{ prepare; prepare_shared; mutate }
;;

let recovery_context_native_service actor_ref =
  let module A = Agent_session.Session_actor in
  let open Result.Let_syntax in
  let remaining access =
    let%bind actor = extension_actor actor_ref in
    A.context_remaining_native actor ~access
  in
  let new_window access window =
    let%bind actor = extension_actor actor_ref in
    A.context_new_window_native actor ~access ~window
  in
  let checkpoint access request =
    let%bind actor = extension_actor actor_ref in
    A.context_checkpoint_native actor ~access request
  in
  Agent_session.Recovery_context_service.{ remaining; new_window; checkpoint }
;;

let native_script_tools
      t
      profile
      actor_ref
      ~(state : Agent_session.Session_state.t)
      native
  =
  let module A = Agent_session.Session_actor in
  let shell_provider = shell_approval_provider t profile actor_ref in
  let shell_store = shell_approval_store state actor_ref (ref state.shell) in
  let shell_context () =
    let open Result.Let_syntax in
    let check () =
      let%bind actor = extension_actor actor_ref in
      let%bind current = A.state actor in
      match Agent_session.Native_tool_invocation.current_scope () with
      | Active invocation
        when Agent_protocol.Id.Session.equal
               current.identity.session_id
               state.identity.session_id
             && Agent_protocol.Id.Session.equal
                  invocation.context.session_id
                  current.identity.session_id
             && Int.equal invocation.context.generation current.identity.generation
             && String.equal
                  profile.Agent_session.Permission_policy.revision_digest
                  current.spec.permission_profile_digest -> Ok ()
      | Active _ | Expired | Unbound ->
        Error (unavailable Permission_denied "shell caller authority is stale or foreign")
    in
    let check () =
      check () |> Result.map_error ~f:(fun error -> error.Agent_protocol.Error.message)
    in
    let%map () = check () in
    Shell_runtime.Call_context.
      { session_id = Agent_protocol.Id.Session.to_string state.identity.session_id
      ; approval_provider = shell_provider
      ; approval_store = shell_store
      ; check
      }
  in
  let registry =
    Lazy.force native.Chat_response.Agent_runtime.capabilities
    |> Result.map_error ~f:(fun error -> error.Chat_response.Tool_capability.message)
    |> Result.ok_or_failwith
  in
  Agent_session.Script_tool_calls.create
    ~registry:(fun () -> registry)
    ~moderator_names:String.Set.empty
    ~now:(fun () -> now t)
    ~is_halted:(fun () ->
      match Result.bind (extension_actor actor_ref) ~f:A.state with
      | Error _ -> true
      | Ok state ->
        state.halted
        || Option.is_some state.failure
        || Agent_protocol.Session.equal_desired_state state.lifecycle.desired Stopped
        || Option.exists state.active_operation ~f:(fun operation ->
          match operation.state with
          | Cancelling | Cancelled | Failed _ | Interrupted _ -> true
          | Starting | Running | Completed -> false))
    ~requires_active_moderator:(fun _ -> false)
    ~authorize:(authorize_extension_native t actor_ref profile native)
    ~prepare_output:(function
      | Openai.Responses.Tool_output.Output.Text text -> Ok (`String text)
      | output -> Ok (Openai.Responses.Tool_output.Output.jsonaf_of_t output))
    ~defer_observation:(fun _ -> Ok ())
  |> fun tools ->
  Agent_session.Script_tool_calls.with_admission_check
    tools
    ~check:(fun invocation _binding ->
      check_extension_native actor_ref profile invocation |> Result.map ~f:ignore)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_generated_creation_service
    tools
    t.generated_creation
  |> fun tools ->
  Agent_session.Script_tool_calls.with_managed_session_service tools t.managed_sessions
  |> fun tools ->
  Agent_session.Script_tool_calls.with_instruction_service
    tools
    (instruction_service t actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_recovery_history_service
    tools
    (t.recovery_history_service actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_recovery_note_service
    tools
    (recovery_note_native_service t actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_successor_guidance
    tools
    (t.successor_guidance actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_recovery_context_service
    tools
    (recovery_context_native_service actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_recurrence_service
    tools
    (t.recurrence_service profile actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_goal_metadata_service
    tools
    (t.goal_metadata_service profile actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_shell_context tools shell_context
  |> fun tools ->
  Agent_session.Script_tool_calls.with_session_helpers tools t.session_helpers
  |> fun tools ->
  Agent_session.Script_tool_calls.with_job_service
    tools
    (extension_jobs t actor_ref registry native)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_subscription_service
    tools
    (extension_subscriptions t actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_schedule_service
    tools
    (extension_schedules actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_notification_service
    tools
    (extension_notifications actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_ingress_service tools (extension_ingress actor_ref)
  |> fun tools ->
  Agent_session.Script_tool_calls.with_progress tools ~emit:(fun invocation progress ->
    match extension_actor actor_ref with
    | Error _ -> ()
    | Ok actor ->
      A.publish_job_progress actor ~invocation_id:invocation.context.id progress)
;;

let extension_services
      ?current_initialization
      t
      profile
      actor_ref
      ~initialization_scope
      ~(state : Agent_session.Session_state.t)
  =
  let module A = Agent_session.Session_actor in
  let notification_snapshot () =
    let open Result.Let_syntax in
    let%bind actor = extension_actor actor_ref in
    let%bind current = A.state actor in
    let%bind () =
      match
        Agent_protocol.Id.Session.equal
          current.identity.session_id
          state.identity.session_id
        && Int.equal current.identity.generation state.identity.generation
        && Agent_protocol.Id.Prompt_revision.equal
             current.spec.prompt_revision_id
             state.spec.prompt_revision_id
        && Agent_protocol.Id.Workspace_instance.equal
             current.spec.workspace_instance.id
             state.spec.workspace_instance.id
        && Agent_session.Workspace_instance.equal_canonical_identity
             current.spec.workspace_instance.canonical_root
             state.spec.workspace_instance.canonical_root
        && Agent_session.Workspace_definition.equal_access
             current.spec.workspace_instance.access
             state.spec.workspace_instance.access
        && String.equal
             current.spec.permission_profile_digest
             state.spec.permission_profile_digest
      with
      | true -> Ok ()
      | false -> Error (unavailable Conflict "notification runtime pin changed")
    in
    Ok (actor, current)
  in
  Agent_session.Runtime_builder.
    { runtime_policy =
        (match state.automatic_turn_budget with
         | Some budget -> budget.policy
         | None -> t.chatml_runtime_policy)
    ; script_tools = native_script_tools t profile actor_ref ~state
    ; standalone_execution_limits =
        Agent_session.Standalone_tool_dispatch.declared_execution_limits
    ; standalone_completion =
        (fun ~tools job ->
          let open Result.Let_syntax in
          let%bind actor, current = notification_snapshot () in
          A.deliver_standalone_completion
            actor
            ~revision:current.counters.revision
            ~job
            ~current_capabilities:
              (Agent_session.Script_tool_calls.current_capabilities tools)
            ~policy:execution_request_policy)
    ; one_off_policy = execution_request_policy
    ; native_service_revision =
        Agent_session.Session_management_channel.policy_fingerprint t.session_helpers
    ; authoring_validation_host = t.authoring_validation_host
    ; initial_agent_guidance =
        Some
          (Agent_session.Instruction_service.agent_guidance
             (instruction_service t actor_ref)
             ~borrow_actor:(fun () ->
               match
                 match current_initialization with
                 | None -> !initialization_scope
                 | Some current -> current ()
               with
               | None -> Ok None
               | Some scope ->
                 Result.bind (extension_actor actor_ref) ~f:(fun actor ->
                   A.initialization_agent_actor actor ~scope)))
    ; claim_lifecycle =
        (fun ~event ~snapshot handle ->
          let open Result.Let_syntax in
          let%bind actor = extension_actor actor_ref in
          A.with_current_moderator_event actor ~operation_id:None ~event ~snapshot handle)
    ; run_actions =
        (fun executing ->
          let open Result.Let_syntax in
          let%bind actor = extension_actor actor_ref in
          A.run_actions actor executing)
    ; lifecycle_started =
        (fun observer ->
          List.exists state.moderator_executions ~f:(fun receipt ->
            receipt.context.generation = state.identity.generation
            && Agent_protocol.Invocation.equal_observer receipt.context.source observer
            && (match receipt.context.phase with
                | Session_start | Session_resume -> true
                | Turn_start
                | Message_appended
                | Pre_tool_call
                | Post_tool_response
                | Turn_end
                | Internal_event -> false)
            &&
            match receipt.status with
            | Completed _ -> true
            | Running | Failed _ | Interrupted _ -> false))
    ; notification_input =
        (fun ~source ~tools ~consume () ->
          let open Result.Let_syntax in
          let%bind _, current = notification_snapshot () in
          let%bind plan =
            Agent_session.Notification_delivery.prepare_for_runtime
              ~state:current
              ~source
              ~current_capabilities:
                (Agent_session.Script_tool_calls.current_capabilities tools)
              ~policy:execution_request_policy
              ~max_count:t.limits.notifications.max_per_source
          in
          match consume plan with
          | Error { code = Conflict; _ } ->
            Ok Chat_response.In_memory_stream.Safe_point_input.empty
          | result -> result)
    ; initial_notification_input =
        (fun ~source ~tools ~consume () ->
          let open Result.Let_syntax in
          let%bind _, current = notification_snapshot () in
          let%bind plan =
            Agent_session.Notification_delivery.prepare_idle_for_runtime
              ~state:current
              ~source
              ~current_capabilities:
                (Agent_session.Script_tool_calls.current_capabilities tools)
              ~policy:execution_request_policy
              ~max_count:t.limits.notifications.max_per_source
          in
          match consume plan with
          | Error { code = Conflict; _ } ->
            Ok Chat_response.In_memory_stream.Safe_point_input.empty
          | result -> result)
    ; idle_notifications =
        (fun ~source ~tools () ->
          let open Result.Let_syntax in
          let%bind actor, current = notification_snapshot () in
          let%bind plan =
            Agent_session.Notification_delivery.prepare_idle_for_runtime
              ~state:current
              ~source
              ~current_capabilities:
                (Agent_session.Script_tool_calls.current_capabilities tools)
              ~policy:execution_request_policy
              ~max_count:t.limits.notifications.max_per_source
          in
          match A.deliver_idle_notifications actor plan with
          | Error { code = Conflict; _ } -> Ok false
          | result -> result)
    ; history =
        (fun () ->
          let result =
            let open Result.Let_syntax in
            let%bind actor = extension_actor actor_ref in
            let%bind state = A.state actor in
            Agent_session.History_codec.all_of_protocol
              state.conversation.canonical_history
          in
          Result.map_error result ~f:(fun error -> error.Agent_protocol.Error.message)
          |> Result.ok_or_failwith)
    }
;;

let rec await_call_cancellation t actor initialization_scope (job : Agent_protocol.Job.t) =
  let state = Agent_session.Session_actor.state actor in
  let scope_active =
    match initialization_scope with
    | None -> true
    | Some scope ->
      Agent_session.Session_actor.initialization_model_job_is_running
        actor
        ~scope
        ~job_id:job.id
        ~generation:job.generation
        ~attempt:job.attempt
      |> Result.ok
      |> Option.value ~default:false
  in
  let is_active =
    scope_active
    && Option.value_map (Result.ok state) ~default:false ~f:(fun state ->
      state.identity.generation = job.generation
      && (not state.halted)
      && List.exists state.jobs ~f:(fun current ->
        Agent_protocol.Id.Job.compare current.id job.id = 0
        && Int.equal current.attempt job.attempt
        &&
        match current.status with
        | Running -> true
        | _ -> false))
  in
  if is_active
  then (
    Eio.Time.sleep (Eio.Stdenv.clock t.env) 0.01;
    await_call_cancellation t actor initialization_scope job)
  else ()
;;

let interrupt_constructor_job actor ~run_preparation (job : Agent_protocol.Job.t) ~reason =
  match run_preparation with
  | None ->
    Agent_session.Session_actor.interrupt_job
      actor
      ~job_id:job.id
      ~generation:job.generation
      ~attempt:job.attempt
      ~reason
  | Some (Constructor_owner.Initial preparation) ->
    Agent_session.Session_actor.interrupt_run_constructor_job
      actor
      ~preparation
      ~job_id:job.id
      ~generation:job.generation
      ~attempt:job.attempt
      ~reason
  | Some (Runtime_construction construction) ->
    Agent_session.Session_actor.Runtime_constructor_mutations.interrupt_model_job
      actor
      ~construction
      ~job_id:job.id
      ~generation:job.generation
      ~attempt:job.attempt
      ~reason
;;

let cancelled_call actor ~run_preparation (job : Agent_protocol.Job.t) =
  Eio.Cancel.protect (fun () ->
    ignore
      (interrupt_constructor_job
         actor
         ~run_preparation
         job
         ~reason:"synchronous model call was cancelled"
       : (Agent_protocol.Job.t, Agent_protocol.Error.t) result));
  Ok
    (Chat_response.Moderation.Capabilities.Model_error
       "synchronous model call was cancelled")
;;

let prepare_model_job_inference
      ?(run_preparation = Constructor_owner.Ordinary (ref None))
      t
      actor
      ~initialization_scope
      (job : Agent_protocol.Job.t)
  =
  let open Result.Let_syntax in
  let%bind state = Agent_session.Session_actor.state actor in
  let%bind binding =
    List.find state.model_job_targets ~f:(fun binding ->
      Agent_protocol.Id.Job.equal (Agent_session.Model_job_target.job_id binding) job.id
      && Int.equal (Agent_session.Model_job_target.generation binding) job.generation)
    |> Result.of_option
         ~error:(unavailable Invalid_state "model job selection binding is absent")
  in
  let%bind target =
    match Inference.Selection.view (Agent_session.Model_job_target.source binding) with
    | Captured target -> Ok target
    | Unresolved ->
      let%bind migrate =
        t.inference_policy.migrate_model_job_target
        |> Result.of_option
             ~error:
               (unavailable
                  Migration_required
                  "model job requires explicit inference migration")
      in
      let%bind target =
        migrate state.spec job
        |> Result.map_error ~f:(fun error ->
          unavailable
            Migration_required
            (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
      in
      let%map () =
        match Constructor_owner.current run_preparation with
        | None ->
          Agent_session.Session_actor.capture_model_job_source
            actor
            ~job_id:job.id
            ~generation:job.generation
            ~target
            ~limits:t.journal_document_limits
        | Some (Constructor_owner.Initial preparation) ->
          Agent_session.Session_actor.capture_run_constructor_model_source
            actor
            ~preparation
            ~job_id:job.id
            ~generation:job.generation
            ~target
            ~limits:t.journal_document_limits
        | Some (Runtime_construction construction) ->
          Agent_session.Session_actor.Runtime_constructor_mutations.capture_model_source
            actor
            ~construction
            ~job_id:job.id
            ~generation:job.generation
            ~target
            ~limits:t.journal_document_limits
      in
      target
  in
  let%map context =
    t.inference_policy.resolve_inference_context target
    |> Result.map_error ~f:(fun error ->
      unavailable
        Invalid_state
        (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
  in
  { context
  ; capture_recipe_target =
      (fun target ->
        match initialization_scope with
        | None ->
          (match Constructor_owner.current run_preparation with
           | None ->
             Agent_session.Session_actor.capture_recipe_target
               actor
               ~job_id:job.id
               ~generation:job.generation
               ~attempt:job.attempt
               ~target
               ~limits:t.journal_document_limits
           | Some (Constructor_owner.Initial preparation) ->
             Agent_session.Session_actor.capture_run_constructor_recipe_target
               actor
               ~preparation
               ~job_id:job.id
               ~generation:job.generation
               ~attempt:job.attempt
               ~target
               ~limits:t.journal_document_limits
           | Some (Runtime_construction construction) ->
             Agent_session.Session_actor.Runtime_constructor_mutations
             .capture_recipe_target
               actor
               ~construction
               ~job_id:job.id
               ~generation:job.generation
               ~attempt:job.attempt
               ~target
               ~limits:t.journal_document_limits)
        | Some scope ->
          Agent_session.Session_actor.capture_initialization_recipe_target
            actor
            ~scope
            ~job_id:job.id
            ~generation:job.generation
            ~attempt:job.attempt
            ~target
            ~limits:t.journal_document_limits)
  }
;;

let model_job_inference t entry job =
  prepare_model_job_inference
    t
    entry.Session_registry.actor
    ~initialization_scope:None
    job
;;

let job_services
      ?construction_checkpoint
      t
      (state : Agent_session.Session_state.t)
      actor_ref
      _pending
      ~initialization_scope
      ~initialization_jobs
      ~run_preparation
  =
  let capacity_key () =
    let prompt =
      Option.value_map
        state.spec.prompt_definition_id
        ~default:"<local>"
        ~f:Agent_protocol.Id.Prompt_definition.to_string
    in
    Job_capacity.Key.create
      ~principal_id:state.identity.creating_principal
      ~prompt
      ~workspace_conflict_domain:state.spec.workspace_instance.conflict_domain
      ~session_id:state.identity.session_id
      ~kind:Agent_protocol.Job.Model_call
      ~nested_depth:0
  in
  let model_outcome = function
    | Ok (Chat_response.Moderation.Capabilities.Model_ok payload) ->
      Agent_session.Runtime_builder.Model_succeeded payload
    | Ok (Model_refused message) | Ok (Model_error message) | Error message ->
      Model_failed message
  in
  let complete_call ?producer actor scope job result =
    let outcome = model_outcome result in
    (match producer, scope with
     | Some producer, _ ->
       Agent_session.Session_actor.complete_initialization_model_call
         actor
         producer
         outcome
     | None, None ->
       (match Constructor_owner.current run_preparation with
        | None ->
          Agent_session.Session_actor.complete_job
            actor
            ~job_id:job.Agent_protocol.Job.id
            ~generation:job.generation
            ~attempt:job.attempt
            outcome
        | Some (Constructor_owner.Initial preparation) ->
          Agent_session.Session_actor.complete_run_constructor_model_job
            actor
            ~preparation
            ~job_id:job.id
            ~generation:job.generation
            ~attempt:job.attempt
            outcome
        | Some (Runtime_construction construction) ->
          Agent_session.Session_actor.Runtime_constructor_mutations.complete_model_job
            actor
            ~construction
            ~job_id:job.id
            ~generation:job.generation
            ~attempt:job.attempt
            outcome)
     | None, Some scope ->
       Agent_session.Session_actor.complete_initialization_model_job
         actor
         ~scope
         ~job_id:job.id
         ~generation:job.generation
         ~attempt:job.attempt
         outcome)
    |> Result.map_error ~f:(fun error -> error.message)
    |> Result.bind ~f:(fun _ -> result)
  in
  let run_call ?producer actor scope job execute =
    match
      Eio.Fiber.first
        (fun () ->
           let result =
             match producer with
             | None -> execute ()
             | Some _ ->
               (match execute () with
                | result -> result
                | exception (Eio.Cancel.Cancelled _ as exn) ->
                  let backtrace = Stdlib.Printexc.get_raw_backtrace () in
                  Exn.raise_with_original_backtrace exn backtrace
                | exception exn ->
                  Error ("synchronous model call failed: " ^ Exn.to_string exn))
           in
           let retained =
             match producer with
             | None -> Ok ()
             | Some producer ->
               Agent_session.Session_actor.retain_initialization_model_call_result
                 actor
                 producer
                 (model_outcome result)
           in
           `Completed (result, retained))
        (fun () ->
           await_call_cancellation t actor scope job;
           `Cancelled)
    with
    | `Completed (result, retained) ->
      let%bind.Result () =
        Result.map_error retained ~f:(fun error -> error.Agent_protocol.Error.message)
      in
      complete_call ?producer actor scope job result
    | `Cancelled ->
      (match producer with
       | Some producer ->
         Agent_session.Session_actor.interrupt_initialization_model_call actor producer
         |> Result.map_error ~f:(fun error -> error.Agent_protocol.Error.message)
         |> Result.bind ~f:(fun _ -> Error "synchronous model call was cancelled")
       | None ->
         cancelled_call
           actor
           ~run_preparation:(Constructor_owner.current run_preparation)
           job)
    | exception (Eio.Cancel.Cancelled _ as exn) ->
      let backtrace = Stdlib.Printexc.get_raw_backtrace () in
      (match producer with
       | Some _ ->
         (* The producer extent records the joined cancellation without another
            RPC that could replace it. Its real Claimed ACK remains Actor-owned. *)
         ()
       | None ->
         Eio.Cancel.protect (fun () ->
           ignore
             (interrupt_constructor_job
                actor
                ~run_preparation:(Constructor_owner.current run_preparation)
                job
                ~reason:"synchronous model call was cancelled"
              : (Agent_protocol.Job.t, Agent_protocol.Error.t) result)));
      Exn.raise_with_original_backtrace exn backtrace
    | exception exn ->
      complete_call
        ?producer
        actor
        scope
        job
        (Error ("synchronous model call failed: " ^ Exn.to_string exn))
  in
  let module Service_owner = struct
    type t =
      | Installed of Agent_session.Model_job_admission.t
      | Constructor of
          { admission : Agent_session.Model_job_admission.t
          ; scope : Agent_session.Session_actor.Initialization_scope.t option
          }
  end
  in
  let services ~construction_checkpoint (owner : Service_owner.t)
    : Agent_session.Runtime_model_services.t
    =
    let scope, admission =
      match owner with
      | Installed admission -> None, admission
      | Constructor { admission; scope } -> scope, admission
    in
    let checkpoint () =
      Option.value_map construction_checkpoint ~default:(Ok ()) ~f:(fun check -> check ())
      |> Result.map_error ~f:(fun error -> error.Agent_protocol.Error.message)
    in
    let admit job =
      let open Result.Let_syntax in
      let%bind () = checkpoint () in
      Agent_session.Model_job_admission.admit admission job
      |> Result.map_error ~f:(fun error -> error.Agent_protocol.Error.message)
    in
    let spawn_model ~recipe ~payload =
      model_job t state ~recipe ~payload ~delivery:Pending
      |> admit
      |> Result.map ~f:(fun job -> Agent_protocol.Id.Job.to_string job.id)
    in
    let call_model ~recipe ~payload ~execute =
      match !actor_ref with
      | None -> Error "synchronous model call requires an initialized session actor"
      | Some actor ->
        let open Result.Let_syntax in
        let%bind current =
          Agent_session.Session_actor.state actor
          |> Result.map_error ~f:(fun error -> error.message)
        in
        let%bind () =
          (* Installed services already carry the real Event/Invocation admission
             port, including an active stopped Policy_only claim. That port must
             decide fresh effects before claim/provider work; desired Stopped is
             not a substitute for its exact owner checks. Unscoped constructor
             services retain their existing running-only boundary. *)
          match owner, current.lifecycle.desired with
          | Installed _, (Running | Stopped)
          | Constructor { scope = Some _; _ }, (Running | Stopped)
          | Constructor { scope = None; _ }, Running -> Ok ()
          | Constructor { scope = None; _ }, Stopped ->
            Error "synchronous model call requires a running session"
        in
        (match Job_capacity.try_acquire t.job_capacity (capacity_key ()) with
         | Error error -> Error error.message
         | Ok None -> Error "synchronous model call capacity is currently unavailable"
         | Ok (Some lease) ->
           Exn.protect
             ~finally:(fun () -> Job_capacity.release lease)
             ~f:(fun () ->
               let invoke producer =
                 let open Result.Let_syntax in
                 let job = model_job t state ~recipe ~payload ~delivery:Not_required in
                 let admit job =
                   match producer with
                   | None -> admit job
                   | Some producer ->
                     let%bind () = checkpoint () in
                     Agent_session.Model_job_admission.admit
                       (Agent_session.Session_actor
                        .initialization_model_producer_admission
                          producer)
                       job
                     |> Result.map_error ~f:(fun error ->
                       error.Agent_protocol.Error.message)
                 in
                 let%bind job =
                   Eio.Cancel.protect (fun () ->
                     let%bind job = admit job in
                     let%bind () = checkpoint () in
                     (match producer, scope with
                      | Some producer, _ ->
                        Agent_session.Session_actor.claim_initialization_model_call
                          actor
                          producer
                      | None, Some scope ->
                        Agent_session.Session_actor.claim_initialization_model_job
                          actor
                          ~scope
                          ~job_id:job.id
                          ~generation:job.generation
                      | None, None ->
                        let open Result.Let_syntax in
                        let%bind claimed =
                          Agent_session.Session_actor.claim_job
                            actor
                            ~job_id:job.id
                            ~generation:job.generation
                        in
                        Result.of_option
                          claimed
                          ~error:
                            (unavailable
                               Conflict
                               "synchronous model call could not claim its durable job"))
                     |> Result.map_error ~f:(fun error ->
                       error.Agent_protocol.Error.message))
                 in
                 (match producer, scope with
                  | Some _, _ -> ()
                  | None, Some _ -> initialization_jobs := job :: !initialization_jobs
                  | None, None -> ());
                 run_call ?producer actor scope job (fun () ->
                   (* Preparation can reject or be cancelled after the durable Job
                    claim. Keep it inside the same terminal-outcome owner as
                    execution so it cannot strand a Run-owned child. *)
                   let%bind () = checkpoint () in
                   let%bind inference =
                     prepare_model_job_inference
                       ~run_preparation
                       t
                       actor
                       ~initialization_scope:scope
                       job
                     |> Result.map_error ~f:(fun error -> error.message)
                   in
                   let%bind () = checkpoint () in
                   let execute_owned allocate_inference =
                     execute
                       ~inference_context:inference.context
                       ~allocate_inference
                       ~before_inference_attempt:(fun _attempt ->
                         (match checkpoint () with
                          | Ok () -> ()
                          | Error _ ->
                            raise Chat_response.Ctx.Inference_admission_rejected);
                         (match scope with
                          | None -> ()
                          | Some scope ->
                            (match
                               Agent_session.Session_actor
                               .initialization_model_job_is_current
                                 actor
                                 ~scope
                                 ~job_id:job.id
                                 ~generation:job.generation
                                 ~attempt:job.attempt
                             with
                             | Ok true -> ()
                             | Ok false | Error _ ->
                               raise Chat_response.Ctx.Inference_admission_rejected));
                         match checkpoint () with
                         | Ok () -> ()
                         | Error _ -> raise Chat_response.Ctx.Inference_admission_rejected)
                       ~capture_recipe_target:(fun target ->
                         let open Result.Let_syntax in
                         let check_construction () =
                           Option.value_map
                             construction_checkpoint
                             ~default:(Ok ())
                             ~f:(fun check -> check ())
                         in
                         let%bind () = check_construction () in
                         let%bind () = inference.capture_recipe_target target in
                         (* The actual capture ACK rotates target Store custody.
                          Refresh outside the mailbox before graph allocation. *)
                         check_construction ())
                   in
                   match scope with
                   | Some scope ->
                     execute_owned
                       (Agent_session.Session_actor.initialization_model_allocation
                          actor
                          ~scope
                          ~job)
                   | None ->
                     Agent_session.Session_actor.with_job_execution
                       actor
                       ~job_id:job.id
                       ~generation:job.generation
                       ~attempt:job.attempt
                       ~deadline:None
                       (fun services -> Ok (execute_owned services.allocate_inference))
                     |> Result.map_error ~f:(fun error ->
                       error.Agent_protocol.Error.message)
                     |> Result.join)
               in
               match scope with
               | None -> invoke None
               | Some scope ->
                 Agent_session.Session_actor.with_initialization_model_producer
                   actor
                   ~scope
                   ~f:(fun producer -> invoke (Some producer))))
    in
    { spawn_model; call_model }
  in
  let initialization =
    let scope = !initialization_scope in
    let admission =
      match !actor_ref, scope with
      | Some actor, Some scope ->
        Agent_session.Session_actor.initialization_model_admission actor ~scope
      | (None | Some _), None | None, Some _ ->
        Agent_session.Invocation_capabilities.unavailable.model_jobs
    in
    services ~construction_checkpoint (Constructor { admission; scope })
  in
  Agent_session.Runtime_model_services.
    { initialization
    ; for_execution =
        (fun admission -> services ~construction_checkpoint:None (Installed admission))
    }
;;

let flush_pending_jobs ?run_preparation actor jobs =
  List.fold_result jobs ~init:() ~f:(fun () job ->
    (match run_preparation with
     | None -> Agent_session.Session_actor.add_job actor job
     | Some (Constructor_owner.Initial preparation) ->
       Agent_session.Session_actor.add_run_constructor_job actor ~preparation job
     | Some (Runtime_construction construction) ->
       Agent_session.Session_actor.Runtime_constructor_mutations.add_job
         actor
         ~construction
         job)
    |> Result.map ~f:(fun _ -> ()))
;;

let install_moderator_if_changed
      ?run_preparation
      ?moderator_manager
      actor
      moderator_snapshot
  =
  let open Result.Let_syntax in
  match run_preparation with
  | Some (Constructor_owner.Initial preparation) ->
    Agent_session.Session_actor.checkpoint_run_moderator
      ?moderator_manager
      actor
      ~preparation
      moderator_snapshot
    |> Result.map ~f:ignore
  | Some (Runtime_construction construction) ->
    Agent_session.Session_actor.Runtime_constructor_mutations.checkpoint_moderator
      ?moderator_manager
      actor
      ~construction
      moderator_snapshot
    |> Result.map ~f:ignore
  | None ->
    let%bind state = Agent_session.Session_actor.state actor in
    let%bind moderator_snapshot =
      Agent_session.Moderator_checkpoint.reuse_unchanged_snapshot
        ~previous:state.moderator
        ~incoming:moderator_snapshot
    in
    if Option.equal Jsonaf.exactly_equal state.moderator moderator_snapshot
    then Ok ()
    else
      Agent_session.Session_actor.change_moderator actor moderator_snapshot
      |> Result.map ~f:ignore
;;

let runtime_inference_ports t actor_ref =
  let open Result.Let_syntax in
  let%bind actor =
    Result.of_option
      !actor_ref
      ~error:
        (unavailable
           Invalid_state
           "runtime preparation requires a durably initialized actor")
  in
  t.inference_policy.runtime_inference_ports actor
  |> Result.map_error ~f:(fun error ->
    unavailable
      Invalid_state
      (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
;;

let create_graph_source () =
  Transcript.Source_id.of_string
    ("graph/"
     ^ (Agent_protocol.Id.Transaction.create () |> Agent_protocol.Id.Transaction.to_string)
    )
  |> Result.map_error ~f:(unavailable Internal_error)
;;

let create_graph_tracking ?policy_restoration ?run_preparation t actor_ref =
  let open Result.Let_syntax in
  let%bind actor =
    Result.of_option
      !actor_ref
      ~error:
        (unavailable Invalid_state "inference graph requires an actual durable actor")
  in
  let%bind upstream = runtime_inference_ports t actor_ref in
  let%bind source = create_graph_source () in
  match policy_restoration, run_preparation with
  | Some restoration, _ ->
    Graph_tracking.create_for_policy_restoration actor ~restoration ~source ~upstream
  | None, None -> Graph_tracking.create actor ~source ~upstream
  | None, Some (Constructor_owner.Ordinary preparation) ->
    Graph_tracking.create ~run_preparation:preparation actor ~source ~upstream
  | None, Some (Installed_resume { preparation; _ }) ->
    Graph_tracking.create ~run_preparation:preparation actor ~source ~upstream
  | None, Some (Constructor_owner.Shared _) ->
    Error (unavailable Invalid_state "callback routing cannot issue graph construction")
  | None, Some (Admitted construction) ->
    let%bind construction =
      Result.of_option
        !construction
        ~error:
          (unavailable
             Invalid_state
             "runtime construction graph requires its actual constructor")
    in
    Graph_tracking.create_for_runtime_construction actor ~construction ~source ~upstream
;;

exception Inference_graph_cleanup_failed of Agent_protocol.Error.t

let finish_failed_graph tracking =
  (* Cleanup must not replace the primary construction error or cancellation. *)
  Eio.Cancel.protect (fun () ->
    (try
       ignore (Graph_tracking.seal tracking : (unit, Agent_protocol.Error.t) Result.t)
     with
     | _ -> ());
    try
      ignore (Graph_tracking.finish tracking : (unit, Agent_protocol.Error.t) Result.t)
    with
    | _ -> ())
;;

let with_auxiliary_graph tracking f =
  match f () with
  | Error _ as failure ->
    finish_failed_graph tracking;
    failure
  | exception exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    finish_failed_graph tracking;
    Exn.raise_with_original_backtrace exn backtrace
  | Ok value ->
    Eio.Cancel.protect (fun () ->
      let capture callback =
        try Ok (callback ()) with
        | exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ())
      in
      (* The request scopes have joined before returning. Both
         tracking steps are attempted while its actor and writer remain live. *)
      let sealed = capture (fun () -> Graph_tracking.seal tracking) in
      let finished = capture (fun () -> Graph_tracking.finish tracking) in
      let unwrap = function
        | Ok result -> result
        | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
      in
      let open Result.Let_syntax in
      let%bind () = unwrap sealed in
      let%map () = unwrap finished in
      value)
;;

let prepare_held_input
      t
      ~(entry : Session_registry.entry)
      ~(runtime : Agent_session.Runtime_builder.t)
      ~scope
  =
  let module A = Agent_session in
  let module Store = Agent_store.Session_store in
  let open Result.Let_syntax in
  let%bind execution = A.Session_actor.Held_input_scope.execution scope in
  let%bind () = execution.checkpoint () in
  let%bind handle =
    Result.of_option
      entry.store_handle
      ~error:(unavailable Invalid_state "held input requires an owned session store")
  in
  let%bind () =
    if
      Store.owns_handle t.store handle
      && Agent_protocol.Id.Session.equal
           (Store.Handle.session_id handle)
           execution.request.session_id
    then Ok ()
    else Error (unavailable Permission_denied "held input has a foreign session store")
  in
  let%bind _ =
    Store.Handle.metadata_checked handle |> Result.map_error ~f:protocol_of_store
  in
  let%bind upstream = runtime_inference_ports t (ref (Some entry.actor)) in
  let%bind source = create_graph_source () in
  let%bind tracking =
    Graph_tracking.create_for_held_input entry.actor ~scope ~source ~upstream
  in
  (* This graph belongs to the actual input scope, not to the constructor's
     already-cleared preparation cell. Join and finish it before the Actor can
     publish Parsed_ready or transfer startup into a root Operation. *)
  with_auxiliary_graph tracking (fun () ->
    let%bind () = execution.checkpoint () in
    let services : A.Runtime_input_preparation.Tracking.t =
      { identity =
          Graph_tracking.bind_identity tracking ~allocate:execution.allocate_inference
      ; on_attempt = Graph_tracking.on_attempt tracking
      ; on_observation = Graph_tracking.on_observation tracking
      ; on_completion = Graph_tracking.on_completion tracking
      }
    in
    try runtime.parse_prepared_input ~execution ~tracking:services with
    | Graph_tracking.Rejected error -> Error error)
;;

(* Exact child's factual parent custody. Original returned pin/outer reports
   remain immutable; later explicit repair uses only their same physical witness
   or same normally returned Lease holder after dependent local/graph exit. *)
module Native_parent_cleanup = struct
  module Native = Runtime_owner.Native_borrow_outcome
  module Scope = Runtime_owner.Scope_outcome
  module Failure = Constructor_inference_graph.Failure
  module Repair = Native_resource_lifetime.Parent_cleanup_repair

  type phase =
    | Fresh
    | Entered
    | Completed of unit Native.t

  type t =
    { domain : int
    ; owner : Runtime_owner.t
    ; mutable release : Runtime_owner.Native_release.t option
    ; mutable phase : phase
    }

  let create ~owner =
    { domain = (Stdlib.Domain.self () :> int); owner; release = None; phase = Fresh }
  ;;

  let same_domain t = Int.equal t.domain (Stdlib.Domain.self () :> int)

  let check_domain t =
    if not (same_domain t)
    then invalid_arg "native parent cleanup belongs to another Eio domain"
  ;;

  let begin_original t =
    check_domain t;
    match t.phase with
    | Fresh -> t.phase <- Entered
    | Entered | Completed _ -> invalid_arg "native parent original already entered"
  ;;

  let capture_release t release =
    check_domain t;
    (match t.phase with
     | Entered -> ()
     | Fresh | Completed _ -> invalid_arg "native parent release outside original call");
    match t.release with
    | None -> t.release <- Some release
    | Some _ -> invalid_arg "native parent release already captured"
  ;;

  let record t outcome =
    check_domain t;
    (match t.phase with
     | Entered -> ()
     | Fresh | Completed _ ->
       invalid_arg "native parent cleanup report outside original call");
    (match t.release, Native.Cleanup.pin (Native.cleanup outcome) with
     | None, Not_acquired -> ()
     | Some captured, Acquired { release; _ } when phys_equal captured release -> ()
     | (Some _ | None), (Not_acquired | Acquired _) ->
       invalid_arg "native parent report changed its actual captured release");
    t.phase <- Completed outcome
  ;;

  let original_cleanup t =
    if not (same_domain t)
    then
      Error
        (Failure.Protocol
           (Agent_protocol.Error.invalid_request
              "native parent cleanup belongs to another Eio domain"))
    else (
      match t.phase with
      | Fresh | Entered ->
        Error
          (Failure.Protocol
             (unavailable Conflict "native parent cleanup report is unavailable"))
      | Completed outcome ->
        (match
           Scope.Cleanup.status (Native.Cleanup.combined (Native.cleanup outcome))
         with
         | Never_acquired | Joined -> Ok ()
         | Failed (Protocol error, _) -> Error (Failure.Protocol error)
         | Failed (Raised (exn, backtrace), _) -> Error (Failure.Raised (exn, backtrace))))
  ;;

  module Original = struct
    module CO = Agent_session.Close_observation

    type observation = (unit, Agent_protocol.Error.t) result CO.t

    module Primary = struct
      type t =
        | Positive
        | Callback_alias
        | Preparation_failure of observation
        | Prior_loan_failure of observation
        | Cleanup_alias of observation
        | Own_control of observation
    end

    type t =
      { cleanup : Repair.t
      ; primary : Primary.t
      }

    let current_cleanup t ~current = Repair.observation t.cleanup ~current
    let repair t ~pin ~current = Repair.retry t.cleanup ~pin ~current
    let primary t = t.primary
  end

  module Original_state = struct
    type t =
      | Never_entered
      | Completed of Original.t
  end

  (* Fresh is an explicit original-entry fact, not an absent outcome. Only the
     shared owner after actual Driver completion may use it as no invocation. *)
  let original t ~local =
    let module CO = Agent_session.Close_observation in
    let module D = Agent_session.Cleanup_diagnostic in
    let open Result.Let_syntax in
    let missing_origin () =
      Error
        (unavailable Conflict "native parent original has unavailable producer evidence")
    in
    let selected observation =
      match CO.exit observation with
      | Returned (Ok ()) -> Ok None
      | Returned (Error _) | Raised _ ->
        (match CO.primary observation with
         | Some primary when not (List.is_empty (D.failures primary)) -> Ok (Some primary)
         | None | Some _ -> missing_origin ())
    in
    if not (same_domain t)
    then
      Error
        (Agent_protocol.Error.invalid_request
           "native parent cleanup belongs to another Eio domain")
    else (
      match t.phase with
      | Fresh -> Ok Original_state.Never_entered
      | Entered ->
        Error (unavailable Conflict "native parent cleanup report is unavailable")
      | Completed outcome ->
        let cleanup = Native.Cleanup.observation (Native.cleanup outcome) in
        let%bind _cleanup_selected = selected cleanup in
        let%bind callback_selected =
          selected (Delegated_runtime.Cleanup.Local.observation local)
        in
        let%bind primary =
          match Native.primary outcome with
          | Scope.Returned (Ok ()) ->
            (* A selected negative in the whole Native observation now belongs
               to cleanup, notably a repairable exact returned pin. *)
            (match callback_selected with
             | None -> Ok Original.Primary.Positive
             | Some _ -> missing_origin ())
          | Scope.Returned (Error _) | Scope.Raised _ ->
            let observed = Native.observation outcome in
            let%bind selected = selected observed in
            (match selected with
             | None -> missing_origin ()
             | Some selected ->
               let original_primary =
                 CO.create
                   (match Native.primary outcome with
                    | Scope.Returned result -> CO.Returned result
                    | Raised (exn, trace) -> Raised (exn, trace))
                   ~diagnostics:(CO.diagnostics observed)
                   ~primary:selected
                   ()
               in
               if Option.exists callback_selected ~f:(D.equal selected)
               then Ok Original.Primary.Callback_alias
               else (
                 match Native.preadmission outcome with
                 | Some (Scope.Returned (Error _) | Raised _) ->
                   (* This invocation never acquired a new pin. Existing loans
                      remain the provider's independent cleanup obligation. *)
                   Ok (Original.Primary.Prior_loan_failure original_primary)
                 | None | Some (Scope.Returned (Ok ())) ->
                   if
                     Option.exists (Native.preparation_failure outcome) ~f:(fun failure ->
                       let observed = Native.Preparation_failure.observation failure in
                       Option.exists (CO.primary observed) ~f:(D.equal selected))
                   then Ok (Original.Primary.Preparation_failure original_primary)
                   else if List.mem (CO.diagnostics cleanup) selected ~equal:D.equal
                   then
                     (* Keep its negative raw selection even if this SAME group
                        also appears as positive historical cleanup data. Alias
                        provenance does not make the selected primary success. *)
                     Ok (Original.Primary.Cleanup_alias original_primary)
                   else Ok (Original.Primary.Own_control original_primary)))
        in
        Ok
          (Original_state.Completed
             { Original.cleanup = Repair.create (Native.cleanup outcome) ~owner:t.owner
             ; primary
             }))
  ;;

  let eligible_pin t =
    if not (same_domain t)
    then None
    else (
      match t.phase, t.release with
      | Completed outcome, Some captured ->
        (match
           ( Native.primary outcome
           , Native.Cleanup.pin_only_failure (Native.cleanup outcome) )
         with
         | Returned (Ok ()), Some actual when phys_equal actual captured -> Some actual
         | (Returned _ | Raised _), (Some _ | None) -> None)
      | (Fresh | Entered | Completed _), (Some _ | None) -> None)
  ;;

  (* A failed constructor may still owe the exact acquired pin. This evidence
     alone cannot authorize repair; the shared owner separately requires its
     actual Not_created/Local-joined partial state and completed child graph. *)
  let eligible_preparation_pin t =
    if not (same_domain t)
    then None
    else (
      match t.phase, t.release with
      | Completed outcome, Some captured ->
        (match
           ( Native.preparation_failure outcome
           , Native.Cleanup.pin_only_failure (Native.cleanup outcome) )
         with
         | Some _, Some actual when phys_equal actual captured -> Some actual
         | (None | Some _), (None | Some _) -> None)
      | (Fresh | Entered | Completed _), (None | Some _) -> None)
  ;;
end

module Runtime_close_observation = struct
  module Observation = Agent_session.Close_observation
  module Diagnostic = Agent_session.Cleanup_diagnostic

  let raised exn backtrace =
    let diagnostic =
      Diagnostic.create [ Agent_session.Callback_cleanup.Failure.Raised (exn, backtrace) ]
    in
    Observation.create
      (Raised (exn, backtrace))
      ~diagnostics:[ diagnostic ]
      ~primary:diagnostic
      ()
  ;;

  let capture f =
    match f () with
    | () -> Observation.create (Returned ()) ~diagnostics:[] ()
    | exception exn -> raised exn (Stdlib.Printexc.get_raw_backtrace ())
  ;;

  let failed (observation : unit Observation.t) =
    match Observation.exit observation with
    | Returned () -> false
    | Raised _ -> true
  ;;

  let combine (first : unit Observation.t) (second : unit Observation.t) =
    let primary = if failed first then first else second in
    Observation.create
      (Observation.exit primary)
      ~diagnostics:(Observation.diagnostics first @ Observation.diagnostics second)
      ?primary:(Observation.primary primary)
      ()
  ;;

  (* Materialize the existing legacy protocol-exception wrapper only when
     publishing an actual close result. Keep the supplied producer identity;
     callers retain this value rather than rebuilding it from a later getter. *)
  let of_result observation ~protocol_error =
    let exit =
      match Observation.exit observation with
      | Returned (Ok ()) -> Observation.Returned ()
      | Raised (exn, backtrace) -> Raised (exn, backtrace)
      | Returned (Error error) ->
        (match raise (protocol_error error) with
         | () -> assert false
         | exception exn -> Raised (exn, Stdlib.Printexc.get_raw_backtrace ()))
    in
    Observation.create
      exit
      ~diagnostics:(Observation.diagnostics observation)
      ?primary:
        (match exit with
         | Returned () -> None
         | Raised _ -> Observation.primary observation)
      ()
  ;;

  (* Sequential ownership wrappers used to skip the second operation when the
     first raised. Keep that control law separate from unconditional cleanup. *)
  let continue first ~f = if failed first then first else combine first (f ())
end

module Runtime_result_observation = struct
  module CO = Agent_session.Close_observation
  module O = Native_cleanup_observation

  type 'a t = ('a, Agent_protocol.Error.t) result CO.t

  let raw = O.capture

  let bind observation ~f =
    match CO.exit observation with
    | Returned (Error error) ->
      CO.create
        (Returned (Error error))
        ~diagnostics:(CO.diagnostics observation)
        ?primary:(CO.primary observation)
        ()
    | Raised (exn, trace) ->
      CO.create
        (Raised (exn, trace))
        ~diagnostics:(CO.diagnostics observation)
        ?primary:(CO.primary observation)
        ()
    | Returned (Ok value) ->
      let result = O.capture_observed (fun () -> f value) in
      CO.create
        (CO.exit result)
        ~diagnostics:(CO.diagnostics observation @ CO.diagnostics result)
        ?primary:(CO.primary result)
        ()
  ;;

  (* The existing Result CPS may validate and fail before invoking its callback.
     Only observation DATA crosses its successful branch; no known negative is
     resumed and re-caught to fit that Result boundary. *)
  let through_result f = bind (raw f) ~f:Fn.id
end

module Tracking_cleanup_observation = struct
  module CO = Agent_session.Close_observation
  module Observation = Native_cleanup_observation
  module Close = Runtime_close_observation

  type t =
    { sealed : unit Observation.t
    ; finished : unit Observation.t
    }

  let is_positive t =
    not (Observation.is_negative t.sealed || Observation.is_negative t.finished)
  ;;

  let close_result t ~resource =
    let selected =
      if Close.failed resource
      then resource
      else
        Close.of_result
          (if Observation.is_negative t.sealed then t.sealed else t.finished)
          ~protocol_error:(fun error -> Inference_graph_cleanup_failed error)
    in
    (* Execution is seal, resource, finish; legacy result precedence is
       resource, seal, finish. Diagnostic order must not choose the raw exit. *)
    CO.create
      (CO.exit selected)
      ~diagnostics:
        (CO.diagnostics t.sealed @ CO.diagnostics resource @ CO.diagnostics t.finished)
      ?primary:(if Close.failed selected then CO.primary selected else None)
      ()
  ;;
end

module Fixed_control_observation = struct
  module CO = Agent_session.Close_observation
  module Diagnostic = Agent_session.Cleanup_diagnostic
  module Normalization = Delegated_runtime.Cleanup.Normalization
  module Observation = Native_cleanup_observation

  let unavailable () =
    Error
      (Agent_protocol.Error.create
         Conflict
         ~message:"original scope control has unavailable producer evidence"
         ~retryable:false
         ())
  ;;

  let normalize observation ~normalization =
    match CO.exit observation with
    | Returned (Ok ()) -> Ok observation
    | Returned (Error _) | Raised _ ->
      (match CO.primary observation with
       | None -> unavailable ()
       | Some selected ->
         if List.is_empty (Diagnostic.failures selected)
         then unavailable ()
         else if
           Option.exists normalization ~f:(fun normalization ->
             Diagnostic.equal selected (Normalization.selected normalization))
         then
           Ok (CO.create (Returned (Ok ())) ~diagnostics:(CO.diagnostics observation) ())
         else Ok observation)
  ;;

  module Normalized_delivery = struct
    module Ancestry = Independent_resources.Cleanup
    module Driver = Delegated_runtime.Cleanup

    type t = Diagnostic.t

    let of_original original ~ancestry =
      let local = Driver.Original.local original in
      match
        ( Driver.Original.normalization original
        , CO.exit (Driver.Original.terminal original)
        , Driver.Local.status local
        , CO.exit (Driver.Local.observation local) )
      with
      | Some normalization, Returned (Ok ()), Joined, Returned (Ok ()) ->
        (match CO.exit (Normalization.original normalization) with
         | Raised (Eio.Cancel.Cancelled _, _) ->
           (match Ancestry.Snapshot.cleanup ancestry with
            | Error _ -> None
            | Ok factual ->
              let selected = Normalization.selected normalization in
              let excluded = Driver.Local.diagnostics local @ CO.diagnostics factual in
              List.find_map
                (Ancestry.Snapshot.own_post_callback_checks ancestry)
                ~f:(fun check ->
                  if Ancestry.Own_post_callback_check.eligible check ~selected ~excluded
                  then Some (Ancestry.Own_post_callback_check.diagnostic check)
                  else None))
         | Returned _ | Raised _ -> None)
      | _ -> None
    ;;

    (* This effect belongs to the elected successful owner publication, never
       observation/getter code. The singleton receipt excludes other supporting
       failures, callbacks, Local and actual factual-cleanup groups. *)
    let acknowledge diagnostic =
      ignore
        (Diagnostic.take_legacy_diagnostic_exn ~primary:diagnostic [ diagnostic ]
         : (Diagnostic.t * Agent_session.Callback_cleanup.Failure.t) option)
    ;;
  end

  (* Only original own-scope controls reach this projection. Local release,
     runtime close, revocation and current cleanup never pass through it. A
     positive empty control partition establishes no resource custody. *)
  let observe controls ~normalization =
    List.fold_result controls ~init:(Observation.return ()) ~f:(fun combined control ->
      Result.map (normalize control ~normalization) ~f:(Observation.combine combined))
  ;;
end

module Shared_tracking_cleanup = struct
  module B = Agent_session.Runtime_builder
  module CO = Agent_session.Close_observation
  module O = Native_cleanup_observation
  module Close = Runtime_close_observation
  module Driver = Delegated_runtime.Cleanup
  module Ancestry = Independent_resources.Cleanup
  module Parent = Native_parent_cleanup
  module Repair = Native_resource_lifetime.Parent_cleanup_repair

  module Resource = struct
    type t =
      | Ordinary of B.t
      | Owned of
          { driver : Driver.t
          ; parent : Parent.t
          }
      | Independent of
          { driver : Driver.t
          ; ancestry : Ancestry.t
          }
  end

  module Entry = struct
    type t =
      | Partial
      | Runtime
  end

  module Original = struct
    type t =
      | Ordinary of unit CO.t
      | Owned of
          { driver : Driver.Original.t
          ; parent : (Parent.Original_state.t, Agent_protocol.Error.t) result
          }
      | Independent of Driver.Original.t
      | Join_failed of unit CO.t
      | Join_refused of Agent_protocol.Error.t
  end

  type completed =
    { graph : Tracking_cleanup_observation.t
    ; resource : Original.t
    ; repair : Repair.Current.t option
    ; original : unit CO.t
    ; latest : unit CO.t
    ; normalized_delivery : Fixed_control_observation.Normalized_delivery.t option
    }

  type phase =
    | Open
    | Running of unit CO.t Eio.Promise.t
    | Complete of completed
    | Fixed_escape of unit CO.t

  type t =
    { domain : int
    ; tracking : Graph_tracking.t
    ; resource : Resource.t
    ; phase : phase Atomic.t
    }

  let create ~tracking ~resource =
    { domain = (Stdlib.Domain.self () :> int)
    ; tracking
    ; resource
    ; phase = Atomic.make Open
    }
  ;;

  let same_domain t = Int.equal t.domain (Stdlib.Domain.self () :> int)
  let positive () = CO.create (Returned ()) ~diagnostics:[] ()

  (* Lifecycle/missing-evidence refusals are not producer failures. The actual
     closer can return this negative raw projection, but no diagnostic is minted
     by a getter or by the absence of a receipt. *)
  let refusal error =
    Close.of_result
      (CO.create (Returned (Error error)) ~diagnostics:[] ())
      ~protocol_error:(fun error -> Runtime_owner.Cleanup_failed error)
  ;;

  let conflict message = unavailable Conflict message

  let observe_close f =
    match f () with
    | observed -> observed
    | exception exn -> Close.raised exn (Stdlib.Printexc.get_raw_backtrace ())
  ;;

  let driver_of_resource = function
    | Resource.Ordinary _ -> None
    | Owned { driver; _ } | Independent { driver; _ } -> Some driver
  ;;

  let partial_ready t =
    match driver_of_resource t.resource with
    | None -> true
    | Some driver ->
      (match Driver.adoption driver with
       | Original_running -> false
       | Not_created | Closed_runtime _ -> true)
  ;;

  let not_created t =
    Option.exists (driver_of_resource t.resource) ~f:(fun driver ->
      match Driver.adoption driver with
      | Not_created -> true
      | Original_running | Closed_runtime _ -> false)
  ;;

  let original_resource t =
    match t.resource with
    | Ordinary runtime ->
      Original.Ordinary (observe_close (fun () -> B.close_reported runtime))
    | Owned { driver; parent } ->
      (match Driver.join_original driver with
       | Error error -> Original.Join_refused error
       | Ok observed ->
         (match CO.exit observed with
          | Raised (exn, trace) ->
            Original.Join_failed
              (CO.create
                 (Raised (exn, trace))
                 ~diagnostics:(CO.diagnostics observed)
                 ?primary:(CO.primary observed)
                 ())
          | Returned original ->
            Original.Owned
              { driver = original
              ; parent = Parent.original parent ~local:(Driver.Original.local original)
              }))
    | Independent { driver; _ } ->
      (match Driver.join_original driver with
       | Error error -> Original.Join_refused error
       | Ok observed ->
         (match CO.exit observed with
          | Raised (exn, trace) ->
            Original.Join_failed
              (CO.create
                 (Raised (exn, trace))
                 ~diagnostics:(CO.diagnostics observed)
                 ?primary:(CO.primary observed)
                 ())
          | Returned original -> Original.Independent original))
  ;;

  let result_close observed =
    Close.of_result observed ~protocol_error:(fun error ->
      Runtime_owner.Cleanup_failed error)
  ;;

  let driver_close observed =
    Close.of_result observed ~protocol_error:(fun error ->
      Delegated_runtime.Cleanup_failed error)
  ;;

  let completed_partial t ~entry original =
    match entry with
    | Entry.Runtime -> false
    | Partial ->
      not_created t
      && Driver.Local.equal_status
           (Driver.Local.status (Driver.Original.local original))
           Joined
  ;;

  let local_projection t ~entry original =
    let local = Driver.Original.local original in
    let observed = Driver.Local.observation local in
    if completed_partial t ~entry original
    then
      (* The constructor already delivered its body error and never returned a
         runtime. Keep its groups, but inspect all real cleanup debts separately. *)
      CO.create (Returned ()) ~diagnostics:(CO.diagnostics observed) ()
    else (
      let closed = driver_close observed in
      if
        (not (Close.failed closed))
        && not (Driver.Local.equal_status (Driver.Local.status local) Joined)
      then (
        let missing =
          refusal
            (conflict "delegated local cleanup has incomplete or failed custody evidence")
        in
        CO.create (CO.exit missing) ~diagnostics:(CO.diagnostics observed) ())
      else closed)
  ;;

  let controls original own =
    Fixed_control_observation.observe
      (Option.to_list (Driver.Original.outer_control original) @ own)
      ~normalization:(Driver.Original.normalization original)
  ;;

  let snapshot ancestry ~not_created =
    let open Result.Let_syntax in
    let%bind current = Ancestry.snapshot ancestry in
    match current with
    | Some current -> Ok current
    | None when not_created -> Ancestry.finish_without_entry ancestry
    | None -> Error (conflict "independent original ancestry has not completed")
  ;;

  module Ancestry_read = struct
    type t =
      | Observed of Ancestry.Snapshot.t
      | Refused of
          { refusal : Agent_protocol.Error.t
          ; current : Ancestry.Snapshot.t option
          }
  end

  let refused_ancestry ancestry refusal =
    let current =
      match Ancestry.snapshot ancestry with
      | Ok current -> current
      | Error _ -> None
    in
    Ancestry_read.Refused { refusal; current }
  ;;

  let update_ancestry ancestry ~retry ~not_created =
    if not retry
    then (
      match snapshot ancestry ~not_created with
      | Ok current -> Ancestry_read.Observed current
      | Error refusal -> refused_ancestry ancestry refusal)
    else (
      match Ancestry.retry_observed ancestry with
      | Completed current -> Ancestry_read.Observed current
      | Stopped { refusal; current } -> Refused { refusal; current = Some current }
      | Not_started refusal ->
        (match Ancestry.snapshot ancestry with
         | Ok None when not_created ->
           (match Ancestry.finish_without_entry ancestry with
            | Ok current -> Observed current
            | Error refusal -> Refused { refusal; current = None })
         | Ok current -> Refused { refusal; current }
         | Error _ -> Refused { refusal; current = None }))
  ;;

  let ancestry_diagnostics current =
    let original =
      Cleanup_original_view.diagnostics (Ancestry.Snapshot.original_view current)
    in
    let cleanup =
      match Ancestry.Snapshot.cleanup current with
      | Ok observed -> CO.diagnostics observed
      | Error _ -> []
    in
    let controls =
      match Ancestry.Snapshot.fixed_controls current with
      | Ok controls -> List.concat_map controls ~f:CO.diagnostics
      | Error _ -> []
    in
    original @ cleanup @ controls
  ;;

  module Resource_projection = struct
    type t =
      { observation : unit CO.t
      ; normalized_delivery : Fixed_control_observation.Normalized_delivery.t option
      }

    let plain observation = { observation; normalized_delivery = None }
  end

  let ancestry_refusal error current =
    let observed = refusal error in
    CO.create
      (CO.exit observed)
      ~diagnostics:(Option.value_map current ~default:[] ~f:ancestry_diagnostics)
      ()
  ;;

  let independent_projection t ~entry ~retry original ancestry =
    match update_ancestry ancestry ~retry ~not_created:(not_created t) with
    | Ancestry_read.Refused { refusal; current } ->
      Ok (Resource_projection.plain (ancestry_refusal refusal current))
    | Observed current ->
      let projected =
        let open Result.Let_syntax in
        let%bind own =
          if completed_partial t ~entry original
          then Ancestry.Snapshot.cleanup_controls current
          else Ancestry.Snapshot.fixed_controls current
        in
        let%bind fixed = controls original own in
        let%map factual = Ancestry.Snapshot.cleanup current in
        Close.combine
          (result_close fixed)
          (Close.combine (local_projection t ~entry original) (result_close factual))
      in
      (match projected with
       | Error refusal ->
         Ok (Resource_projection.plain (ancestry_refusal refusal (Some current)))
       | Ok combined ->
         if
           (not (Close.failed combined)) && not (Ancestry.Snapshot.custody_joined current)
         then
           Ok
             (Resource_projection.plain
                (ancestry_refusal
                   (conflict "independent original ancestry custody is not joined")
                   (Some current)))
         else
           Ok
             { Resource_projection.observation =
                 CO.create
                   (CO.exit combined)
                   ~diagnostics:(CO.diagnostics combined @ ancestry_diagnostics current)
                   ?primary:(CO.primary combined)
                   ()
             ; normalized_delivery =
                 Fixed_control_observation.Normalized_delivery.of_original
                   original
                   ~ancestry:current
             })
  ;;

  let parent_projection t = function
    | Error error -> Error error
    | Ok Parent.Original_state.Never_entered ->
      if not_created t
      then Ok None
      else
        Error (conflict "returned delegated runtime has no original native parent scope")
    | Ok (Completed original_parent) -> Ok (Some original_parent)
  ;;

  let owned_projection t ~entry original parent ~repair =
    let open Result.Let_syntax in
    let%bind parent = parent_projection t parent in
    let%bind own =
      match parent with
      | None -> Ok []
      | Some parent ->
        (match Parent.Original.primary parent with
         | Positive | Callback_alias -> Ok []
         | Own_control observed -> Ok [ observed ]
         | Preparation_failure _ | Prior_loan_failure _ | Cleanup_alias _ -> Ok [])
    in
    let%bind fixed = controls original own in
    let primary_alias =
      match parent with
      | None -> positive ()
      | Some parent ->
        (match Parent.Original.primary parent with
         | Positive | Callback_alias | Own_control _ -> positive ()
         | Preparation_failure observed ->
           if completed_partial t ~entry original
           then positive ()
           else result_close observed
         | Prior_loan_failure observed | Cleanup_alias observed -> result_close observed)
    in
    let cleanup =
      match parent with
      | None -> O.return ()
      | Some parent -> Parent.Original.current_cleanup parent ~current:repair
    in
    Ok
      (Close.combine
         (result_close fixed)
         (Close.combine
            primary_alias
            (Close.combine (local_projection t ~entry original) (result_close cleanup))))
  ;;

  let resource_projection t ~entry ~retry resource ~repair =
    match t.resource, resource with
    | Ordinary _, Original.Ordinary observed -> Ok (Resource_projection.plain observed)
    | Owned _, Original.Owned { driver; parent } ->
      Result.map
        (owned_projection t ~entry driver parent ~repair)
        ~f:Resource_projection.plain
    | Independent { ancestry; _ }, Original.Independent original ->
      independent_projection t ~entry ~retry original ancestry
    | _, Original.Join_failed observed -> Ok (Resource_projection.plain observed)
    | _, Original.Join_refused error -> Error error
    | ( (Ordinary _ | Owned _ | Independent _)
      , (Original.Ordinary _ | Owned _ | Independent _) ) ->
      invalid_arg "shared tracking cleanup changed its original resource family"
  ;;

  let original_projection t ~entry resource current =
    let original =
      match resource with
      | Original.Ordinary observed | Join_failed observed -> observed
      | Join_refused error -> refusal error
      | Owned { driver; _ } | Independent driver ->
        if completed_partial t ~entry driver
        then
          CO.create
            (Returned ())
            ~diagnostics:(CO.diagnostics (Driver.Original.terminal driver))
            ()
        else driver_close (Driver.Original.terminal driver)
    in
    Close.combine original current
  ;;

  let retry_step previous f = if O.is_negative previous then O.capture f else previous

  let repair_parent t ~entry resource ~graph previous =
    match t.resource, resource with
    | ( Resource.Owned { parent; _ }
      , Original.Owned { driver; parent = Ok (Parent.Original_state.Completed original) }
      )
      when Tracking_cleanup_observation.is_positive graph
           && Driver.Local.equal_status
                (Driver.Local.status (Driver.Original.local driver))
                Joined ->
      let pin =
        match Parent.eligible_pin parent with
        | Some pin -> Some pin
        | None ->
          if completed_partial t ~entry driver
          then Parent.eligible_preparation_pin parent
          else None
      in
      (match Parent.Original.repair original ~pin ~current:previous with
       | Error _ -> previous, false
       | Ok current -> current, true)
    | (Ordinary _ | Owned _ | Independent _), _ -> previous, false
  ;;

  let perform t ~entry previous =
    let first = Option.is_none previous in
    let sealed =
      match previous with
      | None -> O.capture (fun () -> Graph_tracking.seal t.tracking)
      | Some previous ->
        retry_step previous.graph.sealed (fun () -> Graph_tracking.seal t.tracking)
    in
    let resource =
      match previous with
      | None ->
        (match original_resource t with
         | original -> original
         | exception exn ->
           Original.Join_failed (Close.raised exn (Stdlib.Printexc.get_raw_backtrace ())))
      | Some previous -> previous.resource
    in
    let repair = Option.bind previous ~f:(fun previous -> previous.repair) in
    let capture_projection f =
      match f () with
      | result -> result
      | exception exn ->
        Ok
          (Resource_projection.plain
             (Close.raised exn (Stdlib.Printexc.get_raw_backtrace ())))
    in
    let current =
      capture_projection (fun () ->
        resource_projection t ~entry ~retry:(not first) resource ~repair)
    in
    (* Finish always runs, even after a seal/resource negative. Successful legs
       retain their actual old observation and never replay. *)
    let finished =
      match previous with
      | None -> O.capture (fun () -> Graph_tracking.finish t.tracking)
      | Some previous ->
        retry_step previous.graph.finished (fun () -> Graph_tracking.finish t.tracking)
    in
    let graph = { Tracking_cleanup_observation.sealed; finished } in
    let repaired, attempted_repair =
      if first then repair, false else repair_parent t ~entry resource ~graph repair
    in
    let current =
      if attempted_repair
      then
        capture_projection (fun () ->
          resource_projection t ~entry ~retry:false resource ~repair:repaired)
      else current
    in
    let projected, normalized_delivery =
      match current with
      | Ok projection -> projection.observation, projection.normalized_delivery
      | Error error -> refusal error, None
    in
    let selected =
      if first then original_projection t ~entry resource projected else projected
    in
    let latest = Tracking_cleanup_observation.close_result graph ~resource:selected in
    let original =
      Option.value_map previous ~default:latest ~f:(fun previous -> previous.original)
    in
    let latest =
      if first
      then latest
      else
        CO.create
          (CO.exit latest)
          ~diagnostics:(CO.diagnostics original @ CO.diagnostics latest)
          ?primary:(CO.primary latest)
          ()
    in
    { graph; resource; repair = repaired; original; latest; normalized_delivery }
  ;;

  let rec close t ~entry () =
    if not (same_domain t)
    then
      refusal
        (Agent_protocol.Error.invalid_request
           "shared tracking closer belongs to another domain")
    else if
      match entry with
      | Entry.Partial -> not (partial_ready t)
      | Runtime -> false
    then refusal (conflict "partial delegated driver original has not completed")
    else
      Eio.Cancel.protect (fun () ->
        match Atomic.get t.phase with
        | Running pending -> Eio.Promise.await pending
        | Fixed_escape observed -> observed
        | Complete previous when not (Close.failed previous.latest) -> previous.latest
        | (Open | Complete _) as before ->
          let pending, resolver = Eio.Promise.create () in
          if not (Atomic.compare_and_set t.phase before (Running pending))
          then close t ~entry ()
          else (
            let previous =
              match before with
              | Open -> None
              | Complete previous -> Some previous
              | Running _ | Fixed_escape _ -> assert false
            in
            match
              let completed = perform t ~entry previous in
              if not (Close.failed completed.latest)
              then
                Option.iter
                  completed.normalized_delivery
                  ~f:Fixed_control_observation.Normalized_delivery.acknowledge;
              completed
            with
            | completed ->
              Atomic.set t.phase (Complete completed);
              Eio.Promise.resolve resolver completed.latest;
              completed.latest
            | exception exn ->
              let escaped = Close.raised exn (Stdlib.Printexc.get_raw_backtrace ()) in
              Atomic.set t.phase (Fixed_escape escaped);
              Eio.Promise.resolve resolver escaped;
              escaped))
  ;;

  let partial_closer t = B.Close.reported (close t ~entry:Entry.Partial)
  let runtime_closer t = B.Close.reported (close t ~entry:Entry.Runtime)
end

let tracked_runtime ~cleanup (runtime : Agent_session.Runtime_builder.t) =
  { runtime with close = Shared_tracking_cleanup.runtime_closer cleanup }
;;

let resolve_state_inference_context t (state : Agent_session.Session_state.t) =
  match Inference.Selection.view state.spec.inference_target with
  | Unresolved ->
    Error
      (unavailable
         Migration_required
         "execution requires an explicitly approved persisted inference target")
  | Captured target ->
    t.inference_policy.resolve_inference_context target
    |> Result.map_error ~f:(fun error ->
      unavailable
        Invalid_state
        (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
;;

let original_source_lease (t : t) ~sw ~revision =
  let receipt = (Agent_session.Prompt_revision.artifact revision).source_receipt in
  let selection =
    Option.bind receipt ~f:(fun receipt ->
      Agent_session.Prompt_catalog.source_selection
        t.prompts
        (Agent_store.Prompt_source_receipt.definition_id receipt))
  in
  Agent_session.Prompt_source_lease.create
    receipt
    ~selection
    ~sw
    ~checkpoint:Eio.Fiber.check
;;

let source_binding (t : t) ~source_lease =
  match t.child_sources with
  | None -> Ok None
  | Some policy ->
    let open Result.Let_syntax in
    let%map artifacts =
      Agent_store.Prompt_artifact_store.create
        ~env:t.env
        ~root:
          (Agent_store.Data_root.prompt_artifacts_path
             (Agent_store.Session_store.data_root t.store))
      |> Result.map_error ~f:protocol_of_store
    in
    Some
      (Child_source_policy.bind
         policy
         ~tool_contract:Chatml_compilation.Tool_contract.Standard
         ~active_agent_calls:Agent_session.Selected_agent_depth.Limits.default
         ~content_limits:t.content_limits
         ~artifact_store:artifacts
         ~source_lease)
;;

let source_attachment_error error =
  unavailable Invalid_state (Core.Error.to_string_hum error)
;;

let restore_authored_child
      t
      ~artifacts
      ~source
      (record : Agent_store.Delegation_store.record)
  =
  let module B = Chat_response.Background_request.Agent_artifact in
  let module Path = Source.Portable_path in
  let module Source = Agent_session.Authored_agent_source in
  let open Result.Let_syntax in
  let%bind manifest_sha256 =
    Chatml_source.Digest.of_hex record.admission.manifest_sha256
    |> Result.map_error ~f:(fun _ ->
      protocol_of_store
        (Agent_store.Store_error.Corrupt "authored artifact digest is invalid"))
  in
  let%bind root_relative_path =
    Path.create (Source.identity source).root_relative_path
    |> Result.map_error ~f:(fun _ ->
      protocol_of_store
        (Agent_store.Store_error.Corrupt "authored artifact member is invalid"))
  in
  Agent_session.Prompt_child_source.restore
    ~artifact_store:artifacts
    ~definition:
      (Agent_session.Prompt_revision.definition (Source.defining_revision source))
    ~content_limits:t.content_limits
    (B.create
       ~revision_id:record.admission.revision_id
       ~manifest_sha256
       ~root_relative_path)
    ~checkpoint:Eio.Fiber.check
;;

let restore_authored_code t ~artifacts ~source record =
  restore_authored_child t ~artifacts ~source record
  |> Result.map ~f:Agent_session.Prompt_child_source.revision
;;

(* Only actual Factory allocation/entry paths construct this private tuple.
   It is association DATA; source binding and selected execution remain checked
   by the authentic Actor/Owner receivers. Pre-publication children use the same
   owned Handle/Actor/Owner instead of inventing a temporary registry entry. *)
module Source_target = struct
  type t =
    { actor : Agent_session.Session_actor.t
    ; runtime : Runtime_owner.t
    ; store_handle : Agent_store.Session_store.Handle.t option
    }

  let of_entry (entry : Session_registry.entry) =
    { actor = entry.actor; runtime = entry.runtime; store_handle = entry.store_handle }
  ;;
end

module Native_origin_leaf = struct
  type t =
    { domain : int
    ; target : Source_target.t
    ; consumer : Runtime_owner.Native_consumer.t
    ; reference : Agent_store.Delegation_store.Reference.t
    }

  let create ~target ~consumer ~reference =
    { domain = (Stdlib.Domain.self () :> int); target; consumer; reference }
  ;;

  let check leaf t =
    let module A = Agent_session in
    let module D = Agent_store.Delegation_store in
    let module S = Agent_store.Session_store in
    let module P = Agent_protocol in
    let open Result.Let_syntax in
    let%bind () =
      if Int.equal leaf.domain (Stdlib.Domain.self () :> int)
      then Ok ()
      else Error (P.Error.invalid_request "native origin belongs to another domain")
    in
    let target = leaf.target in
    let%bind () =
      Runtime_owner.Native_consumer.check_owner leaf.consumer ~owner:target.runtime
    in
    let%bind handle =
      Result.of_option
        target.store_handle
        ~error:(unavailable Invalid_state "native origin has no actual Store Handle")
    in
    let%bind () =
      if
        S.owns_handle t.store handle
        && Runtime_owner.belongs_to_actor target.runtime target.actor
        && Option.exists
             (A.Session_actor.runtime_source_owner_identity target.actor)
             ~f:(A.Runtime_source_owner.matches t.runtime_source_owner)
      then Ok ()
      else
        Error
          (unavailable
             Permission_denied
             "native origin is not this Factory's actual owner")
    in
    let%bind _ =
      S.Handle.metadata_checked handle |> Result.map_error ~f:protocol_of_store
    in
    let%bind () =
      match Session_registry.find t.registry (S.Handle.session_id handle) with
      | None -> Ok () (* Actual pre-publication tuple, not a fabricated Registry entry. *)
      | Some actual ->
        if
          phys_equal actual.actor target.actor
          && phys_equal actual.runtime target.runtime
          && Option.exists actual.store_handle ~f:(phys_equal handle)
        then Ok ()
        else Error (unavailable Permission_denied "native origin was replaced")
    in
    let%bind state = A.Session_actor.state target.actor in
    let%bind () =
      Runtime_owner.Native_consumer.check_owner leaf.consumer ~owner:target.runtime
    in
    if
      P.Id.Session.equal state.identity.session_id (S.Handle.session_id handle)
      && P.Id.Session.equal state.identity.session_id leaf.reference.child_session_id
      && P.Id.Prompt_revision.equal
           state.spec.prompt_revision_id
           leaf.reference.revision_id
      && Option.equal D.Reference.equal state.spec.delegation (Some leaf.reference)
    then Ok state
    else Error (unavailable Permission_denied "native origin's original leaf changed")
  ;;
end

let native_parent_metadata t (state : Agent_session.Session_state.t) =
  let module D = Agent_store.Delegation_store in
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let%bind reference =
    Result.of_option
      state.spec.delegation
      ~error:(unavailable Permission_denied "native source has no private parent")
  in
  let%bind record =
    D.resolve (Agent_store.Session_store.delegations t.store) reference
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind () =
    match record.stage, record.revocation with
    | Linked, None
      when D.Reference.equal reference (D.reference record)
           && P.Id.Session.equal state.identity.session_id reference.child_session_id
           && P.Id.Prompt_revision.equal
                state.spec.prompt_revision_id
                reference.revision_id -> Ok ()
    | (Reserved | Artifact_installed | Child_installed | Linked), _ ->
      Error (unavailable Permission_denied "native source private parent changed")
  in
  let%bind parent, current = t.native_metadata_target record.key.parent_session_id in
  if
    P.Id.Session.equal current.identity.session_id record.key.parent_session_id
    && Int.equal current.identity.generation record.key.parent_generation
  then Ok (parent, record, current)
  else Error (unavailable Permission_denied "native parent metadata changed generation")
;;

let native_parent_record t state =
  let%map.Result parent, record, _ = native_parent_metadata t state in
  parent, record
;;

let native_path_host t (leaf : Native_origin_leaf.t) =
  let module A = Agent_session in
  let state id =
    if Agent_protocol.Id.Session.equal id leaf.reference.child_session_id
    then Native_origin_leaf.check leaf t
    else Result.map (t.native_metadata_target id) ~f:snd
  in
  A.Delegation_authority.Resource_path.Host.
    { state
    ; resolve =
        (fun reference ->
          Agent_store.Delegation_store.resolve
            (Agent_store.Session_store.delegations t.store)
            reference
          |> Result.map_error ~f:protocol_of_store)
    ; moderation =
        (fun id -> Result.bind (state id) ~f:Native_resource_authority.moderation_source)
    ; authorize_independent = authorize_independent t
    }
;;

let native_observe_origin t leaf prefix ~expected =
  let module Path = Agent_session.Delegation_authority.Resource_path in
  let open Result.Let_syntax in
  let%bind actual_leaf = Native_origin_leaf.check leaf t in
  let%bind observed =
    Path.observe_prefix
      ~moderation_current:(native_current_moderation t)
      prefix
      ~source_owner:t.runtime_source_owner
      ~host:(native_path_host t leaf)
      ~actual_leaf
  in
  let%bind () =
    Path.Observation.check_prefix observed ~source_owner:t.runtime_source_owner ~prefix
  in
  let actual = Path.Observation.state observed in
  let%bind source = native_current_source t actual in
  let%bind basis =
    Native_resource_authority.Basis.capture_resource_path
      ?installed_source:(Native_current_source.source source)
      observed
  in
  let%bind () = Native_current_source.check source ~expected in
  let%bind () =
    Native_resource_authority.Basis.check
      ?installed_source:(Native_current_source.source source)
      basis
      ~expected
  in
  let%bind _ = Native_origin_leaf.check leaf t in
  let%bind current = Native_current_source.refresh source ~expected in
  let%map () =
    Agent_session.Delegation_authority.check_invocation_owner
      (Path.Observation.record observed)
      current
  in
  observed
;;

let native_resource_origin t ~target ~consumer ~reference =
  let module A = Agent_session in
  let module D = Agent_store.Delegation_store in
  let module P = Agent_protocol in
  let module Path = A.Delegation_authority.Resource_path in
  let open Result.Let_syntax in
  let leaf = Native_origin_leaf.create ~target ~consumer ~reference in
  let%bind actual_leaf = Native_origin_leaf.check leaf t in
  let rec collect visited (state : A.Session_state.t) =
    if
      List.length visited >= t.limits.delegation_max_depth
      || List.mem visited state.identity.session_id ~equal:P.Id.Session.equal
    then
      Error
        (unavailable
           Permission_denied
           "delegation.ancestry_limit: cyclic or excessive ancestry")
    else (
      let%bind _, record, parent_state = native_parent_metadata t state in
      let%map rest =
        match parent_state.spec.delegation with
        | None -> Ok []
        | Some _ -> collect (state.identity.session_id :: visited) parent_state
      in
      record :: rest)
  in
  let%bind records = collect [] actual_leaf in
  let%bind path =
    Path.of_records
      ~source_owner:t.runtime_source_owner
      ~max_depth:t.limits.delegation_max_depth
      ~actual_leaf
      ~reference
      ~records
  in
  let%map _ = Native_origin_leaf.check leaf t in
  Runtime_owner.Native_resource_origin.create
    ~source_owner:t.runtime_source_owner
    ~route:(Ancestry (Path.first path))
    ~authorize:(fun ~route ~target:expected ->
      match route with
      | Direct _ ->
        Error (unavailable Permission_denied "native ancestry origin changed route")
      | Ancestry prefix ->
        Result.map (native_observe_origin t leaf prefix ~expected) ~f:(fun observed ->
          Runtime_owner.Native_resource_origin.Validation.Ancestry observed))
;;

let native_parent_origin t ~origin ~target ~consumer ~reference =
  let module Origin = Runtime_owner.Native_resource_origin in
  let module Path = Agent_session.Delegation_authority.Resource_path in
  let module D = Agent_store.Delegation_store in
  let open Result.Let_syntax in
  let%bind selected =
    match Origin.route origin with
    | Direct _ -> native_resource_origin t ~target ~consumer ~reference
    | Ancestry _ ->
      let%bind next = Origin.parent origin in
      Result.of_option
        next
        ~error:(unavailable Permission_denied "native origin omitted its actual parent")
  in
  let current =
    match Origin.route selected with
    | Direct current -> current
    | Ancestry prefix -> Path.Prefix.reference prefix
  in
  if D.Reference.equal reference current
  then Ok selected
  else Error (unavailable Permission_denied "native origin has a different parent edge")
;;

let native_parent_checked t state ~check =
  let open Result.Let_syntax in
  let%bind () = check () in
  let%bind parent, record = native_parent_record t state in
  let%map () = check () in
  parent, record
;;

let with_parent_native_origin_source_resources_observed
      t
      owner
      ~origin
      ~(physical_target : Source_target.t)
      ~consumer
      ~capture_release
      ~f
  =
  let reference =
    match Runtime_owner.Native_resource_origin.route origin with
    | Direct reference -> reference
    | Ancestry prefix ->
      Agent_session.Delegation_authority.Resource_path.Prefix.reference prefix
  in
  let physical = Native_origin_leaf.create ~target:physical_target ~consumer ~reference in
  let check_physical () =
    let open Result.Let_syntax in
    let%bind state = Native_origin_leaf.check physical t in
    let%bind parent, record = native_parent_record t state in
    let%bind () =
      if
        phys_equal parent.runtime owner
        && Runtime_owner.belongs_to_actor owner parent.actor
        && Agent_store.Delegation_store.Reference.equal
             (Agent_store.Delegation_store.reference record)
             reference
      then Ok ()
      else
        Error
          (unavailable
             Permission_denied
             "native resource parent differs from its actual provider Owner")
    in
    Runtime_owner.Native_consumer.check_owner consumer ~owner:physical_target.runtime
  in
  let guarded ~check ~custody ~source resources =
    let check_current () =
      let open Result.Let_syntax in
      let%bind () = check_physical () in
      let%bind () = check () in
      check_physical ()
    in
    Runtime_result_observation.bind
      (Runtime_result_observation.raw check_current)
      ~f:(fun () -> f ~check:check_current ~custody ~source resources)
  in
  Runtime_owner.with_native_source_resources_for_origin_observed
    owner
    ~consumer
    ~source_owner:t.runtime_source_owner
    ~origin
    ~capture_release
    ~f:guarded
;;

(* This adapter closes over the actual caller-selected child target. The Owner
   receives only its per-consumer Reference/guard, never a new source permission. *)
let with_parent_native_resources_using
      ?consumer
      ~borrow
      t
      owner
      ~reference
      ~(target : Source_target.t)
      ~capture_release
      ~f
  =
  let module A = Agent_session.Session_actor in
  let module D = Agent_store.Delegation_store in
  let open Result.Let_syntax in
  let authorize ~reference:current ~target:parent_state =
    let%bind () =
      Option.value_map consumer ~default:(Ok ()) ~f:(fun consumer ->
        Runtime_owner.Native_consumer.check_owner consumer ~owner:target.runtime)
    in
    let%bind () =
      if
        D.Reference.equal reference current
        && Runtime_owner.belongs_to_actor target.runtime target.actor
        && Option.exists
             (A.runtime_source_owner_identity target.actor)
             ~f:(Agent_session.Runtime_source_owner.matches t.runtime_source_owner)
      then Ok ()
      else
        Error (unavailable Permission_denied "native source consumer association changed")
    in
    let%bind handle =
      Result.of_option
        target.store_handle
        ~error:
          (unavailable Invalid_state "native source consumer has no actual Store Handle")
    in
    let%bind () =
      if Agent_store.Session_store.owns_handle t.store handle
      then Ok ()
      else
        Error (unavailable Permission_denied "native source consumer has a foreign Store")
    in
    let%bind _ =
      Agent_store.Session_store.Handle.metadata_checked handle
      |> Result.map_error ~f:protocol_of_store
    in
    let%bind child = A.state target.actor in
    let%bind () =
      if
        Agent_protocol.Id.Session.equal
          child.identity.session_id
          reference.child_session_id
        && Agent_protocol.Id.Session.equal
             (Agent_store.Session_store.Handle.session_id handle)
             child.identity.session_id
        && Option.equal D.Reference.equal child.spec.delegation (Some reference)
      then Ok ()
      else
        Error
          (unavailable Permission_denied "native source consumer private target changed")
    in
    let%bind parent, record = generated_parent_native t child in
    if
      Runtime_owner.belongs_to_actor owner parent.actor
      && phys_equal parent.runtime owner
      && D.Reference.equal (D.reference record) reference
      && Agent_protocol.Id.Session.equal
           parent_state.Agent_session.Session_state.identity.session_id
           record.key.parent_session_id
    then Ok ()
    else
      Error
        (unavailable
           Permission_denied
           "native source parent differs from private admission")
  in
  borrow
    ?consumer
    owner
    ~source_owner:t.runtime_source_owner
    ~reference
    ~authorize
    ~capture_release
    ~f
;;

let with_parent_native_resources_outcome
      ?consumer
      t
      owner
      ~reference
      ~target
      ~capture_release
      ~f
  =
  with_parent_native_resources_using
    ?consumer
    ~borrow:Runtime_owner.with_native_resources_outcome
    t
    owner
    ~reference
    ~target
    ~capture_release
    ~f
;;

let with_parent_native_resources_observed
      ?consumer
      t
      owner
      ~reference
      ~target
      ~capture_release
      ~f
  =
  with_parent_native_resources_using
    ?consumer
    ~borrow:Runtime_owner.with_native_resources_observed
    t
    owner
    ~reference
    ~target
    ~capture_release
    ~f
;;

let parent_native_public resources ~check =
  let open Result.Let_syntax in
  let%bind () = check () in
  let%bind public =
    Lazy.force resources.Agent_session.Runtime_builder.native.capabilities
    |> Result.map_error ~f:(fun error ->
      unavailable Permission_denied error.Chat_response.Tool_capability.message)
  in
  let%map () = check () in
  public
;;

let with_parent_native_capabilities_outcome
      ?consumer
      t
      owner
      ~reference
      ~target
      ~capture_release
      f
  =
  with_parent_native_resources_outcome
    ?consumer
    t
    owner
    ~reference
    ~target
    ~capture_release
    ~f:(fun ~check resources -> Result.bind (parent_native_public resources ~check) ~f)
;;

let with_parent_native_capabilities_observed
      ?consumer
      t
      owner
      ~reference
      ~target
      ~capture_release
      f
  =
  with_parent_native_resources_observed
    ?consumer
    t
    owner
    ~reference
    ~target
    ~capture_release
    ~f:(fun ~check resources ->
      Runtime_result_observation.bind
        (Runtime_result_observation.raw (fun () -> parent_native_public resources ~check))
        ~f)
;;

let with_parent_native_capabilities_reported ?consumer t owner ~reference ~target f =
  with_parent_native_capabilities_outcome
    ?consumer
    t
    owner
    ~reference
    ~target
    ~capture_release:ignore
    f
  |> Runtime_owner.Native_borrow_outcome.to_scope_outcome
;;

let with_selected_source_target
      ?(parent_record = generated_parent_record)
      ?(parent_check = fun t state -> generated_parent t state)
      t
      (entry : Source_target.t)
      ~with_parent
      ~with_source
      ~check_selected
      f
  =
  let module A = Agent_session in
  let module Source = A.Runtime_builder.Source in
  let module Store = Agent_store.Session_store in
  let open Result.Let_syntax in
  let%bind handle =
    Result.of_option
      entry.store_handle
      ~error:(unavailable Invalid_state "source staging requires an owned session store")
  in
  let%bind () =
    if Store.owns_handle t.store handle
    then Ok ()
    else
      Error (unavailable Permission_denied "source staging has a foreign session store")
  in
  let%bind () =
    if
      Runtime_owner.belongs_to_actor entry.runtime entry.actor
      && Option.exists
           (A.Session_actor.runtime_source_owner_identity entry.actor)
           ~f:(A.Runtime_source_owner.matches t.runtime_source_owner)
    then Ok ()
    else
      Error (unavailable Conflict "source target differs from its actual Factory owner")
  in
  let%bind _ =
    Store.Handle.metadata_checked handle |> Result.map_error ~f:protocol_of_store
  in
  let%bind state = A.Session_actor.state entry.actor in
  let%bind () =
    if
      Agent_protocol.Id.Session.equal
        (Store.Handle.session_id handle)
        state.identity.session_id
    then Ok ()
    else
      Error
        (unavailable Invalid_state "source staging session owner differs from its Handle")
  in
  let%bind retained = restore_state_source t state in
  let invocation =
    A.Runtime_script_preparation.Invocation.of_root state.spec.root_invocation
  in
  let select revision =
    Source.prepare
      revision
      ~script_preparation:t.script_preparation
      ~invocation
      ~env:t.env
      ~checkpoint:Eio.Fiber.check
  in
  let diagnostics values =
    unavailable
      Prompt_unavailable
      (List.map values ~f:(fun (value : A.Prompt_revision_builder.Diagnostic.t) ->
         value.message)
       |> String.concat ~sep:"\n")
  in
  let with_delegated ~captured artifact =
    let%bind parent, record = parent_record t state in
    let with_live_parent () =
      (* A source witness may select existing grants, never cause their creation.
       This lease spans the target's prepared callback, including any held ACK. *)
      with_parent
        parent.runtime
        ~reference:(Agent_store.Delegation_store.reference record)
        ~target:entry
        (fun public ->
           let%bind current_parent, current_record = parent_check t state in
           let%bind () =
             if
               phys_equal parent.actor current_parent.actor
               && Agent_store.Delegation_store.equal_record record current_record
             then Ok ()
             else
               Error
                 (unavailable
                    Conflict
                    "delegation source owner changed before preparation")
           in
           let%bind artifacts =
             Agent_store.Prompt_artifact_store.open_existing
               ~env:t.env
               ~root:
                 (Agent_store.Data_root.prompt_artifacts_path
                    (Agent_store.Session_store.data_root t.store))
             |> Result.map_error ~f:protocol_of_store
           in
           let%bind authored =
             Agent_store.Delegation_store.Admission.authored_source record.admission
             |> Result.map_error ~f:protocol_of_store
           in
           let%bind source =
             match authored with
             | Some origin ->
               let%bind resources =
                 Authored_resources.find t.authored_resources ~public ~name:origin.name
               in
               let%bind _ =
                 Authored_resources.resolve t.authored_resources record ~public
               in
               (match captured with
                | Some retained ->
                  let%bind () =
                    Recurrence_authored_source.check_artifact
                      resources
                      ~selector:origin
                      ~artifact
                  in
                  Source.prepare_captured
                    retained
                    ~script_preparation:t.script_preparation
                    ~invocation
                    ~env:t.env
                    ~checkpoint:Eio.Fiber.check
                | None ->
                  let%bind child =
                    restore_authored_child t ~artifacts ~source:resources.source record
                  in
                  Source.prepare_authored_child
                    child
                    ~record
                    ~script_preparation:t.script_preparation
                    ~invocation
                    ~env:t.env
                    ~checkpoint:Eio.Fiber.check)
             | None when Option.is_some captured ->
               Error
                 (unavailable
                    Permission_denied
                    "captured authored source has no authored admission")
             | None ->
               let%bind definition =
                 A.Generated_definition.restore
                   ?limits:
                     (Option.map
                        t.authoring_validation_host
                        ~f:Chat_response.Authoring_validation.compilation_limits)
                   ?source_limits:
                     (Option.map
                        t.authoring_validation_host
                        ~f:Chat_response.Authoring_validation.bundle_limits)
                   ?catalog:
                     (Option.bind
                        t.authoring_validation_host
                        ~f:Chat_response.Authoring_validation.delegated_catalog)
                   ~env:t.env
                   ~artifact_store:artifacts
                   ~revision_id:artifact.revision_id
                   ~manifest_sha256:record.admission.manifest_sha256
                   ~current_capabilities:(fun () -> public)
                   ~pins:record.admission.capability_pins
                   ()
                 |> Result.map_error ~f:(fun diagnostics ->
                   unavailable
                     Prompt_unavailable
                     (List.map diagnostics ~f:Chatmd_shell_spec.Diagnostic.to_string
                      |> String.concat ~sep:"\n"))
               in
               Source.prepare_generated definition ~invocation
           in
           with_source source (fun prepared ->
             let%bind current_parent, current_record = parent_check t state in
             let%bind () =
               if
                 phys_equal parent.actor current_parent.actor
                 && Agent_store.Delegation_store.equal_record record current_record
               then Ok ()
               else
                 Error
                   (unavailable
                      Conflict
                      "delegation source owner changed during preparation")
             in
             let%bind () =
               match authored with
               | None -> Ok ()
               | Some _ ->
                 Authored_resources.resolve t.authored_resources record ~public
                 |> Result.map ~f:ignore
             in
             let%bind () = check_selected prepared in
             f prepared))
    in
    match
      ( record.admission.lifetime
      , captured
      , record.admission.authored_tool
      , record.admission.captured_recurrence )
    with
    | Independent _, None, None, None ->
      (* Source metadata must not load a stopped Independent parent or construct
         its native ancestry before the Actor's execution barrier. Full live
         capability restoration still occurs inside admitted construction. *)
      let recheck () =
        let%bind current_parent, current_record = parent_check t state in
        if
          phys_equal parent.actor current_parent.actor
          && Agent_store.Delegation_store.equal_record record current_record
        then Ok ()
        else Error (unavailable Conflict "Independent source private record changed")
      in
      let%bind () = recheck () in
      let%bind artifacts =
        Agent_store.Prompt_artifact_store.open_existing
          ~env:t.env
          ~root:
            (Agent_store.Data_root.prompt_artifacts_path
               (Agent_store.Session_store.data_root t.store))
        |> Result.map_error ~f:protocol_of_store
      in
      let%bind retained =
        A.Generated_definition.Source.load
          ?limits:
            (Option.map
               t.authoring_validation_host
               ~f:Chat_response.Authoring_validation.compilation_limits)
          ?source_limits:
            (Option.map
               t.authoring_validation_host
               ~f:Chat_response.Authoring_validation.bundle_limits)
          ~artifact_store:artifacts
          ~record
          ()
        |> Result.map_error ~f:(fun errors ->
          unavailable
            Prompt_unavailable
            (List.map errors ~f:Chatmd_shell_spec.Diagnostic.to_string
             |> String.concat ~sep:"\n"))
      in
      let%bind () =
        if
          Agent_store.Prompt_artifact_store.Artifact.same_content
            artifact
            (A.Generated_definition.Source.artifact retained)
        then Ok ()
        else Error (unavailable Conflict "Independent source artifact changed")
      in
      let%bind source = Source.prepare_generated_artifact retained ~invocation in
      with_source source (fun prepared ->
        let%bind () = recheck () in
        let%bind () = check_selected prepared in
        f prepared)
    | (Owned | Invocation_owned _), _, _, _
    | Independent _, Some _, _, _
    | Independent _, None, Some _, _
    | Independent _, None, None, Some _ -> with_live_parent ()
  in
  match retained with
  | Authored _ ->
    let%bind definition_id =
      Result.of_option
        state.spec.prompt_definition_id
        ~error:(unavailable Prompt_unavailable "session has no catalog prompt identity")
    in
    let%bind revision =
      A.Prompt_catalog.restore_verified_revision
        t.prompts
        ~definition_id
        ~revision_id:state.spec.prompt_revision_id
      |> Result.map_error ~f:diagnostics
    in
    let%bind source = select revision in
    with_source source f
  | Captured_delegation retained ->
    (match
       A.Recurrence_child_origin.source_kind
         (A.Captured_recurrence_source.origin retained)
     with
     | Artifact ->
       let%bind source =
         Source.prepare_captured
           retained
           ~script_preparation:t.script_preparation
           ~invocation
           ~env:t.env
           ~checkpoint:Eio.Fiber.check
       in
       with_source source f
     | Authored_tool _ ->
       with_delegated
         ~captured:(Some retained)
         (A.Prompt_revision.artifact (A.Captured_recurrence_source.revision retained)))
  | Generated_artifact { artifact; _ } -> with_delegated ~captured:None artifact
;;

(* Every callback in the shared selection engine is tail-returned. Preserve that
   law: these adapters transport a known observation as Result DATA, including
   an observed failure, instead of raising it through an opaque raw callback. *)
let with_selected_source_target_observed
      ?parent_record
      ?parent_check
      t
      entry
      ~with_parent
      ~with_source
      ~check_selected
      f
  =
  let module O = Runtime_result_observation in
  O.through_result (fun () ->
    with_selected_source_target
      ?parent_record
      ?parent_check
      t
      entry
      ~with_parent:(fun owner ~reference ~target next ->
        Ok
          (with_parent owner ~reference ~target (fun public ->
             O.through_result (fun () -> next public))))
      ~with_source:(fun source next ->
        Ok
          (with_source source (fun prepared -> O.through_result (fun () -> next prepared))))
      ~check_selected
      (fun prepared ->
         Ok (Native_cleanup_observation.capture_observed (fun () -> f prepared))))
;;

let with_selected_source t entry ~with_parent ~with_source ~check_selected f =
  with_selected_source_target
    t
    (Source_target.of_entry entry)
    ~with_parent
    ~with_source
    ~check_selected
    f
;;

let delegated_runtime_driver
      t
      handle
      actor
      runtime_owner
      (state : Agent_session.Session_state.t)
  =
  match state.spec.delegation with
  | None -> None
  | Some reference ->
    Some
      (fun ~source ~retention ->
        let module O = Runtime_result_observation in
        O.bind
          (O.raw (fun () ->
             let open Result.Let_syntax in
             let%bind runtime =
               Result.of_option
                 !runtime_owner
                 ~error:
                   (unavailable Conflict "delegated runtime driver lost its actual Owner")
             in
             let%map consumer =
               Runtime_owner.Native_consumer.source
                 ~owner:runtime
                 (Runtime_owner.Delegated_load_source.consumer source)
             in
             runtime, consumer))
          ~f:(fun (runtime, consumer) ->
            let target : Source_target.t =
              { actor; runtime; store_handle = Some handle }
            in
            O.bind
              (O.raw (fun () -> native_resource_origin t ~target ~consumer ~reference))
              ~f:(fun origin ->
                let source_leaf =
                  Native_origin_leaf.create ~target ~consumer ~reference
                in
                let parent_check t state =
                  let open Result.Let_syntax in
                  let%bind parent, record, expected = native_parent_metadata t state in
                  let%map _ =
                    match Runtime_owner.Native_resource_origin.route origin with
                    | Ancestry prefix ->
                      native_observe_origin t source_leaf prefix ~expected
                    | Direct _ ->
                      Error
                        (unavailable
                           Permission_denied
                           "native source origin changed route")
                  in
                  parent, record
                in
                with_selected_source_target_observed
                  ~parent_record:native_parent_record
                  ~parent_check
                  t
                  target
                  ~with_parent:(fun parent ~reference:_ ~target f ->
                    let outcome =
                      with_parent_native_origin_source_resources_observed
                        t
                        parent
                        ~origin
                        ~physical_target:target
                        ~consumer
                        ~capture_release:ignore
                        ~f:(fun ~check ~custody:_ ~source:_ resources ->
                          O.through_result (fun () ->
                            let open Result.Let_syntax in
                            let%bind public = parent_native_public resources ~check in
                            Ok (f public)))
                    in
                    Runtime_owner.Native_borrow_outcome.observation outcome)
                  ~with_source:(fun selected f ->
                    O.bind
                      (O.raw (fun () ->
                         match
                           Agent_session.Runtime_builder.Source.selection selected
                         with
                         | Captured _ ->
                           Error
                             (unavailable
                                Invalid_state
                                "captured recurrence child requires reciprocal \
                                 occurrence Run admission")
                         | Authored _
                         | Authored_child _
                         | Generated _
                         | Generated_artifact _ ->
                           Runtime_owner.Delegated_load_source.prepare
                             source
                             ~source:selected))
                      ~f)
                  ~check_selected:Runtime_owner.Prepared_delegated_load.check_basis
                  (fun prepared ->
                     Runtime_owner.load_delegated_runtime_observed
                       runtime
                       ~prepared
                       ~retention))))
;;

let with_selected_run_source t entry ~with_parent ~with_source f =
  with_selected_source
    t
    entry
    ~with_parent
    ~with_source
    ~check_selected:Runtime_owner.Prepared.check_basis
    f
;;

let with_prepared_run_source t entry ~preparation f =
  with_selected_run_source
    t
    entry
    ~with_parent:(fun owner ~reference:_ ~target:_ f ->
      Runtime_owner.with_loaded_source_capabilities_reported
        owner
        ~source_owner:t.runtime_source_owner
        f
      |> Runtime_owner.Scope_outcome.resume)
    ~with_source:(fun source f ->
      Runtime_owner.with_prepared_source entry.runtime ~preparation ~source f)
    f
;;

module Deferred_run_attempt = struct
  type 'a t =
    { result : ('a, Agent_protocol.Error.t) result
    ; no_effects : Agent_session.Session_actor.No_effects_observation.t option
    ; retry : Agent_session.Session_actor.Recurrence_retry.t option
    }

  let result t = t.result
  let no_effects t = t.no_effects
  let retry t = t.retry

  module Outcome = struct
    type 'a attempt = 'a t

    type 'a t =
      | Retained of Agent_protocol.Run_receipt.t
      | Attempted of 'a attempt
  end
end

module Deferred_parent_cleanup = struct
  type t =
    | Not_acquired
    | Awaiting_report
    | Reported of Runtime_owner.Scope_outcome.Cleanup.t

  let succeeded = function
    | Not_acquired -> true
    | Awaiting_report -> false
    | Reported report ->
      (match Runtime_owner.Scope_outcome.Cleanup.status report with
       | Never_acquired | Joined -> true
       | Failed _ -> false)
  ;;
end

module Deferred_observation = struct
  type t =
    | Operator of
        { actor : Operator_authorization.t
        ; authorize :
            Agent_session.Session_state.t -> (unit, Agent_protocol.Error.t) result
        }
    | Native_goal_start of Agent_session.Session_actor.Goal_native_start.Selection.t
end

let with_deferred_run_source t entry ~observation ~with_source_stage f =
  let module A = Agent_session in
  let module Scope = Runtime_owner.Scope_outcome in
  let module Deferred = Runtime_owner.Deferred_source in
  let open Result.Let_syntax in
  let%bind () =
    if Runtime_owner.belongs_to_actor entry.Session_registry.runtime entry.actor
    then Ok ()
    else Error (unavailable Invalid_state "source runtime belongs to another Actor")
  in
  let capture f =
    try Ok (f ()) with
    | exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ())
  in
  let parent_cleanup = ref Deferred_parent_cleanup.Not_acquired in
  let report =
    with_source_stage (fun deferred ->
      let%bind consumer =
        Runtime_owner.Native_consumer.source
          ~owner:entry.runtime
          (Deferred.consumer deferred)
      in
      with_selected_run_source
        t
        entry
        ~with_parent:(fun owner ~reference:_ ~target:_ f ->
          parent_cleanup := Awaiting_report;
          let outcome =
            Runtime_owner.with_loaded_source_capabilities_reported
              ~consumer
              owner
              ~source_owner:t.runtime_source_owner
              f
          in
          parent_cleanup := Reported (Scope.cleanup outcome);
          Scope.resume outcome)
        ~with_source:(fun source f -> Result.bind (Deferred.prepare deferred ~source) ~f)
        (f deferred))
  in
  let outcome = Deferred.Report.outcome report in
  (* Resumption only applies the established primary/cleanup precedence. Capture
     its exception until the exact Actor preparation has been factually closed. *)
  let primary = capture (fun () -> Scope.resume outcome) in
  match Deferred.Report.deferred report with
  | None ->
    (match primary with
     | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
     | Ok (Error _ as failure) -> failure
     | Ok (Ok (Deferred.Decision.Retained receipt)) ->
       Ok (Deferred_run_attempt.Outcome.Retained receipt)
     | Ok (Ok (Fresh _)) ->
       Error (unavailable Invalid_state "deferred source lost its issued preparation"))
  | Some preparation ->
    let closed =
      Eio.Cancel.protect (fun () ->
        capture (fun () ->
          A.Session_actor.close_effect_deferred_preparation entry.actor preparation))
    in
    let closed =
      match Scope.Cleanup.status (Scope.cleanup outcome), closed, observation with
      | Joined, Ok (Ok completion), Deferred_observation.Native_goal_start selection
        when Deferred_parent_cleanup.succeeded !parent_cleanup ->
        Eio.Cancel.protect (fun () ->
          capture (fun () ->
            let%map () =
              A.Session_actor.finish_native_goal_start_dispatch
                entry.actor
                ~selection
                ~completion
            in
            completion))
      | (Never_acquired | Joined | Failed _), _, _ -> closed
    in
    let completion =
      lazy
        (Eio.Cancel.protect (fun () ->
           capture (fun () ->
             match Scope.Cleanup.status (Scope.cleanup outcome), closed with
             | Joined, Ok (Ok closed)
               when Deferred_parent_cleanup.succeeded !parent_cleanup ->
               A.Run_preparation.Closed_attempt.complete
                 closed
                 ~source_owner:t.runtime_source_owner
             | (Never_acquired | Joined | Failed _), _ ->
               Error
                 (unavailable
                    Conflict
                    "deferred source cleanup did not establish closure"))))
    in
    let retry_completion =
      Option.map (Deferred.Report.retry report) ~f:(fun retry ->
        let completed =
          match Lazy.force completion with
          | Error failure -> Error failure
          | Ok (Error failure) -> Ok (Error failure)
          | Ok (Ok completion) ->
            Eio.Cancel.protect (fun () ->
              capture (fun () ->
                A.Session_actor.complete_recurrence_retry_source
                  entry.actor
                  ~retry
                  ~completion))
        in
        retry, completed)
    in
    let resumable_retry =
      match retry_completion with
      | Some (retry, Ok (Ok ())) -> Some retry
      | Some (_, (Error _ | Ok (Error _))) | None -> None
    in
    let no_effects () =
      match observation with
      | Deferred_observation.Native_goal_start _ ->
        (* Joined native closure above does not request an operator NEXT/retry
           capability or evaluate its separate eligibility calculation. *)
        Ok None
      | Operator { actor; authorize } ->
        let%bind completion =
          match Lazy.force completion with
          | Ok result -> result
          | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
        in
        A.Session_actor.observe_no_run_effects entry.actor ~actor ~authorize ~completion
        |> Result.map ~f:Option.some
    in
    let finish result =
      (* Even a raised/cancelled body has already factually closed its issued
         retry above. Completion errors cannot replace the original failure. *)
      (match retry_completion, result with
       | Some (_, Error (exn, backtrace)), Ok _ ->
         Exn.raise_with_original_backtrace exn backtrace
       | Some (_, (Error _ | Ok _)), Error _ | Some (_, Ok _), Ok _ | None, _ -> ());
      let observation =
        match resumable_retry with
        | Some _ ->
          (* Pending rotation retains only this exact frozen retry. It cannot
             fork another request through an independent NEXT observation. *)
          None
        | None ->
          (* Failure to close as prewriter custody is never interpreted as ACK.
             The Actor independently rejects every pending/unconfirmed lineage. *)
          (match Eio.Cancel.protect (fun () -> capture no_effects) with
           | Ok observation -> Option.join (Result.ok observation)
           | Error (exn, backtrace) ->
             (match result with
              | Error _ -> None
              | Ok _ -> Exn.raise_with_original_backtrace exn backtrace))
      in
      Ok
        (Deferred_run_attempt.Outcome.Attempted
           { result; no_effects = observation; retry = resumable_retry })
    in
    (match primary with
     | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
     | Ok (Error _ as failure) -> finish failure
     | Ok (Ok decision) ->
       (match closed with
        | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
        | Ok (Error error) -> finish (Error error)
        | Ok (Ok _) ->
          (match decision with
           | Fresh value -> finish (Ok value)
           | Retained _ ->
             Error
               (unavailable
                  Invalid_state
                  "retained Run unexpectedly issued a preparation"))))
;;

let with_effect_deferred_run_source t entry ~actor ~authorize ~request f =
  with_deferred_run_source
    t
    entry
    ~observation:(Deferred_observation.Operator { actor; authorize })
    ~with_source_stage:
      (Runtime_owner.with_effect_deferred_source_reported
         entry.Session_registry.runtime
         ~source_owner:t.runtime_source_owner
         ~actor
         ~authorize
         ~request)
    (fun source -> f (Runtime_owner.Deferred_source.preparation source))
;;

let retry_source_callback f source prepared =
  match Runtime_owner.Deferred_source.retry source with
  | Some retry -> f retry prepared
  | None -> Error (unavailable Invalid_state "retry source lost its issued retry")
;;

let retry_source_attempt = function
  | Deferred_run_attempt.Outcome.Attempted attempt -> Ok attempt
  | Retained _ -> Error (unavailable Invalid_state "retry source returned retained DATA")
;;

let with_recurrence_retry_run_source
      t
      entry
      ~observation
      ~actor
      ~authorize
      ~intent
      ~previous
      ~request
      f
  =
  with_deferred_run_source
    t
    entry
    ~observation:(Deferred_observation.Operator { actor; authorize })
    ~with_source_stage:
      (Runtime_owner.with_recurrence_retry_source_reported
         entry.Session_registry.runtime
         ~source_owner:t.runtime_source_owner
         ~observation
         ~actor
         ~authorize
         ~intent
         ~previous
         ~request)
    (retry_source_callback f)
  |> Result.bind ~f:retry_source_attempt
;;

let resume_recurrence_retry_run_source t entry ~retry ~actor ~authorize f =
  with_deferred_run_source
    t
    entry
    ~observation:(Deferred_observation.Operator { actor; authorize })
    ~with_source_stage:
      (Runtime_owner.resume_recurrence_retry_source_reported
         entry.Session_registry.runtime
         ~source_owner:t.runtime_source_owner
         ~retry
         ~actor
         ~authorize)
    (retry_source_callback f)
  |> Result.bind ~f:retry_source_attempt
;;

let restore_authored_selection t ~artifacts ~public record =
  let module Source = Agent_session.Authored_agent_source in
  let open Result.Let_syntax in
  let%bind source =
    Agent_store.Delegation_store.Admission.authored_source
      record.Agent_store.Delegation_store.admission
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind origin =
    Result.of_option
      source
      ~error:(unavailable Permission_denied "authored selection has no original wrapper")
  in
  let%bind prepared =
    Authored_resources.find t.authored_resources ~public ~name:origin.name
  in
  let%bind _ = Authored_resources.resolve t.authored_resources record ~public in
  match record.admission.captured_recurrence with
  | Some _ ->
    let%bind artifact =
      Source.load_recorded_artifact ~artifact_store:artifacts ~reservation:record
    in
    let%map () =
      Recurrence_authored_source.check_artifact prepared ~selector:origin ~artifact
    in
    artifact
  | None ->
    (match Source.defining_reference prepared.source with
     | None -> Source.load_artifact ~artifact_store:artifacts ~reservation:record
     | Some _ ->
       restore_authored_code t ~artifacts ~source:prepared.source record
       |> Result.map ~f:Agent_session.Prompt_revision.artifact)
;;

let select_authored_code t ~binding ~parent ~reference ~recorded ~checkpoint =
  let module Child = Agent_session.Prompt_child_source in
  let open Result.Let_syntax in
  let%bind policy =
    Result.of_option
      t.script_preparation
      ~error:
        (unavailable Invalid_state "authored child requires script preparation policy")
  in
  match binding with
  | Some binding ->
    Agent_session.Captured_agent_runner.Source_binding.select_child
      binding
      ~script_preparation:policy
      ~env:t.env
      ~parent
      ~reference
      ~invocation:Delegated_ui
      ~recorded
      ~checkpoint
  | None ->
    let%bind artifacts =
      Agent_store.Prompt_artifact_store.create
        ~env:t.env
        ~root:
          (Agent_store.Data_root.prompt_artifacts_path
             (Agent_store.Session_store.data_root t.store))
      |> Result.map_error ~f:protocol_of_store
    in
    (match recorded, Prompt.Chat_markdown.Agent_reference.source_mode reference with
     | Some recorded, _ ->
       Child.restore
         ~artifact_store:artifacts
         ~definition:(Agent_session.Prompt_revision.definition parent)
         ~content_limits:t.content_limits
         recorded
         ~checkpoint
     | None, Captured ->
       Child.captured
         ~parent
         ~reference
         ~artifact_store:artifacts
         ~policy
         ~tool_contract:Chatml_compilation.Tool_contract.Standard
         ~invocation:Delegated_ui
         ~content_limits:t.content_limits
         ~env:t.env
         ~checkpoint
     | None, File ->
       Error (unavailable Permission_denied "authored File source owner is unavailable"))
;;

let prepare_authored_job_source
      t
      ?selected_context
      ~actor_ref
      prepared
      ~implementation
      ~owner
      ~request
      ~checkpoint
  =
  let module C = Chat_response.Tool_capability in
  let module B = Chat_response.Background_request in
  let module A = Agent_session.Session_actor in
  let module Source = Agent_session.Authored_agent_source in
  let open Result.Let_syntax in
  checkpoint ();
  let%bind actor = extension_actor actor_ref in
  let%bind state = A.state actor in
  let%bind parent =
    Session_registry.find t.registry state.identity.session_id
    |> Result.of_option
         ~error:(unavailable Invalid_state "authored source runtime is not installed")
  in
  Runtime_owner.with_execution_runtime parent.runtime ~owner (fun runtime ->
    let%bind native =
      Result.of_option
        runtime.Agent_session.Runtime_builder.native_runtime
        ~error:
          (unavailable Invalid_state "authored source native resources are unavailable")
    in
    let%bind capabilities =
      Lazy.force native.capabilities
      |> Result.map_error ~f:(fun error -> unavailable Permission_denied error.C.message)
    in
    let%bind execution =
      B.prepare
        ~env:t.env
        ~current_capabilities:(fun () -> capabilities)
        ~policy:(B.policy request)
        request
    in
    let%bind input =
      match execution with
      | Script _ ->
        Error (unavailable Invalid_request "authored source requires a Tool request")
      | Tool { capabilities; reference; input; _ } ->
        let%bind binding =
          C.resolve capabilities ~id:reference.id ~fingerprint:reference.fingerprint
          |> Result.map_error ~f:(fun error ->
            unavailable Permission_denied error.C.message)
        in
        (match C.native_implementation binding with
         | Some actual when phys_equal actual implementation -> Ok input
         | Some _ | None ->
           Error
             (unavailable
                Permission_denied
                "authored source belongs to another native function"))
    in
    let source = prepared.Agent_session.Runtime_builder.source in
    let%bind call =
      Chat_response.Agent_tool_contract.decode (Source.identity source).policy input
    in
    let%bind _ =
      Agent_session.Job_launch.derive
        ~session_id:state.identity.session_id
        ~generation:state.identity.generation
        ~invocations:state.invocations
        ~events:state.moderator_executions
        ~jobs:state.jobs
        ~owner
    in
    match call.session_id with
    | Some _ -> Ok None
    | None ->
      let%bind parent, reference =
        match selected_context with
        | Some (parent, reference) -> Ok (parent, reference)
        | None ->
          let%map reference =
            Result.of_option
              (Source.defining_reference source)
              ~error:
                (unavailable
                   Permission_denied
                   "authored queued source has no owned declaration")
          in
          Source.defining_revision source, reference
      in
      let%bind binding = source_binding t ~source_lease:prepared.resources.source_lease in
      checkpoint ();
      let%map selected =
        select_authored_code
          t
          ~binding
          ~parent
          ~reference
          ~recorded:(B.agent_artifact request)
          ~checkpoint
      in
      checkpoint ();
      Some (Agent_session.Prompt_child_source.reference selected))
;;

let prepare_authored_code
      ~preparation
      ?construction_checkpoint
      ?shell_projection
      t
      ~prepared
      ~revision
      ~authority
      ~(state : Agent_session.Session_state.t)
      ~profile
      ~sw
      ~actor_ref
      ~approval_provider
      ~storage_paths
      ~shell_state
      ~run_preparation
  =
  let module B = Agent_session.Runtime_builder in
  let module Code = Agent_session.Authored_code_preparation in
  let module C = Chat_response.Tool_capability in
  let open Result.Let_syntax in
  match Agent_session.Authored_agent_source.defining_reference prepared.B.source with
  | None -> Ok None
  | Some _ ->
    let%bind policy =
      Result.of_option
        t.script_preparation
        ~error:
          (unavailable Invalid_state "selected specialist requires script preparation")
    in
    let%bind capabilities =
      Lazy.force prepared.resources.native.capabilities
      |> Result.map_error ~f:(fun error -> unavailable Permission_denied error.C.message)
    in
    let authorize () =
      let artifact = Agent_session.Prompt_revision.artifact revision in
      let check =
        match preparation with
        | B.Native_preparation.Original_execution ->
          Agent_session.Delegation_authority.check_authored_preparation authority
        | Resource_setup { prefix; check_resource } ->
          Agent_session.Delegation_authority.check_native_resource_authored_preparation
            authority
            ~prefix
            ~check_resource
      in
      check
        ~origin:
          { name =
              (Agent_session.Authored_agent_source.identity prepared.source).tool_name
          ; source_sha256 =
              Agent_session.Authored_agent_source.fingerprint prepared.source
          }
        ~capabilities
        ~session_id:state.identity.session_id
        ~revision_id:artifact.revision_id
        ~manifest_sha256:artifact.manifest_sha256
        ~permission_profile:profile
    in
    let%bind () = authorize () in
    let exception Admission_rejected of Agent_protocol.Error.t in
    let check_authority () =
      Eio.Fiber.check ();
      let admitted =
        let%bind () = authorize () in
        Option.value_map construction_checkpoint ~default:(Ok ()) ~f:(fun check ->
          check ())
      in
      match admitted with
      | Ok () -> Eio.Fiber.check ()
      | Error error -> raise (Admission_rejected error)
    in
    let prepare_persistent_source
          ~binding
          ~defining_revision
          ~reference
          ~owner
          ~request
          ~checkpoint
      =
      checkpoint ();
      let%bind implementation =
        C.native_implementation binding
        |> Result.of_option
             ~error:
               (unavailable Permission_denied "persistent source is not a native binding")
      in
      let%bind public =
        Lazy.force prepared.resources.native.capabilities
        |> Result.map_error ~f:(fun error ->
          unavailable Permission_denied error.C.message)
      in
      let saved = C.reference binding in
      let%bind current =
        C.resolve public ~id:saved.id ~fingerprint:saved.fingerprint
        |> Result.map_error ~f:(fun error ->
          unavailable Permission_denied error.C.message)
      in
      let%bind () =
        match C.native_implementation current with
        | Some actual when phys_equal actual implementation -> Ok ()
        | None | Some _ ->
          Error (unavailable Permission_denied "persistent source native owner changed")
      in
      let%bind nested =
        Authored_resources.find t.authored_resources ~public ~name:saved.name
      in
      prepare_authored_job_source
        t
        ~selected_context:(defining_revision, reference)
        ~actor_ref
        nested
        ~implementation
        ~owner
        ~request
        ~checkpoint
    in
    let persist_extension_snapshots extension_snapshots =
      Eio.Switch.check sw;
      let saved =
        match !actor_ref with
        | None -> Ok ()
        | Some actor ->
          (match Constructor_owner.current run_preparation with
           | None ->
             Agent_session.Session_actor.replace_shell_extension_snapshots
               actor
               extension_snapshots
           | Some (Constructor_owner.Initial preparation) ->
             Agent_session.Session_actor.Constructor_mutations
             .replace_shell_extension_snapshots
               actor
               ~preparation
               extension_snapshots
           | Some (Runtime_construction construction) ->
             Agent_session.Session_actor.Runtime_constructor_mutations
             .replace_shell_extension_snapshots
               actor
               ~construction
               extension_snapshots)
          |> Result.map_error ~f:(fun error -> error.Agent_protocol.Error.message)
      in
      Result.map saved ~f:(fun () ->
        (* Initialization transfers this same projection into its candidate only
           after the actor's acknowledged write; it must not restore stale state. *)
        shell_state := { !shell_state with Session.Shell_state.extension_snapshots };
        Option.iter shell_projection ~f:(fun current ->
          Option.iter (current ()) ~f:(fun actual ->
            actual := { !actual with Session.Shell_state.extension_snapshots })))
    in
    Chat_response.Startup_compilation.with_context
      ~limits:(Agent_session.Runtime_script_preparation.compilation policy)
      ~env:t.env
      ~checkpoint:Eio.Fiber.check
      ~map_error:(fun error ->
        unavailable Prompt_unavailable error.Chatml_compilation.message)
      ~f:(fun startup ->
        let prepared =
          try
            Code.prepare
              { source = prepared.source
              ; revision = prepared.revision
              ; native = prepared.resources.native
              ; definition = prepared.resources.definition
              ; managed = prepared.resources.managed
              ; agent_source = B.authored_source_binding prepared
              ; prepare_persistent_source = Some prepare_persistent_source
              }
              ~selected:revision
              ~script_preparation:policy
              ~startup
              ~env:t.env
              ~sw
              ~manifest_authorizer:(B.authored_code_authorizer prepared revision)
              ~approval_provider
              ~response_dir:
                Eio.Path.(
                  storage_paths.Agent_session.Runtime_paths.session_dir / "responses")
              ~extension_snapshots:!shell_state.Session.Shell_state.extension_snapshots
              ~persist_extension_snapshots
              ~check_authority
              ~checkpoint:Eio.Fiber.check
          with
          | Admission_rejected error -> Error error
        in
        Result.map prepared ~f:Option.some)
      ()
;;

let prepare_authored_graph
      ?construction_checkpoint
      t
      ~startup
      ~sw
      ~revision
      ~source_lease
      ~paths
      ~storage_paths
      ~(state : Agent_session.Session_state.t)
      ~profile
      ~actor_ref
      ~tracking
      ~shell_state
      ~native_service_revision
      ~one_off_policy
      ~authoring_validation_host
  =
  let open Result.Let_syntax in
  let%bind inference_context = resolve_state_inference_context t state in
  let%bind agent_source = source_binding t ~source_lease in
  Authored_resources.prepare
    t.authored_resources
    ~sw
    ~max_depth:t.limits.delegation_max_depth
    ~revision
    ~services:t.authored_services
    ~prepare_source:(prepare_authored_job_source t ?selected_context:None ~actor_ref)
    ~capture:(fun ~parent_revision ~tool_name ->
      Agent_session.Authored_source_preparation.with_prepared
        ~startup:(Some startup)
        ~script_preparation:t.script_preparation
        ~content_limits:t.content_limits
        ~parent:parent_revision
        ~tool_name
        ~env:t.env
        ~checkpoint:Eio.Fiber.check
        ~f:(fun _ source -> Ok source))
    ~build:(fun ~source ~native_registrations ->
      let%bind () =
        Option.value_map construction_checkpoint ~default:(Ok ()) ~f:(fun check ->
          check ())
      in
      Agent_session.Runtime_builder.prepare_authored_resources_from_source
        source
        ~agent_source
        ~startup
        ~native_registrations
        ~native_service_revision
        ~inference_context
        ~inference_identity:(Graph_tracking.identity tracking)
        ~on_inference_attempt:(Graph_tracking.on_attempt tracking)
        ~on_inference_completion:(Graph_tracking.on_completion tracking)
        ~on_inference_observation:(Graph_tracking.on_observation tracking)
        ~env:t.env
        ~sw
        ~paths
        ~storage_paths
        ~session_id:state.identity.session_id
        ~one_off_policy
        ~authoring_validation_host
        ~manifest_authorizer:(fun specialist ->
          match
            Chat_response.Agent_runtime.inspect_resources
              ~env:t.env
              ~platform:(Chat_response.Agent_runtime.platform ())
              ~prompt_elements:(Agent_session.Prompt_revision.elements specialist)
          with
          | Error _ ->
            fun _ ->
              Shell_runtime.Manifest_authorizer.Reject
                "captured specialist shell manifest cannot be verified"
          | Ok inspection ->
            manifest_authorizer
              ~manifest_sha256:inspection.manifest.sha256
              t
              profile
              revision
              state
              actor_ref
              shell_state)
        ~approval_provider:(shell_approval_provider t profile actor_ref)
        ~approval_store:(shell_approval_store state actor_ref shell_state)
      |> Result.bind ~f:(fun prepared ->
        Agent_session.Runtime_builder.with_authored_source_lease prepared ~source_lease
        |> Result.map_error ~f:source_attachment_error))
;;

let independent_resource_host ?construction_checkpoint t =
  let module R = Independent_resources in
  let module B = Agent_session.Runtime_builder in
  let module G = Agent_session.Generated_definition in
  let open Result.Let_syntax in
  let entry id =
    Session_registry.find t.registry id
    |> Result.of_option
         ~error:
           (unavailable
              Permission_denied
              "delegation.parent_missing: independent ancestor is not loaded")
  in
  let artifacts () =
    Agent_store.Prompt_artifact_store.create
      ~env:t.env
      ~root:
        (Agent_store.Data_root.prompt_artifacts_path
           (Agent_store.Session_store.data_root t.store))
    |> Result.map_error ~f:protocol_of_store
  in
  let diagnostics errors =
    unavailable
      Prompt_unavailable
      (List.map errors ~f:Chatmd_shell_spec.Diagnostic.to_string
       |> String.concat ~sep:"\n")
  in
  { R.find =
      (fun id ->
        let%bind parent = entry id in
        let%map state = Agent_session.Session_actor.state parent.actor in
        { R.state; owner = parent.runtime })
  ; resolve =
      (fun reference ->
        Agent_store.Delegation_store.resolve
          (Agent_store.Session_store.delegations t.store)
          reference
        |> Result.map_error ~f:protocol_of_store)
  ; authorize = authorize_independent t
  ; build_root =
      (fun ~sw ~register_tracking ancestor ->
        let state = ancestor.R.state in
        let%bind parent = entry state.identity.session_id in
        let%bind handle =
          parent.store_handle
          |> Result.of_option
               ~error:
                 (unavailable
                    Invalid_state
                    "independent resources need a durable ancestor store")
        in
        let%bind () =
          Agent_session.Workspace_resolver.verify_available
            ~env:t.env
            state.spec.workspace_instance
          |> Result.map_error ~f:protocol_of_store
        in
        let%bind source = restore_state_source t state in
        match source with
        | Generated_artifact _ | Captured_delegation _ ->
          Error
            (unavailable
               Permission_denied
               "independent ancestry has no authorized authored root")
        | Authored revision ->
          Agent_session.Runtime_script_preparation.with_revision
            t.script_preparation
            revision
            ~env:t.env
            ~invocation:
              (Agent_session.Runtime_script_preparation.Invocation.of_root
                 state.spec.root_invocation)
            ~checkpoint:Eio.Fiber.check
            ~f:(fun startup ~compilation_limits:_ ~programs:_ ->
              let%bind paths = runtime_paths t handle source state in
              let%bind profile = restore_state_profile t state in
              let actor_ref = ref (Some parent.actor) in
              let shell_state = ref state.shell in
              let%bind tracking = create_graph_tracking t actor_ref in
              register_tracking tracking;
              let source_lease = original_source_lease t ~sw ~revision in
              let%bind prepared, native_registrations =
                prepare_authored_graph
                  ?construction_checkpoint
                  t
                  ~startup
                  ~sw
                  ~revision
                  ~source_lease
                  ~paths
                  ~storage_paths:paths
                  ~state
                  ~profile
                  ~actor_ref
                  ~tracking
                  ~shell_state
                  ~native_service_revision:
                    (Agent_session.Session_management_channel.policy_fingerprint
                       t.session_helpers)
                  ~one_off_policy:execution_request_policy
                  ~authoring_validation_host:t.authoring_validation_host
              in
              let%bind inference_context = resolve_state_inference_context t state in
              let%bind agent_source = source_binding t ~source_lease in
              let%bind () =
                Option.value_map construction_checkpoint ~default:(Ok ()) ~f:(fun check ->
                  check ())
              in
              let%bind resources =
                B.prepare_resources
                  ~agent_source
                  ~startup:(Some startup)
                  ~root_invocation:state.Agent_session.Session_state.spec.root_invocation
                  ~script_preparation:t.script_preparation
                  ~inference_context
                  ~inference_identity:(Graph_tracking.identity tracking)
                  ~on_inference_attempt:(Graph_tracking.on_attempt tracking)
                  ~on_inference_completion:(Graph_tracking.on_completion tracking)
                  ~on_inference_observation:(Graph_tracking.on_observation tracking)
                  ~native_registrations
                  ~native_service_revision:
                    (Agent_session.Session_management_channel.policy_fingerprint
                       t.session_helpers)
                  ~env:t.env
                  ~sw
                  ~paths
                  ~storage_paths:paths
                  ~revision
                  ~session_id:state.identity.session_id
                  ~one_off_policy:execution_request_policy
                  ~authoring_validation_host:t.authoring_validation_host
                  ~manifest_authorizer:
                    (manifest_authorizer t profile revision state actor_ref shell_state)
                  ~approval_provider:(shell_approval_provider t profile actor_ref)
                  ~approval_store:(shell_approval_store state actor_ref shell_state)
              in
              let%bind resources =
                B.with_resource_source_lease resources ~source_lease
                |> Result.map_error ~f:source_attachment_error
              in
              let%bind public =
                Lazy.force resources.native.capabilities
                |> Result.map_error ~f:(fun error ->
                  unavailable
                    Permission_denied
                    error.Chat_response.Tool_capability.message)
              in
              let%map () =
                Authored_resources.install t.authored_resources ~sw ~public prepared
              in
              resources))
  ; build_generated =
      (fun ~sw:_ ~parent ancestor ->
        let state = ancestor.R.state in
        let%bind reference =
          state.spec.delegation
          |> Result.of_option
               ~error:
                 (unavailable
                    Permission_denied
                    "independent generated ancestor has no private reference")
        in
        let%bind record =
          Agent_store.Delegation_store.resolve
            (Agent_store.Session_store.delegations t.store)
            reference
          |> Result.map_error ~f:protocol_of_store
        in
        let%bind artifact_store = artifacts () in
        let%bind capabilities =
          Lazy.force parent.B.native.capabilities
          |> Result.map_error ~f:(fun error ->
            unavailable Permission_denied error.Chat_response.Tool_capability.message)
        in
        let%bind authored =
          Agent_store.Delegation_store.Admission.authored_source record.admission
          |> Result.map_error ~f:protocol_of_store
        in
        match authored with
        | Some origin ->
          let%bind prepared =
            Authored_resources.find
              t.authored_resources
              ~public:capabilities
              ~name:origin.name
          in
          let%bind private_capabilities =
            Authored_resources.resolve t.authored_resources record ~public:capabilities
          in
          let%bind _ =
            restore_authored_selection
              t
              ~artifacts:artifact_store
              ~public:capabilities
              record
          in
          let%bind selected =
            Chat_response.Background_request.rebind_capabilities
              ~pins:record.admission.capability_pins
              ~capabilities:private_capabilities
          in
          (match
             String.equal
               (Chat_response.Tool_capability.fingerprint selected)
               (Chat_response.Tool_capability.fingerprint private_capabilities)
           with
           | true -> Ok prepared.resources
           | false ->
             Error
               (unavailable
                  Permission_denied
                  "delegation.authored_resources_changed: private ancestor pins differ"))
        | None ->
          let%bind definition =
            G.restore
              ?limits:
                (Option.map
                   t.authoring_validation_host
                   ~f:Chat_response.Authoring_validation.compilation_limits)
              ?source_limits:
                (Option.map
                   t.authoring_validation_host
                   ~f:Chat_response.Authoring_validation.bundle_limits)
              ?catalog:
                (Option.bind
                   t.authoring_validation_host
                   ~f:Chat_response.Authoring_validation.delegated_catalog)
              ~env:t.env
              ~artifact_store
              ~revision_id:state.spec.prompt_revision_id
              ~manifest_sha256:record.admission.manifest_sha256
              ~current_capabilities:(fun () -> capabilities)
              ~pins:record.admission.capability_pins
              ()
            |> Result.map_error ~f:diagnostics
          in
          B.inherit_resources ~parent ~definition)
  }
;;

let prepare_independent_eligibility
      ?retained_sources
      ?construction_checkpoint
      t
      ~parent
      ~check_request
  =
  let validation = t.authoring_validation_host in
  let host =
    Independent_eligibility.
      { registry = t.registry
      ; store = t.store
      ; env = t.env
      ; prompts = t.prompts
      ; script_preparation = t.script_preparation
      ; content_limits = t.content_limits
      ; max_depth = t.limits.delegation_max_depth
      ; generated_limits =
          Option.map validation ~f:Chat_response.Authoring_validation.compilation_limits
      ; generated_source_limits =
          Option.map validation ~f:Chat_response.Authoring_validation.bundle_limits
      ; target = (fun id -> Result.map (t.native_metadata_target id) ~f:fst)
      ; profile = restore_state_profile t
      }
  in
  Independent_eligibility.prepare
    ?retained_sources
    host
    ~walk:(independent_resource_host ?construction_checkpoint t)
    ~parent
    ~check_request
;;

let recheck_independent_eligibility t eligibility =
  Independent_eligibility.recheck eligibility ~walk:(independent_resource_host t)
;;

let check_independent_eligibility_current eligibility =
  let open Result.Let_syntax in
  let%bind () = Independent_eligibility.check_reservations eligibility in
  Independent_eligibility.check_current eligibility
;;

let prepare_extension_runtime_scope t build =
  let ready, ready_u = Eio.Promise.create () in
  let stop, stop_u = Eio.Promise.create () in
  let exited, exited_u = Eio.Promise.create () in
  let stopping = Atomic.make false in
  let delivered = ref false in
  let unwrap = function
    | Ok () -> ()
    | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
  in
  let capture f =
    try
      f ();
      Ok ()
    with
    | exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ())
  in
  let signal_stop () =
    if not (Atomic.exchange stopping true) then Eio.Promise.resolve stop_u ()
  in
  let stop_and_join () =
    Eio.Cancel.protect (fun () ->
      signal_stop ();
      Eio.Promise.await exited |> unwrap)
  in
  let deliver result =
    delivered := true;
    Eio.Promise.resolve ready_u result
  in
  Eio.Fiber.fork ~sw:t.sw (fun () ->
    let outcome =
      capture (fun () ->
        Eio.Cancel.sub (fun context ->
          Eio.Switch.run (fun sw ->
            Eio.Fiber.fork_daemon ~sw (fun () ->
              Eio.Promise.await stop;
              Eio.Cancel.cancel context Exit;
              `Stop_daemon);
            match build sw with
            | Error error ->
              deliver (Ok (Error error));
              signal_stop ();
              Eio.Promise.await stop
            | Ok runtime ->
              let close_started = Atomic.make false in
              let closed, closed_u = Eio.Promise.create () in
              let close_reported () =
                Eio.Cancel.protect (fun () ->
                  if Atomic.exchange close_started true
                  then Eio.Promise.await closed
                  else (
                    let primary = Agent_session.Runtime_builder.close_reported runtime in
                    let joined = Runtime_close_observation.capture stop_and_join in
                    let result = Runtime_close_observation.combine primary joined in
                    Eio.Promise.resolve closed_u result;
                    result))
              in
              deliver
                (Ok
                   (Ok
                      { runtime with
                        close =
                          Agent_session.Runtime_builder.Close.reported close_reported
                      }));
              Eio.Promise.await stop)))
    in
    let joined =
      match outcome with
      | Error (Eio.Cancel.Cancelled Exit, _) when Atomic.get stopping -> Ok ()
      | outcome -> outcome
    in
    (* An intentional stop is a successful join, but it is still a failed
       construction if no runtime was delivered. Keep that original outcome
       for the waiting constructor rather than turning it into success. *)
    Eio.Promise.resolve exited_u joined;
    match !delivered, outcome, Atomic.get stopping with
    | false, Error failure, _ -> deliver (Error failure)
    | false, Ok (), _ -> assert false
    | true, Error (exn, backtrace), false ->
      Exn.raise_with_original_backtrace exn backtrace
    | true, _, _ -> ());
  match Eio.Promise.await ready with
  | Ok (Ok runtime) -> Ok runtime
  | Ok (Error error) ->
    ignore (capture stop_and_join : (unit, _) Result.t);
    Error error
  | Error (exn, backtrace) ->
    ignore (capture stop_and_join : (unit, _) Result.t);
    Exn.raise_with_original_backtrace exn backtrace
  | exception exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    ignore (capture stop_and_join : (unit, _) Result.t);
    Exn.raise_with_original_backtrace exn backtrace
;;

(* Request-local membership and resource scopes. Native ancestry and policy
   effects retain their existing independent admission/cleanup engines. *)
(* The original actual request/owner/private/dependency check remains shared;
   complete Source membership and all resource pins precede policy evaluation. *)
let delegated_tool_preparation
      ~ancestor_sources
      t
      ~authority
      ~actor_ref
      ~reference
      ~selected
      ~(inherited_managed : Agent_session.Runtime_builder.inherited_managed option)
      (request : Agent_session.Script_tool_calls.preparation)
  =
  let open Result.Let_syntax in
  let module P = Agent_protocol in
  let module D = Agent_store.Delegation_store in
  let module C = Chat_response.Tool_capability in
  let module A = Agent_session.Delegation_authority in
  let reject message = Error (unavailable Permission_denied message) in
  let check ~check_execution () =
    let%bind () = check_execution () in
    let%bind actor = extension_actor actor_ref in
    let%bind () =
      Agent_session.Session_actor.check_delegated_policy_caller actor request
    in
    let%bind child = Agent_session.Session_actor.state actor in
    let%bind () =
      match child.lifecycle.desired, child.halted, child.failure with
      | Running, false, None
        when P.Id.Session.equal request.session_id child.identity.session_id
             && Int.equal request.generation child.identity.generation
             && Option.equal D.Reference.equal child.spec.delegation (Some reference) ->
        Ok ()
      | _ -> reject "delegation.candidate_inactive: child owner is unavailable"
    in
    let%bind () =
      match request.owner with
      | Model_call (operation_id, call_id) ->
        (match child.active_operation with
         | Some operation when P.Id.Operation.equal operation.id operation_id ->
           (match operation.state with
            | Starting | Running ->
              let input : Agent_session.Operation_worker.Input.t =
                { session_id = child.identity.session_id
                ; session_generation = child.identity.generation
                ; operation
                ; history = []
                }
              in
              if
                String.equal
                  (History_entry.Id.namespace call_id)
                  (P.Id.Session.to_string request.session_id)
                && Int64.(
                     of_int (History_entry.Id.sequence call_id)
                     < child.conversation.reserved_history_through)
                && P.Id.Invocation.equal
                     request.invocation_id
                     (Agent_session.Stream_invocation.id_for_call ~input ~call_id)
              then Ok ()
              else reject "delegation.candidate_identity: foreign model reservation"
            | _ -> reject "delegation.candidate_inactive: model operation ended")
         | _ -> reject "delegation.candidate_inactive: model owner changed")
      | Native_call id ->
        (match
           List.find child.invocations ~f:(fun i -> P.Id.Invocation.equal i.context.id id)
         with
         | Some { status = Dispatching; context; _ }
           when P.Id.Session.equal context.session_id request.session_id
                && Int.equal context.generation request.generation -> Ok ()
         | _ -> reject "delegation.candidate_inactive: native owner ended")
      | Moderator_event id ->
        (match
           List.find child.moderator_executions ~f:(fun e ->
             P.Id.Moderator_execution.equal e.context.id id)
         with
         | Some { status = Running; context; _ }
           when P.Id.Session.equal context.session_id request.session_id
                && Int.equal context.generation request.generation -> Ok ()
         | _ -> reject "delegation.candidate_inactive: moderator owner ended")
    in
    let fits ceiling =
      match
        C.select
          ceiling
          ~names:(List.map (C.references request.selected) ~f:(fun r -> r.name))
      with
      | Ok selected ->
        String.equal (C.fingerprint selected) (C.fingerprint request.selected)
      | Error _ -> false
    in
    match fits selected with
    | true -> Ok ()
    | false ->
      (match inherited_managed, request.owner with
       | Some inherited, Native_call id ->
         let module Managed = Chat_response.Managed_tool_registry in
         let%bind () =
           Managed.revalidate
             (Managed.delegation_registry inherited.delegation)
             ~current:(inherited.current ())
           |> Result.map_error ~f:(fun error ->
             unavailable Permission_denied error.C.message)
         in
         let%bind () =
           match
             fits
               (Managed.capabilities (Managed.delegation_registry inherited.delegation))
           with
           | true -> Ok ()
           | false ->
             reject
               "delegation.candidate_tools: call is outside inherited implementation \
                dependencies"
         in
         let%bind invocation =
           List.find child.invocations ~f:(fun invocation ->
             P.Id.Invocation.equal invocation.context.id id)
           |> Result.of_option
                ~error:
                  (unavailable
                     Permission_denied
                     "delegation.candidate_owner: handler owner ended")
         in
         let%bind dependencies =
           match
             Managed.delegated_invocation_dependencies inherited.delegation invocation
           with
           | Ok dependencies -> Ok dependencies
           | Error _ ->
             let module Native = Agent_session.Native_tool_invocation in
             let%bind borrowed = Native.borrow () in
             let%bind () =
               match
                 P.Invocation.equal_context
                   (Native.borrowed_invocation borrowed).context
                   invocation.context
               with
               | true -> Ok ()
               | false ->
                 reject
                   "delegation.candidate_owner: native borrow belongs to another \
                    invocation"
             in
             let%bind launch =
               Agent_session.Job_launch.derive
                 ~session_id:child.identity.session_id
                 ~generation:child.identity.generation
                 ~invocations:child.invocations
                 ~events:child.moderator_executions
                 ~jobs:child.jobs
                 ~owner:(Invocation invocation.context.id)
             in
             let%bind () =
               match launch.parent_job with
               | None -> Ok ()
               | Some (id, attempt) ->
                 (match List.find child.jobs ~f:(fun job -> P.Id.Job.equal job.id id) with
                  | Some
                      { kind = Async_tool
                      ; status = Running | Waiting_permission _
                      ; launch = Some _
                      ; generation
                      ; attempt = current
                      ; _
                      }
                    when Int.equal generation child.identity.generation
                         && Int.equal current attempt -> Ok ()
                  | _ ->
                    reject
                      "delegation.candidate_owner: private background work has no \
                       current owned launch")
             in
             Native.borrowed_capabilities borrowed
         in
         (match fits dependencies with
          | true -> Ok ()
          | false -> reject "delegation.candidate_tools: handler dependencies changed")
       | _ -> reject "delegation.candidate_tools: selected ceiling changed")
  in
  let validation : Delegated_policy_vector.validation =
    { authorize = check ~check_execution:(fun () -> A.check_execution authority)
    ; read_ancestry = (fun () -> A.check_ancestry authority)
    }
  in
  let%bind () = validation.authorize () in
  let%bind sources =
    Result.of_option
      ancestor_sources
      ~error:
        (unavailable
           Permission_denied
           "delegation.resources_unavailable: complete ancestor Sources are not retained")
  in
  let%bind ancestry = validation.read_ancestry () in
  let host : Delegated_policy_vector.host =
    { registry = t.registry
    ; runtime_source_owner = t.runtime_source_owner
    ; native_metadata_target = t.native_metadata_target
    }
  in
  Delegated_policy_vector.with_members
    host
    ~ancestry
    ~sources
    ~validation
    ~f:(fun membership ->
      let%bind ancestry = Delegated_policy_vector.check_members membership in
      let%bind child = extension_actor actor_ref in
      (* Preflight restoration requires genuine governance. Capture/bind must be
         adjacent; no yielding request check may stale this captured State. *)
      let%bind captured =
        Agent_session.Session_actor.Causal_governance.capture child ~request
      in
      let%bind governance =
        Agent_session.Session_actor.Causal_governance.bind_registered
          child
          captured
          ~source_owner:t.runtime_source_owner
          ~ancestry:(Some ancestry)
      in
      let authorize ?validation () =
        let%bind _ = Delegated_policy_vector.check_members ?validation membership in
        Agent_session.Session_actor.Causal_governance.check_current governance
      in
      let authorize_restoration member_id =
        let read_ancestry () =
          A.check_policy_restoration_ancestry authority ~promoting:member_id
        in
        let validation : Delegated_policy_vector.validation =
          { authorize =
              check ~check_execution:(fun () -> Result.map (read_ancestry ()) ~f:ignore)
          ; read_ancestry
          }
        in
        authorize ~validation ()
      in
      Delegated_policy_vector.with_resources
        membership
        ~actor:child
        ~request
        ~governance
        ~authorize:(fun () -> authorize ())
        ~authorize_restoration
        ~f:(fun prepared ->
          let%bind bound = Delegated_policy_vector.bind_current prepared in
          Delegated_policy_vector.evaluate bound ~reference))
;;

let legacy_construction
      ?construction_checkpoint
      t
      profile
      actor_ref
      state
      pending_jobs
      ~initialization_scope
      ~initialization_jobs
      ~run_preparation
  =
  let module A = Agent_session.Session_actor in
  let module B = Agent_session.Runtime_builder in
  let with_services
        ~construction_checkpoint
        actor
        scope
        (jobs : Agent_session.Runtime_model_services.t)
        ~commit
        f
    =
    let check_construction () =
      Option.value_map construction_checkpoint ~default:(Ok ()) ~f:(fun check -> check ())
    in
    let check_current () =
      let open Result.Let_syntax in
      (* A preceding callback-owned ACK invalidates Store currentness. Refresh
         the same constructor before its strict physical callback/effect gate. *)
      let%bind () = check_construction () in
      A.check_callback_current actor scope
    in
    let check_service () =
      check_current ()
      |> Result.map_error ~f:(fun error -> error.Agent_protocol.Error.message)
    in
    let jobs : Agent_session.Runtime_model_services.t =
      { spawn_model =
          (fun ~recipe ~payload ->
            let open Result.Let_syntax in
            let%bind () = check_service () in
            jobs.spawn_model ~recipe ~payload)
      ; call_model =
          (fun ~recipe ~payload ~execute ->
            let open Result.Let_syntax in
            let%bind () = check_service () in
            jobs.call_model ~recipe ~payload ~execute)
      }
    in
    let is_halted () =
      match check_current () with
      | Error _ -> true
      | Ok () ->
        (match A.state actor with
         | Error _ -> true
         | Ok current ->
           current.halted
           || Option.is_some current.failure
           || Result.is_error (check_current ()))
    in
    let checkpoint () =
      match A.Callback_scope.committed_checkpoint scope with
      | Some checkpoint -> Ok checkpoint
      | None ->
        Error
          (unavailable
             Invalid_state
             "legacy callback has not acknowledged its checkpoint")
    in
    let services : B.legacy_callback_services =
      { jobs
      ; schedules = A.callback_schedule_services actor ~scope
      ; execute =
          (fun ~invocation execute ->
            let open Result.Let_syntax in
            let%bind () = check_construction () in
            A.callback_tool_executor
              actor
              ~scope
              ~invocation
              (fun ~dispatched ~capabilities ->
                 let%bind () = check_construction () in
                 execute ~dispatched ~capabilities))
      ; executing = A.Callback_scope.executing scope
      ; policy_caller = (fun () -> A.callback_policy_caller actor ~scope)
      ; check_current
      ; is_halted
      ; checkpoint
      }
    in
    f ~services ~commit
  in
  let claim ~manager ~callback f =
    let open Result.Let_syntax in
    let%bind () =
      Option.value_map construction_checkpoint ~default:(Ok ()) ~f:(fun check -> check ())
    in
    match !actor_ref, !initialization_scope with
    | Some actor, Some constructor ->
      (* Capture this exact Init owner. Returning/closing it cannot retarget these
         services to a later constructor or the ordinary raw Job writer. *)
      let jobs =
        (job_services
           ?construction_checkpoint
           t
           state
           actor_ref
           pending_jobs
           ~initialization_scope:(ref (Some constructor))
           ~initialization_jobs
           ~run_preparation)
          .initialization
      in
      A.with_initialization_callback
        actor
        ~scope:constructor
        ~manager
        ~callback
        (fun ~scope ~commit ->
           with_services ~construction_checkpoint actor scope jobs ~commit f)
    | None, _ | Some _, None ->
      Error
        (unavailable
           Permission_denied
           "legacy constructor callback requires its actual initialization owner")
  in
  (* Installed callbacks have no construction fallback or mutable preparation.
     Their actual callback port owns admission; ordinary claimed Job execution
     independently owns synchronous child lifetime and inference allocation. *)
  let installed_jobs =
    job_services
      t
      state
      actor_ref
      pending_jobs
      ~initialization_scope:(ref None)
      ~initialization_jobs:(ref [])
      ~run_preparation:(Constructor_owner.Ordinary (ref None))
  in
  let installed_claim ?capture_cleanup ~operation_id ~manager ~callback f =
    match !actor_ref with
    | None ->
      Error (unavailable Permission_denied "installed legacy callback requires its actor")
    | Some actor ->
      if not (Chat_response.Moderator_manager.callback_is_current manager callback)
      then Error (unavailable Conflict "installed legacy callback has no current Manager")
      else (
        let claim =
          match Chat_response.Moderator_manager.Callback.selection callback with
          | Boundary _ -> A.with_legacy_callback actor ~operation_id
          | Queue_head -> A.with_legacy_queued_callback actor ~operation_id
        in
        claim ?capture_cleanup ~callback (fun ~scope ~commit ->
          let jobs = installed_jobs.for_execution (A.callback_model_jobs actor ~scope) in
          with_services ~construction_checkpoint:None actor scope jobs ~commit f))
  in
  let history () =
    let open Result.Let_syntax in
    match !actor_ref with
    | None ->
      Error (unavailable Permission_denied "installed legacy history requires its actor")
    | Some actor ->
      let%bind current = A.state actor in
      Agent_session.History_codec.all_of_protocol current.conversation.canonical_history
  in
  let startup =
    match state.runtime_initialization, !initialization_scope with
    | Ready, None -> B.Legacy_startup.Installed_resume
    | Ready, Some _ | Pending _, (Some _ | None) -> Constructor
  in
  B.
    { startup
    ; claim
    ; installed_claim
    ; history
    ; script_tools = native_script_tools t profile actor_ref ~state
    }
;;

(* Genuine retained ACK/Set facts remain writable while shutdown preserves the
   complete loaded graph. This never admits execution or an unregistered tuple. *)
let check_registered_factual_owner t entry ~session =
  if registered_owner_tuple t entry ~session
  then Session_registry.check_retained_factual_owner t.registry entry
  else
    Error
      (unavailable
         Conflict
         "factual entry is not this Factory's current registered owner")
;;

let descendant_host t ~handle ~actor_ref ~check_ancestry =
  Descendant_accounting_host.create
    { registry = t.registry
    ; store = t.store
    ; runtime_source_owner = t.runtime_source_owner
    ; check_registered_owner = check_registered_owner t
    ; check_registered_factual_owner = check_registered_factual_owner t
    }
    ~handle
    ~actor_ref
    ~check_ancestry
;;

let selected_runtime_source t source =
  let module S = Agent_session.Runtime_builder.Source in
  let open Result.Let_syntax in
  let generated artifact =
    let%map artifacts =
      Agent_store.Prompt_artifact_store.open_existing
        ~env:t.env
        ~root:
          (Agent_store.Data_root.prompt_artifacts_path
             (Agent_store.Session_store.data_root t.store))
      |> Result.map_error ~f:protocol_of_store
    in
    Generated_artifact
      { artifact
      ; materialized_tree =
          Agent_store.Prompt_artifact_store.materialized_tree
            artifacts
            artifact.Agent_store.Prompt_artifact_store.Artifact.revision_id
      }
  in
  match S.selection source with
  | Authored revision -> Ok (Authored revision)
  | Captured source -> Ok (Captured_delegation source)
  | Authored_child selected ->
    let revision = Agent_session.Prompt_child_source.revision selected.source in
    Ok
      (Generated_artifact
         { artifact = Agent_session.Prompt_revision.artifact revision
         ; materialized_tree = Agent_session.Prompt_revision.materialized_tree revision
         })
  | Generated definition ->
    generated (Agent_session.Generated_definition.artifact definition)
  | Generated_artifact source ->
    generated (Agent_session.Generated_definition.Source.artifact source)
;;

(* Fixed per-entry checks independently re-resolve private facts for EACH Owner
   admission. No first consumer's closure becomes another consumer's permission. *)
module Native_admission_proof = struct
  type t =
    | Construction of Agent_session.Runtime_builder.Source.t
    | Current of Native_current_source.t

  let installed_source = function
    | Construction _ -> None
    | Current source -> Native_current_source.source source
  ;;

  let state t ~expected =
    match t with
    | Construction _ -> expected
    | Current source -> Native_current_source.state source ~expected
  ;;

  let fingerprint t ~expected =
    match t with
    | Construction source -> Native_resource_authority.fingerprint ~source expected
    | Current source -> Native_current_source.fingerprint source ~expected
  ;;

  let check t ~expected =
    match t with
    | Construction _ -> Ok ()
    | Current source -> Native_current_source.check source ~expected
  ;;
end

module Native_admission_observation = struct
  module Validation = struct
    type t =
      | Direct of Agent_store.Delegation_store.record
      | Ancestry of Agent_session.Delegation_authority.Resource_path.Observation.t
  end

  type t =
    { validation : Validation.t
    ; proof : Native_admission_proof.t
    }

  let current_source t =
    match t.proof with
    | Current source -> Ok source
    | Construction _ ->
      Error
        (unavailable
           Conflict
           "native construction proof cannot be used for current resource pin")
  ;;

  let basis t ~expected =
    let open Result.Let_syntax in
    let%bind source = current_source t in
    let%bind () = Native_current_source.check source ~expected in
    match t.validation with
    | Direct record ->
      Native_resource_authority.Basis.capture
        ?installed_source:(Native_current_source.source source)
        ~record
        expected
    | Ancestry observed ->
      let%bind basis =
        Native_resource_authority.Basis.capture_resource_path
          ?installed_source:(Native_current_source.source source)
          observed
      in
      let%map () =
        Native_resource_authority.Basis.check
          ?installed_source:(Native_current_source.source source)
          basis
          ~expected
      in
      basis
  ;;

  let check_basis t basis ~expected =
    let open Result.Let_syntax in
    let%bind source = current_source t in
    let%bind () = Native_current_source.check source ~expected in
    Native_resource_authority.Basis.check
      ?installed_source:(Native_current_source.source source)
      basis
      ~expected
  ;;
end

let check_native_resource_admission ?source t handle actor admission expected =
  let module A = Agent_session in
  let module D = Agent_store.Delegation_store in
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let%bind validation =
    Runtime_owner.Native_resource_admission.observe admission ~expected
  in
  let%bind () =
    if
      Agent_store.Session_store.owns_handle t.store handle
      && P.Id.Session.equal
           (Agent_store.Session_store.Handle.session_id handle)
           expected.A.Session_state.identity.session_id
      && Option.exists
           (A.Session_actor.runtime_source_owner_identity actor)
           ~f:(A.Runtime_source_owner.matches t.runtime_source_owner)
    then Ok ()
    else
      Error
        (unavailable
           Permission_denied
           "native resource target is not this Factory's Store/Actor")
  in
  let%bind _ =
    Agent_store.Session_store.Handle.metadata_checked handle
    |> Result.map_error ~f:protocol_of_store
  in
  let reference = Runtime_owner.Native_resource_admission.reference admission in
  let%bind record =
    D.resolve (Agent_store.Session_store.delegations t.store) reference
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind () =
    match record.stage, record.revocation with
    | Linked, None
      when P.Id.Session.equal record.key.parent_session_id expected.identity.session_id ->
      Ok ()
    | (Reserved | Artifact_installed | Child_installed | Linked), _ ->
      Error
        (unavailable
           Permission_denied
           "native resource private relationship is not current")
  in
  let%bind () = A.Delegation_authority.check_invocation_owner record expected in
  let%bind proof =
    match source with
    | Some source ->
      (* This actual selected construction Source is not current Cell evidence.
         Keep origin/Path checks above and baseline Basis(None) below: no cold
         Source-required admission can bypass them through a partial Cell. *)
      Ok (Native_admission_proof.Construction source)
    | None ->
      native_current_source t expected
      |> Result.map ~f:(fun source -> Native_admission_proof.Current source)
  in
  let%bind () =
    A.Delegation_authority.check_invocation_owner
      record
      (Native_admission_proof.state proof ~expected)
  in
  let%bind fingerprint = Native_admission_proof.fingerprint proof ~expected in
  let%bind () = authorize_independent t record in
  let%bind () =
    if String.equal fingerprint record.admission.authority_sha256
    then Ok ()
    else Error (unavailable Permission_denied "native resource parent authority changed")
  in
  let%bind () =
    match validation with
    | Runtime_owner.Native_resource_origin.Validation.Direct ->
      Native_resource_authority.check_active record expected
    | Ancestry observed ->
      let%bind () =
        if
          D.equal_record
            record
            (A.Delegation_authority.Resource_path.Observation.record observed)
        then Ok ()
        else
          Error
            (unavailable Permission_denied "native path record changed during validation")
      in
      let%bind basis =
        Native_resource_authority.Basis.capture_resource_path
          ?installed_source:(Native_admission_proof.installed_source proof)
          observed
      in
      Native_resource_authority.Basis.check
        ?installed_source:(Native_admission_proof.installed_source proof)
        basis
        ~expected
  in
  (* The original Factory callback checks the actual child and exact stop epoch
     again after all private Store/fingerprint waits. *)
  let%bind current_validation =
    Runtime_owner.Native_resource_admission.observe admission ~expected
  in
  let%bind current =
    D.resolve (Agent_store.Session_store.delegations t.store) reference
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind () =
    if D.equal_record record current
    then Ok ()
    else
      Error
        (unavailable
           Permission_denied
           "native resource private record changed during validation")
  in
  let%bind () = Native_admission_proof.check proof ~expected in
  match validation, current_validation with
  | Runtime_owner.Native_resource_origin.Validation.Direct, Direct ->
    Ok Native_admission_observation.{ validation = Direct record; proof }
  | Ancestry _, Ancestry observed ->
    let%bind () =
      if
        D.equal_record
          current
          (A.Delegation_authority.Resource_path.Observation.record observed)
      then Ok ()
      else
        Error
          (unavailable Permission_denied "native path record changed after authorization")
    in
    let%bind basis =
      Native_resource_authority.Basis.capture_resource_path
        ?installed_source:(Native_admission_proof.installed_source proof)
        observed
    in
    let%map () =
      Native_resource_authority.Basis.check
        ?installed_source:(Native_admission_proof.installed_source proof)
        basis
        ~expected
    in
    Native_admission_observation.{ validation = Ancestry observed; proof }
  | Direct, Ancestry _ | Ancestry _, Direct ->
    Error (unavailable Permission_denied "native admission changed validation route")
;;

module Native_parent = struct
  type t =
    { resources : Agent_session.Runtime_builder.resources
    ; record : Agent_store.Delegation_store.record
    ; preparation : Agent_session.Runtime_builder.Native_preparation.t
    ; sources : Agent_session.Runtime_builder.ancestor_sources
    ; current : unit -> (Chat_response.Tool_capability.t, Agent_protocol.Error.t) result
    ; capabilities : Agent_session.Runtime_builder.ancestor_capabilities
    }
end

let native_public (resources : Agent_session.Runtime_builder.resources) =
  Lazy.force resources.native.capabilities
  |> Result.map_error ~f:(fun error ->
    unavailable Permission_denied error.Chat_response.Tool_capability.message)
;;

(* Capture the actual public binding registry under strict custody before
   storing these views. During policy construction only the original binding
   evidence can be compared. It never forces the native capability lazy value. *)
let native_parent_views
      t
      (resources : Agent_session.Runtime_builder.resources)
      ~(provider : Source_target.t)
      ~source
      ~custody
      ~parent_id
  =
  let open Result.Let_syntax in
  let module B = Agent_session.Runtime_builder in
  let module Evidence = Agent_session.Delegation_authority.Binding_evidence in
  let module Id = Agent_protocol.Id.Session in
  let check_resources () = Runtime_owner.Native_resource_custody.check custody in
  let%bind () = check_resources () in
  let%bind public = native_public resources in
  let%bind () = check_resources () in
  let evidence = Evidence.of_registry public in
  let check_provider () =
    match Session_registry.find t.registry parent_id with
    | Some current
      when phys_equal current.actor provider.actor
           && phys_equal current.runtime provider.runtime
           && Option.equal phys_equal current.store_handle provider.store_handle
           && Runtime_owner.belongs_to_actor provider.runtime provider.actor -> Ok ()
    | Some _ | None ->
      Error
        (unavailable
           Permission_denied
           "delegation.resources_unavailable: Source provider changed")
  in
  let check_source () =
    let%bind () = Runtime_owner.Native_resource_custody.check_source custody ~source in
    check_provider ()
  in
  let lookup ~check ~local ~ancestor id =
    let%bind () = check () in
    let%bind bindings =
      if Id.equal id parent_id
      then Ok local
      else (
        match resources.ancestor_capabilities with
        | Some bindings -> ancestor bindings id
        | None ->
          Error
            (unavailable
               Permission_denied
               "delegation.resources_unavailable: ancestor bindings are not retained"))
    in
    let%map () = check () in
    bindings
  in
  let for_execution id =
    lookup
      ~check:check_resources
      ~local:public
      ~ancestor:(fun views -> views.for_execution)
      id
  in
  let for_policy_restoration ~promoting id =
    let check () =
      if Id.equal parent_id promoting
      then check_source ()
      else (
        let%bind () = check_resources () in
        check_provider ())
    in
    lookup
      ~check
      ~local:evidence
      ~ancestor:(fun bindings -> bindings.for_policy_restoration ~promoting)
      id
  in
  let with_source id ~f =
    let%bind () = check_source () in
    let result =
      if Id.equal id parent_id
      then f ~source
      else (
        match resources.ancestor_sources with
        | Some sources -> sources.with_source id ~f
        | None ->
          Error
            (unavailable
               Permission_denied
               "delegation.resources_unavailable: ancestor Sources are not retained"))
    in
    (* Preserve the callback's actual failure. Only success is postchecked. *)
    match result with
    | Error _ -> result
    | Ok value ->
      let%map () = check_source () in
      value
  in
  let current () = for_execution parent_id in
  Ok (current, B.{ for_execution; for_policy_restoration }, B.{ with_source })
;;

let with_native_parent_observed
      t
      (target : Source_target.t)
      ~origin
      ~consumer
      ~lifetime
      (state : Agent_session.Session_state.t)
      f
  =
  let module R = Runtime_result_observation in
  let module Origin = Runtime_owner.Native_resource_origin in
  let open Result.Let_syntax in
  R.bind
    (R.raw (fun () ->
       Runtime_owner.Native_consumer.check_owner consumer ~owner:target.runtime))
    ~f:(fun () ->
      match state.spec.delegation with
      | None -> f None
      | Some reference ->
        R.bind
          (R.raw (fun () ->
             let%bind parent_origin =
               native_parent_origin t ~origin ~target ~consumer ~reference
             in
             let%map parent, record = native_parent_record t state in
             parent_origin, parent, record))
          ~f:(fun (parent_origin, parent, record) ->
            let report = Native_resource_lifetime.parent lifetime in
            let outcome =
              with_parent_native_origin_source_resources_observed
                t
                parent.runtime
                ~origin:parent_origin
                ~physical_target:target
                ~consumer
                ~capture_release:(Native_resource_lifetime.Parent.capture_release report)
                ~f:(fun ~check ~custody ~source resources ->
                  R.bind
                    (R.raw (fun () ->
                       let%bind () = check () in
                       native_parent_views
                         t
                         resources
                         ~provider:(Source_target.of_entry parent)
                         ~source
                         ~custody
                         ~parent_id:record.key.parent_session_id))
                    ~f:(fun (current, capabilities, sources) ->
                      let preparation =
                        match Origin.route parent_origin with
                        | Direct _ ->
                          Agent_session.Runtime_builder.Native_preparation
                          .Original_execution
                        | Ancestry prefix ->
                          Resource_setup { prefix; check_resource = check }
                      in
                      f
                        (Some
                           Native_parent.
                             { resources
                             ; record
                             ; preparation
                             ; sources
                             ; current
                             ; capabilities
                             })))
            in
            Native_resource_lifetime.Parent.record report ~owner:parent.runtime outcome;
            Runtime_owner.Native_borrow_outcome.observation outcome))
;;

let native_delegation_authority t state parent selected =
  let module D = Agent_store.Delegation_store in
  let open Result.Let_syntax in
  let record = parent.Native_parent.record in
  let parent_stop_epoch =
    Option.value
      state.Agent_session.Session_state.parent_stop_epoch
      ~default:(Option.value record.admission.parent_stop_epoch ~default:0L)
  in
  Ok
    (Agent_session.Delegation_authority.create
       ~policy_restoration_bindings:
         parent.Native_parent.capabilities.for_policy_restoration
       ~source_owner:t.runtime_source_owner
       ~authored_capabilities:(Authored_resources.resolve t.authored_resources)
       ~max_depth:t.limits.delegation_max_depth
       ~moderation_current:(native_current_moderation t)
       ~authorize_independent:(authorize_independent t)
       ~parent_stop_epoch
       ~reference:(D.reference record)
       ~capabilities:selected
       ~host:
         { state = (fun id -> Result.map (t.native_metadata_target id) ~f:snd)
         ; resolve =
             (fun reference ->
               D.resolve (Agent_store.Session_store.delegations t.store) reference
               |> Result.map_error ~f:protocol_of_store)
         ; capabilities = parent.Native_parent.capabilities.for_execution
         }
       ())
;;

(* Runs under the actual retained parent CPS. This prepares only constructor
   resources; the separate Cell attachment owns Manager/history/worker setup. *)
let prepare_native_family
      t
      handle
      actor
      source
      ~(parent : Native_parent.t option)
      ~child
      ~tracking
      ~state
      ~profile
      ~check_source
      ~native_routing
  =
  let module A = Agent_session in
  let module B = A.Runtime_builder in
  let open Result.Let_syntax in
  let%bind retained = selected_runtime_source t source in
  let%bind paths = runtime_paths t handle retained state in
  let%bind inference_context = resolve_state_inference_context t state in
  let actor_ref = ref (Some actor) in
  let shell_state = ref state.A.Session_state.shell in
  let initialization_scope = ref None in
  let services =
    extension_services
      ~current_initialization:(fun () ->
        Native_constructor_routing.initialization_scope native_routing)
      t
      profile
      actor_ref
      ~initialization_scope
      ~state
  in
  let host ~startup ~manifest_authorizer =
    B.Native_host.
      { preparation =
          Option.value_map
            parent
            ~default:B.Native_preparation.Original_execution
            ~f:(fun parent -> parent.Native_parent.preparation)
      ; check_source
      ; startup
      ; env = t.env
      ; inference_context
      ; inference_identity = Graph_tracking.identity tracking
      ; bind_inference_identity =
          (fun allocate -> Graph_tracking.bind_identity tracking ~allocate)
      ; on_inference_attempt = Graph_tracking.on_attempt tracking
      ; on_inference_completion = Graph_tracking.on_completion tracking
      ; on_inference_observation = Graph_tracking.on_observation tracking
      ; paths
      ; storage_paths = paths
      ; session_id = state.identity.session_id
      ; permission_profile = profile
      ; native_service_revision = services.native_service_revision
      ; one_off_policy = Some services.one_off_policy
      ; authoring_validation_host = services.authoring_validation_host
      ; initial_agent_guidance = services.initial_agent_guidance
      ; ancestor_capabilities =
          Option.map parent ~f:(fun parent -> parent.Native_parent.capabilities)
      ; ancestor_sources =
          Option.map parent ~f:(fun parent -> parent.Native_parent.sources)
      ; manifest_authorizer
      ; approval_provider = shell_approval_provider t profile actor_ref
      ; approval_store =
          shell_approval_store
            ~run_preparation:(Native_constructor_routing.constructor native_routing)
            state
            actor_ref
            shell_state
      }
  in
  let prepare ~source ~family ~host ~source_lease ~install =
    let%bind input = B.Native_input.create ~source ~family in
    let%bind prepared =
      B.Prepared_native.prepare
        input
        ~construction:(Native_resource_lifetime.Child.construction child)
        ~host
    in
    let%bind () =
      Option.value_map source_lease ~default:(Ok ()) ~f:(fun source_lease ->
        B.Prepared_native.attach_source_lease prepared ~source_lease
        |> Result.map_error ~f:source_attachment_error)
    in
    let%bind () =
      B.Prepared_native.with_resources prepared ~f:(fun resources ->
        let%bind public = native_public resources in
        install public)
    in
    let%map () = check_source () in
    source, prepared
  in
  let root revision captured =
    let root_invocation =
      match captured with
      | None -> state.spec.root_invocation
      | Some (captured, _) ->
        A.Recurrence_child_origin.root_invocation
          (A.Captured_recurrence_source.origin captured)
    in
    A.Runtime_script_preparation.with_revision
      t.script_preparation
      revision
      ~env:t.env
      ~invocation:(A.Runtime_script_preparation.Invocation.of_root root_invocation)
      ~checkpoint:Eio.Fiber.check
      ~f:(fun startup ~compilation_limits:_ ~programs:_ ->
        let source_lease =
          original_source_lease
            t
            ~sw:(Native_resource_lifetime.Child.switch child)
            ~revision
        in
        let%bind agent_source = source_binding t ~source_lease in
        let%bind graph, native_registrations =
          if t.qualify_chatml_extensions
          then (
            let%map prepared, registrations =
              prepare_authored_graph
                ~construction_checkpoint:check_source
                t
                ~startup
                ~sw:(Native_resource_lifetime.Child.switch child)
                ~revision
                ~source_lease
                ~paths
                ~storage_paths:paths
                ~state
                ~profile
                ~actor_ref
                ~tracking
                ~shell_state
                ~native_service_revision:services.native_service_revision
                ~one_off_policy:services.one_off_policy
                ~authoring_validation_host:services.authoring_validation_host
            in
            Some prepared, registrations)
          else Ok (None, [])
        in
        let family =
          match captured with
          | None ->
            B.Native_input.Authored
              { revision
              ; root_invocation
              ; agent_source
              ; script_preparation = t.script_preparation
              ; native_registrations
              }
          | Some (captured, authority) ->
            Captured
              { captured
              ; authority
              ; agent_source
              ; script_preparation = t.script_preparation
              ; native_registrations
              }
        in
        prepare
          ~source
          ~family
          ~host:
            (host
               ~startup:(Some startup)
               ~manifest_authorizer:
                 (manifest_authorizer
                    ~run_preparation:
                      (Native_constructor_routing.constructor native_routing)
                    t
                    profile
                    revision
                    state
                    actor_ref
                    shell_state))
          ~source_lease:(Some source_lease)
          ~install:(fun public ->
            Option.value_map graph ~default:(Ok ()) ~f:(fun graph ->
              Authored_resources.install
                t.authored_resources
                ~sw:(Native_resource_lifetime.Child.switch child)
                ~public
                graph)))
  in
  match B.Source.selection source with
  | Authored revision -> root revision None
  | (Captured _ | Generated _ | Generated_artifact _ | Authored_child _) as selection ->
    let%bind parent =
      Result.of_option
        parent
        ~error:
          (unavailable Permission_denied "delegated native source has no retained parent")
    in
    let%bind current = parent.current () in
    let%bind () = check_source () in
    let record = parent.record in
    let%bind artifact_store =
      Agent_store.Prompt_artifact_store.open_existing
        ~env:t.env
        ~root:
          (Agent_store.Data_root.prompt_artifacts_path
             (Agent_store.Session_store.data_root t.store))
      |> Result.map_error ~f:protocol_of_store
    in
    let%bind authored =
      Agent_store.Delegation_store.Admission.authored_source record.admission
      |> Result.map_error ~f:protocol_of_store
    in
    let%bind selected =
      match authored with
      | Some _ -> Authored_resources.resolve t.authored_resources record ~public:current
      | None ->
        Chat_response.Background_request.rebind_capabilities
          ~pins:record.admission.capability_pins
          ~capabilities:current
    in
    let%bind authority = native_delegation_authority t state parent selected in
    (match selection with
     | Authored _ ->
       Error
         (unavailable Invalid_state "delegated native branch lost its selected family")
     | Captured captured ->
       let origin = A.Captured_recurrence_source.origin captured in
       let%bind () = A.Recurrence_child_origin.validate_source origin state in
       (match A.Recurrence_child_origin.source_kind origin with
        | Artifact ->
          root
            (A.Captured_recurrence_source.revision captured)
            (Some (captured, authority))
        | Authored_tool selector ->
          let%bind prepared =
            Authored_resources.find
              t.authored_resources
              ~public:current
              ~name:selector.name
          in
          let revision = A.Captured_recurrence_source.revision captured in
          let%bind () =
            Recurrence_authored_source.check_artifact
              prepared
              ~selector
              ~artifact:(A.Prompt_revision.artifact revision)
          in
          let%bind code =
            prepare_authored_code
              ~preparation:parent.preparation
              ~construction_checkpoint:check_source
              t
              ~prepared
              ~revision
              ~authority
              ~state
              ~profile
              ~sw:(Native_resource_lifetime.Child.switch child)
              ~actor_ref
              ~approval_provider:(shell_approval_provider t profile actor_ref)
              ~storage_paths:paths
              ~shell_state
              ~shell_projection:(fun () ->
                Native_constructor_routing.shell_projection native_routing)
              ~run_preparation:(Native_constructor_routing.constructor native_routing)
          in
          prepare
            ~source
            ~family:
              (B.Native_input.Authored_child { revision; prepared; code; authority })
            ~host:
              (host ~startup:None ~manifest_authorizer:(fun _ ->
                 Shell_runtime.Manifest_authorizer.Reject
                   "delegated native source cannot authorize new manifests"))
            ~source_lease:None
            ~install:(fun _ -> Ok ()))
     | Authored_child child_source ->
       let%bind origin =
         Result.of_option
           authored
           ~error:(unavailable Permission_denied "authored child has no private source")
       in
       let%bind prepared =
         Authored_resources.find t.authored_resources ~public:current ~name:origin.name
       in
       let revision = A.Prompt_child_source.revision child_source.source in
       let%bind code =
         prepare_authored_code
           ~preparation:parent.preparation
           ~construction_checkpoint:check_source
           t
           ~prepared
           ~revision
           ~authority
           ~state
           ~profile
           ~sw:(Native_resource_lifetime.Child.switch child)
           ~actor_ref
           ~approval_provider:(shell_approval_provider t profile actor_ref)
           ~storage_paths:paths
           ~shell_state
           ~shell_projection:(fun () ->
             Native_constructor_routing.shell_projection native_routing)
           ~run_preparation:(Native_constructor_routing.constructor native_routing)
       in
       prepare
         ~source
         ~family:(B.Native_input.Authored_child { revision; prepared; code; authority })
         ~host:
           (host ~startup:None ~manifest_authorizer:(fun _ ->
              Shell_runtime.Manifest_authorizer.Reject
                "delegated native source cannot authorize new manifests"))
         ~source_lease:None
         ~install:(fun _ -> Ok ())
     | Generated _ | Generated_artifact _ ->
       let%bind definition =
         match selection with
         | Generated definition -> Ok definition
         | Generated_artifact _ ->
           A.Generated_definition.restore
             ?limits:
               (Option.map
                  t.authoring_validation_host
                  ~f:Chat_response.Authoring_validation.compilation_limits)
             ?source_limits:
               (Option.map
                  t.authoring_validation_host
                  ~f:Chat_response.Authoring_validation.bundle_limits)
             ?catalog:
               (Option.bind
                  t.authoring_validation_host
                  ~f:Chat_response.Authoring_validation.delegated_catalog)
             ~env:t.env
             ~artifact_store
             ~revision_id:(B.Source.artifact source).revision_id
             ~manifest_sha256:record.admission.manifest_sha256
             ~current_capabilities:(fun () -> current)
             ~pins:record.admission.capability_pins
             ()
           |> Result.map_error ~f:(fun diagnostics ->
             unavailable
               Prompt_unavailable
               (List.map diagnostics ~f:Chatmd_shell_spec.Diagnostic.to_string
                |> String.concat ~sep:"\n"))
         | Authored _ | Captured _ | Authored_child _ ->
           Error
             (unavailable
                Invalid_state
                "native Generated branch lost its selected family")
       in
       let%bind () =
         match selection with
         | Generated_artifact retained ->
           A.Generated_definition.Source.check_definition retained ~definition
         | Generated _ -> Ok ()
         | Authored _ | Captured _ | Authored_child _ ->
           Error
             (unavailable
                Invalid_state
                "native Generated branch lost its selected family")
       in
       let%bind source =
         B.Source.prepare_generated definition ~invocation:(B.Source.invocation source)
       in
       let%bind inherited_managed =
         match parent.resources.managed with
         | None -> Ok None
         | Some managed ->
           Chat_response.Managed_tool_registry.delegate_generated_foreground
             managed
             ~selected
           |> Result.map_error ~f:(fun error ->
             unavailable Permission_denied error.Chat_response.Tool_capability.message)
           |> Result.map ~f:(fun delegation ->
             Some
               B.
                 { delegation
                 ; current =
                     (fun () -> Chat_response.Managed_tool_registry.capabilities managed)
                 })
       in
       prepare
         ~source
         ~family:
           (B.Native_input.Generated
              { definition
              ; artifact_store
              ; parent_runtime = parent.resources.native
              ; inherited_managed
              ; authority
              ; source_lease = parent.resources.source_lease
              })
         ~host:
           (host ~startup:None ~manifest_authorizer:(fun _ ->
              Shell_runtime.Manifest_authorizer.Reject
                "generated native source cannot authorize new manifests"))
         ~source_lease:None
         ~install:(fun _ -> Ok ()))
;;

(* The same Prepared unit owns this original delegation context and its complete
   retained ancestor CPS. The Product's actual admission is independently fresh;
   no temporary ancestry is reconstructed and no lexical setup token escapes. *)
let with_native_delegation_services
      t
      ~source_target
      ~source
      ~prepared
      ~(state : Agent_session.Session_state.t)
      ~profile:_
      ~actor_ref
      services
      f
  =
  let module A = Agent_session in
  let module B = A.Runtime_builder in
  let module D = Agent_store.Delegation_store in
  let open Result.Let_syntax in
  let%bind () = B.Source.validate_target source state in
  let%bind () =
    if
      Runtime_owner.belongs_to_actor
        source_target.Source_target.runtime
        source_target.actor
      && Option.exists !actor_ref ~f:(phys_equal source_target.actor)
    then Ok ()
    else Error (unavailable Permission_denied "native Product source target changed")
  in
  B.Prepared_native.with_delegation prepared ~f:(function
    | None ->
      (match state.spec.delegation with
       | None -> f services ~check_ancestry:None
       | Some _ ->
         Error (unavailable Permission_denied "native Product lost delegation context"))
    | Some context ->
      B.Prepared_native.with_resources prepared ~f:(fun resources ->
        let authority = context.B.Prepared_native.Delegation.authority in
        let reference = A.Delegation_authority.reference authority in
        let%bind () =
          if Option.equal D.Reference.equal state.spec.delegation (Some reference)
          then Ok ()
          else Error (unavailable Permission_denied "native Product delegation changed")
        in
        let%bind () = A.Delegation_authority.check_execution authority in
        let prepare =
          delegated_tool_preparation
            ~ancestor_sources:resources.ancestor_sources
            t
            ~authority
            ~actor_ref
            ~reference
            ~selected:context.selected
            ~inherited_managed:context.inherited_managed
        in
        let services =
          Option.map services ~f:(fun (services : B.extension_services) ->
            { services with
              script_tools =
                (fun native ->
                  A.Script_tool_calls.with_preparation
                    (services.script_tools native)
                    ~prepare)
            })
        in
        f
          services
          ~check_ancestry:
            (Some (fun () -> A.Delegation_authority.check_ancestry authority))))
;;

(* Actual selection, never a current-Owner lookup or a pre-key reservation.
   Keep the Resource token alongside the earlier Source obligation. *)
let capture_resource_consumer owner ~source ~target =
  let open Result.Let_syntax in
  let%bind consumer = Runtime_owner.Resource_consumer.capture owner ~target in
  let%map () =
    Option.value_map source ~default:(Ok ()) ~f:(fun source ->
      Runtime_owner.Resource_consumer.bind_source consumer ~source)
  in
  consumer
;;

let prepare_native_resource
      t
      handle
      _writer
      actor
      policy_resource
      runtime_owner
      ~native_routing
      ~admission
      ~stage
  =
  let module A = Agent_session in
  let module Cell = Session_policy_resource in
  let module Stage = Runtime_owner.Native_source_stage in
  let module Failure = Constructor_inference_graph.Failure in
  let module O = Runtime_result_observation in
  let module CO = Agent_session.Close_observation in
  let open Result.Let_syntax in
  O.through_result (fun () ->
    let%bind runtime =
      Result.of_option
        !runtime_owner
        ~error:(unavailable Conflict "native source lost its actual Runtime Owner")
    in
    let%bind source_consumer =
      Runtime_owner.Native_consumer.source ~owner:runtime (Stage.consumer stage)
    in
    let target = Source_target.{ actor; runtime; store_handle = Some handle } in
    let lifetime = Native_resource_lifetime.create ~sw:t.sw in
    let check_with_state read_state () =
      let%bind () = Stage.check stage in
      let%bind expected = read_state () in
      let%bind () = Runtime_owner.Native_resource_admission.check admission ~expected in
      Stage.check stage
    in
    let check = check_with_state (fun () -> A.Session_actor.state actor) in
    let origin = Runtime_owner.Native_resource_admission.origin admission in
    let with_parent ~consumer owner ~reference ~target f =
      O.bind
        (O.raw (fun () -> native_parent_origin t ~origin ~target ~consumer ~reference))
        ~f:(fun parent_origin ->
          let report = Native_resource_lifetime.parent lifetime in
          let outcome =
            with_parent_native_origin_source_resources_observed
              t
              owner
              ~origin:parent_origin
              ~physical_target:target
              ~consumer
              ~capture_release:(Native_resource_lifetime.Parent.capture_release report)
              ~f:(fun ~check ~custody:_ ~source:_ resources ->
                O.through_result (fun () ->
                  let%bind public = parent_native_public resources ~check in
                  Ok (f public)))
          in
          Native_resource_lifetime.Parent.record report ~owner outcome;
          Runtime_owner.Native_borrow_outcome.observation outcome)
    in
    let selected ~consumer f =
      with_selected_source_target_observed
        ~parent_record:native_parent_record
        ~parent_check:(fun t state -> native_parent_checked t state ~check)
        t
        target
        ~with_parent:(with_parent ~consumer)
        ~with_source:(fun source f -> f source)
        ~check_selected:(fun _ -> check ())
        f
    in
    let publish loan ~prepare_setup =
      let caller_retains = ref true in
      let primary =
        Native_cleanup_observation.capture (fun () ->
          let%bind _consumer =
            capture_resource_consumer
              runtime
              ~source:(Some (Stage.consumer stage))
              ~target:(Cell.Native_lease.cleanup_target loan)
          in
          let%bind setup = prepare_setup () in
          let publication = Stage.publish stage ~setup ~loan in
          (match Stage.Publication.custody publication with
           | Caller_retains -> ()
           | Owner_retains -> caller_retains := false);
          Stage.Publication.resume publication)
      in
      let cleanup =
        Native_cleanup_observation.capture_observed (fun () ->
          if !caller_retains
          then Eio.Cancel.protect (fun () -> Cell.Native_lease.close_reported loan)
          else Native_cleanup_observation.return ())
      in
      Native_cleanup_observation.combine primary cleanup
    in
    let capture source =
      let%bind initial = A.Session_actor.state actor in
      let%bind profile = restore_state_profile t initial in
      let%bind _record =
        check_native_resource_admission ~source t handle actor admission initial
      in
      let%bind expected = A.Session_actor.state actor in
      let%bind () = check () in
      let%bind () =
        if phys_equal initial expected
        then Ok ()
        else Error (unavailable Conflict "native source changed during authorization")
      in
      let%map key =
        Cell.Native_source_key.capture ~actor ~handle ~source ~profile ~expected
      in
      expected, profile, key
    in
    let build_selected build ~key =
      let prepare () =
        O.through_result (fun () ->
          let%bind () =
            Cell.Native_build.scope
              build
              (Native_resource_lifetime.scope lifetime)
              ~close:(fun () -> Native_resource_lifetime.close_observed lifetime)
          in
          Native_resource_lifetime.started lifetime;
          let setup = ref None in
          let prepared_source = ref None in
          let construct ~retain =
            (* The actual Scope driver is Running before this first operation.
               A refused association therefore has its real no-entry/exit path;
               no dependent borrow or Actor/source work has begun. *)
            O.bind
              (O.raw (fun () ->
                 capture_resource_consumer
                   runtime
                   ~source:(Some (Stage.consumer stage))
                   ~target:(Cell.Native_build.cleanup_target build)))
              ~f:(fun resource_consumer ->
                let consumer = Runtime_owner.Native_consumer.resource resource_consumer in
                O.bind
                  (O.raw (fun () -> A.Session_actor.state actor))
                  ~f:(fun state ->
                    with_native_parent_observed
                      t
                      target
                      ~origin
                      ~consumer
                      ~lifetime
                      state
                      (fun parent ->
                         selected ~consumer (fun source ->
                           retain
                             ~prepare:(fun () ->
                               O.raw (fun () ->
                                 let%bind expected, profile, current_key =
                                   capture source
                                 in
                                 let%bind () =
                                   if Cell.Native_source_key.equal key current_key
                                   then Ok ()
                                   else
                                     Error
                                       (unavailable
                                          Conflict
                                          "native source key changed before setup")
                                 in
                                 let%bind actual_setup =
                                   Stage.prepare
                                     stage
                                     ~source_owner:t.runtime_source_owner
                                     ~source
                                     ~expected
                                 in
                                 setup := Some actual_setup;
                                 let%bind graph_source = create_graph_source () in
                                 let%bind upstream =
                                   runtime_inference_ports t (ref (Some actor))
                                 in
                                 let%bind tracking =
                                   Eio.Cancel.protect (fun () ->
                                     Graph_tracking.create_for_native_setup
                                       actor
                                       ~setup:actual_setup
                                       ~source:graph_source
                                       ~upstream
                                     |> Result.map ~f:(fun tracking ->
                                       Native_resource_lifetime.capture_tracking
                                         lifetime
                                         tracking;
                                       tracking))
                                 in
                                 let%bind () =
                                   Cell.Native_build.tracking build tracking
                                 in
                                 let%bind child =
                                   Native_resource_lifetime.Child.create
                                     ~sw:t.sw
                                     ~capture:(fun child ->
                                       Native_resource_lifetime.capture_child
                                         lifetime
                                         child)
                                 in
                                 let%bind observation =
                                   A.Session_actor.observe_resource_state actor
                                 in
                                 let check_state =
                                   check_with_state (fun () ->
                                     (* The mailbox read was a cooperative scheduling
                                        point. Revalidate after giving concurrent
                                        lifecycle and cancellation work the same chance. *)
                                     Eio.Fiber.yield ();
                                     A.Session_actor.Resource_observation.check_current
                                       observation)
                                 in
                                 let check_source () =
                                   let%bind () = check_state () in
                                   A.Session_actor.Native_setup.check actual_setup
                                 in
                                 let%bind executable, prepared =
                                   prepare_native_family
                                     t
                                     handle
                                     actor
                                     source
                                     ~parent
                                     ~child
                                     ~tracking
                                     ~state:expected
                                     ~profile
                                     ~check_source
                                     ~native_routing
                                 in
                                 prepared_source := Some executable;
                                 Ok prepared))
                             ~close_attempt:(fun () ->
                               Native_resource_lifetime.close_local_observed lifetime)))))
          in
          let prepared =
            Runtime_native_scope.prepare_observed
              (Native_resource_lifetime.scope lifetime)
              ~f:construct
          in
          Ok
            (O.bind prepared ~f:(fun prepared ->
               O.through_result (fun () ->
                 let%bind source =
                   Result.of_option
                     !prepared_source
                     ~error:
                       (unavailable
                          Invalid_state
                          "native preparation returned without its source")
                 in
                 let%bind setup =
                   Result.of_option
                     !setup
                     ~error:
                       (unavailable
                          Invalid_state
                          "native preparation returned without its actual setup")
                 in
                 let%bind expected, _profile, key = capture source in
                 let%bind () = A.Session_actor.Native_setup.check setup in
                 let%bind () = Cell.Native_build.prepared build prepared ~source in
                 let%bind () = check () in
                 let%bind loan = Cell.Native_build.publish build ~key in
                 Ok (publish loan ~prepare_setup:(fun () -> Ok setup))))))
      in
      let observed = Native_cleanup_observation.capture_observed prepare in
      (* Record the original failure as DATA, retaining the supplied producer
       rather than resuming it through another opaque callback boundary. *)
      (match CO.exit observed with
       | Returned (Ok ()) -> ()
       | Returned (Error error) -> Cell.Native_build.fail build (Failure.Protocol error)
       | Raised (exn, trace) -> Cell.Native_build.fail build (Failure.Raised (exn, trace)));
      observed
    in
    Ok
      (selected ~consumer:source_consumer (fun source ->
         O.through_result (fun () ->
           let%bind expected, _profile, key = capture source in
           let%bind native_selection =
             Cell.select_native policy_resource ~key ~expected_native:None
           in
           Ok
             (match native_selection with
              | Reuse loan ->
                publish loan ~prepare_setup:(fun () ->
                  Stage.prepare
                    stage
                    ~source_owner:t.runtime_source_owner
                    ~source
                    ~expected)
              | Build build -> build_selected build ~key)))))
;;

module Product_preparation = struct
  type t =
    | Cold of Session_policy_resource.Build.t
    | Promoted of Session_policy_resource.Promotion.t

  let build = function
    | Cold build -> Some build
    | Promoted _ -> None
  ;;

  let promotion = function
    | Cold _ -> None
    | Promoted promotion -> Some promotion
  ;;

  let fail = function
    | Cold build -> Session_policy_resource.Build.fail build
    | Promoted promotion -> Session_policy_resource.Promotion.fail promotion
  ;;

  let physical t runtime =
    match t with
    | Cold build ->
      let abandon () =
        (* Physical adoption has not transferred this returned runtime to the
           Cell. Its own closer must join it before retaining the failed build;
           the original registration failure remains the caller's result. *)
        try
          Eio.Cancel.protect (fun () ->
            ignore
              (Agent_session.Runtime_builder.close_reported runtime
               : unit Agent_session.Close_observation.t))
        with
        | _ -> ()
      in
      (match Session_policy_resource.Build.physical build runtime with
       | Ok () -> Ok ()
       | Error _ as failure ->
         abandon ();
         failure
       | exception exn ->
         let backtrace = Stdlib.Printexc.get_raw_backtrace () in
         abandon ();
         Exn.raise_with_original_backtrace exn backtrace)
    | Promoted _ -> Ok ()
  ;;

  let restored_policy_access t ~source ~basis ~expected =
    match t with
    | Cold build ->
      Session_policy_resource.Build.restored_policy_access build ~source ~basis ~expected
    | Promoted promotion ->
      Session_policy_resource.Promotion.restored_policy_access
        promotion
        ~source
        ~basis
        ~expected
  ;;

  let publish_restored t ~key ~access ~expected =
    match t with
    | Cold build ->
      Session_policy_resource.Build.publish_restored build ~key ~access ~expected
    | Promoted promotion ->
      Session_policy_resource.Promotion.publish_restored promotion ~key ~access ~expected
  ;;

  let cleanup_target = function
    | Cold build -> Session_policy_resource.Build.cleanup_target build
    | Promoted promotion -> Session_policy_resource.Promotion.cleanup_target promotion
  ;;
end

let native_promotion_source
      promotion
      ~selected
      ~profile
      ~(expected : Agent_session.Session_state.t)
  =
  let module B = Agent_session.Runtime_builder in
  let module G = Agent_session.Generated_definition in
  let open Result.Let_syntax in
  let prepared = Session_policy_resource.Promotion.prepared promotion in
  let%bind () = B.Source.validate_target selected expected in
  let%bind source = B.Prepared_native.selected_source prepared in
  let%bind () = B.Source.validate_target source expected in
  let%bind () =
    match B.Source.selection selected, B.Source.selection source with
    | Generated_artifact retained, Generated definition ->
      let%bind () = G.Source.check_definition retained ~definition in
      if
        Agent_session.Runtime_script_preparation.Invocation.equal
          (B.Source.invocation selected)
          (B.Source.invocation source)
      then Ok ()
      else
        Error
          (unavailable Conflict "native promotion generated source invocation changed")
    | ( Generated_artifact _
      , (Authored _ | Captured _ | Authored_child _ | Generated_artifact _) ) ->
      Error
        (unavailable
           Conflict
           "native promotion has no retained executable Generated source")
    | (Authored _ | Captured _ | Authored_child _ | Generated _), _ ->
      B.Prepared_native.check
        prepared
        ~source:selected
        ~session_id:expected.identity.session_id
        ~permission_profile_digest:profile.Agent_session.Permission_policy.revision_digest
  in
  (* Cell selection already checked this SAME unit's Actor/Handle/spec including
     its private child locator. Metadata never supplies the executable value;
     both target projections and exact artifact/invocation/pins must match. *)
  let%map () =
    B.Prepared_native.check
      prepared
      ~source
      ~session_id:expected.identity.session_id
      ~permission_profile_digest:profile.Agent_session.Permission_policy.revision_digest
  in
  source
;;

let prepare_runtime_from_native
      ?policy_restoration
      ~source_target
      ~native_routing
      ~promotion
      ~source
      ~construction_checkpoint
      t
      handle
      profile
      (state : Agent_session.Session_state.t)
      ~next_history_sequence
      ~existing_history
      ~existing_moderator_snapshot
      ~actor_ref
      ~pending_schedule_operations
      ~pending_jobs
      ~initialization_scope
      ~initialization_jobs
      ~run_preparation
  =
  let module A = Agent_session in
  let module B = A.Runtime_builder in
  let module Promotion = Session_policy_resource.Promotion in
  let open Result.Let_syntax in
  let%bind () = construction_checkpoint () in
  let%bind source =
    native_promotion_source promotion ~selected:source ~profile ~expected:state
  in
  let prepared = Promotion.prepared promotion in
  let%bind attachment = B.Product_attachment.create prepared in
  (* The Cell owns partial Manager/executor cleanup before Builder can yield. *)
  let%bind () = Promotion.attachment promotion attachment in
  let%bind actor =
    Result.of_option
      !actor_ref
      ~error:(unavailable Conflict "native promotion lost its actual Actor")
  in
  let shell_state = ref state.shell in
  let%bind () =
    match policy_restoration with
    | Some _ -> Ok ()
    | None -> Native_constructor_routing.bind_shell native_routing shell_state
  in
  let legacy_construction =
    Some
      (legacy_construction
         ~construction_checkpoint
         t
         profile
         actor_ref
         state
         pending_jobs
         ~initialization_scope
         ~initialization_jobs
         ~run_preparation)
  in
  let services =
    if t.qualify_chatml_extensions
    then Some (extension_services t profile actor_ref ~initialization_scope ~state)
    else None
  in
  with_native_delegation_services
    t
    ~source_target
    ~source
    ~prepared
    ~state
    ~profile
    ~actor_ref
    services
    (fun services ~check_ancestry ->
       let%bind () = construction_checkpoint () in
       let host, causal_driver = descendant_host t ~handle ~actor_ref ~check_ancestry in
       let%bind host_binding =
         A.Session_actor.install_descendant_host
           ?policy_restoration
           ~causal_driver
           actor
           ~source_owner:t.runtime_source_owner
           ~expected:state
           ~check_ancestry
           ~host
       in
       let captured = ref false in
       Exn.protect
         ~finally:(fun () ->
           if not !captured
           then A.Session_actor.Descendant_host.Binding.close host_binding)
         ~f:(fun () ->
           let%bind product, binding =
             B.build_product_from_native
               prepared
               ~attachment
               ~source
               ~construction_checkpoint
               ~legacy_construction
               ~services
               ~history_namespace:
                 (Agent_protocol.Id.Session.to_string state.identity.session_id)
               ~next_history_sequence
               ~existing_history
               ~existing_moderator_snapshot
               ~moderator_reservation_size:t.limits.moderator_reservation_size
               ~permission_profile:profile
               ~review_permission:(review_permission t actor_ref profile)
               ~schedule_services:
                 (schedule_services
                    t
                    state
                    actor_ref
                    pending_schedule_operations
                    ~run_preparation)
               ~job_services:
                 (job_services
                    ~construction_checkpoint
                    t
                    state
                    actor_ref
                    pending_jobs
                    ~initialization_scope
                    ~initialization_jobs
                    ~run_preparation)
           in
           let%bind () = Promotion.product promotion ~product ~binding in
           let raw = B.Product.Binding.runtime binding in
           let scope = !initialization_scope in
           let close_reported () =
             let retire () =
               match scope, raw.moderator_manager with
               | Some scope, Some moderator_manager ->
                 (match
                    A.Session_actor.retire_initialization_resource
                      actor
                      ~scope
                      ~moderator_manager
                  with
                  | Ok () | Error { code = Server_shutting_down; _ } -> ()
                  | Error error -> raise (Inference_graph_cleanup_failed error))
               | None, _ | Some _, None -> ()
             in
             let retired_host =
               Runtime_close_observation.capture (fun () ->
                 A.Session_actor.Descendant_host.Binding.close host_binding)
             in
             Runtime_close_observation.continue retired_host ~f:(fun () ->
               Eio.Cancel.protect (fun () ->
                 let retired = Runtime_close_observation.capture retire in
                 let closed = B.close_reported raw in
                 Runtime_close_observation.combine retired closed))
           in
           let runtime = { raw with close = B.Close.reported close_reported } in
           let%map () = Promotion.physical promotion runtime in
           captured := true;
           runtime, shell_state))
;;

(* Keep the actual installed child through construction instead of projecting
   its revision and restoring the same source a second time for classification. *)
module Authored_runtime_selection = struct
  type t =
    | Child of Agent_session.Prompt_child_source.t
    | Captured of Agent_session.Captured_recurrence_source.t

  let revision = function
    | Child child -> Agent_session.Prompt_child_source.revision child
    | Captured captured -> Agent_session.Captured_recurrence_source.revision captured
  ;;

  let input t ~record ~invocation =
    let module Input = Agent_session.Runtime_source_preparation.Revision_input in
    match t with
    | Child child -> Input.authored_child child ~record ~invocation
    | Captured captured -> Input.captured captured ~invocation
  ;;
end

let retain_generated_source
      definition
      ~prepared_source
      ~(state : Agent_session.Session_state.t)
      ~(lifetime : Agent_store.Delegation_store.Admission.lifetime)
  =
  let open Result.Let_syntax in
  let module Source = Agent_session.Runtime_builder.Source in
  let module G = Agent_session.Generated_definition in
  let invocation =
    Agent_session.Runtime_script_preparation.Invocation.of_root state.spec.root_invocation
  in
  let%bind selected_source =
    match prepared_source with
    | Some selected ->
      let%bind () = Source.validate_target selected state in
      (match Source.selection selected with
       | Generated retained when phys_equal retained definition -> Ok selected
       | Generated retained ->
         (* Independent already rehydrates against its own retained
            registry. Keep that actual executable, never the old
            live-parent bindings, after exact immutable comparison. *)
         let%bind actual = Source.prepare_generated definition ~invocation in
         let a = G.artifact retained in
         let b = G.artifact definition in
         let%bind () =
           if
             (match lifetime with
              | Independent _ -> true
              | Owned | Invocation_owned _ -> false)
             && Agent_protocol.Id.Prompt_revision.equal a.revision_id b.revision_id
             && String.equal a.manifest_sha256 b.manifest_sha256
             && Agent_store.Prompt_artifact_store.Artifact.same_content a b
             && List.equal
                  (Tuple2.equal ~eq1:String.equal ~eq2:String.equal)
                  (G.capability_pins retained)
                  (G.capability_pins definition)
             && Source.Moderator.equal
                  (Source.moderator selected)
                  (Source.moderator actual)
           then Ok ()
           else
             Error
               (unavailable
                  Invalid_state
                  "generated source differs from its actual retained construction")
         in
         Ok actual
       | Generated_artifact retained ->
         let%bind () = G.Source.check_definition retained ~definition in
         Source.prepare_generated definition ~invocation
       | Authored _ | Captured _ | Authored_child _ ->
         Error
           (unavailable
              Invalid_state
              "generated construction has a different selected source family"))
    | None -> Source.prepare_generated definition ~invocation
  in
  let%bind () = Source.validate_target selected_source state in
  Ok selected_source
;;

let prepare_runtime_at_paths
      ?source_consumer
      ?resource_consumer
      ?policy_restoration
      ?policy_build
      ?prepared_source
      ?construction_checkpoint
      ~(source_target : Source_target.t)
      ~native_routing
      t
      paths
      storage_paths
      source
      profile
      ~handle
      (state : Agent_session.Session_state.t)
      ~next_history_sequence
      ~existing_history
      ~existing_moderator_snapshot
      ~actor_ref
      ~pending_schedule_operations
      ~pending_jobs
      ~initialization_scope
      ~initialization_jobs
      ~run_preparation
  =
  let open Result.Let_syntax in
  let%bind () =
    let active =
      Option.value_map state.instruction_selection ~default:false ~f:(fun selection ->
        let status = Agent_session.Instruction_selection.summary selection in
        status.project_selected || status.skills > 0)
    in
    if (not t.qualify_chatml_extensions) && active
    then
      Error
        (unavailable
           Configuration_invalid
           "active instructions require the session-owned qualified runtime")
    else Ok ()
  in
  let%bind inference_context = resolve_state_inference_context t state in
  let%bind tracking =
    create_graph_tracking ?policy_restoration ~run_preparation t actor_ref
  in
  let%bind () =
    Option.value_map policy_build ~default:(Ok ()) ~f:(fun build ->
      Session_policy_resource.Build.tracking build tracking)
  in
  let descendant_binding = ref None in
  let shared_cleanup = ref None in
  let register_delegated_cleanup driver resource =
    let cleanup = Shared_tracking_cleanup.create ~tracking ~resource in
    let adoption () =
      let module Driver = Delegated_runtime.Cleanup.Adoption in
      let module Partial = Session_policy_resource.Partial_close.Adoption in
      match Delegated_runtime.Cleanup.adoption driver with
      | Driver.Original_running -> Partial.Original_running
      | Not_created -> Partial.Not_created
      | Closed_runtime { runtime; observation } ->
        Partial.Closed_runtime { runtime; observation }
    in
    let%map () =
      Option.value_map policy_build ~default:(Ok ()) ~f:(fun build ->
        Session_policy_resource.Build.partial_close
          build
          (Session_policy_resource.Partial_close.create
             ~close:(Shared_tracking_cleanup.partial_closer cleanup)
             ~adoption))
    in
    (* Publish the SAME owner only after actual partial registration. Both
       preparation failure and the returned runtime forward this closer. *)
    shared_cleanup := Some cleanup
  in
  let finish_failed_preparation () =
    match !shared_cleanup with
    | None -> finish_failed_graph tracking
    | Some cleanup ->
      (* The original construction error stays primary. Actual failed custody
         remains on this same Cell-owned scope for its later explicit retry. *)
      (try
         Eio.Cancel.protect (fun () ->
           ignore
             (Agent_session.Runtime_builder.Close.run_reported
                (Shared_tracking_cleanup.partial_closer cleanup)
              : unit Agent_session.Close_observation.t))
       with
       | _ -> ())
  in
  let retire_descendant_binding () =
    Option.iter
      !descendant_binding
      ~f:Agent_session.Session_actor.Descendant_host.Binding.close
  in
  let install_descendant_binding sw check_ancestry =
    let module Actor = Agent_session.Session_actor in
    let%bind actor =
      Result.of_option
        !actor_ref
        ~error:(unavailable Conflict "runtime source requires its actual Actor")
    in
    let host, causal_driver = descendant_host t ~handle ~actor_ref ~check_ancestry in
    let%map binding =
      match source, state, check_ancestry, policy_restoration, run_preparation with
      | ( Authored _
        , { runtime_initialization = Ready
          ; lifecycle = { desired = Stopped; observed = Stopped }
          ; _
          }
        , None
        , None
        , Constructor_owner.Ordinary preparation )
        when phys_equal actor source_target.actor && Option.is_none !preparation ->
        Actor.install_ordinary_ready_descendant_host
          ?initialization_scope:!initialization_scope
          ~causal_driver
          actor
          ~source_owner:t.runtime_source_owner
          ~expected:state
          ~host
      | _ ->
        Actor.install_descendant_host
          ?policy_restoration
          ~causal_driver
          actor
          ~source_owner:t.runtime_source_owner
          ~expected:state
          ~check_ancestry
          ~host
    in
    (* Install transfers exact ownership before any cancellable await. Never
       read a later Actor slot from cleanup or retire a replacement source. *)
    descendant_binding := Some binding;
    Eio.Switch.on_release sw (fun () ->
      Agent_session.Session_actor.Descendant_host.Binding.close binding);
    binding
  in
  let legacy_construction =
    Some
      (legacy_construction
         ?construction_checkpoint
         t
         profile
         actor_ref
         state
         pending_jobs
         ~initialization_scope
         ~initialization_jobs
         ~run_preparation)
  in
  let prepare () =
    let shell_state = ref state.Agent_session.Session_state.shell in
    let%bind () =
      match policy_restoration with
      | Some _ -> Ok ()
      | None -> Native_constructor_routing.bind_shell native_routing shell_state
    in
    let approval_provider = shell_approval_provider t profile actor_ref in
    let approval_store =
      shell_approval_store ~run_preparation state actor_ref shell_state
    in
    let construct sw build manifest_authorizer =
      let%bind product, binding =
        build
          ~sw
          ~env:t.env
          ~inference_context
          ~inference_identity:(Graph_tracking.identity tracking)
          ~bind_inference_identity:(fun allocate ->
            Graph_tracking.bind_identity tracking ~allocate)
          ~on_inference_attempt:(Graph_tracking.on_attempt tracking)
          ~on_inference_completion:(Graph_tracking.on_completion tracking)
          ~on_inference_observation:(Graph_tracking.on_observation tracking)
          ~paths
          ~storage_paths
          ~session_id:state.Agent_session.Session_state.identity.session_id
          ~history_namespace:
            (Agent_protocol.Id.Session.to_string state.identity.session_id)
          ~next_history_sequence
          ~existing_history
          ~existing_moderator_snapshot
          ~moderator_reservation_size:t.limits.moderator_reservation_size
          ~manifest_authorizer
          ~approval_provider
          ~approval_store
          ~permission_profile:profile
          ~review_permission:(review_permission t actor_ref profile)
          ~schedule_services:
            (schedule_services
               t
               state
               actor_ref
               pending_schedule_operations
               ~run_preparation)
          ~job_services:
            (job_services
               ?construction_checkpoint
               t
               state
               actor_ref
               pending_jobs
               ~initialization_scope
               ~initialization_jobs
               ~run_preparation)
      in
      let%map () =
        Option.value_map policy_build ~default:(Ok ()) ~f:(fun build ->
          Session_policy_resource.Build.product build ~product ~binding)
      in
      Agent_session.Runtime_builder.Product.Binding.runtime binding
    in
    let retain_source prepare =
      let module Source = Agent_session.Runtime_builder.Source in
      let%bind source =
        match prepared_source with
        | Some source -> Ok source
        | None -> prepare ()
      in
      let%map () = Source.validate_target source state in
      source
    in
    let build_root
          sw
          ~revision
          ~captured
          ~binding
          ~ancestor_capabilities
          ~ancestor_sources
      =
      let root_invocation =
        match captured with
        | None -> state.Agent_session.Session_state.spec.root_invocation
        | Some (captured, _) ->
          Agent_session.Recurrence_child_origin.root_invocation
            (Agent_session.Captured_recurrence_source.origin captured)
      in
      let construction_checkpoint =
        match captured with
        | None -> construction_checkpoint
        | Some (captured, authority) ->
          Some
            (fun () ->
              let%bind () =
                Option.value_map construction_checkpoint ~default:(Ok ()) ~f:(fun check ->
                  check ())
              in
              let artifact = Agent_session.Prompt_revision.artifact revision in
              let%bind () =
                Agent_session.Delegation_authority.check_captured_artifact_preparation
                  authority
                  ~origin:(Agent_session.Captured_recurrence_source.origin captured)
                  ~session_id:state.identity.session_id
                  ~revision_id:artifact.revision_id
                  ~manifest_sha256:artifact.manifest_sha256
                  ~permission_profile:profile
              in
              Agent_session.Delegation_authority.check_execution authority)
      in
      let check_captured () =
        match captured with
        | None -> Ok ()
        | Some _ ->
          Option.value_map construction_checkpoint ~default:(Ok ()) ~f:(fun check ->
            check ())
      in
      let%bind () = check_captured () in
      let invocation =
        Agent_session.Runtime_script_preparation.Invocation.of_root root_invocation
      in
      Agent_session.Runtime_script_preparation.with_revision_plan
        t.script_preparation
        revision
        ~env:t.env
        ~invocation
        ~checkpoint:Eio.Fiber.check
        ~f:(fun startup ~compilation_limits ~plan ~programs ->
          let%bind () = check_captured () in
          let%bind selected_source =
            retain_source (fun () ->
              let module Source = Agent_session.Runtime_builder.Source in
              let%bind prepared =
                Source.Prepared_revision.capture
                  revision
                  ~invocation
                  ~startup
                  ~compilation_limits
                  ~plan
                  ~programs
                  ~checkpoint:(fun () ->
                    Chat_response.Startup_compilation.checkpoint startup)
              in
              let%bind input =
                match captured with
                | None -> Ok (Source.Revision_input.authored revision ~invocation)
                | Some (captured, _) ->
                  Source.Revision_input.captured captured ~invocation
              in
              Source.Prepared_revision.bind prepared ~input)
          in
          let source_lease = original_source_lease t ~sw ~revision in
          let%bind agent_source = source_binding t ~source_lease in
          let built =
            match t.qualify_chatml_extensions with
            | false ->
              construct
                sw
                (match captured with
                 | None ->
                   Agent_session.Runtime_builder.build_product
                     ~selected_source:(Some selected_source)
                     ~ancestor_capabilities
                     ~ancestor_sources
                     ~construction_checkpoint
                     ~legacy_construction
                     ~agent_source
                     ~startup:(Some startup)
                     ~root_invocation
                     ~script_preparation:t.script_preparation
                     ~revision
                 | Some (captured, authority) ->
                   Agent_session.Runtime_builder.build_product_captured_artifact
                     ~selected_source:(Some selected_source)
                     ~ancestor_capabilities
                     ~ancestor_sources
                     ~captured
                     ~authority
                     ~construction_checkpoint
                     ~legacy_construction
                     ~agent_source
                     ~startup:(Some startup)
                     ~script_preparation:t.script_preparation
                     ~native_registrations:[]
                     ~services:None)
                (manifest_authorizer
                   ~run_preparation
                   t
                   profile
                   revision
                   state
                   actor_ref
                   shell_state)
            | true ->
              let module B = Agent_session.Runtime_builder in
              let services =
                extension_services t profile actor_ref ~initialization_scope ~state
              in
              let%bind prepared, native_registrations =
                prepare_authored_graph
                  ?construction_checkpoint
                  t
                  ~startup
                  ~sw
                  ~revision
                  ~source_lease
                  ~paths
                  ~storage_paths
                  ~state
                  ~profile
                  ~actor_ref
                  ~tracking
                  ~shell_state
                  ~native_service_revision:services.native_service_revision
                  ~one_off_policy:services.one_off_policy
                  ~authoring_validation_host:services.authoring_validation_host
              in
              let%bind runtime =
                construct
                  sw
                  (match captured with
                   | None ->
                     B.build_product_with_extensions
                       ~selected_source:(Some selected_source)
                       ~ancestor_capabilities
                       ~ancestor_sources
                       ~construction_checkpoint
                       ~legacy_construction
                       ~agent_source
                       ~startup:(Some startup)
                       ~root_invocation
                       ~script_preparation:t.script_preparation
                       ~native_registrations
                       ~revision
                       ~services
                   | Some (captured, authority) ->
                     B.build_product_captured_artifact
                       ~selected_source:(Some selected_source)
                       ~ancestor_capabilities
                       ~ancestor_sources
                       ~captured
                       ~authority
                       ~construction_checkpoint
                       ~legacy_construction
                       ~agent_source
                       ~startup:(Some startup)
                       ~script_preparation:t.script_preparation
                       ~native_registrations
                       ~services:(Some services))
                  (manifest_authorizer
                     ~run_preparation
                     t
                     profile
                     revision
                     state
                     actor_ref
                     shell_state)
              in
              let installed =
                let%bind public =
                  Lazy.force (Option.value_exn runtime.native_runtime).capabilities
                  |> Result.map_error ~f:(fun error ->
                    unavailable
                      Permission_denied
                      error.Chat_response.Tool_capability.message)
                in
                Authored_resources.install t.authored_resources ~sw ~public prepared
              in
              (match installed with
               | Ok () -> Ok runtime
               | Error error ->
                 Agent_session.Session_actor.Descendant_host.Binding.close binding;
                 (try
                    Eio.Cancel.protect (fun () ->
                      Agent_session.Runtime_builder.close runtime)
                  with
                  | _ -> ());
                 Error error)
          in
          Result.bind built ~f:(fun runtime ->
            Agent_session.Runtime_builder.with_source_lease runtime ~source_lease
            |> Result.map_error ~f:source_attachment_error))
      |> Result.bind ~f:(fun (runtime : Agent_session.Runtime_builder.t) ->
        match captured with
        | None -> Ok runtime
        | Some _ ->
          let accepted = ref false in
          Exn.protect
            ~finally:(fun () ->
              if not !accepted
              then
                Exn.protect
                  ~f:(fun () ->
                    Agent_session.Session_actor.Descendant_host.Binding.close binding)
                  ~finally:(fun () ->
                    Eio.Cancel.protect (fun () ->
                      Agent_session.Runtime_builder.close runtime)))
            ~f:(fun () ->
              let%map () = check_captured () in
              accepted := true;
              runtime))
    in
    let prepare_delegated ~captured artifact =
      let%bind consumer =
        Result.of_option
          resource_consumer
          ~error:
            (unavailable Invalid_state "delegated preparation has no resource consumer")
        |> Result.map ~f:Runtime_owner.Native_consumer.resource
      in
      let%bind () =
        Runtime_owner.Native_consumer.check_owner consumer ~owner:source_target.runtime
      in
      let%bind parent, record = generated_parent_native t state in
      let parent_stop_epoch =
        Option.value
          state.parent_stop_epoch
          ~default:(Option.value record.admission.parent_stop_epoch ~default:0L)
      in
      let%bind artifact_store =
        Agent_store.Prompt_artifact_store.create
          ~env:t.env
          ~root:
            (Agent_store.Data_root.prompt_artifacts_path
               (Agent_store.Session_store.data_root t.store))
        |> Result.map_error ~f:protocol_of_store
      in
      let reference = Agent_store.Delegation_store.reference record in
      let on_revoked () =
        match record.admission.lifetime with
        | Independent _ | Invocation_owned _ ->
          let%bind () =
            match Session_registry.is_closing t.registry, !actor_ref with
            | true, _ | _, None -> Ok ()
            | false, Some actor ->
              Agent_session.Session_actor.stop_delegated actor ~reference ~mode:Cancel
              |> Result.map ~f:ignore
          in
          (match Session_registry.find t.registry reference.child_session_id with
           | None -> Ok ()
           | Some child -> Runtime_owner.prepare_dependency_close child.runtime)
        | Owned ->
          (match Agent_session.Session_actor.state parent.actor, !actor_ref with
           | Ok current, Some actor
             when Agent_protocol.Session.equal_desired_state
                    current.lifecycle.desired
                    Stopped
                  || not (Int64.equal current.stop_epoch parent_stop_epoch) ->
             Agent_session.Session_actor.stop_delegated_at_epoch
               actor
               ~reference
               ~epoch:current.stop_epoch
             |> Result.map ~f:ignore
           | Error { code = Server_shutting_down; _ }, _ | Ok _, _ -> Ok ()
           | Error error, _ -> Error error)
      in
      let build
            ~sw
            ~native
            ~current
            ~managed
            ~managed_current
            ~ancestor_capabilities
            ~ancestor_sources
            ~source_lease
        =
        let%bind authored =
          Agent_store.Delegation_store.Admission.authored_source record.admission
          |> Result.map_error ~f:protocol_of_store
        in
        let%bind source, selected =
          match authored with
          | Some origin ->
            let%bind prepared =
              Authored_resources.find
                t.authored_resources
                ~public:current
                ~name:origin.name
            in
            let%bind selected =
              Authored_resources.resolve t.authored_resources record ~public:current
            in
            let%map selection =
              match
                ( captured
                , Option.map
                    prepared_source
                    ~f:Agent_session.Runtime_builder.Source.selection )
              with
              | Some expected, Some (Captured actual) when phys_equal expected actual ->
                let%bind () =
                  Agent_session.Recurrence_child_origin.validate_source
                    (Agent_session.Captured_recurrence_source.origin actual)
                    state
                in
                let%map () =
                  Recurrence_authored_source.check_artifact
                    prepared
                    ~selector:origin
                    ~artifact
                in
                Authored_runtime_selection.Captured actual
              | Some _, (Some _ | None) ->
                Error
                  (unavailable
                     Invalid_state
                     "captured authored runtime needs its exact admitted source")
              | None, Some (Authored_child selected) ->
                Ok (Authored_runtime_selection.Child selected.source)
              | ( None
                , ( Some (Authored _ | Captured _ | Generated _ | Generated_artifact _)
                  | None ) ) ->
                restore_authored_child
                  t
                  ~artifacts:artifact_store
                  ~source:prepared.source
                  record
                |> Result.map ~f:(fun child -> Authored_runtime_selection.Child child)
            in
            `Authored (prepared, selection), selected
          | None when Option.is_some captured ->
            (match
               ( captured
               , Option.map
                   prepared_source
                   ~f:Agent_session.Runtime_builder.Source.selection )
             with
             | Some expected, Some (Captured actual) when phys_equal expected actual ->
               let origin = Agent_session.Captured_recurrence_source.origin actual in
               let%bind () =
                 match Agent_session.Recurrence_child_origin.source_kind origin with
                 | Artifact
                   when Agent_session.Recurrence_child_origin.matches_record origin record
                   -> Agent_session.Recurrence_child_origin.validate_source origin state
                 | Artifact | Authored_tool _ ->
                   Error
                     (unavailable
                        Permission_denied
                        "captured Artifact differs from actual admission")
               in
               let%map selected =
                 Chat_response.Background_request.rebind_capabilities
                   ~pins:record.admission.capability_pins
                   ~capabilities:current
               in
               `Artifact actual, selected
             | (None | Some _), _ ->
               Error
                 (unavailable
                    Invalid_state
                    "captured Artifact needs its exact admitted source"))
          | None ->
            let%bind definition =
              match
                ( record.admission.lifetime
                , Option.map
                    prepared_source
                    ~f:Agent_session.Runtime_builder.Source.selection )
              with
              | (Owned | Invocation_owned _), Some (Generated definition) -> Ok definition
              | (Owned | Invocation_owned _), Some (Generated_artifact _) ->
                Error
                  (unavailable
                     Invalid_state
                     "Owned construction cannot use inert Independent source")
              | ( Independent _
                , ( Some
                      ( Generated _
                      | Generated_artifact _
                      | Authored _
                      | Captured _
                      | Authored_child _ )
                  | None ) )
              | ( (Owned | Invocation_owned _)
                , (Some (Authored _ | Captured _ | Authored_child _) | None) ) ->
                (* Rebind the exact retained artifact and durable pins against
                   the actual canonical parent capabilities. Independent source
                   selection can retain metadata before that parent is borrowed;
                   restore uses the admitted loan's current capability identities.
                   Owned construction can reuse its exact prepared definition.
                   Restore recompiles immutable bytes without initializers. *)
                Agent_session.Generated_definition.restore
                  ?limits:
                    (Option.map
                       t.authoring_validation_host
                       ~f:Chat_response.Authoring_validation.compilation_limits)
                  ?source_limits:
                    (Option.map
                       t.authoring_validation_host
                       ~f:Chat_response.Authoring_validation.bundle_limits)
                  ?catalog:
                    (Option.bind
                       t.authoring_validation_host
                       ~f:Chat_response.Authoring_validation.delegated_catalog)
                  ~env:t.env
                  ~artifact_store
                  ~revision_id:artifact.revision_id
                  ~manifest_sha256:record.admission.manifest_sha256
                  ~current_capabilities:(fun () -> current)
                  ~pins:record.admission.capability_pins
                  ()
                |> Result.map_error ~f:(fun diagnostics ->
                  unavailable
                    Prompt_unavailable
                    (List.map diagnostics ~f:Chatmd_shell_spec.Diagnostic.to_string
                     |> String.concat ~sep:"\n"))
            in
            let%map () =
              match
                Option.map
                  prepared_source
                  ~f:Agent_session.Runtime_builder.Source.selection
              with
              | Some (Generated_artifact source) ->
                Agent_session.Generated_definition.Source.check_definition
                  source
                  ~definition
              | Some (Generated _ | Authored _ | Captured _ | Authored_child _) | None ->
                Ok ()
            in
            ( `Generated definition
            , Chat_response.Generated_admission.capabilities
                (Agent_session.Generated_definition.admission definition) )
        in
        let lookup id =
          Session_registry.find t.registry id
          |> Result.of_option
               ~error:
                 (unavailable
                    Permission_denied
                    "delegation.parent_missing: ancestor is not loaded")
        in
        let authority =
          Agent_session.Delegation_authority.create
            ~policy_restoration_bindings:
              ancestor_capabilities.Agent_session.Runtime_builder.for_policy_restoration
            ~source_owner:t.runtime_source_owner
            ~authored_capabilities:(Authored_resources.resolve t.authored_resources)
            ~max_depth:t.limits.delegation_max_depth
            ~moderation_current:(native_current_moderation t)
            ~authorize_independent:(authorize_independent t)
            ~parent_stop_epoch
            ~reference
            ~capabilities:selected
            ~host:
              { state =
                  (fun id ->
                    Result.bind (lookup id) ~f:(fun entry ->
                      Agent_session.Session_actor.state entry.actor))
              ; resolve =
                  (fun reference ->
                    Agent_store.Delegation_store.resolve
                      (Agent_store.Session_store.delegations t.store)
                      reference
                    |> Result.map_error ~f:protocol_of_store)
              ; capabilities =
                  ancestor_capabilities.Agent_session.Runtime_builder.for_execution
              }
            ()
        in
        let%bind binding =
          install_descendant_binding
            sw
            (Some (fun () -> Agent_session.Delegation_authority.check_ancestry authority))
        in
        let handed_off = ref false in
        Exn.protect
          ~finally:(fun () ->
            if not !handed_off
            then Agent_session.Session_actor.Descendant_host.Binding.close binding)
          ~f:(fun () ->
            let services =
              extension_services t profile actor_ref ~initialization_scope ~state
            in
            let%bind inherited_managed =
              match source, managed with
              | (`Authored _ | `Artifact _), _ | `Generated _, None -> Ok None
              | `Generated _, Some managed ->
                Chat_response.Managed_tool_registry.delegate_generated_foreground
                  managed
                  ~selected
                |> Result.map ~f:(fun delegation ->
                  Some
                    Agent_session.Runtime_builder.
                      { delegation; current = managed_current })
                |> Result.map_error ~f:(fun error ->
                  unavailable
                    Permission_denied
                    error.Chat_response.Tool_capability.message)
            in
            let prepare =
              delegated_tool_preparation
                ~ancestor_sources:(Some ancestor_sources)
                t
                ~authority
                ~actor_ref
                ~reference
                ~selected
                ~inherited_managed
            in
            let services =
              { services with
                script_tools =
                  (fun native ->
                    Agent_session.Script_tool_calls.with_preparation
                      (services.script_tools native)
                      ~prepare)
              }
            in
            let construct_delegated build =
              construct sw build (fun _ ->
                Shell_runtime.Manifest_authorizer.Reject
                  "generated definitions cannot authorize new shell manifests")
            in
            let%bind runtime =
              match source with
              | `Artifact captured ->
                build_root
                  sw
                  ~ancestor_capabilities:(Some ancestor_capabilities)
                  ~ancestor_sources:(Some ancestor_sources)
                  ~revision:(Agent_session.Captured_recurrence_source.revision captured)
                  ~captured:(Some (captured, authority))
                  ~binding
              | `Generated definition ->
                let%bind selected_source =
                  retain_generated_source
                    definition
                    ~prepared_source
                    ~state
                    ~lifetime:record.admission.lifetime
                in
                construct_delegated
                  (Agent_session.Runtime_builder.build_product_generated
                     ~selected_source:(Some selected_source)
                     ~ancestor_capabilities:(Some ancestor_capabilities)
                     ~ancestor_sources:(Some ancestor_sources)
                     ~construction_checkpoint
                     ~services
                     ~definition
                     ~artifact_store
                     ~parent_runtime:native
                     ~inherited_managed
                     ~authority)
              | `Authored (prepared, selection) ->
                let revision = Authored_runtime_selection.revision selection in
                let reject_missing_history () =
                  Error
                    (unavailable
                       Invalid_state
                       "authored child requires admitted stored history")
                in
                let%bind () =
                  match
                    ( existing_history
                    , captured
                    , state.runtime_initialization
                    , Constructor_owner.current run_preparation
                    , !initialization_scope )
                  with
                  | Some _, _, _, _, _ -> Ok ()
                  | ( None
                    , Some _
                    , Pending { fresh_history = true }
                    , Some (Runtime_construction _)
                    , Some _ ) -> Ok ()
                  | ( None
                    , None
                    , Pending { fresh_history = true }
                    , Some (Runtime_construction construction)
                    , Some _ ) ->
                    let module Construction =
                      Agent_session.Session_actor.Runtime_construction
                    in
                    (match Construction.initialization construction with
                     | Installed_resume -> reject_missing_history ()
                     | Scoped ->
                       (match
                          Agent_session.Runtime_source_preparation.selection
                            (Construction.source construction)
                        with
                        | Authored_child _ -> Ok ()
                        | Authored _ | Captured _ | Generated _ | Generated_artifact _ ->
                          reject_missing_history ()))
                  | None, _, _, _, _ -> reject_missing_history ()
                in
                let%bind code =
                  prepare_authored_code
                    ~preparation:
                      Agent_session.Runtime_builder.Native_preparation.Original_execution
                    ?construction_checkpoint
                    t
                    ~prepared
                    ~revision
                    ~authority
                    ~state
                    ~profile
                    ~sw
                    ~actor_ref
                    ~approval_provider
                    ~storage_paths
                    ~shell_state
                    ~run_preparation
                in
                let%bind selected_source =
                  retain_source (fun () ->
                    let prepared_revision =
                      match code with
                      | Some code ->
                        Agent_session.Authored_code_preparation.prepared_revision code
                      | None -> prepared.prepared_revision
                    in
                    let%bind input =
                      Authored_runtime_selection.input
                        selection
                        ~record
                        ~invocation:
                          (Agent_session.Runtime_script_preparation.Invocation.of_root
                             state.spec.root_invocation)
                    in
                    Agent_session.Runtime_builder.Source.Prepared_revision.bind
                      prepared_revision
                      ~input)
                in
                construct_delegated
                  (fun
                      ~sw
                       ~env
                       ~inference_context
                       ~inference_identity
                       ~bind_inference_identity
                       ~on_inference_attempt
                       ~on_inference_completion
                       ~on_inference_observation
                       ~paths
                       ~storage_paths
                       ~session_id
                       ~history_namespace
                       ~next_history_sequence
                       ~existing_history
                     ->
                     Agent_session.Runtime_builder.build_product_authored_child
                       ~selected_source:(Some selected_source)
                       ~ancestor_capabilities:(Some ancestor_capabilities)
                       ~ancestor_sources:(Some ancestor_sources)
                       ~construction_checkpoint
                       ~services
                       ~revision
                       ~prepared
                       ~code
                       ~authority
                       ~existing_history
                       ~sw
                       ~env
                       ~inference_context
                       ~inference_identity
                       ~bind_inference_identity
                       ~on_inference_attempt
                       ~on_inference_completion
                       ~on_inference_observation
                       ~paths
                       ~storage_paths
                       ~session_id
                       ~history_namespace
                       ~next_history_sequence)
            in
            let%map runtime =
              match source with
              | `Artifact _ -> Ok runtime
              | `Generated _ | `Authored _ ->
                Agent_session.Runtime_builder.with_source_lease
                  runtime
                  ~source_lease:(Agent_session.Prompt_source_lease.borrow source_lease)
                |> Result.map_error ~f:source_attachment_error
            in
            let original_close = runtime.close in
            let close =
              Agent_session.Runtime_builder.Close.reported (fun () ->
                let retired =
                  Runtime_close_observation.capture (fun () ->
                    Agent_session.Session_actor.Descendant_host.Binding.close binding)
                in
                Runtime_close_observation.continue retired ~f:(fun () ->
                  Agent_session.Runtime_builder.Close.run_reported original_close))
            in
            handed_off := true;
            { runtime with close; ancestor_capabilities = Some ancestor_capabilities })
      in
      match record.admission.lifetime with
      | Owned | Invocation_owned _ | Independent _ ->
        let prepare_eligibility ?retained_sources ~check () =
          match record.admission.lifetime with
          | Owned | Invocation_owned _ -> Ok None
          | Independent _ ->
            let%bind eligibility =
              prepare_independent_eligibility
                ?retained_sources
                ?construction_checkpoint
                t
                ~parent
                ~check_request:check
            in
            let%map () = recheck_independent_eligibility t eligibility in
            Some eligibility
        in
        let check_eligibility =
          Option.value_map ~default:(Ok ()) ~f:check_independent_eligibility_current
        in
        let cleanup = Native_parent_cleanup.create ~owner:parent.runtime in
        let driver = Delegated_runtime.Cleanup.create () in
        let%bind () =
          register_delegated_cleanup
            driver
            (Shared_tracking_cleanup.Resource.Owned { driver; parent = cleanup })
        in
        let with_resources f =
          Runtime_result_observation.bind
            (Runtime_result_observation.raw (fun () ->
               let%bind source =
                 Result.of_option
                   source_consumer
                   ~error:
                     (unavailable
                        Invalid_state
                        "native resource origin requires its actual admitted Source")
               in
               let%bind source_guard =
                 Runtime_owner.Native_consumer.source ~owner:source_target.runtime source
               in
               let check () =
                 Runtime_owner.Native_consumer.check_owner
                   source_guard
                   ~owner:source_target.runtime
               in
               let%bind _ = prepare_eligibility ~check () in
               native_resource_origin
                 t
                 ~target:source_target
                 ~consumer:source_guard
                 ~reference))
            ~f:(fun origin ->
              Native_parent_cleanup.begin_original cleanup;
              let outcome =
                with_parent_native_origin_source_resources_observed
                  t
                  parent.runtime
                  ~origin
                  ~physical_target:source_target
                  ~consumer
                  ~capture_release:(Native_parent_cleanup.capture_release cleanup)
                  ~f:(fun ~check ~custody ~source resources ->
                    Runtime_result_observation.bind
                      (Runtime_result_observation.raw (fun () ->
                         let%bind () = check () in
                         prepare_eligibility
                           ?retained_sources:
                             resources.Agent_session.Runtime_builder.ancestor_sources
                           ~check
                           ()))
                      ~f:(fun eligibility ->
                        let check () =
                          let%bind () = check () in
                          check_eligibility eligibility
                        in
                        f (resources, check, custody, source)))
              in
              Native_parent_cleanup.record cleanup outcome;
              Runtime_owner.Native_borrow_outcome.observation outcome)
        in
        Delegated_runtime.prepare_resources_reported
          ~cleanup:driver
          ~with_resources
          ~sw:t.sw
          ~on_revoked
          ~build:(fun ~sw (parent_resources, check, custody, source) ->
            let%bind current_view, ancestor_capabilities, ancestor_sources =
              native_parent_views
                t
                parent_resources
                ~provider:(Source_target.of_entry parent)
                ~source
                ~custody
                ~parent_id:record.key.parent_session_id
            in
            let%bind current = current_view () in
            let%bind () = check () in
            let native = parent_resources.Agent_session.Runtime_builder.native in
            let managed = parent_resources.managed in
            let managed_current () =
              match managed with
              | Some managed -> Chat_response.Managed_tool_registry.capabilities managed
              | None -> current
            in
            build
              ~sw
              ~native
              ~current
              ~managed
              ~managed_current
              ~ancestor_capabilities
              ~ancestor_sources
              ~source_lease:parent_resources.source_lease)
    in
    let%map runtime =
      match source with
      | Captured_delegation captured ->
        (match
           Option.map prepared_source ~f:Agent_session.Runtime_builder.Source.selection
         with
         | Some (Captured actual) when phys_equal captured actual ->
           (match
              Agent_session.Recurrence_child_origin.source_kind
                (Agent_session.Captured_recurrence_source.origin actual)
            with
            | Authored_tool _ ->
              prepare_delegated
                ~captured:(Some actual)
                (Agent_session.Prompt_revision.artifact
                   (Agent_session.Captured_recurrence_source.revision actual))
            | Artifact ->
              prepare_delegated
                ~captured:(Some actual)
                (Agent_session.Prompt_revision.artifact
                   (Agent_session.Captured_recurrence_source.revision actual)))
         | Some _ | None ->
           Error
             (unavailable
                Invalid_state
                "captured recurrence runtime awaits occurrence Run admission"))
      | Authored revision ->
        let construct_root sw =
          let%bind binding = install_descendant_binding sw None in
          let handed_off = ref false in
          Exn.protect
            ~finally:(fun () ->
              if not !handed_off
              then Agent_session.Session_actor.Descendant_host.Binding.close binding)
            ~f:(fun () ->
              let%map runtime =
                build_root
                  sw
                  ~revision
                  ~captured:None
                  ~binding
                  ~ancestor_capabilities:None
                  ~ancestor_sources:None
              in
              let original_close = runtime.close in
              let close =
                Agent_session.Runtime_builder.Close.reported (fun () ->
                  let retired =
                    Runtime_close_observation.capture (fun () ->
                      Agent_session.Session_actor.Descendant_host.Binding.close binding)
                  in
                  Runtime_close_observation.continue retired ~f:(fun () ->
                    Agent_session.Runtime_builder.Close.run_reported original_close))
              in
              handed_off := true;
              { runtime with close })
        in
        prepare_extension_runtime_scope t construct_root
      | Generated_artifact { artifact; _ } -> prepare_delegated ~captured:None artifact
    in
    runtime, shell_state
  in
  match prepare () with
  | Ok (runtime, shell_state) ->
    let cleanup =
      match !shared_cleanup with
      | Some cleanup -> cleanup
      | None ->
        Shared_tracking_cleanup.create
          ~tracking
          ~resource:(Shared_tracking_cleanup.Resource.Ordinary runtime)
    in
    let runtime = tracked_runtime ~cleanup runtime in
    let original_close = runtime.close in
    let binding = !descendant_binding in
    let close =
      Agent_session.Runtime_builder.Close.reported (fun () ->
        let retired =
          Runtime_close_observation.capture (fun () ->
            Option.iter
              binding
              ~f:Agent_session.Session_actor.Descendant_host.Binding.close)
        in
        Runtime_close_observation.continue retired ~f:(fun () ->
          Agent_session.Runtime_builder.Close.run_reported original_close))
    in
    Ok ({ runtime with close }, shell_state)
  | Error _ as failure ->
    retire_descendant_binding ();
    finish_failed_preparation ();
    failure
  | exception exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    retire_descendant_binding ();
    finish_failed_preparation ();
    Exn.raise_with_original_backtrace exn backtrace
;;

let prepare_runtime
      ?source_consumer
      ?resource_consumer
      ?policy_restoration
      ?policy_build
      ?native_promotion
      ?prepared_source
      ?construction_checkpoint
      ~source_target
      ~native_routing
      t
      handle
      revision
      profile
      state
      ~next_history_sequence
      ~existing_history
      ~existing_moderator_snapshot
      ~actor_ref
      ~pending_schedule_operations
      ~pending_jobs
      ~initialization_scope
      ~initialization_jobs
      ~run_preparation
  =
  let open Result.Let_syntax in
  match native_promotion with
  | Some promotion ->
    let%bind source =
      Result.of_option
        prepared_source
        ~error:
          (unavailable
             Invalid_state
             "native promotion requires its actual selected source")
    in
    let check () =
      Option.value_map construction_checkpoint ~default:(Ok ()) ~f:(fun f -> f ())
    in
    prepare_runtime_from_native
      ?policy_restoration
      ~source_target
      ~native_routing
      ~promotion
      ~source
      ~construction_checkpoint:check
      t
      handle
      profile
      state
      ~next_history_sequence
      ~existing_history
      ~existing_moderator_snapshot
      ~actor_ref
      ~pending_schedule_operations
      ~pending_jobs
      ~initialization_scope
      ~initialization_jobs
      ~run_preparation
  | None ->
    let%bind paths = runtime_paths t handle revision state in
    prepare_runtime_at_paths
      ?source_consumer
      ?resource_consumer
      ~source_target
      ~native_routing
      ?policy_restoration
      ?policy_build
      ?prepared_source
      ?construction_checkpoint
      t
      paths
      paths
      revision
      profile
      ~handle
      state
      ~next_history_sequence
      ~existing_history
      ~existing_moderator_snapshot
      ~actor_ref
      ~pending_schedule_operations
      ~pending_jobs
      ~initialization_scope
      ~initialization_jobs
      ~run_preparation
;;

let persist_metadata t handle state =
  Agent_store.Session_store.write_metadata
    ~entry:(index_entry state)
    t.store
    handle
    (metadata state)
;;

let create_journal t handle session_id =
  let open Result.Let_syntax in
  let%bind journal =
    Agent_store.Journal.create
      ~env:t.env
      ~directory:(Agent_store.Session_store.Handle.journal_directory handle)
      ~max_payload_length:t.limits.max_journal_payload
      ~max_segment_bytes:t.limits.max_segment_bytes
      ~max_segment_frames:t.limits.max_segment_frames
  in
  let%map writer =
    Agent_store.Commit_writer.create
      ~sw:t.sw
      ~journal
      ~session_id
      ~next_transaction_sequence:1L
      ~previous_transaction_hash:None
      ~queue_capacity:t.limits.commit_queue_capacity
  in
  journal, writer
;;

let mark_command_accepted t encoded transaction_sequence =
  let open Result.Let_syntax in
  let result =
    let%bind audit = Agent_store.Idempotency_store.Command_audit.decode encoded in
    Agent_store.Idempotency_store.mark_accepted
      t.idempotency_store
      ~key:audit.key
      ~request_digest:audit.request_digest
      ~transaction_sequence
    |> Result.map ~f:(fun _ -> ())
  in
  ignore (result : (unit, Agent_store.Store_error.t) result)
;;

let workspace_lease_mode = function
  | Agent_session.Workspace_definition.Read_only | Shared_write ->
    Some Agent_session.Workspace_lease.Shared
  | Exclusive -> Some Exclusive
;;

let quota_overflow = function
  | Agent_session.Workspace_definition.Reject -> Agent_session.Quota_manager.Reject
  | Queue -> Queue
;;

let capacity_for_state t (state : Agent_session.Session_state.t) =
  let open Result.Let_syntax in
  match state.Agent_session.Session_state.spec.quota_key with
  | None -> Ok None
  | Some quota_key ->
    let%bind principal_id =
      state.identity.creating_principal
      |> Result.of_option
           ~error:(unavailable Invalid_state "durable session has no creating principal")
    in
    let%bind definition_id =
      state.spec.workspace_instance.definition_id
      |> Result.of_option
           ~error:
             (unavailable Invalid_state "durable session has no workspace definition")
    in
    let%bind workspace =
      Catalogs.find_workspace t.catalogs definition_id
      |> Result.of_option
           ~error:(unavailable Workspace_not_found "workspace definition is unavailable")
    in
    let prompt_limit =
      Agent_session.Workspace_definition.prompt_limit workspace quota_key.prompt_id
    in
    let limit =
      Option.value_map prompt_limit ~default:Int.max_value ~f:(fun value ->
        value.max_root_agents)
    in
    let overflow =
      Option.value_map
        prompt_limit
        ~default:Agent_session.Quota_manager.Reject
        ~f:(fun value -> quota_overflow value.overflow)
    in
    Ok
      (Some
         (Session_capacity.create
            ~manager:t.quota_manager
            ~session_id:state.identity.session_id
            ~principal_id
            ~quota_key
            ~prompt_limit:limit
            ~configured_overflow:overflow
            ~workspace_lease_mode:(workspace_lease_mode workspace.access)))
;;

let event_stops_session (event : Agent_protocol.Event.Durable.t) =
  match Agent_protocol.Event.Durable.Payload.of_json ~kind:event.kind event.payload with
  | Ok (Session_state_changed { observed_state = Stopped; _ }) -> true
  | Ok _ | Error _ -> false
;;

let release_stopped_capacity capacity events =
  if List.exists events ~f:event_stops_session
  then Option.iter capacity ~f:Session_capacity.release
;;

let unload_stopped_runtime t runtime_owner state events =
  let stop_requested =
    List.exists events ~f:(fun (event : Agent_protocol.Event.Durable.t) ->
      match
        Agent_protocol.Event.Durable.Payload.of_json ~kind:event.kind event.payload
      with
      | Ok (Session_state_changed { desired_state = Stopped; _ }) -> true
      | Ok _ | Error _ -> false)
  in
  match
    state.Agent_session.Session_state.lifecycle.desired, stop_requested, !runtime_owner
  with
  | Stopped, true, Some runtime ->
    (* Never enter another owner synchronously from the actor's commit callback.
       A parent's foreground cleanup must not delay cancellation of descendants,
       but its runtime must remain alive until that foreground operation ends. *)
    let cleanup =
      match state.lifecycle.observed with
      | Stopped -> Runtime_owner.unload_and_wait
      | _ -> Runtime_owner.prepare_dependency_stop
    in
    Eio.Fiber.fork ~sw:t.sw (fun () ->
      ignore (cleanup runtime : (unit, Agent_protocol.Error.t) result))
  | Running, _, _ | Stopped, false, _ | Stopped, true, None -> ()
;;

let validate_recovery_archives t handle state =
  List.fold_result
    state.Agent_session.Session_state.conversation.compaction_archives
    ~init:()
    ~f:(fun () reference ->
      Agent_session.Compaction_archive.read
        ~env:t.env
        ~handle
        ~max_payload_length:t.limits.snapshot_payload_limit
        reference
      |> Result.map ~f:ignore
      |> Result.map_error ~f:(fun error ->
        Agent_store.Store_error.Corrupt error.Agent_protocol.Error.message))
;;

let validate_recovery_state t handle = function
  | None ->
    Error (Agent_store.Store_error.Corrupt "durable session has no valid snapshot")
  | Some restored ->
    let open Result.Let_syntax in
    let%bind () = Agent_session.Session_persistence.validate restored in
    validate_recovery_archives
      t
      handle
      (Agent_session.Session_persistence.Restored.state restored)
;;

let validate_recovery_document t handle document =
  let open Result.Let_syntax in
  let%bind () =
    Agent_session.Session_recovery_cpu.validate_native t.recovery_cpu document
  in
  match document with
  | None ->
    Error (Agent_store.Store_error.Corrupt "durable session has no valid snapshot")
  | Some document ->
    validate_recovery_archives
      t
      handle
      (Agent_session.Session_state_document.value document)
;;

let restore_recovery_document t snapshot =
  Agent_session.Session_recovery_cpu.restore t.recovery_cpu snapshot
;;

let apply_recovery_document t state transaction =
  Agent_session.Session_recovery_cpu.apply t.recovery_cpu state transaction
;;

let equivalent_recovery_documents t left right =
  Agent_session.Session_recovery_cpu.equivalent t.recovery_cpu left right
;;

let restore_recovery_state t snapshot =
  Agent_session.Session_persistence.restore_snapshot ~limits:t.document_limits snapshot
  |> Result.map ~f:Option.some
;;

let apply_recovery_transaction t state transaction =
  match state with
  | None -> Error (Agent_store.Store_error.Corrupt "journal replay has no snapshot state")
  | Some state ->
    Agent_session.Session_persistence.apply_transaction
      ~limits:t.document_limits
      state
      transaction
    |> Result.map ~f:Option.some
;;

let create_retention_preflight t handle journal =
  Agent_store.Recovery.Retention_preflight.create
    ~restoration_budget:Agent_store.Recovery.Retention_preflight.Budget.default
    ~env:t.env
    ~journal
    ~snapshot_directory:(Agent_store.Session_store.Handle.snapshot_directory handle)
    ~max_snapshot_payload_length:t.limits.snapshot_payload_limit
    ~session_id:(Agent_store.Session_store.Handle.session_id handle)
    ~initial:None
    ~restore_snapshot:(restore_recovery_document t)
    ~apply:(apply_recovery_document t)
    ~equivalent:(equivalent_recovery_documents t)
    ~validate_transaction:
      (Agent_session.Session_persistence.validate_transaction
         ~limits:t.journal_document_limits)
    ~validate:(validate_recovery_document t handle)
;;

let seed_recovery t =
  Session_seed_recovery.create
    ~env:t.env
    ~store:t.store
    ~registry:t.registry
    ~idempotency_store:t.idempotency_store
    ~journal_document_limits:t.journal_document_limits
    ~storage_limits:
      { max_journal_payload = t.limits.max_journal_payload
      ; max_segment_bytes = t.limits.max_segment_bytes
      ; max_segment_frames = t.limits.max_segment_frames
      ; snapshot_payload_limit = t.limits.snapshot_payload_limit
      }
    ~max_work_steps:(Document_schema.Limits.max_nodes t.document_limits)
;;

let with_seed_work = Session_seed_recovery.with_work

let require_seed_success t handle =
  Session_seed_recovery.require_success (seed_recovery t) handle
;;

let require_maintenance_writer writer =
  if Agent_store.Commit_writer.is_available writer
  then Ok ()
  else
    Error
      (Agent_store.Store_error.Corrupt
         "cache maintenance requires an available commit writer")
;;

let prune_snapshot t handle journal writer persistence =
  let open Result.Let_syntax in
  let%bind () = require_maintenance_writer writer in
  (* The first audited Created is the Pending seed's recovery authority. Neither
     cache maintenance nor closure may seal it away before durable Success. *)
  let%bind () =
    require_seed_success t handle
    |> Result.map_error ~f:(fun failure ->
      Agent_store.Store_error.Corrupt failure.message)
  in
  let directory = Agent_store.Session_store.Handle.snapshot_directory handle in
  let%bind () =
    match Agent_session.Session_persistence.retention_preflight persistence with
    | Some preflight -> Agent_store.Recovery.Retention_preflight.check preflight
    | None ->
      Agent_store.Recovery.Retention_preflight.check
        (create_retention_preflight t handle journal)
  in
  let%bind () = Agent_store.Journal.validate_seal_checkpoint journal in
  let%bind pruned =
    Agent_store.Snapshot.prune_older_with_floor
      ~env:t.env
      ~directory
      ~keep:2
      ~max_payload_length:t.limits.snapshot_payload_limit
  in
  let transaction_sequence = Agent_store.Snapshot.Pruned.retention_floor pruned in
  let%bind _ =
    Agent_store.Journal.prune_before_transaction journal ~transaction_sequence
  in
  Agent_store.Journal.seal_checkpoint journal
;;

module Loaded_retention = struct
  type factory = t

  type t =
    { factory : factory
    ; recovery_owner : Session_recovery_owner.t
    ; actor : Agent_session.Session_actor.t
    ; runtime : Runtime_owner.t
    ; handle : Agent_store.Session_store.Handle.t
    ; journal : Agent_store.Journal.t
    ; writer : Agent_store.Commit_writer.t
    ; persistence : Agent_session.Session_persistence.t
    ; preflight : Agent_store.Recovery.Retention_preflight.t
    }

  type basis =
    { state : Agent_session.Session_state.t
    ; restored : Agent_session.Session_persistence.Restored.t
    ; transaction_hash : string option
    }

  let create factory ~recovery_owner ~actor ~runtime ~handle ~journal ~writer ~persistence
    =
    match Agent_session.Session_persistence.retention_preflight persistence with
    | None ->
      Error
        (Agent_protocol.Error.create
           Invalid_state
           ~message:"loaded retention requires its persistence-owned preflight"
           ~retryable:false
           ())
    | Some preflight ->
      Ok
        { factory
        ; recovery_owner
        ; actor
        ; runtime
        ; handle
        ; journal
        ; writer
        ; persistence
        ; preflight
        }
  ;;

  let with_current t ~f =
    (* These brief requests exclude live scopes and competing lifecycle work.
       Neither reservation nor Actor mailbox is held during speculative replay. *)
    Agent_session.Session_actor.with_quiescent_state t.actor ~f:(fun state ->
      let result =
        Session_registry.with_loaded_retention
          t.factory.registry
          ~actor:t.actor
          ~runtime:t.runtime
          ~handle:t.handle
          (fun () ->
             if
               (not (Session_recovery_owner.is_closing t.recovery_owner))
               && Session_recovery_owner.owns_actor t.recovery_owner t.actor
               && Agent_store.Commit_writer.is_available t.writer
             then f state
             else Ok None)
      in
      (* Never wait on a lifecycle holder which may itself await this Actor. *)
      match result with
      | Error error when Agent_protocol.Error.equal_code error.code Conflict -> Ok None
      | Error error -> Error error
      | Ok None -> Ok None
      | Ok (Some result) -> result)
    |> Result.map ~f:Option.join
  ;;

  let check_metadata_and_seed t =
    let open Result.Let_syntax in
    let%bind _ =
      Agent_store.Session_store.Handle.metadata_checked t.handle
      |> Result.map_error ~f:protocol_of_store
    in
    require_seed_success t.factory t.handle
    |> Result.map_error ~f:(fun failure ->
      Agent_store.Store_error.Corrupt failure.message)
    |> Result.map_error ~f:protocol_of_store
  ;;

  let capture t =
    with_current t ~f:(fun state ->
      let open Result.Let_syntax in
      let%map () = check_metadata_and_seed t in
      Some
        { state
        ; restored = Agent_session.Session_persistence.restored t.persistence
        ; transaction_hash =
            Agent_session.Session_persistence.transaction_hash t.persistence
        })
  ;;

  let warm t = Agent_store.Recovery.Retention_preflight.check t.preflight

  let finish t basis warmed =
    with_current t ~f:(fun state ->
      if
        not
          (phys_equal state basis.state
           && phys_equal
                (Agent_session.Session_persistence.restored t.persistence)
                basis.restored
           && Option.equal
                String.equal
                (Agent_session.Session_persistence.transaction_hash t.persistence)
                basis.transaction_hash)
      then Ok None
      else
        let open Result.Let_syntax in
        let%bind () = check_metadata_and_seed t in
        let%bind () = warmed |> Result.map_error ~f:protocol_of_store in
        (* Warming is read-only and non-atomic. Only this fresh, excluded full
           check and the original prune sequence authorize physical changes. *)
        let%map () =
          prune_snapshot t.factory t.handle t.journal t.writer t.persistence
          |> Result.map_error ~f:protocol_of_store
        in
        Some Session_retention.Completed)
    |> Result.map ~f:(Option.value ~default:Session_retention.Deferred)
  ;;

  let attempt t =
    (* Join every admitted Actor request and CPU worker before this retained
       resource owner's protected attempt can end, including on cancellation. *)
    Eio.Cancel.protect (fun () ->
      let open Result.Let_syntax in
      let%bind basis = capture t in
      match basis with
      | None -> Ok Session_retention.Deferred
      | Some basis -> finish t basis (warm t))
  ;;
end

let bind_retention
      t
      retention
      handle
      journal
      writer
      persistence
      actor
      runtime
      ~recovery_owner
  =
  let open Result.Let_syntax in
  let%map loaded =
    Loaded_retention.create
      t
      ~recovery_owner
      ~actor
      ~runtime
      ~handle
      ~journal
      ~writer
      ~persistence
  in
  Session_retention.bind_exn
    retention
    ~sw:t.sw
    ~clock:(Eio.Stdenv.mono_clock t.env)
    ~attempt:(fun () -> Loaded_retention.attempt loaded)
;;

let actor_services
      t
      handle
      journal
      persistence
      durable_events
      capacity
      runtime_owner
      ~retention
      ~creating_principal
  =
  let open Result.Let_syntax in
  let%bind result_blobs =
    Agent_store.Blob_store.with_max_upload_bytes
      t.blob_store
      ~max_upload_bytes:(Int64.of_int t.limits.job_result_max_bytes)
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind goal_descendant_profile = goal_descendant_profile t in
  let principal =
    Option.value_or_thunk creating_principal ~default:Agent_protocol.Id.Principal.create
  in
  let%map job_results =
    Agent_store.Job_result_store.Publisher.create
      ~env:t.env
      ~blobs:result_blobs
      ~sw:t.sw
      ~session:handle
      ~principal
      ~inline_bytes:t.limits.job_result_inline_bytes
      ~max_bytes:t.limits.job_result_max_bytes
  in
  let last_snapshot_sequence = ref 0L in
  let last_snapshot_at = ref (Eio.Time.now (Eio.Stdenv.clock t.env)) in
  let snapshot_due state =
    let events_due =
      Int64.(
        state.Agent_session.Session_state.counters.event_sequence
        - !last_snapshot_sequence
        >= of_int t.limits.snapshot_every_events)
    in
    let elapsed_ms =
      (Eio.Time.now (Eio.Stdenv.clock t.env) -. !last_snapshot_at) *. 1000.
    in
    events_due || Float.(elapsed_ms >= of_int t.limits.snapshot_every_ms)
  in
  let install_snapshot state =
    match
      Agent_session.Session_persistence.install_snapshot
        persistence
        ~env:t.env
        ~handle
        ~max_payload_length:t.limits.snapshot_payload_limit
        ~transaction_hash:(Agent_session.Session_persistence.transaction_hash persistence)
        state
    with
    | Error _ -> ()
    | Ok _ ->
      Session_retention.request retention;
      last_snapshot_sequence := state.counters.event_sequence;
      last_snapshot_at := Eio.Time.now (Eio.Stdenv.clock t.env)
  in
  Agent_session.Session_actor.
    { now = (fun () -> now t)
    ; monotonic_now = (fun () -> Eio.Time.Mono.now (Eio.Stdenv.mono_clock t.env))
    ; job_results = Some job_results
    ; subscription_limits = t.limits.subscriptions
    ; schedule_limits = t.limits.schedules
    ; notification_limits = t.limits.notifications
    ; ingress_limits = t.limits.ingress
    ; goal_descendant_profile
    ; create_attachment_id = Agent_protocol.Id.Attachment.create
    ; create_reclaim_token =
        (fun () ->
          let bytes = Cstruct.create 32 in
          Eio.Flow.read_exact (Eio.Stdenv.secure_random t.env) bytes;
          Cstruct.to_string bytes
          |> Base64.encode_exn ~pad:false ~alphabet:Base64.uri_safe_alphabet)
    ; state_committed =
        (fun state events ->
          Agent_session.Durable_event_log.append
            ~documents:
              (Agent_session.Session_persistence.take_replay_documents persistence)
            durable_events
            events
          |> Result.map_error ~f:(fun error -> error.Agent_protocol.Error.message)
          |> Result.ok_or_failwith;
          release_stopped_capacity capacity events;
          unload_stopped_runtime t runtime_owner state events;
          ignore
            (persist_metadata t handle state : (unit, Agent_store.Store_error.t) result);
          if snapshot_due state then install_snapshot state;
          Recovery_asset_submission.committed
            t.recovery_asset_submissions
            ~handle
            state
            events)
    }
;;

let history_source t actor session_id =
  Agent_session.History_id_source.create
    ~namespace:(Agent_protocol.Id.Session.to_string session_id)
    ~block_size:t.limits.history_block_size
    ~reserve:(fun ~count ->
      Agent_session.Session_actor.reserve_history_block actor ~count)
;;

let prepared_schedules initial operations =
  List.fold operations ~init:initial ~f:(fun schedules -> function
    | Add schedule -> schedule :: schedules
    | Cancel id ->
      List.map schedules ~f:(fun schedule ->
        if Agent_protocol.Id.Schedule.compare schedule.Agent_protocol.Schedule.id id = 0
        then { schedule with status = Cancelled }
        else schedule))
;;

let prepared_state state runtime shell schedules jobs ~fresh_history =
  let conversation = state.Agent_session.Session_state.conversation in
  { state with
    conversation =
      { conversation with
        canonical_history =
          Agent_session.History_codec.all_to_protocol
            ~previous:(if fresh_history then [] else conversation.canonical_history)
            runtime.Agent_session.Runtime_builder.initial_history
      ; initial_prompt_entry_count =
          (if fresh_history
           then runtime.initial_prompt_entry_count
           else conversation.initial_prompt_entry_count)
      ; next_history_sequence = Int64.of_int runtime.reserved_history_through
      ; reserved_history_through = Int64.of_int runtime.reserved_history_through
      }
  ; moderator = runtime.moderator_snapshot ()
  ; shell = !shell
  ; schedules = prepared_schedules state.schedules !schedules
  ; jobs = state.jobs @ !jobs
  }
;;

let preparation_sequence t state =
  let conversation = state.Agent_session.Session_state.conversation in
  let next =
    Int64.max conversation.next_history_sequence conversation.reserved_history_through
  in
  let maximum = Int.max_value - t.limits.moderator_reservation_size in
  if Int64.(next > of_int maximum)
  then Error (unavailable Invalid_state "history sequence space is exhausted")
  else Ok (Int64.to_int_exn next)
;;

let prepare_administration t entry ~previous state ~fresh_history =
  let open Result.Let_syntax in
  let%bind () =
    Agent_session.Session_state.validate_administration_candidate state ~previous
  in
  let%bind handle =
    entry.Session_registry.store_handle
    |> Result.of_option
         ~error:(unavailable Invalid_state "session has no administration store")
  in
  let%bind revision = lookup_state_source t state in
  let%bind () = check_source_for_execution t state revision in
  let%bind _profile = restore_state_profile t state in
  let%bind () =
    Agent_session.Workspace_resolver.verify_available
      ~env:t.env
      state.spec.workspace_instance
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind () =
    match revision with
    | Captured_delegation _ ->
      Error
        (unavailable
           Invalid_state
           "captured recurrence cannot be administratively initialized")
    | Generated_artifact _ -> Ok ()
    | Authored revision ->
      let%bind paths = runtime_paths t handle (Authored revision) state in
      let prompt_elements = Agent_session.Prompt_revision.elements revision in
      let diagnostics values =
        unavailable
          Invalid_request
          (List.map values ~f:Chat_response.Agent_runtime.diagnostic_to_string
           |> String.concat ~sep:"\n")
      in
      let%bind host =
        Chat_response.Agent_runtime.host
          ~env:t.env
          ~workspace:paths.workspace
          ~tool_dir:paths.tool_dir
          ~prompt_dir:paths.prompt_dir
          ~session_dir:paths.session_dir
          ~cache_dir:paths.cache_dir
          ~home:paths.home
          ~session_id:(Agent_protocol.Id.Session.to_string state.identity.session_id)
          ~prompt_elements
        |> Result.map_error ~f:diagnostics
      in
      Chat_response.Agent_runtime.validate_tool_paths host ~prompt_elements
      |> Result.map_error ~f:diagnostics
  in
  let%bind current =
    match Inference.Selection.view state.spec.inference_target with
    | Captured target -> Ok target
    | Unresolved ->
      Error
        (unavailable
           Migration_required
           "administration requires explicit inference migration")
  in
  let%bind proposed =
    match revision with
    | Authored revision ->
      t.inference_policy.recapture_inference_target
        ~current
        ~prompt_revision_id:state.spec.prompt_revision_id
        ~config:
          (Chat_response.Config.of_elements
             (Agent_session.Prompt_revision.elements revision))
      |> Result.map_error ~f:(fun error ->
        unavailable
          Invalid_state
          (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
    | Captured_delegation _ ->
      Error
        (unavailable
           Invalid_state
           "captured recurrence cannot be administratively initialized")
    | Generated_artifact _ -> Ok current
  in
  let%bind () =
    t.inference_policy.approve_inference_target_change ~current ~proposed
    |> Result.map_error ~f:(fun error ->
      unavailable
        Permission_denied
        (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
  in
  let%bind history =
    if fresh_history
    then Ok []
    else Agent_session.History_codec.all_of_protocol state.conversation.canonical_history
  in
  let%bind () =
    let compatible =
      Result.bind
        (t.inference_policy.resolve_inference_context proposed)
        ~f:(fun context -> Inference_runtime.Context.preflight_history context history)
    in
    Result.map_error compatible ~f:(fun error ->
      unavailable
        Invalid_request
        (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
  in
  let%bind inference_target =
    Inference.Selection.change
      state.spec.inference_target
      ~target:proposed
      ~limits:t.document_limits
    |> Result.map_error ~f:(fun error ->
      unavailable
        Invalid_request
        (Sexp.to_string_hum (Inference.Request.Error.sexp_of_t error)))
  in
  let candidate =
    { state with
      spec = { state.spec with inference_target }
    ; runtime_initialization = Pending { fresh_history }
    }
  in
  let%map () =
    Agent_session.Session_state.validate_administration_candidate candidate ~previous
  in
  candidate
;;

let checkpoint_entry t handle journal writer persistence actor =
  (* A released failed startup is disposal-only. Do not dispatch Checkpoint or
     enter its callback, even if an unexpected backend availability change occurs.
     The actual unavailable writer keeps its existing Store diagnostic. *)
  if Agent_session.Session_actor.is_startup_disposal_only actor
  then (
    match require_maintenance_writer writer with
    | Error error -> Error (protocol_of_store error)
    | Ok () ->
      Error
        (unavailable
           Conflict
           "failed startup has released execution custody for disposal only"))
  else
    Agent_session.Session_actor.checkpoint actor ~persist:(fun state ->
      let open Result.Let_syntax in
      let%bind () =
        require_maintenance_writer writer |> Result.map_error ~f:protocol_of_store
      in
      let%bind _ =
        Agent_session.Session_persistence.install_snapshot
          persistence
          ~env:t.env
          ~handle
          ~max_payload_length:t.limits.snapshot_payload_limit
          ~transaction_hash:
            (Agent_session.Session_persistence.transaction_hash persistence)
          state
        |> Result.map_error ~f:protocol_of_store
      in
      prune_snapshot t handle journal writer persistence
      |> Result.map_error ~f:protocol_of_store)
;;

let close_unretained_handle_after_failure t handle =
  (* Outer failure cleanup cannot release a Handle retained by the actual failed
     Entry or recovery owner. A failed custody check also preserves that Handle;
     cleanup must never replace the caller's already selected primary failure. *)
  try
    Eio.Cancel.protect (fun () ->
      if not (Session_registry.retains_cleanup_handle t.registry handle)
      then
        ignore
          (Agent_store.Session_store.close_session t.store handle
           : (unit, Agent_store.Store_error.t) result))
  with
  | _ -> ()
;;

let refresh_runtime_construction construction =
  let module A = Agent_session.Session_actor in
  let module C = A.Runtime_construction in
  let open Result.Let_syntax in
  let%bind () = C.refresh construction in
  let%bind () = C.check_policy construction in
  let%bind () = C.check_timing construction in
  let%bind () = C.check_authority construction in
  C.check_basis construction
;;

let ordinary_runtime_construction = function
  | Runtime_owner.Construction_result.Built runtime -> Ok runtime
  | Callback_completed _ ->
    Error (unavailable Invalid_state "Goal control reached ordinary runtime construction")
;;

(* Record the original End control invocation before the constructor adapter
   can preserve its primary and suppress a secondary cleanup result. This is
   observation only: neither this helper nor recovery replays End. *)
let end_initialization_with_cleanup boundary actor scope =
  let outcome =
    try Ok (Agent_session.Session_actor.end_initialization actor ~scope) with
    | exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ())
  in
  Option.iter boundary ~f:(fun boundary ->
    Initialization_capture_data.record_original_end boundary outcome);
  match outcome with
  | Ok result -> result
  | Error (exn, trace) -> Exn.raise_with_original_backtrace exn trace
;;

let build_runtime_for_actor_cold
      ~initialization_cleanup
      ?source_consumer
      ?resource_consumer
      ?policy_build
      ?native_promotion
      ?run_preparation
      ?original_actor
      ?deferred
      ~source_target
      ~native_routing
      t
      handle
      actor
  =
  let open Result.Let_syntax in
  let check_deferred () =
    Option.value_map deferred ~default:(Ok ()) ~f:(fun (_, construction) ->
      refresh_runtime_construction construction)
  in
  let%bind () = check_deferred () in
  let%bind () =
    match deferred with
    | None -> Agent_session.Session_actor.check_runtime_admission actor
    | Some (_, construction) ->
      Agent_session.Session_actor.check_runtime_construction_admission actor ~construction
  in
  let%bind state = Agent_session.Session_actor.state actor in
  let%bind revision =
    match deferred with
    | None -> restore_state_source t state
    | Some (source, _) ->
      let%bind () = Agent_session.Runtime_builder.Source.validate_target source state in
      selected_runtime_source t source
  in
  let%bind () =
    match deferred with
    | None -> check_source_for_execution t state revision
    | Some _ -> check_deferred ()
  in
  let%bind blocked = legacy_checkpoint_activation_blocked state revision in
  let%bind () =
    match blocked with
    | None -> Ok ()
    | Some failure -> Error failure
  in
  let%bind profile = restore_state_profile t state in
  let%bind () = check_deferred () in
  let%bind reservation =
    match deferred, run_preparation with
    | Some (_, construction), _ ->
      Agent_session.Session_actor.reserve_runtime_history_block
        actor
        ~construction
        ~count:t.limits.moderator_reservation_size
    | None, None ->
      Agent_session.Session_actor.reserve_history_block
        actor
        ~count:t.limits.moderator_reservation_size
    | None, Some preparation ->
      Agent_session.Session_actor.reserve_run_history_block
        actor
        ~preparation
        ~count:t.limits.moderator_reservation_size
  in
  let%bind next_history_sequence =
    if Int64.(reservation.first_sequence > of_int Int.max_value)
    then Error (unavailable Invalid_state "history sequence space is exhausted")
    else Ok (Int64.to_int_exn reservation.first_sequence)
  in
  let%bind () = check_deferred () in
  let%bind expected = Agent_session.Session_actor.state actor in
  let%bind () = check_deferred () in
  let pending =
    match expected.runtime_initialization with
    | Ready -> None
    | Pending { fresh_history } -> Some fresh_history
  in
  let%bind existing_history =
    match pending with
    | Some true -> Ok None
    | Some false | None ->
      Agent_session.History_codec.all_of_protocol expected.conversation.canonical_history
      |> Result.map ~f:Option.some
  in
  let%bind scope =
    let open Agent_session.Session_actor.Initialization_scope in
    let purpose =
      match pending with
      | Some _ -> Purpose.Pending_initialization
      | None -> Runtime_construction
    in
    let unresolved_run =
      Option.exists expected.run_state ~f:(fun index ->
        List.exists (Agent_session.Run_state.runs index) ~f:(fun run ->
          match run.Agent_protocol.Run.lifecycle with
          | Admitted | Active | Waiting _ -> true
          | Terminal _ -> false))
    in
    match deferred with
    | Some (_, construction) ->
      (match
         Agent_session.Session_actor.Runtime_construction.initialization construction
       with
       | Scoped ->
         Agent_session.Session_actor.begin_runtime_initialization
           actor
           ~construction
           ~purpose
           ~expected
         |> Result.map ~f:Option.some
       | Installed_resume ->
         (match pending with
          | None -> Ok None
          | Some _ ->
            Error (unavailable Conflict "Pending child cannot use installed resume")))
    | None ->
      (match pending, original_actor, run_preparation with
       | None, None, None -> Ok None
       | None, _, _ when unresolved_run -> Ok None
       | _ ->
         (match run_preparation with
          | None ->
            (match original_actor with
             | None ->
               Agent_session.Session_actor.begin_initialization ~purpose actor ~expected
             | Some original_actor ->
               Agent_session.Session_actor.begin_initialization_authenticated
                 ~purpose
                 actor
                 ~actor:original_actor
                 ~expected)
          | Some preparation ->
            Agent_session.Session_actor.begin_run_initialization
              ~purpose
              actor
              ~preparation
              ~expected)
         |> Result.map ~f:Option.some)
  in
  let initialization_scope = ref scope in
  let initialization_boundary = ref None in
  let constructor_preparation =
    match deferred with
    | None -> Constructor_owner.Ordinary (ref run_preparation)
    | Some (_, construction) ->
      (match
         Agent_session.Session_actor.Runtime_construction.initialization construction
       with
       | Scoped -> Admitted (ref (Some construction))
       | Installed_resume ->
         Installed_resume
           { construction = ref (Some construction)
           ; preparation =
               ref
                 (Agent_session.Session_actor.Runtime_construction.initial_preparation
                    construction)
           })
  in
  let initialization_jobs = ref [] in
  let actor_ref = ref (Some actor) in
  let schedules = ref [] in
  let jobs = ref [] in
  let initialize () =
    let%bind () = check_deferred () in
    let%bind prepared_source =
      match native_promotion, deferred, revision with
      | None, _, _ -> Ok (Option.map deferred ~f:fst)
      | Some _, Some (source, _), _ -> Ok (Some source)
      | Some _, None, Authored revision ->
        Agent_session.Runtime_builder.Source.prepare
          revision
          ~script_preparation:t.script_preparation
          ~invocation:
            (Agent_session.Runtime_script_preparation.Invocation.of_root
               expected.spec.root_invocation)
          ~env:t.env
          ~checkpoint:Eio.Fiber.check
        |> Result.map ~f:Option.some
      | Some _, None, (Captured_delegation _ | Generated_artifact _) ->
        Error (unavailable Conflict "native promotion needs its admitted child source")
    in
    let%bind runtime, shell =
      prepare_runtime
        ?source_consumer
        ?resource_consumer
        ~source_target
        ~native_routing
        ?policy_build
        ?native_promotion
        ?prepared_source
        ?construction_checkpoint:(Option.map deferred ~f:(fun _ -> check_deferred))
        t
        handle
        revision
        profile
        expected
        ~next_history_sequence
        ~existing_history
        ~existing_moderator_snapshot:expected.moderator
        ~actor_ref
        ~pending_schedule_operations:schedules
        ~pending_jobs:jobs
        ~initialization_scope
        ~initialization_jobs
        ~run_preparation:constructor_preparation
    in
    let runtime =
      match native_promotion, scope, runtime.moderator_manager with
      | Some _, _, _ -> runtime
      | None, Some scope, Some manager ->
        let original_close = runtime.close in
        let close_reported () =
          let exception Constructor_cleanup_failed of Agent_protocol.Error.t in
          let cleanup () =
            match
              Agent_session.Session_actor.retire_initialization_resource
                actor
                ~scope
                ~moderator_manager:manager
            with
            | Ok () | Error { code = Server_shutting_down; _ } -> ()
            | Error failure -> raise (Constructor_cleanup_failed failure)
          in
          Eio.Cancel.protect (fun () ->
            let retired = Runtime_close_observation.capture cleanup in
            let closed =
              Agent_session.Runtime_builder.Close.run_reported original_close
            in
            Runtime_close_observation.combine retired closed)
        in
        { runtime with
          close = Agent_session.Runtime_builder.Close.reported close_reported
        }
      | None, None, _ | None, Some _, None -> runtime
    in
    let finish () =
      (* A delegated runtime may already have a live driver. Keep physical
         adoption inside the same abort guard as the remaining initialization. *)
      let%bind () =
        match native_promotion with
        | Some _ -> Ok ()
        | None ->
          Option.value_map policy_build ~default:(Ok ()) ~f:(fun build ->
            Session_policy_resource.Build.physical build runtime)
      in
      let%bind () = check_deferred () in
      let%bind moderator = runtime.start_moderator () in
      let%bind completion =
        Option.value_map scope ~default:(Ok None) ~f:(fun scope ->
          Agent_session.Session_actor.initialization_goal_completion actor ~scope)
      in
      match completion with
      | Some completion ->
        let%bind () =
          match native_promotion with
          | Some promotion -> Session_policy_resource.Promotion.closed promotion
          | None ->
            Eio.Cancel.protect (fun () -> Agent_session.Runtime_builder.close runtime);
            Ok ()
        in
        Ok (Runtime_owner.Construction_result.Callback_completed completion)
      | None ->
        let%bind () = check_deferred () in
        let current_constructor = Constructor_owner.current constructor_preparation in
        let%bind () =
          flush_pending_schedules ?run_preparation:current_constructor actor !schedules
        in
        let%bind () =
          flush_pending_jobs ?run_preparation:current_constructor actor !jobs
        in
        let%bind () =
          match pending with
          | None ->
            (match scope with
             | Some scope ->
               Agent_session.Session_actor.checkpoint_runtime_construction
                 ?moderator_manager:runtime.moderator_manager
                 actor
                 ~scope
                 moderator
               |> Result.map ~f:ignore
             | None ->
               install_moderator_if_changed
                 ?run_preparation:current_constructor
                 ?moderator_manager:runtime.moderator_manager
                 actor
                 moderator)
          | Some fresh_history ->
            let candidate =
              prepared_state expected runtime shell (ref []) (ref []) ~fresh_history
            in
            let candidate = { candidate with moderator } in
            (match scope with
             | None ->
               Error (unavailable Conflict "Pending initialization has no host scope")
             | Some scope ->
               let complete () =
                 let%bind _ =
                   Agent_session.Session_actor.complete_initialization
                     ?moderator_manager:runtime.moderator_manager
                     ?installed_originals:
                       (if fresh_history
                        then runtime.initial_installed_originals
                        else None)
                     actor
                     ~scope
                     ~candidate
                 in
                 match native_promotion, prepared_source with
                 | None, _ -> Ok ()
                 | Some promotion, Some source ->
                   let%bind acknowledgement =
                     Agent_session.Session_actor.Initialization_scope.source_handoff scope
                   in
                   let%bind current = Agent_session.Session_actor.state actor in
                   let%bind native_key =
                     Session_policy_resource.Native_source_key.capture
                       ~actor
                       ~handle
                       ~source
                       ~profile
                       ~expected:current
                   in
                   let%bind key =
                     Session_policy_resource.Key.capture
                       ~actor
                       ~handle
                       ~source
                       ~profile
                       ~expected:current
                   in
                   Session_policy_resource.Promotion.advance_initialized
                     promotion
                     ~acknowledgement
                     ~native_key
                     ~key
                     ~expected:current
                 | Some _, None ->
                   Error
                     (unavailable
                        Invalid_state
                        "Init native handoff lost its actual source")
               in
               (match native_promotion with
                | None -> complete ()
                | Some _ -> Eio.Cancel.protect complete))
        in
        Ok (Runtime_owner.Construction_result.Built runtime)
    in
    match finish () with
    | Ok _ as result -> result
    | Error _ as failure ->
      (* The typed initializer failure remains authoritative if resource cleanup
         also fails. Cleanup has no useful replacement failure for this owner. *)
      (match native_promotion with
       | Some _ -> ()
       | None ->
         (try
            Eio.Cancel.protect (fun () -> Agent_session.Runtime_builder.close runtime)
          with
          | _ -> ()));
      failure
    | exception exn ->
      let backtrace = Stdlib.Printexc.get_raw_backtrace () in
      (* Cleanup must not replace the initializer's original failure. *)
      (match native_promotion with
       | Some _ -> ()
       | None ->
         (try
            Eio.Cancel.protect (fun () -> Agent_session.Runtime_builder.close runtime)
          with
          | _ -> ()));
      Exn.raise_with_original_backtrace exn backtrace
  in
  let record_failure failure =
    Option.iter
      (match pending with
       | None -> None
       | Some _ -> scope)
      ~f:(fun scope ->
        (* Best effort: cancellation and a failed writer must not replace the
         original initializer failure. No exception details enter storage. *)
        try
          Eio.Cancel.protect (fun () ->
            ignore
              (Agent_session.Session_actor.fail_initialization actor ~scope failure
               : (Agent_protocol.Session.t, Agent_protocol.Error.t) result))
        with
        | _ -> ())
  in
  let cleanup_error = ref None in
  let cleanup_exception = ref None in
  let record_cleanup f =
    try
      match f () with
      | Ok () -> ()
      | Error failure ->
        if Option.is_none !cleanup_error then cleanup_error := Some failure
    with
    | exn ->
      if Option.is_none !cleanup_exception
      then cleanup_exception := Some (exn, Stdlib.Printexc.get_raw_backtrace ())
  in
  let result =
    Exn.protect
      ~f:(fun () ->
        Option.iter scope ~f:(fun scope ->
          initialization_boundary
          := Some
               (Initialization_capture_data.initialization
                  initialization_cleanup
                  ~actor
                  ~scope));
        match
          Native_constructor_routing.with_constructor
            native_routing
            ~owner:constructor_preparation
            ~initialization:scope
            ~f:initialize
        with
        | Ok _ as result -> result
        | Error failure ->
          record_failure failure;
          Error failure
        | exception exn ->
          let backtrace = Stdlib.Printexc.get_raw_backtrace () in
          record_failure (unavailable Invalid_state "runtime initialization failed");
          Exn.raise_with_original_backtrace exn backtrace)
      ~finally:(fun () ->
        let current_constructor = Constructor_owner.current constructor_preparation in
        Constructor_owner.clear constructor_preparation;
        initialization_scope := None;
        (* End before the runtime escapes. Residual exact synchronous attempts are
         interrupted on failed preparation/cancellation; queued async work is
         preserved. Cleanup never replaces the original constructor outcome. *)
        Eio.Cancel.protect (fun () ->
          Option.iter scope ~f:(fun scope ->
            record_cleanup (fun () ->
              end_initialization_with_cleanup !initialization_boundary actor scope);
            List.iter !initialization_jobs ~f:(fun job ->
              try
                ignore
                  (interrupt_constructor_job
                     actor
                     ~run_preparation:current_constructor
                     job
                     ~reason:"runtime initialization scope ended"
                   : (Agent_protocol.Job.t, Agent_protocol.Error.t) result)
              with
              | _ -> ()))))
  in
  match result with
  | Ok (Runtime_owner.Construction_result.Callback_completed _ as completed) ->
    (match !cleanup_exception, !cleanup_error with
     | Some (exn, backtrace), _ -> Exn.raise_with_original_backtrace exn backtrace
     | None, Some failure -> Error failure
     | None, None -> Ok completed)
  | Ok (Built _) | Error _ -> result
;;

let policy_resource_key_and_profile ?deferred t handle actor expected =
  let open Result.Let_syntax in
  let%bind profile = restore_state_profile t expected in
  let%map key =
    match deferred with
    | Some (source, _) ->
      Session_policy_resource.Key.capture ~actor ~handle ~source ~profile ~expected
    | None ->
      let%bind source = restore_state_source t expected in
      (match source with
       | Authored revision ->
         (* Historical checkpoints must reach their migration diagnostic before a
            current resource key validates the source identity. The cold builder
            still rechecks the same gate before constructing runtime resources. *)
         let%bind blocked = legacy_checkpoint_activation_blocked expected source in
         let%bind () =
           match blocked with
           | None -> Ok ()
           | Some failure -> Error failure
         in
         Session_policy_resource.Key.capture_authored
           ~actor
           ~handle
           ~revision
           ~profile
           ~expected
       | Captured_delegation _ | Generated_artifact _ ->
         Error
           (unavailable
              Conflict
              "child policy construction requires its actual source stage"))
  in
  key, profile
;;

let policy_resource_key ?deferred t handle actor expected =
  policy_resource_key_and_profile ?deferred t handle actor expected |> Result.map ~f:fst
;;

module Policy_attachment_close = struct
  include Runtime_close_observation

  let release lease =
    match Session_policy_resource.Lease.close_reported lease with
    | exception exn ->
      (* Only an actual escape BEFORE a Cell observation has no producer report.
         Keep this independent boundary, including in retire's old fallback. *)
      raised exn (Stdlib.Printexc.get_raw_backtrace ())
    | observed ->
      let exit =
        match Observation.exit observed with
        | Returned (Ok ()) -> Observation.Returned ()
        | Raised (exn, backtrace) -> Raised (exn, backtrace)
        | Returned (Error error) ->
          (* Preserve this legacy projection, without making its wrapper another
             diagnostic for the SAME actual Cell producer failure. *)
          (try raise (Inference_graph_cleanup_failed error) with
           | exn -> Raised (exn, Stdlib.Printexc.get_raw_backtrace ()))
      in
      Observation.create
        exit
        ~diagnostics:(Observation.diagnostics observed)
        ?primary:(Observation.primary observed)
        ()
  ;;
end

let release_policy_lease lease =
  Agent_session.Close_observation.resume (Policy_attachment_close.release lease)
;;

let bind_retained_policy_resource
      ~initialization_cleanup
      t
      handle
      actor
      ~source
      ~construction
      ~expected
      lease
  =
  let module A = Agent_session.Session_actor in
  let module B = Agent_session.Runtime_builder in
  let module C = A.Runtime_construction in
  let open Result.Let_syntax in
  let actor_ref = ref (Some actor) in
  let scope = ref None in
  let initialization_boundary = ref None in
  let resource_scope = ref None in
  let pending_jobs = ref [] in
  let initialization_jobs = ref [] in
  let preparation =
    match C.initialization construction with
    | Scoped -> Constructor_owner.Admitted (ref (Some construction))
    | Installed_resume ->
      Installed_resume
        { construction = ref (Some construction)
        ; preparation = ref (C.initial_preparation construction)
        }
  in
  let descendant_binding = ref None in
  let handed_off = ref false in
  let local_attachment = ref None in
  let close_binding () =
    match !local_attachment with
    | Some attachment -> B.close (B.Attachment.runtime attachment)
    | None ->
      Option.iter !descendant_binding ~f:A.Descendant_host.Binding.close;
      Eio.Cancel.protect (fun () -> release_policy_lease lease)
  in
  let cleanup_scope () =
    let current_constructor = Constructor_owner.current preparation in
    Constructor_owner.clear preparation;
    let owned = !scope in
    scope := None;
    Eio.Cancel.protect (fun () ->
      Option.iter owned ~f:(fun scope ->
        Exn.protect
          ~f:(fun () ->
            ignore
              (end_initialization_with_cleanup !initialization_boundary actor scope
               : (unit, Agent_protocol.Error.t) result))
          ~finally:(fun () ->
            List.iter !initialization_jobs ~f:(fun job ->
              try
                ignore
                  (interrupt_constructor_job
                     actor
                     ~run_preparation:current_constructor
                     job
                     ~reason:"runtime initialization scope ended"
                   : (Agent_protocol.Job.t, Agent_protocol.Error.t) result)
              with
              | _ -> ()))))
  in
  Exn.protect
    ~finally:(fun () ->
      (* Preserve the original preparation outcome; an unsuccessful closer stays
         discoverable in the SAME resource Cell and Owner cleanup port. *)
      if not !handed_off
      then (
        try close_binding () with
        | _ -> ()))
    ~f:(fun () ->
      let%bind () = refresh_runtime_construction construction in
      let%bind () = B.Source.validate_target source expected in
      let physical = Session_policy_resource.Lease.runtime lease in
      let%bind () =
        Option.value_map physical.check_execution ~default:(Ok ()) ~f:(fun check ->
          check ())
      in
      let%bind history =
        Agent_session.History_codec.all_of_protocol
          expected.conversation.canonical_history
      in
      let%bind binding =
        B.Product.bind
          (Session_policy_resource.Lease.product lease)
          ~source
          ~expected
          ~history
          ~moderator_checkpoint:expected.moderator
      in
      let raw = B.Product.Binding.runtime binding in
      let%bind profile = restore_state_profile t expected in
      let run () =
        let%bind () = refresh_runtime_construction construction in
        let check_ancestry = physical.check_ancestry in
        let host, causal_driver = descendant_host t ~handle ~actor_ref ~check_ancestry in
        let%bind actual =
          A.install_descendant_host
            ~causal_driver
            actor
            ~source_owner:t.runtime_source_owner
            ~expected
            ~check_ancestry
            ~host
        in
        descendant_binding := Some actual;
        let%bind raw =
          B.with_source_lease
            raw
            ~source_lease:(Agent_session.Prompt_source_lease.borrow physical.source_lease)
          |> Result.map_error ~f:source_attachment_error
        in
        let close_reported () =
          let retire () =
            match !resource_scope, raw.moderator_manager with
            | Some scope, Some moderator_manager ->
              (match A.retire_initialization_resource actor ~scope ~moderator_manager with
               | Ok () | Error { code = Server_shutting_down; _ } -> ()
               | Error error -> raise (Inference_graph_cleanup_failed error))
            | None, _ | Some _, None -> ()
          in
          let descendant =
            Policy_attachment_close.capture (fun () ->
              A.Descendant_host.Binding.close actual)
          in
          if Policy_attachment_close.failed descendant
          then descendant
          else
            Eio.Cancel.protect (fun () ->
              let retired = Policy_attachment_close.capture retire in
              (* The existing exception fallback attempts this SAME lease even
               when retire failed; retain its secondary before raw projection. *)
              let released = Policy_attachment_close.release lease in
              Policy_attachment_close.combine retired released)
        in
        let close () = Agent_session.Close_observation.resume (close_reported ()) in
        let%bind initial_attachment =
          B.Product.Binding.attach_reported binding ~runtime:raw ~close:close_reported
        in
        local_attachment := Some initial_attachment;
        let%bind () =
          match C.initialization construction with
          | Installed_resume -> Ok ()
          | Scoped ->
            (match B.Attachment.runtime_resume initial_attachment with
             | Error error -> Error error
             | Ok (Continue_live | Pending _) -> Ok ()
             | Ok (Pending_legacy pending) ->
               let%bind actual_scope =
                 A.begin_runtime_initialization
                   actor
                   ~construction
                   ~purpose:Runtime_construction
                   ~expected
               in
               scope := Some actual_scope;
               resource_scope := Some actual_scope;
               initialization_boundary
               := Some
                    (Initialization_capture_data.initialization
                       initialization_cleanup
                       ~actor
                       ~scope:actual_scope);
               let host =
                 legacy_construction
                   ~construction_checkpoint:(fun () ->
                     refresh_runtime_construction construction)
                   t
                   profile
                   actor_ref
                   expected
                   pending_jobs
                   ~initialization_scope:scope
                   ~initialization_jobs
                   ~run_preparation:preparation
               in
               let module Graph = Session_policy_resource.Constructor_graph in
               let module Failure = Constructor_inference_graph.Failure in
               let graph = ref None in
               let inference =
                 lazy
                   (let%bind reserved = Graph.reserve lease in
                    graph := Some reserved;
                    (* Graph creation protects the actual Actor publication/reply.
                       Install its result without another effect or fallible
                       source check, including when cancellation is pending. *)
                    match
                      Failure.capture (fun () ->
                        create_graph_tracking ~run_preparation:preparation t actor_ref)
                    with
                    | Ok tracking ->
                      Graph.allocated reserved tracking;
                      Ok (Graph.inference reserved)
                    | Error failure ->
                      Graph.abandon_unallocated reserved;
                      Failure.resume (Error failure))
               in
               let primary =
                 Failure.capture (fun () ->
                   B.Pending_legacy_resume.run_scoped pending ~host ~inference)
               in
               let cleanup =
                 Eio.Cancel.protect (fun () ->
                   Failure.capture (fun () ->
                     Option.value_map !graph ~default:(Ok ()) ~f:(fun graph ->
                       Graph.callback_exited graph;
                       Graph.finish graph)))
               in
               let%bind _ =
                 match primary, cleanup with
                 | Error failure, _ -> Failure.resume (Error failure)
                 | Ok _, Error failure -> Failure.resume (Error failure)
                 | Ok resume, Ok () -> Ok resume
               in
               let%bind current = A.state actor in
               A.checkpoint_runtime_construction
                 ?moderator_manager:raw.moderator_manager
                 actor
                 ~scope:actual_scope
                 current.moderator
               |> Result.map ~f:ignore)
        in
        let%bind completion =
          Option.value_map !scope ~default:(Ok None) ~f:(fun scope ->
            A.initialization_goal_completion actor ~scope)
        in
        match completion with
        | Some completion ->
          close ();
          Ok (Runtime_owner.Construction_result.Callback_completed completion)
        | None ->
          let%bind () = refresh_runtime_construction construction in
          let%bind () =
            Option.value_map raw.check_execution ~default:(Ok ()) ~f:(fun check ->
              check ())
          in
          let%bind current = A.state actor in
          let%bind key =
            policy_resource_key ~deferred:(source, construction) t handle actor current
          in
          let%bind () = Session_policy_resource.Lease.check_key lease ~key in
          let runtime = { raw with moderator_snapshot = (fun () -> current.moderator) } in
          let%map attachment =
            B.Product.Binding.attach_reported binding ~runtime ~close:close_reported
          in
          Runtime_owner.Construction_result.Built attachment
      in
      let primary =
        try Ok (run ()) with
        | exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ())
      in
      let cleanup =
        try
          cleanup_scope ();
          Ok ()
        with
        | exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ())
      in
      match primary, cleanup with
      | Error (exn, backtrace), _ -> Exn.raise_with_original_backtrace exn backtrace
      | Ok (Error _ as failure), _ -> failure
      | Ok (Ok _), Error (exn, backtrace) ->
        Exn.raise_with_original_backtrace exn backtrace
      | Ok (Ok _ as result), Ok () ->
        handed_off := true;
        result)
;;

let restore_policy_resource
      t
      handle
      writer
      actor
      policy_resource
      runtime_owner
      ~native_routing
      ~stage
      ~request:_
      ~governance
      ~authorize
  =
  let module A = Agent_session in
  let module B = A.Runtime_builder in
  let module Scope = Runtime_owner.Policy_restoration_source in
  let open Result.Let_syntax in
  let check () =
    let%bind () = Scope.check stage in
    let%bind () = A.Session_actor.Causal_governance.check_current governance in
    let%bind () = authorize () in
    if Agent_store.Commit_writer.is_available writer
    then Ok ()
    else
      Error
        (unavailable
           Persistence_error
           "policy restoration requires an available commit writer")
  in
  let%bind () = check () in
  let%bind runtime =
    Result.of_option
      !runtime_owner
      ~error:(unavailable Conflict "policy restoration lost its actual runtime Owner")
  in
  let%bind consumer =
    Runtime_owner.Native_consumer.source ~owner:runtime (Scope.consumer stage)
  in
  let target : Source_target.t = { actor; runtime; store_handle = Some handle } in
  with_selected_source_target
    t
    target
    ~with_parent:(fun owner ~reference:_ ~target:_ f ->
      Runtime_owner.with_loaded_source_capabilities_reported
        ~consumer
        owner
        ~source_owner:t.runtime_source_owner
        f
      |> Runtime_owner.Scope_outcome.resume)
    ~with_source:(fun source f -> f source)
    ~check_selected:(fun source ->
      let%bind () = check () in
      let%bind current = A.Session_actor.state actor in
      let%bind () = check () in
      B.Source.validate_target source current)
    (fun source ->
       let%bind () = check () in
       let%bind state = A.Session_actor.state actor in
       let%bind () = check () in
       let%bind () = B.Source.validate_target source state in
       let%bind basis = A.Policy_restore_basis.of_state state in
       let%bind restoration =
         Scope.prepare stage ~source_owner:t.runtime_source_owner ~source ~basis
       in
       let check_construction () =
         let%bind () = check () in
         A.Session_actor.Policy_restoration.check restoration
       in
       let restore () =
         let%bind () = check_construction () in
         let%bind reservation =
           A.Session_actor.reserve_policy_restoration_history_block
             actor
             ~restoration
             ~count:t.limits.moderator_reservation_size
         in
         let%bind next_history_sequence =
           if Int64.(reservation.first_sequence > of_int Int.max_value)
           then Error (unavailable Invalid_state "history sequence space is exhausted")
           else Ok (Int64.to_int_exn reservation.first_sequence)
         in
         let%bind expected = A.Session_actor.state actor in
         let%bind () = check_construction () in
         let%bind () = A.Policy_restore_basis.check_construction basis ~state:expected in
         let%bind profile = restore_state_profile t expected in
         let%bind () = check_construction () in
         let%bind revision = selected_runtime_source t source in
         let%bind () = check_construction () in
         let%bind key =
           Session_policy_resource.Key.capture ~actor ~handle ~source ~profile ~expected
         in
         let%bind selected =
           Session_policy_resource.select_for_product
             policy_resource
             ~key
             ~profile
             ~expected
             ~expected_product:None
         in
         let construct construction =
           let build = Product_preparation.build construction in
           let promotion = Product_preparation.promotion construction in
           let fail = Product_preparation.fail construction in
           let caller_loan = ref None in
           let prepare () =
             let%bind resource_consumer =
               capture_resource_consumer
                 runtime
                 ~source:(Some (Scope.consumer stage))
                 ~target:(Product_preparation.cleanup_target construction)
             in
             let%bind existing_history =
               A.History_codec.all_of_protocol expected.conversation.canonical_history
             in
             let%bind runtime, _shell =
               prepare_runtime
                 ~source_consumer:(Scope.consumer stage)
                 ~resource_consumer
                 ~source_target:target
                 ~native_routing
                 ~policy_restoration:restoration
                 ?policy_build:build
                 ?native_promotion:promotion
                 ~prepared_source:source
                 ~construction_checkpoint:check_construction
                 t
                 handle
                 revision
                 profile
                 expected
                 ~next_history_sequence
                 ~existing_history:(Some existing_history)
                 ~existing_moderator_snapshot:expected.moderator
                 ~actor_ref:(ref (Some actor))
                 ~pending_schedule_operations:(ref [])
                 ~pending_jobs:(ref [])
                 ~initialization_scope:(ref None)
                 ~initialization_jobs:(ref [])
                 ~run_preparation:(Constructor_owner.Ordinary (ref None))
             in
             (* The Actor document retains the full envelope, including unknown
               queue provenance. Builder validates its known Manager projection. *)
             let runtime =
               { runtime with moderator_snapshot = (fun () -> expected.moderator) }
             in
             let%bind () = Product_preparation.physical construction runtime in
             let%bind () = check_construction () in
             let%bind current = A.Session_actor.state actor in
             let%bind () = check_construction () in
             let%bind () =
               A.Policy_restore_basis.check_construction basis ~state:current
             in
             let%bind current_profile = restore_state_profile t current in
             let%bind () = check_construction () in
             let%bind current_key =
               Session_policy_resource.Key.capture
                 ~actor
                 ~handle
                 ~source
                 ~profile:current_profile
                 ~expected:current
             in
             let%bind access =
               Product_preparation.restored_policy_access
                 construction
                 ~source
                 ~basis
                 ~expected:current
             in
             let%bind () = check_construction () in
             let%bind loan =
               Product_preparation.publish_restored
                 construction
                 ~key:current_key
                 ~access
                 ~expected:current
             in
             caller_loan := Some loan;
             let publication = Scope.publish stage ~restoration ~loan ~access in
             (match Scope.Publication.custody publication with
              | Caller_retains -> ()
              | Owner_retains -> caller_loan := None);
             Scope.Publication.resume publication
           in
           (* Same primary/cleanup precedence as the existing retained binding
              and Owner Scope_outcome: capture both independently before resume. *)
           let capture f =
             match f () with
             | result -> Ok result
             | exception exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ())
           in
           let primary = capture prepare in
           (match primary with
            | Ok (Ok ()) -> ()
            | Ok (Error error) -> fail (Protocol error)
            | Error (exn, backtrace) -> fail (Raised (exn, backtrace)));
           let cleanup =
             capture (fun () ->
               Eio.Cancel.protect (fun () ->
                 match !caller_loan with
                 | None -> Ok ()
                 | Some loan ->
                   caller_loan := None;
                   Session_policy_resource.Lease.close loan))
           in
           match primary, cleanup with
           | Error (exn, backtrace), _ -> Exn.raise_with_original_backtrace exn backtrace
           | Ok (Error _ as failure), _ -> failure
           | Ok (Ok ()), Error (exn, backtrace) ->
             Exn.raise_with_original_backtrace exn backtrace
           | Ok (Ok ()), Ok (Error error) -> Error error
           | Ok (Ok ()), Ok (Ok ()) -> Ok ()
         in
         match selected with
         | Reuse loan ->
           Eio.Cancel.protect (fun () -> release_policy_lease loan);
           Error
             (unavailable Conflict "policy restoration cannot replace a selected Product")
         | Build build -> construct (Product_preparation.Cold build)
         | Promote promotion -> construct (Product_preparation.Promoted promotion)
       in
       (* The actual Owner source stage captured this lexical token before
          returning it. Its independent finalizers end Constructing, preserve
          Published and join pending Cell custody with the original primary. *)
       restore ())
;;

let policy_resource_access
      t
      handle
      writer
      actor
      policy_resource
      runtime_owner
      ~native_routing
  =
  Runtime_owner.Policy_resource_access.create
    ~pin:(fun ~expected_product ->
      let open Result.Let_syntax in
      let%bind selected =
        Session_policy_resource.pin_retained
          policy_resource
          ~expected_product:(Some expected_product)
      in
      match selected with
      | Retained loan -> Ok loan
      | No_retained_product ->
        Error (unavailable Conflict "selected parent policy Product disappeared"))
    ~prepare_access:(fun loan ~expected ->
      let open Result.Let_syntax in
      let%bind profile = restore_state_profile t expected in
      Session_policy_resource.Lease.policy_access loan ~actor ~handle ~profile ~expected)
  |> Runtime_owner.Policy_resource_access.with_restoration
       ~restore:
         (restore_policy_resource
            t
            handle
            writer
            actor
            policy_resource
            runtime_owner
            ~native_routing)
       ~check_restored:(fun loan ~access ~expected ->
         let open Result.Let_syntax in
         let%bind profile = restore_state_profile t expected in
         Session_policy_resource.Lease.check_restored_policy_access
           loan
           ~access
           ~actor
           ~handle
           ~profile
           ~expected)
;;

let prepare_ordinary_warm
      t
      handle
      actor
      policy_resource
      ~expected_product
      ~original_actor
      ~run_preparation
  =
  let module A = Agent_session.Session_actor in
  let module B = Agent_session.Runtime_builder in
  let open Result.Let_syntax in
  (* No yielding source/Actor/Manager operation precedes this exact Cell pin.
     The Owner's actual resource-bearing stage already holds the old binding. *)
  let%bind selected =
    Session_policy_resource.pin_retained policy_resource ~expected_product
  in
  match selected with
  | No_retained_product -> Ok Runtime_owner.Ordinary_warm.No_retained_product
  | Retained lease ->
    let attached = ref None in
    let host = ref None in
    let handed_off = ref false in
    let close_reported () =
      let descendant =
        Policy_attachment_close.capture (fun () ->
          Option.iter !host ~f:A.Descendant_host.Binding.close)
      in
      if Policy_attachment_close.failed descendant
      then descendant
      else Eio.Cancel.protect (fun () -> Policy_attachment_close.release lease)
    in
    let close () = Agent_session.Close_observation.resume (close_reported ()) in
    let original_actor =
      Option.first_some
        original_actor
        (Option.bind run_preparation ~f:Agent_session.Run_preparation.original_actor)
    in
    let check_original () =
      match original_actor with
      | Some original when not (Operator_authorization.is_current original) ->
        Error
          (unavailable Permission_denied "ordinary warm original authentication expired")
      | Some _ | None -> Ok ()
    in
    Exn.protect
      ~finally:(fun () ->
        if not !handed_off
        then (
          (* Preserve primary failure; failed release stays in the same Cell. *)
          try
            match !attached with
            | None -> close ()
            | Some attachment -> B.close (B.Attachment.runtime attachment)
          with
          | _ -> ()))
      ~f:(fun () ->
        let%bind () = check_original () in
        let%bind () = A.check_runtime_admission actor in
        let%bind expected = A.state actor in
        let%bind basis = A.Ordinary_attachment_basis.capture expected in
        let%bind definition_id =
          Result.of_option
            expected.spec.prompt_definition_id
            ~error:
              (unavailable
                 Prompt_unavailable
                 "ordinary warm root has no catalog identity")
        in
        let%bind revision =
          Agent_session.Prompt_catalog.restore_verified_revision
            t.prompts
            ~definition_id
            ~revision_id:expected.spec.prompt_revision_id
          |> Result.map_error ~f:(fun diagnostics ->
            unavailable
              Prompt_unavailable
              (List.map diagnostics ~f:(fun diagnostic ->
                 diagnostic.Agent_session.Prompt_revision_builder.Diagnostic.message)
               |> String.concat ~sep:"\n"))
        in
        let%bind () = check_original () in
        let%bind profile = restore_state_profile t expected in
        let%bind key =
          Session_policy_resource.Key.capture_authored
            ~actor
            ~handle
            ~revision
            ~profile
            ~expected
        in
        let%bind () = Session_policy_resource.Lease.check_key lease ~key in
        let physical = Session_policy_resource.Lease.runtime lease in
        (* Metadata/history may progress during verified source reads. Preserve
           the original Stop/source basis, but bind the actual latest checkpoint
           and physical State required by the finite descendant-host install. *)
        let%bind selected = A.state actor in
        let%bind () = A.Ordinary_attachment_basis.check basis selected in
        let%bind selected_profile = restore_state_profile t selected in
        let%bind selected_key =
          Session_policy_resource.Key.capture_authored
            ~actor
            ~handle
            ~revision
            ~profile:selected_profile
            ~expected:selected
        in
        let%bind () = Session_policy_resource.Lease.check_key lease ~key:selected_key in
        let%bind history =
          Agent_session.History_codec.all_of_protocol
            selected.conversation.canonical_history
        in
        let%bind binding =
          B.Product.bind_authored
            (Session_policy_resource.Lease.product lease)
            ~revision
            ~expected:selected
            ~history
            ~moderator_checkpoint:selected.moderator
        in
        let actor_ref = ref (Some actor) in
        let physical_host, causal_driver =
          descendant_host t ~handle ~actor_ref ~check_ancestry:None
        in
        let%bind actual =
          A.install_descendant_host
            ~causal_driver
            actor
            ~source_owner:t.runtime_source_owner
            ~expected:selected
            ~check_ancestry:None
            ~host:physical_host
        in
        host := Some actual;
        let%bind raw =
          B.with_source_lease
            (B.Product.Binding.runtime binding)
            ~source_lease:(Agent_session.Prompt_source_lease.borrow physical.source_lease)
          |> Result.map_error ~f:source_attachment_error
        in
        let%bind attachment =
          B.Product.Binding.attach_reported binding ~runtime:raw ~close:close_reported
        in
        attached := Some attachment;
        let%bind () = check_original () in
        let%bind () = A.check_runtime_admission actor in
        let%bind current = A.state actor in
        let%bind () = A.Ordinary_attachment_basis.check basis current in
        let%bind current_profile = restore_state_profile t current in
        let%bind current_key =
          Session_policy_resource.Key.capture_authored
            ~actor
            ~handle
            ~revision
            ~profile:current_profile
            ~expected:current
        in
        let%bind () = Session_policy_resource.Lease.check_key lease ~key:current_key in
        handed_off := true;
        Ok (Runtime_owner.Ordinary_warm.Attached { attachment; expected = basis }))
;;

let build_runtime_for_actor
      ~initialization_cleanup
      ?source_consumer
      ?run_preparation
      ?original_actor
      ?deferred
      ?expected_product
      ~policy_resource
      ~(source_target : Source_target.t)
      ~native_routing
      t
      handle
      actor
  =
  let module B = Agent_session.Runtime_builder in
  let open Result.Let_syntax in
  let%bind () =
    match deferred with
    | None -> Agent_session.Session_actor.check_runtime_admission actor
    | Some (_, construction) -> refresh_runtime_construction construction
  in
  let%bind expected = Agent_session.Session_actor.state actor in
  let%bind key, profile =
    policy_resource_key_and_profile ?deferred t handle actor expected
  in
  let%bind selected =
    Session_policy_resource.select_for_product
      policy_resource
      ~key
      ~profile
      ~expected
      ~expected_product
  in
  match selected with
  | Reuse lease ->
    let associated =
      try
        capture_resource_consumer
          source_target.runtime
          ~source:source_consumer
          ~target:(Session_policy_resource.Lease.cleanup_target lease)
      with
      | exn ->
        let trace = Stdlib.Printexc.get_raw_backtrace () in
        (try Eio.Cancel.protect (fun () -> release_policy_lease lease) with
         | _ -> ());
        Exn.raise_with_original_backtrace exn trace
    in
    (match associated with
     | Error error ->
       (try Eio.Cancel.protect (fun () -> release_policy_lease lease) with
        | _ -> ());
       Error error
     | Ok _ ->
       (match deferred with
        | None ->
          (* OCH-598 owns the separate ordinary-root warm adapter. A retained
          product is never converted into a cold compile or Legacy runtime. *)
          (try Eio.Cancel.protect (fun () -> release_policy_lease lease) with
           | _ -> ());
          Error
            (unavailable
               Conflict
               "ordinary retained policy requires its selected warm adapter")
        | Some (source, construction) ->
          bind_retained_policy_resource
            ~initialization_cleanup
            t
            handle
            actor
            ~source
            ~construction
            ~expected
            lease))
  | Promote promotion ->
    let fail failure = Session_policy_resource.Promotion.fail promotion failure in
    let prepare () =
      let%bind resource_consumer =
        capture_resource_consumer
          source_target.runtime
          ~source:source_consumer
          ~target:(Session_policy_resource.Promotion.cleanup_target promotion)
      in
      let%bind result =
        build_runtime_for_actor_cold
          ~initialization_cleanup
          ?source_consumer
          ~resource_consumer
          ~source_target
          ~native_routing
          ~native_promotion:promotion
          ?run_preparation
          ?original_actor
          ?deferred
          t
          handle
          actor
      in
      match result with
      | Callback_completed completion ->
        Ok (Runtime_owner.Construction_result.Callback_completed completion)
      | Built runtime ->
        let%bind current = Agent_session.Session_actor.state actor in
        let%bind key = policy_resource_key ?deferred t handle actor current in
        let%bind binding = Session_policy_resource.Promotion.binding promotion in
        let%bind lease =
          Session_policy_resource.Promotion.publish_ordinary promotion ~key
        in
        (match
           B.Product.Binding.attach_reported binding ~runtime ~close:(fun () ->
             Policy_attachment_close.release lease)
         with
         | Ok attachment -> Ok (Runtime_owner.Construction_result.Built attachment)
         | Error error ->
           (try Eio.Cancel.protect (fun () -> release_policy_lease lease) with
            | _ -> ());
           Error error)
    in
    (match Constructor_inference_graph.Failure.capture prepare with
     | Ok result -> Ok result
     | Error failure ->
       fail failure;
       Constructor_inference_graph.Failure.resume (Error failure))
  | Build build ->
    let fail error = Session_policy_resource.Build.fail build error in
    let prepare () =
      let%bind resource_consumer =
        capture_resource_consumer
          source_target.runtime
          ~source:source_consumer
          ~target:(Session_policy_resource.Build.cleanup_target build)
      in
      match
        build_runtime_for_actor_cold
          ~initialization_cleanup
          ?source_consumer
          ~resource_consumer
          ~source_target
          ~native_routing
          ~policy_build:build
          ?run_preparation
          ?original_actor
          ?deferred
          t
          handle
          actor
      with
      | Error error ->
        fail (Protocol error);
        Error error
      | Ok (Callback_completed completion) ->
        let%map () = Session_policy_resource.Build.closed build in
        Runtime_owner.Construction_result.Callback_completed completion
      | Ok (Built runtime) ->
        let prepared =
          let%bind current = Agent_session.Session_actor.state actor in
          let%bind key = policy_resource_key ?deferred t handle actor current in
          let%bind binding = Session_policy_resource.Build.binding build in
          let%bind lease = Session_policy_resource.Build.publish build ~key in
          match
            B.Product.Binding.attach_reported binding ~runtime ~close:(fun () ->
              Policy_attachment_close.release lease)
          with
          | Ok attachment -> Ok (Runtime_owner.Construction_result.Built attachment)
          | Error error ->
            (try Eio.Cancel.protect (fun () -> release_policy_lease lease) with
             | _ -> ());
            Error error
        in
        Result.iter_error prepared ~f:(fun error -> fail (Protocol error));
        prepared
    in
    (try
       let result = prepare () in
       Result.iter_error result ~f:(fun error -> fail (Protocol error));
       result
     with
     | exn ->
       let backtrace = Stdlib.Printexc.get_raw_backtrace () in
       fail (Raised (exn, backtrace));
       Exn.raise_with_original_backtrace exn backtrace)
;;

let collect_results t handle journal persistence durable_events services runtime actor () =
  match services.Agent_session.Session_actor.job_results with
  | None -> Ok None
  | Some publisher ->
    Result_retention.collect
      ~sessions:t.store
      ~blobs:t.blob_store
      ~runtime
      ~actor
      ~publisher
      ~handle
      ~journal
      ~persistence
      ~durable_events
      ~idempotency_store:t.idempotency_store
      ~limits:t.limits.job_result_collection
      ~max_frame_bytes:
        (Int.max t.limits.max_journal_payload t.limits.snapshot_payload_limit)
      ~max_events:t.limits.event_replay_capacity
;;

let retire_owned_children t actor ~closing:_ =
  let module A = Agent_session.Session_actor in
  let module D = Agent_store.Delegation_store in
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let%bind parent = A.state actor in
  match parent.lifecycle.desired with
  | Running ->
    (* Physical retirement follows actual registered consumers. Historical
       delegation rows do not imply an outstanding resource dependency. *)
    Ok ()
  | Stopped ->
    let ledger = Agent_store.Session_store.delegations t.store in
    let%bind records =
      D.with_records
        ledger
        ~max_records:t.limits.delegation_recovery_max_count
        ~max_bytes:t.limits.delegation_recovery_max_bytes
        ~f:(fun records -> Ok records)
      |> Result.map_error ~f:protocol_of_store
    in
    let children id =
      List.filter records ~f:(fun record ->
        P.Id.Session.equal record.D.key.parent_session_id id
        &&
        match record.admission.lifetime with
        | Owned | Invocation_owned _ -> true
        | Independent _ -> false)
    in
    (* Validate the complete dependency graph before entering other owners. A
       malformed cycle must fail rather than join this owner's own retirement. *)
    let rec validate trail id =
      match List.mem trail id ~equal:P.Id.Session.equal with
      | true -> Error (unavailable Permission_denied "owned stop ancestry is cyclic")
      | false ->
        List.fold_result (children id) ~init:() ~f:(fun () record ->
          validate (id :: trail) record.admission.child_session_id)
    in
    let%bind () = validate [] parent.identity.session_id in
    Eio.Fiber.List.map
      (fun (record : D.record) ->
         match Session_registry.find t.registry record.admission.child_session_id with
         | None -> Ok ()
         | Some child ->
           Delegation_lifecycle.stop_owned
             ~parent_stop_epoch:parent.stop_epoch
             ~clock:(Eio.Stdenv.clock t.env)
             ~delegations:ledger
             ~reference:(D.reference record)
             ~actor:child.actor
             ~runtime:child.runtime
             ()
           |> Result.map ~f:ignore)
      (children parent.identity.session_id)
    |> Result.all_unit
;;

let install_compaction_inference t actor owner =
  let module A = Agent_session.Session_actor in
  let port : A.Compaction_inference.t =
    { with_execution =
        (fun ~operation ~selection ~borrow_agent_actor f ->
          let guidance =
            Agent_session.Instruction_service.agent_guidance
              (instruction_service t (ref (Some actor)))
              ~borrow_actor:borrow_agent_actor
          in
          let run inference =
            Result.join
              (guidance.with_guidance (fun prepared ->
                 let inference =
                   Inference_client.Execution.with_submission_guard
                     inference
                     prepared.guard
                 in
                 f
                   inference
                   ~guidance:prepared.guidance
                   ~reserved_input_tokens:prepared.reserved_input_tokens))
          in
          let open Result.Let_syntax in
          let%bind target =
            match Inference.Selection.view selection with
            | Captured target -> Ok target
            | Unresolved ->
              Error
                (unavailable
                   Migration_required
                   "compaction requires an explicitly approved persisted inference target")
          in
          Runtime_owner.with_auxiliary_execution_lifetime owner (fun installed ->
            let%bind state = A.state actor in
            let%bind () =
              match state.active_operation with
              | Some current
                when Agent_protocol.Id.Operation.equal current.id operation.id
                     && Int.equal current.generation operation.generation
                     && Agent_protocol.Operation.equal_kind current.kind Compaction
                     && Document_schema.Json.equal
                          (Inference.Selection.to_json state.spec.inference_target)
                          (Inference.Selection.to_json selection) -> Ok ()
              | Some _ | None ->
                Error (unavailable Conflict "compaction inference admission changed")
            in
            let check_target context =
              if
                Inference.Request.Target.equal
                  (Inference_runtime.Context.target context)
                  target
              then Ok ()
              else
                Error
                  (unavailable Conflict "selected compaction inference target changed")
            in
            match installed with
            | Some inference ->
              let%bind () = check_target (Inference_client.Execution.context inference) in
              run inference
            | None ->
              let%bind context =
                t.inference_policy.resolve_inference_context target
                |> Result.map_error ~f:(fun error ->
                  unavailable
                    Configuration_invalid
                    (Sexp.to_string_hum
                       (Inference_runtime.Preparation_error.sexp_of_t error)))
              in
              let%bind () = check_target context in
              let%bind tracking = create_graph_tracking t (ref (Some actor)) in
              with_auxiliary_graph tracking (fun () ->
                let inference =
                  Inference_client.Execution.create
                    ~context
                    ~identity:(Graph_tracking.identity tracking)
                    ~relation:Root
                    ~before_dispatch:(fun _ -> ())
                    ~on_attempt:(Graph_tracking.on_attempt tracking)
                    ~on_completion:(Graph_tracking.on_completion tracking)
                    ~on_observation:(Graph_tracking.on_observation tracking)
                in
                run inference)))
    }
  in
  A.set_compaction_inference actor (Some port)
;;

let organization_admission t =
  Agent_session.Session_organization_admission.create
    (fun ~principal ~host_id ~additions ~commit ->
       Agent_store.Organization_store.with_live_membership
         (Agent_store.Session_store.organizations t.store)
         ~principal
         ~host_id
         ~additions
         ~commit)
;;

(* Configuration policy is host composition, not graph activation. Both loaded
   and stopped entries retain the same authorization/resolver ports. Resolution
   runs outside the actor through Configuration_update's two-phase admission. *)
let configuration_policy t : Agent_session.Configuration_policy.t =
  let lower result =
    Result.map_error result ~f:(fun _ ->
      unavailable
        Permission_denied
        "selected profile or configuration is unavailable to this runtime host")
  in
  { select_profile =
      (fun ~current ~profile ->
        t.inference_policy.select_inference_profile ~current ~profile |> lower)
  ; approve =
      (fun ~current ~proposed ->
        t.inference_policy.approve_inference_target_change ~current ~proposed |> lower)
  ; resolve = (fun target -> t.inference_policy.resolve_inference_context target |> lower)
  }
;;

let install_recurrence_controller t handle writer actor =
  let open Result.Let_syntax in
  let%bind controller =
    Agent_session.Recurrence_controller.create
      t.store
      ~handle
      ~writer
      ~entry_projection:index_entry
  in
  let%bind () = Agent_session.Session_actor.set_recurrence_controller actor controller in
  match t.recurrence_planning_host with
  | None -> Ok ()
  | Some host -> Agent_session.Session_actor.set_recurrence_planning_host actor host
;;

module Entry_checkpoint = struct
  type t =
    | Expected of Disposal_report_data.Diagnostic.t
    | Raised of Disposal_report_data.Diagnostic.t

  let diagnostic = function
    | Expected diagnostic | Raised diagnostic -> diagnostic
  ;;
end

let recovered_entry_closer t owner handle journal writer persistence actor =
  let module Report = Disposal_report_data in
  let checkpoint = ref None in
  let retained_exception f =
    try f () with
    | exn ->
      let backtrace = Stdlib.Printexc.get_raw_backtrace () in
      let diagnostic =
        Report.Diagnostic.create [ Report.Failure.Raised (exn, backtrace) ]
      in
      Report.create ~primary:diagnostic ~disposition:Retained [ diagnostic ]
  in
  let retain_if_unfinished report =
    (match Report.disposition report with
     | Disposed -> ()
     | Retained ->
       (* Direct Factory close can fail before its caller publishes an Entry.
          Keep this SAME actual owner/report in the existing Registry custody;
          returning data must never orphan live Handle/Actor/writer resources. *)
       Session_registry.retain_recovery_owner_reported t.registry owner report);
    report
  in
  Session_registry.Entry_close.reported (fun () ->
    Session_recovery_owner.with_entry_close owner (fun () ->
      let first_close = not (Session_recovery_owner.is_closing owner) in
      let prepared =
        retained_exception (fun () -> Session_recovery_owner.prepare_close_reported owner)
      in
      match Report.disposition prepared with
      | Retained -> retain_if_unfinished prepared
      | Disposed ->
        if first_close
        then (
          let maintenance =
            try
              match Agent_store.Session_store.Handle.metadata_checked handle with
              | Error _ -> None
              | Ok _ ->
                (match require_seed_success t handle with
                 | Error _ -> None
                 | Ok () ->
                   (match checkpoint_entry t handle journal writer persistence actor with
                    | Ok () -> None
                    | Error failure ->
                      Session_recovery_owner.record_checkpoint_failure owner failure;
                      Some
                        (Entry_checkpoint.Expected
                           (Report.Diagnostic.create [ Report.Failure.Protocol failure ]))))
            with
            | exn ->
              let backtrace = Stdlib.Printexc.get_raw_backtrace () in
              Some
                (Entry_checkpoint.Raised
                   (Report.Diagnostic.create [ Report.Failure.Raised (exn, backtrace) ]))
          in
          checkpoint := maintenance);
        (* A failed cache operation is diagnostic, never successful repair. Its
           exact raw primary survives while actual resource disposal still runs. *)
        let closed =
          retained_exception (fun () -> Session_recovery_owner.close_reported owner)
        in
        let checkpoint_diagnostics =
          Option.to_list (Option.map !checkpoint ~f:Entry_checkpoint.diagnostic)
        in
        let diagnostics =
          Report.diagnostics prepared @ checkpoint_diagnostics @ Report.diagnostics closed
        in
        let primary =
          match !checkpoint with
          | Some (Entry_checkpoint.Raised diagnostic) -> Some diagnostic
          | Some (Expected diagnostic) ->
            Option.first_some (Report.primary closed) (Some diagnostic)
          | None -> Report.primary closed
        in
        Report.create ?primary ~disposition:(Report.disposition closed) diagnostics
        |> retain_if_unfinished))
;;

let native_resource_access
      t
      handle
      writer
      actor
      policy_resource
      runtime_owner
      ~native_routing
  =
  let module A = Agent_session in
  let open Result.Let_syntax in
  let capture_current admission =
    let%bind initial = A.Session_actor.state actor in
    let%bind profile = restore_state_profile t initial in
    let%bind observation =
      check_native_resource_admission t handle actor admission initial
    in
    (* The actual checked record and ORIGINAL immutable State bind this read
       window. Factual progress grants no authority: compare the complete native
       authority read set, then pin/check the actual Cell without another yield. *)
    let%bind basis = Native_admission_observation.basis observation ~expected:initial in
    let%bind expected = A.Session_actor.state actor in
    let%bind () = Native_admission_observation.check_basis observation basis ~expected in
    if
      String.equal
        profile.A.Permission_policy.revision_digest
        expected.spec.permission_profile_digest
    then Ok (expected, profile)
    else Error (unavailable Conflict "native resource permission profile changed")
  in
  Runtime_owner.Native_resource_access.create_observed
    ~prepare:
      (prepare_native_resource
         t
         handle
         writer
         actor
         policy_resource
         runtime_owner
         ~native_routing)
    ~pin:(fun ~admission ~expected_native ->
      let%bind expected, profile = capture_current admission in
      (* All yielding checks precede this pure final capture/pin. A returned loan
         is captured by the actual Owner before cancellation can resume. *)
      Session_policy_resource.pin_native
        policy_resource
        ~expected_native
        ~actor
        ~handle
        ~profile
        ~expected)
    ~check:(fun loan ~admission ~expected:_ ->
      let%bind expected, profile = capture_current admission in
      Session_policy_resource.Native_lease.check_current
        loan
        ~actor
        ~handle
        ~profile
        ~expected)
    ~check_custody:(fun loan query ->
      let%bind initial = A.Session_actor.state actor in
      let%bind profile = restore_state_profile t initial in
      let%bind expected = A.Session_actor.state actor in
      let%bind () =
        if
          String.equal
            profile.A.Permission_policy.revision_digest
            expected.spec.permission_profile_digest
        then Ok ()
        else Error (unavailable Conflict "native custody permission profile changed")
      in
      match query with
      | Resources ->
        Session_policy_resource.Native_lease.check_current
          loan
          ~actor
          ~handle
          ~profile
          ~expected
      | Retained_source source ->
        Session_policy_resource.Native_lease.check_retained_source
          loan
          ~source
          ~actor
          ~handle
          ~profile
          ~expected)
;;

let create_unloaded_entry
      ?recovery_owner
      ?(recovery_purpose = Ordinary_recovery)
      t
      handle
      journal
      (state : Agent_session.Session_state.t)
      writer
      persistence
      initial_events
      capacity
  =
  let create owner () =
    let open Result.Let_syntax in
    let%bind profile =
      permission_profile_revision t state.spec.permission_profile_digest
    in
    let documents = Agent_session.Session_persistence.take_replay_documents persistence in
    let initial_events =
      match documents with
      | [] -> initial_events
      | _ -> List.map documents ~f:Agent_session.Durable_event_document.value
    in
    let%bind durable_events =
      Agent_session.Durable_event_log.create
        ~documents
        ~capacity:t.limits.event_replay_capacity
        initial_events
    in
    let retention = Session_retention.create () in
    let runtime_owner = ref None in
    let%bind services =
      actor_services
        t
        handle
        journal
        persistence
        durable_events
        capacity
        runtime_owner
        ~retention
        ~creating_principal:state.identity.creating_principal
    in
    let actual_actor = ref None in
    let ordinary_execution_admission () =
      match recovery_purpose with
      | Ordinary_recovery -> Ok ()
      | Metadata_target_recovery ->
        (match
           ( !actual_actor
           , !runtime_owner
           , Session_registry.find t.registry state.identity.session_id )
         with
         | Some actor, Some runtime, Some actual
           when phys_equal actor actual.actor
                && phys_equal runtime actual.runtime
                && Session_registry.execution_selected t.registry actual -> Ok ()
         | _ ->
           Error
             (unavailable Conflict "target has not been selected for ordinary execution"))
    in
    let recovery_note_owner =
      Agent_protocol.Session_ref.create
        ~server_id:(Agent_store.Session_store.server_id t.store)
        ~session_id:state.identity.session_id
    in
    let%bind () =
      Agent_session.Recovery_note_session.check_owner
        state.recovery_notes
        ~owner:recovery_note_owner
    in
    let actor_persistence, canonical_persistence =
      Agent_session.Session_persistence.actor_persistence_with_startup_disposal
        ~recovery_notes:(recovery_note_owner, t.limits.snapshot_payload_limit)
        ?local_recovery_host:t.local_recovery_host
        persistence
    in
    let actor =
      Agent_session.Session_actor.create_with_bound_runtime_source_owner
        ~canonical_persistence
        ~runtime_source_owner:
          (Agent_session.Runtime_source_owner.identity t.runtime_source_owner)
        ~ordinary_execution_admission
        ~interactive_permission_responder:t.interactive_permission_responder
        ~schedule_permission_timeouts:false
        ~sw:t.sw
        ~clock:(Eio.Stdenv.clock t.env)
        ~mailbox_capacity:t.limits.mailbox_capacity
        ~owner_lease_duration_ms:t.limits.owner_lease_duration_ms
        ~max_attachments:t.limits.max_attachments_per_session
        ~subscriber_capacity:t.limits.subscriber_queue_capacity
        ~compaction_env:(Some t.env)
        ~initial_state:state
        ~persistence:actor_persistence
        ~operation_worker:None
        ~services
    in
    actual_actor := Some actor;
    Session_recovery_owner.adopt_actor_exn owner actor;
    Session_recovery_owner.adopt_retention_exn owner retention;
    let%bind () = install_recurrence_controller t handle writer actor in
    let%bind () = Agent_session.Session_actor.reconcile_run_recovery actor in
    let%bind () =
      Agent_session.Session_actor.set_organization_admission
        actor
        (organization_admission t)
    in
    let%bind () =
      Agent_session.Session_actor.set_configuration_policy actor (configuration_policy t)
    in
    let%bind () =
      Agent_session.Session_actor.set_context_capacity_host actor t.context_capacity_host
    in
    let policy_resource = Session_policy_resource.create () in
    let native_routing = Native_constructor_routing.create () in
    let source_target () =
      let open Result.Let_syntax in
      let%map runtime =
        Result.of_option
          !runtime_owner
          ~error:(unavailable Conflict "runtime construction lost its actual Owner")
      in
      Source_target.{ actor; runtime; store_handle = Some handle }
    in
    let runtime =
      Runtime_owner.create_with_deferred_run_unload
        ~native_resource_access:
          (Some
             (native_resource_access
                t
                handle
                writer
                actor
                policy_resource
                runtime_owner
                ~native_routing))
        ~source_owner:t.runtime_source_owner
        ~before_unload:(retire_owned_children t actor)
        ~policy_resource_access:
          (Some
             (policy_resource_access
                t
                handle
                writer
                actor
                policy_resource
                runtime_owner
                ~native_routing))
        ~policy_resource_cleanup:
          (Runtime_owner.Policy_resource_cleanup.of_cell policy_resource)
        ~actor
        ~initial:None
        ~build:(fun ~initialization_cleanup ~original_actor run_preparation ->
          let open Result.Let_syntax in
          let%bind source_target = source_target () in
          build_runtime_for_actor
            ~initialization_cleanup
            ~source_target
            ~native_routing
            ?run_preparation
            ?original_actor
            ~policy_resource
            t
            handle
            actor
          |> Result.bind ~f:ordinary_runtime_construction)
        ~ordinary_warm:
          (if Option.is_none state.spec.delegation
           then Some (prepare_ordinary_warm t handle actor policy_resource)
           else None)
        ~build_deferred:
          (fun
            ~initialization_cleanup
            ~source_consumer
            ~source
            ~expected_product
            ~construction ->
          let open Result.Let_syntax in
          let%bind source_target = source_target () in
          build_runtime_for_actor
            ~initialization_cleanup
            ~source_consumer
            ~source_target
            ~native_routing
            ?expected_product
            ~deferred:(source, construction)
            ~policy_resource
            t
            handle
            actor)
        ~delegated_load:
          (Option.map
             (delegated_runtime_driver t handle actor runtime_owner state)
             ~f:Runtime_owner.Delegated_loader.observed)
    in
    runtime_owner := Some runtime;
    Session_recovery_owner.adopt_runtime_exn owner runtime;
    let%bind () =
      bind_retention
        t
        retention
        handle
        journal
        writer
        persistence
        actor
        runtime
        ~recovery_owner:owner
    in
    let%bind () = install_compaction_inference t actor runtime in
    match history_source t actor state.identity.session_id with
    | Error _ as failure ->
      runtime_owner := None;
      failure
    | Ok history_ids ->
      Ok
        Session_registry.
          { actor
          ; history_ids
          ; runtime
          ; durable_events
          ; capacity
          ; store_handle = Some handle
          ; expire_permissions = expire_permissions t actor profile
          ; collect_results =
              collect_results
                t
                handle
                journal
                persistence
                durable_events
                services
                runtime
                actor
          ; close = recovered_entry_closer t owner handle journal writer persistence actor
          }
  in
  match recovery_owner with
  | Some owner -> create owner ()
  | None ->
    let open Result.Let_syntax in
    let%bind owner =
      Session_recovery_owner.create
        ~store:t.store
        ~handle
        ~job_capacity:t.job_capacity
        ~capacity
    in
    Session_recovery_owner.adopt_writer_exn owner writer;
    Session_registry.with_recovery_owner t.registry owner (create owner)
;;

let cleanup_failed_session t handle =
  (* This fence covers index/data removal as well as lock release. A successful
     best-effort close is not permission to delete another retained owner's data. *)
  if not (Session_registry.retains_cleanup_handle t.registry handle)
  then (
    (try
       ignore
         (Agent_store.Session_store.close_session t.store handle
          : (unit, Agent_store.Store_error.t) result)
     with
     | _ -> ());
    ignore
      (Agent_store.Session_index.remove
         (Agent_store.Session_store.session_index t.store)
         (Agent_store.Session_store.Handle.session_id handle)
       : (unit, Agent_store.Store_error.t) result);
    Eio.Path.rmtree
      ~missing_ok:true
      Eio.Path.(Eio.Stdenv.fs t.env / Agent_store.Session_store.Handle.directory handle))
;;

let close_runtime_writer runtime writer =
  Agent_session.Runtime_builder.close runtime;
  Agent_store.Commit_writer.close writer
;;

let with_observed (state : Agent_session.Session_state.t) observed =
  { state with Agent_session.Session_state.lifecycle = { state.lifecycle with observed } }
;;

let prepare_initial_capacity t state =
  let open Result.Let_syntax in
  let%bind capacity = capacity_for_state t state in
  match state.Agent_session.Session_state.lifecycle.desired, capacity with
  | Stopped, _ | Running, None -> Ok (state, capacity)
  | Running, Some capacity ->
    (match Session_capacity.try_acquire capacity ~queue_if_limited:true with
     | Acquired | Already_acquired ->
       Session_capacity.runtime_ready capacity;
       let observed =
         match state.runtime_initialization with
         | Ready -> Agent_protocol.Session.Idle
         | Pending _ -> Queued_for_slot
       in
       Ok (with_observed state observed, Some capacity)
     | Queue_required _ -> Ok (with_observed state Queued_for_slot, Some capacity)
     | Rejected error -> Error error)
;;

let commit_creation t persistence state ~command_audit =
  let open Result.Let_syntax in
  let%bind transition =
    Agent_session.Session_transition.apply
      ~now:(now t)
      state
      ~delta:(Agent_session.Session_delta.Created state)
      ~payloads:
        [ Agent_protocol.Event.Durable.Payload.Session_created
            (Agent_session.Session_state.summary state)
        ]
  in
  let%map () =
    Agent_session.Session_persistence.commit
      persistence
      ~command_audit
      ~previous:state
      transition
  in
  transition
;;

let persist_initial_snapshot
      ?(retain_initial_proof = false)
      t
      handle
      journal
      writer
      persistence
      state
  =
  let open Result.Let_syntax in
  let%bind _ =
    Agent_session.Session_persistence.install_snapshot
      persistence
      ~env:t.env
      ~handle
      ~max_payload_length:t.limits.snapshot_payload_limit
      ~transaction_hash:(Agent_session.Session_persistence.transaction_hash persistence)
      state
    |> Result.map_error ~f:protocol_of_store
  in
  if not retain_initial_proof
  then
    ignore
      (prune_snapshot t handle journal writer persistence
       : (unit, Agent_store.Store_error.t) result);
  persist_metadata t handle state |> Result.map_error ~f:protocol_of_store
;;

let finish_unloaded_creation ?(retain_initial_proof = false) t handle state ~command_audit
  =
  let open Result.Let_syntax in
  let%bind state, capacity = prepare_initial_capacity t state in
  let cleanup = ref (fun () -> Option.iter capacity ~f:Session_capacity.release) in
  let create () =
    let%bind journal, writer =
      create_journal t handle state.identity.session_id
      |> Result.map_error ~f:protocol_of_store
    in
    (cleanup
     := fun () ->
          Exn.protect
            ~f:(fun () -> Option.iter capacity ~f:Session_capacity.release)
            ~finally:(fun () -> Agent_store.Commit_writer.close writer));
    let persistence =
      Agent_session.Session_persistence.create
        ~pending_archive:
          (Some
             (fun archive ->
               Agent_session.Pending_archive.write
                 archive
                 ~env:t.env
                 ~handle
                 ~limits:t.document_limits))
        ~before_commit:
          (Some
             (fun state ->
               Agent_store.Session_store.prepare_canonical_projection
                 t.store
                 handle
                 ~metadata:(metadata state)
                 ~entry:(index_entry state)
               |> Result.map_error ~f:protocol_of_store))
        ~retention_preflight:(Some (create_retention_preflight t handle journal))
        ~limits:t.journal_document_limits
        ~archive_limits:t.document_limits
        ~restored:(Agent_session.Session_persistence.Restored.authored state)
        ~archive:
          (Agent_session.Compaction_archive.write_document
             ~env:t.env
             ~handle
             ~max_payload_length:t.limits.snapshot_payload_limit)
        ~command_accepted:(mark_command_accepted t)
        ~writer
        ~durability:t.durability
        ~previous_transaction_hash:None
    in
    match commit_creation t persistence state ~command_audit with
    | Error _ as failure -> failure
    | Ok creation ->
      let state = creation.Agent_session.Session_transition.state in
      (match
         persist_initial_snapshot
           ~retain_initial_proof
           t
           handle
           journal
           writer
           persistence
           state
       with
       | Error _ as failure -> failure
       | Ok () ->
         (* [create_unloaded_entry] takes ownership on entry, including failures. *)
         cleanup := ignore;
         create_unloaded_entry
           t
           handle
           journal
           state
           writer
           persistence
           creation.events
           capacity)
  in
  let close_failed () =
    try Eio.Cancel.protect !cleanup with
    | _ -> ()
  in
  match create () with
  | Ok _ as result -> result
  | Error _ as failure ->
    close_failed ();
    failure
  | exception exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    close_failed ();
    Exn.raise_with_original_backtrace exn backtrace
;;

let finish_creation ?original_actor t handle _revision _profile provisional ~command_audit
  =
  let open Result.Let_syntax in
  let provisional =
    { provisional with
      Agent_session.Session_state.runtime_initialization =
        Pending { fresh_history = true }
    }
  in
  let%bind entry = finish_unloaded_creation t handle provisional ~command_audit in
  let initialize_entry () =
    let%bind () =
      match original_actor with
      | None -> Runtime_owner.ensure_loaded entry.runtime
      | Some actor -> Runtime_owner.ensure_loaded_authenticated entry.runtime ~actor
    in
    let%bind state = Agent_session.Session_actor.state entry.actor in
    let%map () =
      match state.lifecycle.desired with
      | Stopped -> Runtime_owner.unload entry.runtime
      | Running ->
        if Option.for_all entry.capacity ~f:Session_capacity.is_acquired
        then
          Agent_session.Session_actor.activate_queued_start entry.actor
          |> Result.map ~f:ignore
        else Ok ()
    in
    entry
  in
  Session_registry.close_provisional
    t.registry
    ~session_id:(Agent_store.Session_store.Handle.session_id handle)
    entry
    initialize_entry
;;

let with_catalog_admission t ~f =
  match
    Catalogs.with_admission t.catalogs ~f:(fun () ->
      match Agent_session.Prompt_catalog.publication_state t.prompts with
      | Available -> f ()
      | Sealed -> Error (unavailable Conflict "prompt catalog publication is pending")
      | Uncertain ->
        Error (unavailable Invalid_state "prompt catalog publication is uncertain"))
  with
  | Ok result -> result
  | Error Busy -> Error (unavailable Conflict "factory catalog publication is pending")
  | Error Publication_uncertain ->
    Error (unavailable Invalid_state "factory catalog publication is uncertain")
  | Error Foreign_domain ->
    Error (unavailable Invalid_state "factory catalog belongs to another Eio domain")
;;

let create_session_admitted
      ?original_actor
      t
      ~command_audit
      ~principal
      (request : Agent_protocol.Session.Create_request.t)
  =
  let open Result.Let_syntax in
  let%bind definition, revision = resolve_prompt t request.spec.prompt in
  let%bind workspace_definition =
    resolve_workspace_definition t definition request.spec.workspace
  in
  let%bind profile = permission_profile t definition.permission_profile in
  let%bind target =
    capture_prompt_inference_target t.inference_policy revision
    |> Result.map_error ~f:(fun error ->
      unavailable
        Invalid_state
        (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
  in
  let%bind inference_target =
    Inference.Selection.captured target ~limits:t.document_limits
    |> Result.map_error ~f:(fun error ->
      unavailable
        Invalid_request
        (Sexp.to_string_hum (Inference.Request.Error.sexp_of_t error)))
  in
  let session_id = Agent_protocol.Id.Session.create () in
  let final_directory =
    Agent_store.Data_root.session_path
      (Agent_store.Session_store.data_root t.store)
      session_id
  in
  let now = now t in
  let provisional = ref None in
  let handle_result =
    Agent_store.Session_store.create_session_initialized
      t.store
      ~sw:t.sw
      ~transaction_id:(Agent_protocol.Id.Transaction.create ())
      ~actor_lock_nonce:
        (Agent_protocol.Id.Transaction.create ()
         |> Agent_protocol.Id.Transaction.to_string)
      ~initialize:
        (initialize_layout
           t
           ~principal
           ~request
           ~session_id
           ~now
           ~definition
           ~revision
           ~inference_target
           ~workspace_definition
           ~profile
           ~final_directory
           ~on_state:(fun state -> provisional := Some state))
  in
  let%bind handle = Result.map_error handle_result ~f:protocol_of_store in
  let%bind provisional =
    Option.value_map
      !provisional
      ~default:
        (Error
           (unavailable
              Internal_error
              "session initializer did not return workspace state"))
      ~f:Result.return
  in
  match
    finish_creation ?original_actor t handle revision profile provisional ~command_audit
  with
  | Ok entry -> Ok entry
  | Error _ as failure ->
    close_unretained_handle_after_failure t handle;
    failure
  | exception exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    close_unretained_handle_after_failure t handle;
    Exn.raise_with_original_backtrace exn backtrace
;;

let create_session t ~command_audit ~principal request =
  with_catalog_admission t ~f:(fun () ->
    create_session_admitted t ~command_audit ~principal request)
;;

let create_session_authenticated t ~command_audit ~actor request =
  if not (Operator_authorization.is_current actor)
  then Error (unavailable Permission_denied "session creation authentication expired")
  else
    with_catalog_admission t ~f:(fun () ->
      create_session_admitted
        ~original_actor:actor
        t
        ~command_audit
        ~principal:(Operator_authorization.principal actor)
        request)
;;

let validate_import_request request legacy source_path =
  let spec = request.Agent_protocol.Session.Create_request.spec in
  if not (Filename.is_absolute source_path)
  then Error (unavailable Invalid_request "legacy source path must be absolute")
  else if request.subscribe || Option.is_some request.requested_mode
  then Error (unavailable Invalid_request "legacy import cannot create an attachment")
  else (
    match
      spec.execution_host, spec.persistence, spec.liveness, spec.start_immediately
    with
    | Daemon, Durable, Detached, false ->
      Session.validate legacy
      |> Result.map_error ~f:(fun message -> unavailable Migration_required message)
    | _ ->
      Error
        (unavailable
           Invalid_request
           "legacy import requires a stopped detached durable daemon session"))
;;

let save_legacy_provenance t handle ~source_id ~source_path legacy =
  let provenance =
    Legacy_provenance.
      { version = 1
      ; source_id
      ; source_path
      ; prompt_file = legacy.Session.prompt_file
      ; local_prompt_copy = legacy.local_prompt_copy
      ; vfs_root = legacy.vfs_root
      ; imported_at = now t
      ; diagnostics = []
      }
  in
  Agent_store.Durable_file.replace
    ~env:t.env
    ~durability:Flush_file_and_directory
    ~path:
      (Filename.concat
         (Agent_store.Session_store.Handle.archive_directory handle)
         "legacy-import.sexp")
    (Sexp.to_string_mach ([%sexp_of: Legacy_provenance.t] provenance))
  |> Result.map_error ~f:protocol_of_store
;;

let import_legacy_admitted t ~principal ~source_id ~source_path ~legacy request =
  let open Result.Let_syntax in
  let%bind () = validate_import_request request legacy source_path in
  let%bind definition, revision = resolve_prompt t request.spec.prompt in
  let%bind workspace_definition =
    resolve_workspace_definition t definition request.spec.workspace
  in
  let%bind profile = permission_profile t definition.permission_profile in
  let session_id = Agent_protocol.Id.Session.create () in
  let final_directory =
    Agent_store.Data_root.session_path
      (Agent_store.Session_store.data_root t.store)
      session_id
  in
  let provisional = ref None in
  let handle_result =
    Agent_store.Session_store.create_session_initialized
      t.store
      ~sw:t.sw
      ~transaction_id:(Agent_protocol.Id.Transaction.create ())
      ~actor_lock_nonce:
        (Agent_protocol.Id.Transaction.create ()
         |> Agent_protocol.Id.Transaction.to_string)
      ~initialize:
        (initialize_layout
           t
           ~principal
           ~request
           ~session_id
           ~now:(now t)
           ~definition
           ~revision
           ~inference_target:legacy.Session.inference_target
           ~workspace_definition
           ~profile
           ~final_directory
           ~on_state:(fun state -> provisional := Some state))
  in
  let%bind handle = Result.map_error handle_result ~f:protocol_of_store in
  let result =
    let open Result.Let_syntax in
    let%bind provisional =
      Option.value_map
        !provisional
        ~default:(Error (unavailable Internal_error "legacy import state is unavailable"))
        ~f:Result.return
    in
    let%bind state = imported_state provisional legacy in
    let%bind () = save_legacy_provenance t handle ~source_id ~source_path legacy in
    finish_unloaded_creation t handle state ~command_audit:None
  in
  match result with
  | Ok _ as success -> success
  | Error _ as failure ->
    (try Eio.Cancel.protect (fun () -> cleanup_failed_session t handle) with
     | _ -> ());
    failure
;;

let import_legacy t ~principal ~source_id ~source_path ~legacy request =
  with_catalog_admission t ~f:(fun () ->
    import_legacy_admitted t ~principal ~source_id ~source_path ~legacy request)
;;

let with_uninstalled_recovery_entry
      t
      (entry : Session_registry.entry)
      ~session_id
      ~fresh
      f
  =
  let owned = ref fresh in
  let installed () =
    match Session_registry.find t.registry session_id with
    | Some actual when phys_equal actual.actor entry.actor ->
      owned := false;
      Ok ()
    | None | Some _ ->
      Error (unavailable Conflict "recovered entry ownership did not transfer")
  in
  let cleanup primary =
    if !owned then Session_registry.rollback_recovered t.registry ~primary [ entry ]
  in
  match f ~installed with
  | Ok _ as success -> success
  | Error error as failure ->
    cleanup (Session_registry.Cleanup_failure.rejected error);
    failure
  | exception exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    cleanup (Session_registry.Cleanup_failure.raised exn backtrace);
    Exn.raise_with_original_backtrace exn backtrace
;;

let corrupt message = protocol_of_store (Agent_store.Store_error.Corrupt message)

let validate_snapshot handle installed (state : Agent_session.Session_state.t) =
  let snapshot = installed.Agent_store.Snapshot.snapshot in
  let session_id = Agent_store.Session_store.Handle.session_id handle in
  let prompt_revision =
    Agent_protocol.Id.Prompt_revision.to_string
      state.Agent_session.Session_state.spec.prompt_revision_id
  in
  if Agent_protocol.Id.Session.compare session_id state.identity.session_id <> 0
  then Error (corrupt "snapshot session identity does not match its directory")
  else if not (String.equal snapshot.prompt_artifact prompt_revision)
  then Error (corrupt "snapshot prompt artifact does not match session state")
  else if
    not
      (String.equal
         snapshot.workspace_identity
         state.spec.workspace_instance.conflict_domain)
  then Error (corrupt "snapshot workspace identity does not match session state")
  else if
    not (Int64.equal snapshot.transaction_sequence state.counters.transaction_sequence)
  then Error (corrupt "snapshot transaction counter does not match session state")
  else Ok ()
;;

let initial_recovery_state t handle =
  let open Result.Let_syntax in
  let%bind installed =
    Agent_store.Snapshot.load_current
      ~env:t.env
      ~directory:(Agent_store.Session_store.Handle.snapshot_directory handle)
      ~max_payload_length:t.limits.snapshot_payload_limit
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind installed =
    Option.value_map
      installed
      ~default:(Error (corrupt "durable session has no valid snapshot"))
      ~f:Result.return
  in
  let%bind state =
    Agent_session.Session_persistence.restore_snapshot
      ~limits:t.document_limits
      installed.snapshot
    |> Result.map_error ~f:protocol_of_store
  in
  let state = Agent_session.Session_persistence.Restored.state state in
  let%map () = validate_snapshot handle installed state in
  state
;;

let open_recovery t handle =
  let open Result.Let_syntax in
  let%bind journal =
    Agent_store.Journal.open_existing
      ~env:t.env
      ~directory:(Agent_store.Session_store.Handle.journal_directory handle)
      ~max_payload_length:t.limits.max_journal_payload
      ~max_segment_bytes:t.limits.max_segment_bytes
      ~max_segment_frames:t.limits.max_segment_frames
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind recovery =
    Agent_store.Recovery.load
      ~env:t.env
      ~journal
      ~snapshot_directory:(Agent_store.Session_store.Handle.snapshot_directory handle)
      ~max_snapshot_payload_length:t.limits.snapshot_payload_limit
      ~session_id:(Agent_store.Session_store.Handle.session_id handle)
      ~initial:None
      ~restore_snapshot:(restore_recovery_state t)
      ~apply:(apply_recovery_transaction t)
      ~validate_transaction:
        (Agent_session.Session_persistence.validate_transaction
           ~limits:t.journal_document_limits)
      ~validate:(validate_recovery_state t handle)
    |> Result.map_error ~f:protocol_of_store
  in
  let%map state =
    recovery.state
    |> Result.of_option ~error:(corrupt "durable session has no restored state")
  in
  journal, { recovery with state }
;;

let recovered_revision = restore_state_source
let recovered_profile = restore_state_profile

let verify_recovered_workspace t (state : Agent_session.Session_state.t) =
  Agent_session.Workspace_resolver.verify_available
    ~env:t.env
    state.Agent_session.Session_state.spec.workspace_instance
  |> Result.map_error ~f:protocol_of_store
;;

let recovery_reservation t first =
  let count = t.limits.moderator_reservation_size in
  let maximum = Int64.of_int Int.max_value in
  if count < 0
  then Error (unavailable Configuration_invalid "negative moderator reservation size")
  else if Int64.(first > maximum - of_int count)
  then Error (unavailable Invalid_state "history sequence space is exhausted")
  else Ok (Int64.to_int_exn first, Int64.(first + of_int count))
;;

let interrupted_operation now operation =
  { operation with
    Agent_protocol.Operation.state =
      Interrupted
        { reason = "daemon restarted while the operation was active"; retryable = true }
  ; updated_at = now
  }
;;

let interrupted_permission now (permission : Agent_protocol.Permission.t) =
  { permission with
    state = Cancelled
  ; resolution =
      Some
        { choice = Deny
        ; principal_id = None
        ; resolved_at = now
        ; reason = Some "daemon restarted while approval was pending"
        }
  }
;;

let interrupted_permissions state now =
  List.filter_map state.Agent_session.Session_state.permissions ~f:(fun permission ->
    if Agent_protocol.Permission.equal_state permission.state Pending
    then Some (interrupted_permission now permission)
    else None)
;;

let is_permission_review_job (job : Agent_protocol.Job.t) =
  match job.payload with
  | `Object fields ->
    List.Assoc.find fields "type" ~equal:String.equal
    |> Option.value_map ~default:false ~f:(function
      | `String value -> String.equal value "permission_review"
      | _ -> false)
  | _ -> false
;;

let interrupted_reviewer_job now (job : Agent_protocol.Job.t) =
  if is_permission_review_job job
  then (
    match job.status with
    | Running ->
      Some
        { job with
          status = Interrupted "daemon restarted while permission reviewer was active"
        ; completed_at = Some now
        ; delivery = Pending
        }
    | Queued ->
      Some { job with status = Cancelled; completed_at = Some now; delivery = Pending }
    | Waiting_permission _
    | Waiting_completion _
    | Succeeded
    | Failed _
    | Cancelled
    | Interrupted _ -> None)
  else None
;;

let interrupted_reviewer_jobs state now =
  List.filter_map state.Agent_session.Session_state.jobs ~f:(interrupted_reviewer_job now)
;;

let recovery_attachment_deltas (state : Agent_session.Session_state.t) ~now =
  let disconnect_owner attachment lease disconnect_grace_ms =
    let grace =
      now
      |> Agent_protocol.Timestamp.to_time_ns
      |> Fn.flip Time_ns.add (Time_ns.Span.of_ms (Float.of_int disconnect_grace_ms))
      |> Agent_protocol.Timestamp.of_time_ns
    in
    let existing_deadline =
      Option.value
        lease.Agent_protocol.Session.Owner_lease.disconnect_grace_until
        ~default:grace
    in
    let deadline =
      List.min_elt
        [ lease.expires_at; existing_deadline ]
        ~compare:Agent_protocol.Timestamp.compare
      |> Option.value_exn
    in
    let lease = { lease with disconnect_grace_until = Some deadline } in
    Agent_session.Session_delta.Attachment_added
      { attachment with Agent_protocol.Session.Attachment.owner_lease = Some lease }
  in
  List.map state.Agent_session.Session_state.attachments ~f:(fun attachment ->
    match
      ( attachment.Agent_protocol.Session.Attachment.mode
      , attachment.owner_lease
      , state.spec.protocol.liveness )
    with
    | Owner_read_write, Some lease, Owner_bound { disconnect_grace_ms; _ } ->
      disconnect_owner attachment lease disconnect_grace_ms
    | _ -> Agent_session.Session_delta.Attachment_removed attachment.id)
;;

let recovery_transition
      ~recurrence_delta
      ~parent_stop
      ~inference_target
      ~pending_retention
      state
      ~now
      ~reserved_history_through
      ~observed
      ~(invocations : Agent_session.Invocation_recovery.t)
  =
  let open Result.Let_syntax in
  let lifecycle =
    Agent_session.Session_state.Lifecycle.
      { desired =
          (if Option.exists parent_stop ~f:(fun parent -> parent.stop)
           then Stopped
           else state.Agent_session.Session_state.lifecycle.desired)
      ; observed
      }
  in
  let attachment_deltas = recovery_attachment_deltas state ~now in
  let owner_was_attached =
    List.exists state.attachments ~f:(fun attachment ->
      Agent_protocol.Session.equal_attachment_mode attachment.mode Owner_read_write)
  in
  let%bind operation_delta, operation_payload =
    match state.active_operation with
    | None -> Ok ([], [])
    | Some operation ->
      let interrupted = interrupted_operation now operation in
      let%map release =
        match operation.kind with
        | Compaction -> Ok []
        | Turn _ ->
          let%bind proof =
            Agent_protocol.Pending_input.Terminal_proof.of_operation interrupted
          in
          let%map prepared =
            Agent_session.Pending_transition.prepare
              state
              ~change:(Release proof)
              ~retention:pending_retention
              ~archive:None
              ~limits:Agent_session.Session_delta.native_limits
          in
          if
            Agent_protocol.Pending_input.Revision.equal
              state.conversation.pending_revision
              (Agent_session.Pending_plan.revision
                 (Agent_session.Pending_transition.plan prepared))
          then []
          else [ Agent_session.Pending_transition.delta prepared ]
      in
      ( release @ [ Agent_session.Session_delta.Active_operation_changed None ]
      , [ Agent_protocol.Event.Durable.Payload.Operation_interrupted interrupted ] )
  in
  let permissions = interrupted_permissions state now in
  let permission_deltas =
    List.map permissions ~f:(fun permission ->
      Agent_session.Session_delta.Permission_changed permission)
  in
  let permission_payloads =
    List.map permissions ~f:(fun permission ->
      Agent_protocol.Event.Durable.Payload.Permission_resolved permission)
  in
  let reviewer_jobs = interrupted_reviewer_jobs state now in
  let reviewer_job_deltas =
    List.map reviewer_jobs ~f:(fun job -> Agent_session.Session_delta.Job_changed job)
  in
  let reviewer_job_payloads =
    List.map reviewer_jobs ~f:(fun job ->
      Agent_protocol.Event.Durable.Payload.Job_state_changed job)
  in
  Agent_session.Session_transition.apply
    ~now
    state
    ~delta:
      (Batch
         (Option.to_list recurrence_delta
          @ operation_delta
          @ [ Agent_session.Session_delta.History_block_reserved reserved_history_through
            ; Lifecycle_changed lifecycle
            ]
          @ invocations.deltas
          @ permission_deltas
          @ reviewer_job_deltas
          @ attachment_deltas
          @ Option.to_list
              (Option.map inference_target ~f:(fun target ->
                 Agent_session.Session_delta.Inference_target_captured target))
          @ (match observed with
             | Agent_protocol.Session.Failed failure ->
               [ Agent_session.Session_delta.Failure_changed (Some failure) ]
             | Stopped
             | Queued_for_slot
             | Starting
             | Recovering
             | Idle
             | Running_turn _
             | Compacting _
             | Waiting_for_permission _
             | Stopping -> [])
          @
          match parent_stop with
          | None -> []
          | Some { stop = true; _ } -> [ Initial_start_consumed ]
          | Some { stop = false; epoch; _ } -> [ Parent_stop_epoch_changed epoch ]))
    ~payloads:
      (operation_payload
       @ (if List.is_empty invocations.appended
          then []
          else
            [ Agent_protocol.Event.Durable.Payload.History_appended invocations.appended ])
       @ permission_payloads
       @ reviewer_job_payloads
       @ Option.to_list
           (Option.some_if
              owner_was_attached
              (Agent_protocol.Event.Durable.Payload.Attachment_owner_changed None))
       @ [ Agent_protocol.Event.Durable.Payload.Session_state_changed
             { desired_state = lifecycle.desired; observed_state = lifecycle.observed }
         ])
;;

let create_recovery_writer t journal recovery session_id =
  if Int64.equal recovery.Agent_store.Recovery.latest_transaction_sequence Int64.max_value
  then Error (unavailable Invalid_state "transaction sequence space is exhausted")
  else
    Agent_store.Commit_writer.create
      ~sw:t.sw
      ~journal
      ~session_id
      ~next_transaction_sequence:Int64.(recovery.latest_transaction_sequence + 1L)
      ~previous_transaction_hash:recovery.latest_transaction_hash
      ~queue_capacity:t.limits.commit_queue_capacity
    |> Result.map_error ~f:protocol_of_store
;;

let commit_recovery_boundary
      ~recurrence_recovery
      ~parent_stop
      ~inference_target
      t
      persistence
      state
      reserved_history_through
      observed
      invocations
  =
  let open Result.Let_syntax in
  let pending_retention = Agent_session.Pending_disposition.Retention.default in
  let%bind transition =
    recovery_transition
      ~recurrence_delta:(Agent_session.Recurrence_recovery.delta recurrence_recovery)
      ~parent_stop
      ~inference_target
      ~pending_retention
      state
      ~now:(now t)
      ~reserved_history_through
      ~observed
      ~invocations
  in
  let%bind () = Agent_session.Recurrence_recovery.check recurrence_recovery in
  let%map () =
    Agent_session.Session_persistence.commit
      persistence
      ~command_audit:None
      ~previous:state
      transition
  in
  transition
;;

let recovered_events t recovery =
  Result.all
    (List.map recovery.Agent_store.Recovery.transactions ~f:(fun transaction ->
       Agent_session.Session_persistence.event_documents
         ~limits:t.journal_document_limits
         transaction))
  |> Result.map ~f:List.concat
  |> Result.map_error ~f:protocol_of_store
;;

let reconcile_command_audits t recovery =
  let open Result.Let_syntax in
  let%bind accepted =
    List.filter_map recovery.Agent_store.Recovery.transactions ~f:(fun transaction ->
      Option.map transaction.Agent_store.Transaction.command_audit ~f:(fun encoded ->
        encoded, transaction.transaction_sequence))
    |> List.map ~f:(fun (encoded, sequence) ->
      Result.map
        (Agent_store.Idempotency_store.Command_audit.decode encoded)
        ~f:(fun audit -> audit, sequence))
    |> Result.all
    |> Result.map_error ~f:protocol_of_store
  in
  Agent_store.Idempotency_store.reconcile_accepted t.idempotency_store accepted
  |> Result.map ~f:(fun _ -> ())
  |> Result.map_error ~f:protocol_of_store
;;

let prepare_recovery_capacity t state =
  let open Result.Let_syntax in
  let%bind capacity = capacity_for_state t state in
  match state.Agent_session.Session_state.lifecycle.desired, capacity with
  | Stopped, _ -> Ok (Agent_protocol.Session.Stopped, capacity)
  | Running, None -> Ok (Idle, None)
  | Running, Some capacity ->
    (match Session_capacity.try_acquire capacity ~queue_if_limited:true with
     | Acquired | Already_acquired ->
       Session_capacity.runtime_ready capacity;
       Ok (Idle, Some capacity)
     | Queue_required _ | Rejected _ -> Ok (Queued_for_slot, Some capacity))
;;

let prepare_metadata_target_capacity t ~owner (state : Agent_session.Session_state.t) =
  let open Result.Let_syntax in
  let%bind capacity = capacity_for_state t state in
  match state.lifecycle.desired, capacity with
  | Stopped, _ ->
    Option.iter capacity ~f:(Session_recovery_owner.adopt_capacity_exn owner);
    Ok (Agent_protocol.Session.Stopped, capacity)
  | Running, None -> Ok (Agent_protocol.Session.Idle, None)
  | Running, Some capacity ->
    (match Session_capacity.try_acquire capacity ~queue_if_limited:false with
     | Acquired | Already_acquired ->
       Session_recovery_owner.adopt_capacity_exn owner capacity;
       (* Release only construction credit; this owner retains its actual
          session/workspace acquisition. No runtime or Start ticket is created. *)
       Session_capacity.runtime_ready capacity;
       Ok (Agent_protocol.Session.Idle, Some capacity)
     | Rejected failure -> Error failure
     | Queue_required _ ->
       Error (unavailable Resource_limit "recurrence target capacity is unavailable"))
;;

let commit_moderator_snapshot t persistence state moderator =
  let open Result.Let_syntax in
  let%bind transition =
    Agent_session.Session_transition.apply
      ~now:(now t)
      state
      ~delta:(Agent_session.Session_delta.Moderator_changed moderator)
      ~payloads:[]
  in
  let%map () =
    Agent_session.Session_persistence.commit
      persistence
      ~command_audit:None
      ~previous:state
      transition
  in
  transition.state
;;

let persist_recovered_state t handle journal writer persistence state =
  let open Result.Let_syntax in
  let%bind _ =
    Agent_session.Session_persistence.install_snapshot
      persistence
      ~env:t.env
      ~handle
      ~max_payload_length:t.limits.snapshot_payload_limit
      ~transaction_hash:(Agent_session.Session_persistence.transaction_hash persistence)
      state
    |> Result.map_error ~f:protocol_of_store
  in
  ignore
    (prune_snapshot t handle journal writer persistence
     : (unit, Agent_store.Store_error.t) result);
  persist_metadata t handle state |> Result.map_error ~f:protocol_of_store
;;

let recover_open_handle_with_selection
      ?original_actor
      ?(prepare_parent_policy = fun () -> Ok Loaded_only)
      ?(selection = Explicit_recovery Ordinary_recovery)
      ?before_recovery
      t
      handle
  =
  let open Result.Let_syntax in
  let%bind owner =
    Session_recovery_owner.create
      ~store:t.store
      ~handle
      ~job_capacity:t.job_capacity
      ~capacity:None
  in
  Session_registry.with_recovered_owner t.registry owner (fun () ->
    let%bind () =
      match before_recovery with
      | None -> Ok ()
      | Some check -> check handle
    in
    let%bind () = require_seed_success t handle in
    let%bind parent_policy = prepare_parent_policy () in
    let%bind lifecycle_observation =
      Agent_store.Session_store.read_lifecycle t.store handle
      |> Result.map_error ~f:protocol_of_store
    in
    let lifecycle =
      Agent_store.Session_store.Lifecycle.Observation.value lifecycle_observation
    in
    let%bind () =
      if
        Agent_store.Session_archive_record.Status.equal
          (Agent_store.Session_archive_record.status lifecycle)
          Active
        && Agent_store.Session_archive_record.Admission.equal
             (Agent_store.Session_archive_record.admission lifecycle)
             Automatic
      then Ok ()
      else
        Error
          (unavailable
             Invalid_state
             "session lifecycle requires explicit restoration or resume")
    in
    let receipts =
      Session_lifecycle_receipts.create
        ~store:t.idempotency_store
        ~server_id:(Agent_store.Session_store.server_id t.store)
    in
    let%bind lifecycle_observation =
      Agent_session.Recurrence_recovery.reconcile_lifecycle_receipts
        lifecycle_observation
        ~store:t.store
        ~handle
        ~complete:(Session_lifecycle_receipts.complete receipts)
    in
    let%bind journal, recovery = open_recovery t handle in
    let%bind () = reconcile_command_audits t recovery in
    let state =
      Agent_session.Session_persistence.Restored.state recovery.Agent_store.Recovery.state
    in
    let%bind parent_stop = parent_stop_recovery t ~policy:parent_policy state in
    let stopping = Option.exists parent_stop ~f:(fun parent -> parent.stop) in
    let%bind revision = recovered_revision t state in
    let%bind purpose =
      match selection, revision with
      | Registered_recovery, Captured_delegation _ -> Ok Metadata_target_recovery
      | Registered_recovery, (Authored _ | Generated_artifact _) -> Ok Ordinary_recovery
      | Ordinary_entry_recovery, Captured_delegation _ ->
        Error
          (unavailable
             Invalid_state
             "captured recurrence recovery requires retained execution selection")
      | Ordinary_entry_recovery, (Authored _ | Generated_artifact _) ->
        Ok Ordinary_recovery
      | ( Explicit_recovery purpose
        , (Authored _ | Generated_artifact _ | Captured_delegation _) ) -> Ok purpose
    in
    let%bind legacy_activation_blocked =
      legacy_checkpoint_activation_blocked state revision
    in
    let%bind inference_target =
      match
        ( Inference.Selection.view state.spec.inference_target
        , state.lifecycle.desired
        , stopping
        , t.inference_policy.migrate_inference_target )
      with
      | Unresolved, Running, false, Some migrate
        when match purpose with
             | Ordinary_recovery -> true
             | Metadata_target_recovery -> false ->
        let%bind target =
          migrate state.spec
          |> Result.map_error ~f:(fun error ->
            unavailable
              Migration_required
              (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
        in
        let%map _ =
          Inference.Selection.capture
            state.spec.inference_target
            ~target
            ~limits:t.document_limits
          |> Result.map_error ~f:(fun error ->
            unavailable
              Migration_required
              (Sexp.to_string_hum (Inference.Request.Error.sexp_of_t error)))
        in
        Some target
      | Unresolved, Running, false, Some _
      | Captured _, _, _, _
      | Unresolved, Stopped, _, _
      | Unresolved, Running, true, _
      | Unresolved, Running, false, None -> Ok None
    in
    let migration_blocked () =
      match Inference.Selection.view state.spec.inference_target, inference_target with
      | Unresolved, None
        when Agent_protocol.Session.equal_desired_state state.lifecycle.desired Running ->
        Some
          (unavailable
             Migration_required
             "execution requires explicit inference migration")
      | Captured _, _ | Unresolved, _ -> None
    in
    let activation_blocked =
      match legacy_activation_blocked, purpose, state.runtime_initialization with
      | Some failure, _, _ -> Some failure
      | None, Ordinary_recovery, Pending _ ->
        Some
          (unavailable
             Invalid_state
             "selected runtime initialization requires explicit activation")
      | None, Ordinary_recovery, Ready
      | None, Metadata_target_recovery, (Pending _ | Ready) -> migration_blocked ()
    in
    let dormant_capture =
      match revision with
      | Authored _ | Generated_artifact _ -> false
      | Captured_delegation source ->
        Agent_session.Recurrence_child_origin.validate_initial_state
          (Agent_session.Captured_recurrence_source.origin source)
          state
        |> Result.is_ok
    in
    let%bind () =
      match state.lifecycle.desired with
      | Stopped -> Ok ()
      | Running when not stopping ->
        (match purpose with
         | Ordinary_recovery -> check_source_for_execution t state revision
         | Metadata_target_recovery -> Ok ())
      | Running -> Ok ()
    in
    let%bind profile = recovered_profile t state in
    let%bind () = verify_recovered_workspace t state in
    let%bind recovery_first = preparation_sequence t state in
    let%bind invocations =
      Agent_session.Invocation_recovery.plan
        ~state
        ~namespace:(Agent_protocol.Id.Session.to_string state.identity.session_id)
        ~first_sequence:recovery_first
        ~reason:"daemon restarted before the invocation recorded an outcome"
    in
    let%bind _first_sequence, reserved_history_through =
      if dormant_capture
      then Ok (0, 0L)
      else recovery_reservation t (Int64.of_int invocations.next_sequence)
    in
    let%bind recovered_event_documents = recovered_events t recovery in
    let durable_events =
      List.map recovered_event_documents ~f:Agent_session.Durable_event_document.value
    in
    let%bind observed, capacity =
      match dormant_capture, stopping, activation_blocked with
      | true, false, Some _ -> Ok (Agent_protocol.Session.Stopped, None)
      | false, false, Some failure -> Ok (Agent_protocol.Session.Failed failure, None)
      | (true | false), true, _ | (true | false), false, None ->
        let state =
          if stopping
          then { state with lifecycle = { desired = Stopped; observed = Stopped } }
          else state
        in
        (match purpose with
         | Ordinary_recovery -> prepare_recovery_capacity t state
         | Metadata_target_recovery -> prepare_metadata_target_capacity t ~owner state)
    in
    (match purpose with
     | Ordinary_recovery ->
       Option.iter capacity ~f:(Session_recovery_owner.adopt_capacity_exn owner)
     | Metadata_target_recovery -> ());
    let%bind writer =
      create_recovery_writer t journal recovery state.identity.session_id
    in
    Session_recovery_owner.adopt_writer_exn owner writer;
    let persistence =
      Agent_session.Session_persistence.create
        ~pending_archive:
          (Some
             (fun archive ->
               Agent_session.Pending_archive.write
                 archive
                 ~env:t.env
                 ~handle
                 ~limits:t.document_limits))
        ~before_commit:
          (Some
             (fun state ->
               Agent_store.Session_store.prepare_canonical_projection
                 t.store
                 handle
                 ~metadata:(metadata state)
                 ~entry:(index_entry state)
               |> Result.map_error ~f:protocol_of_store))
        ~retention_preflight:(Some (create_retention_preflight t handle journal))
        ~limits:t.journal_document_limits
        ~archive_limits:t.document_limits
        ~restored:recovery.state
        ~archive:
          (Agent_session.Compaction_archive.write_document
             ~env:t.env
             ~handle
             ~max_payload_length:t.limits.snapshot_payload_limit)
        ~command_accepted:(mark_command_accepted t)
        ~writer
        ~durability:t.durability
        ~previous_transaction_hash:recovery.latest_transaction_hash
    in
    Agent_session.Session_persistence.restore_replay_documents
      persistence
      recovered_event_documents;
    let%bind recurrence_recovery =
      Agent_session.Recurrence_recovery.prepare
        state
        ~store:t.store
        ~handle
        ~observation:lifecycle_observation
    in
    match
      commit_recovery_boundary
        ~recurrence_recovery
        ~parent_stop
        ~inference_target
        t
        persistence
        state
        reserved_history_through
        observed
        invocations
    with
    | Error _ as failure -> failure
    | Ok recovery_transition ->
      let state = recovery_transition.Agent_session.Session_transition.state in
      let durable_events = durable_events @ recovery_transition.events in
      (match persist_recovered_state t handle journal writer persistence state with
       | Error failure -> Error failure
       | Ok () ->
         let%bind entry =
           create_unloaded_entry
             ~recovery_owner:owner
             ~recovery_purpose:purpose
             t
             handle
             journal
             state
             writer
             persistence
             durable_events
             capacity
         in
         let restored () =
           let%bind () =
             Agent_session.Session_actor.reconcile_inference_recovery entry.actor
           in
           match parent_stop with
           | Some { stop = true; reference; epoch } ->
             let%bind _ =
               Agent_session.Session_actor.stop_delegated_at_epoch
                 ~force:true
                 entry.actor
                 ~reference
                 ~epoch
             in
             Runtime_owner.unload_and_wait entry.runtime
           | None | Some { stop = false; _ } ->
             (match purpose with
              | Metadata_target_recovery -> Ok ()
              | Ordinary_recovery ->
                (match state.lifecycle.observed, activation_blocked with
                 | Stopped, _ | _, Some _ -> Ok ()
                 | ( ( Queued_for_slot
                     | Starting
                     | Recovering
                     | Idle
                     | Running_turn _
                     | Compacting _
                     | Waiting_for_permission _
                     | Stopping
                     | Failed _ )
                   , None ) ->
                   (match original_actor with
                    | None -> Runtime_owner.ensure_loaded entry.runtime
                    | Some actor ->
                      Runtime_owner.ensure_loaded_authenticated entry.runtime ~actor)))
         in
         let%map () = restored () in
         (match purpose with
          | Ordinary_recovery -> Session_registry.Recovered.ordinary entry
          | Metadata_target_recovery -> Session_registry.Recovered.metadata entry)))
;;

let recover_open_handle
      ?original_actor
      ?prepare_parent_policy
      ?(purpose = Ordinary_recovery)
      t
      handle
  =
  recover_open_handle_with_selection
    ?original_actor
    ?prepare_parent_policy
    ~selection:(Explicit_recovery purpose)
    t
    handle
  |> Result.map ~f:Session_registry.Recovered.entry
;;

type archive_validation =
  | Validate_archives
  | Defer_archive_reads

let read_owned_session_with_archives ?(check_source = true) t handle archive_validation =
  let open Result.Let_syntax in
  let%bind metadata =
    Agent_store.Session_store.Handle.metadata_checked handle
    |> Result.map_error ~f:protocol_of_store
  in
  let session_id = metadata.session.id in
  let%bind journal =
    Agent_store.Journal.open_existing
      ~env:t.env
      ~directory:(Agent_store.Session_store.Handle.journal_directory handle)
      ~max_payload_length:t.limits.max_journal_payload
      ~max_segment_bytes:t.limits.max_segment_bytes
      ~max_segment_frames:t.limits.max_segment_frames
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind recovered =
    Agent_store.Recovery.read
      ~env:t.env
      ~journal
      ~snapshot_directory:(Agent_store.Session_store.Handle.snapshot_directory handle)
      ~max_snapshot_payload_length:t.limits.snapshot_payload_limit
      ~session_id
      ~initial:None
      ~restore_snapshot:(restore_recovery_state t)
      ~apply:(apply_recovery_transaction t)
      ~validate_transaction:
        (Agent_session.Session_persistence.validate_transaction
           ~limits:t.journal_document_limits)
      ~validate:(fun restored ->
        match archive_validation, restored with
        | Validate_archives, _ -> validate_recovery_state t handle restored
        | Defer_archive_reads, None ->
          Error (Agent_store.Store_error.Corrupt "durable session has no valid snapshot")
        | Defer_archive_reads, Some restored ->
          Agent_session.Session_persistence.validate restored)
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind restored =
    Result.of_option
      recovered.state
      ~error:(corrupt "durable session has no restored state")
  in
  let state = Agent_session.Session_persistence.Restored.state restored in
  let%map () =
    match state.spec.protocol.prompt with
    | Generated _ when check_source ->
      lookup_state_source t state |> Result.map ~f:(fun _ -> ())
    | Generated _ | Catalog _ | Local_path _ -> Ok ()
  in
  state
;;

let read_owned_session t handle =
  read_owned_session_with_archives t handle Validate_archives
;;

let fold_indexed_retained_states t indexed ~authorize ~checkpoint ~admit_archive ~init ~f =
  let module Archive = Agent_session.Session_state.Compaction_archive in
  let open Result.Let_syntax in
  let poll () =
    Eio.Fiber.check ();
    checkpoint ();
    Eio.Fiber.check ()
  in
  Session_registry.with_indexed_retention_read t.registry indexed ~f:(fun indexed ->
    poll ();
    let%bind () = authorize indexed.Agent_store.Session_index.Entry.session in
    poll ();
    Eio.Switch.run (fun sw ->
      let%bind handle =
        Agent_store.Session_store.open_session
          t.store
          ~sw
          ~actor_lock_nonce:
            (Agent_protocol.Id.Transaction.create ()
             |> Agent_protocol.Id.Transaction.to_string)
          indexed.session.id
        |> Result.map_error ~f:protocol_of_store
      in
      Session_registry.with_recovery_handle t.registry ~store:t.store handle (fun () ->
        let%bind () =
          if Agent_store.Session_store.owns_handle t.store handle
          then Ok ()
          else Error (corrupt "retention handle belongs to another store")
        in
        let%bind state = read_owned_session_with_archives t handle Defer_archive_reads in
        let%bind () = authorize (Agent_session.Session_state.summary state) in
        (* Admit the entire prefix before retaining its filename lookup or reading
           any archive. Filenames contain only validated bounded operation IDs
           and a fixed kind prefix; map comparisons therefore have a fixed cap. *)
        let rec admit = function
          | [] -> Ok ()
          | _ :: rest ->
            poll ();
            let%bind () = admit_archive () in
            admit rest
        in
        let references = state.conversation.compaction_archives in
        let%bind () = admit references in
        let%bind inventory =
          List.fold_result
            references
            ~init:String.Map.empty
            ~f:(fun inventory reference ->
              poll ();
              let filename = Agent_session.Compaction_archive.filename reference in
              if Map.mem inventory filename
              then Error (corrupt "retained archive inventory repeats a file")
              else Ok (Map.set inventory ~key:filename ~data:reference))
        in
        let check_nested (historical : Agent_session.Session_state.t) =
          List.fold_result
            historical.conversation.compaction_archives
            ~init:()
            ~f:(fun () reference ->
              poll ();
              match
                Map.find inventory (Agent_session.Compaction_archive.filename reference)
              with
              | Some original
                when Archive.equal_kind original.kind reference.kind
                     && Int64.equal original.revision reference.revision
                     && String.equal original.sha256 reference.sha256 -> Ok ()
              | Some _ | None ->
                Error (corrupt "historical archive is absent from retained inventory"))
        in
        let%bind accumulator = f init state in
        let%bind result =
          List.fold_result references ~init:accumulator ~f:(fun accumulator reference ->
            poll ();
            let%bind historical =
              Agent_session.Compaction_archive.read
                ~env:t.env
                ~handle
                ~max_payload_length:t.limits.snapshot_payload_limit
                reference
            in
            let%bind () = check_nested historical in
            f accumulator historical)
        in
        poll ();
        let%map () = authorize (Agent_session.Session_state.summary state) in
        result)))
;;

let with_read_handle t index_entry f =
  let open Result.Let_syntax in
  let session_id = index_entry.Agent_store.Session_index.Entry.session.id in
  Eio.Switch.run (fun sw ->
    let%bind handle =
      Agent_store.Session_store.open_session
        t.store
        ~sw
        ~actor_lock_nonce:
          (Agent_protocol.Id.Transaction.create ()
           |> Agent_protocol.Id.Transaction.to_string)
        session_id
      |> Result.map_error ~f:protocol_of_store
    in
    Session_registry.with_recovery_handle t.registry ~store:t.store handle (fun () ->
      f handle))
;;

let read_session t index_entry = with_read_handle t index_entry (read_owned_session t)

let read_indexed_recovery_notes t indexed =
  with_read_handle t indexed (fun handle ->
    read_owned_session_with_archives ~check_source:false t handle Defer_archive_reads)
;;

let read_recurrence_snapshot t ~actor ~authorize ~request indexed =
  let open Result.Let_syntax in
  with_read_handle t indexed (fun handle ->
    let%bind state = read_owned_session t handle in
    let%map snapshot =
      Agent_session.Recurrence_query.read_indexed
        state
        ~store:t.store
        ~handle
        ~indexed
        ~actor
        ~authorize
        ~request
    in
    state, snapshot)
;;

let owns_handle t handle = Agent_store.Session_store.owns_handle t.store handle

let registered_entry_reservation t entry ~session =
  let open Result.Let_syntax in
  let reserved =
    Session_registry.lifecycle_reserved
      t.registry
      (Agent_protocol.Session_ref.session_id session)
  in
  (* The reservation lookup can yield. Validate the exact owner and failed
     cleanup afterwards, before interpreting the reservation. *)
  let%map () = check_registered_owner t entry ~session in
  reserved
;;

let check_registered_entry t entry ~session =
  let open Result.Let_syntax in
  let%bind reserved = registered_entry_reservation t entry ~session in
  if reserved
  then
    Error
      (unavailable
         Conflict
         "recurrence entry is not this Factory's current registered owner")
  else Ok ()
;;

let await_held_recurrence_controller t entry ~session ~check_current =
  Session_registry.await_loaded_retention t.registry entry ~check_current:(fun ~resumed ->
    let open Result.Let_syntax in
    let%bind () = check_registered_owner t entry ~session in
    let%bind () = check_current ~resumed in
    if resumed then check_registered_owner t entry ~session else Ok ())
;;

module Recovery_source_host = struct
  module P = Agent_protocol
  module Source = Agent_session.Recovery_source_reader
  module Actor = Agent_session.Session_actor
  module Observation = Actor.Resource_observation

  let denied () = P.Error.invalid_request "recovery source is unavailable"

  let with_observed_source t source ~authorize ~f =
    if
      not
        (P.Id.Server.equal
           (P.Session_ref.server_id source)
           (Agent_store.Session_store.server_id t.store))
    then Error Source.Denied
    else (
      let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock t.env) 5. in
      let run () =
        Session_registry.with_loaded_read
          t.registry
          (P.Session_ref.session_id source)
          (fun (entry : Session_registry.entry) ->
             let open Result.Let_syntax in
             let check_owner = check_recovery_source_owner t entry ~session:source in
             let%bind () = check_owner () in
             let%bind observation = Actor.observe_resource_state entry.actor in
             let%bind () = authorize (Observation.state observation) in
             let%bind handle = Result.of_option entry.store_handle ~error:(denied ()) in
             Actor.Recovery_note_shares.with_source_custody
               entry.actor
               ~check_owner
               ~f:(fun live ->
                 let current () =
                   if not (live ())
                   then Error (denied ())
                   else (
                     let%bind state = Observation.check_recovery_current observation in
                     let%map () = authorize state in
                     state)
                 in
                 f handle ~observation ~current ~check_owner))
      in
      try
        match Eio.Time.Timeout.run_exn timeout run with
        | Error _ -> Error Source.Denied
        | Ok outcome -> outcome
      with
      | Eio.Time.Timeout -> Error Source.Unavailable)
  ;;

  let with_source t source ~authorize ~f =
    with_observed_source
      t
      source
      ~authorize
      ~f:(fun handle ~observation ~current ~check_owner:_ ->
        f handle ~observation ~current)
  ;;
end

let recovery_history_native_service t actor_ref ~tool admission ~binding json =
  let module A = Agent_session.Session_actor in
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let%bind actor = extension_actor actor_ref in
  let%bind observation = A.observe_resource_state actor in
  let state = A.Resource_observation.state observation in
  let owner =
    P.Session_ref.create
      ~server_id:(Agent_store.Session_store.server_id t.store)
      ~session_id:state.identity.session_id
  in
  let source =
    Recovery_history_native_host.
      { with_source =
          (fun owner ~authorize ~f ->
            Recovery_source_host.with_observed_source t owner ~authorize ~f)
      ; custody = recovery_note_source_custody t
      }
  in
  Recovery_history_native_host.prepare
    t.store
    ~blobs:t.blob_store
    ~max_payload_bytes:t.limits.max_journal_payload
    ~now:(fun () -> Eio.Time.Mono.now (Eio.Stdenv.mono_clock t.env))
    source
    ~actor
    ~owner
    ~tool
    admission
    ~binding
    json
;;

module Recovery_history = struct
  module P = Agent_protocol
  module Text = Agent_session.Recovery_item_text
  module Source = Agent_session.Recovery_source_reader

  type error =
    | Source of Source.error
    | Range of P.Error.t
  [@@deriving sexp_of]

  let source_checkpoint t =
    let clock = Eio.Stdenv.mono_clock t.env in
    let started = Eio.Time.Mono.now clock in
    fun () ->
      if
        Mtime.Span.compare
          (Mtime.span started (Eio.Time.Mono.now clock))
          (Mtime.Span.of_uint64_ns 5_000_000_000L)
        >= 0
      then raise Eio.Time.Timeout
  ;;

  let context_facts t ~on_release ~authorize (request : P.Recovery_context_facts.t) =
    let module O = Agent_session.Session_actor.Resource_observation in
    let module Projection = Agent_session.Recovery_context_facts_projection in
    let open Result.Let_syntax in
    let denied () =
      unavailable Permission_denied "context window facts are unavailable"
    in
    let changed () =
      P.Error.create
        Conflict
        ~message:"context window facts changed before release"
        ~retryable:true
        ()
    in
    let checkpoint = source_checkpoint t in
    Recovery_source_host.with_observed_source
      t
      request.session
      ~authorize
      ~f:(fun handle ~observation ~current ~check_owner ->
        let%map facts, accepted =
          Projection.read
            t.store
            ~handle
            ~checkpoint
            ~current
            ~max_frame_bytes:t.limits.snapshot_payload_limit
            ~max_payload_bytes:t.limits.max_journal_payload
            request
        in
        let check () =
          let%bind () = check_owner () |> Result.map_error ~f:(fun _ -> denied ()) in
          let%bind latest = O.check_recovery_current observation in
          let%bind () = authorize latest in
          if phys_equal latest accepted then Ok () else Error (changed ())
        in
        on_release check;
        facts)
    |> Result.map_error ~f:(function
      | Source.Denied -> denied ()
      | Source.Stale -> changed ()
      | Limit | Budget_exhausted ->
        unavailable Resource_limit "context window facts exceed source examination limits"
      | Unavailable | Withdrawn | Expired | Missing | Corrupt | Unsupported ->
        P.Error.create
          Interrupted
          ~message:"context window facts could not be verified"
          ~retryable:true
          ())
  ;;

  let inspect_rollover
        t
        ~on_release
        ~checkpoint_control
        ~actor
        ~authorize
        ~authorize_writer
        ~authorize_force
        (request : P.Recovery_rollover_control.Inspect.t)
    =
    let module A = Agent_session.Session_actor in
    let module Status = P.Recovery_rollover_control.Status in
    let open Result.Let_syntax in
    let denied () = unavailable Permission_denied "recovery status is unavailable" in
    let%bind outcome =
      Recovery_source_host.with_observed_source
        t
        request.session
        ~authorize
        ~f:(fun _handle ~observation ~current ~check_owner ->
          let inspect () =
            A.inspect_context_rollover
              observation
              ~checkpoint_control
              ~actor
              ~authorize
              ~authorize_writer
              ~authorize_force
              request
          in
          let outcome = inspect () in
          let%map _ = current () |> Result.map_error ~f:(fun _ -> Source.Denied) in
          Result.map outcome ~f:(fun result ->
            let check () =
              let%bind () = check_owner () in
              let%bind latest = inspect () in
              if Status.equal result latest
              then Ok ()
              else Error (unavailable Conflict "recovery status changed before release")
            in
            on_release check;
            result))
      |> Result.map_error ~f:(fun _ -> denied ())
    in
    outcome
  ;;

  let list_windows t ?(on_release = ignore) ~actor ~session ?generation ?state page =
    let principal = Operator_authorization.principal actor in
    let denied () =
      P.Error.create
        Permission_denied
        ~message:"recovery window list is unavailable"
        ~retryable:false
        ()
    in
    let admitted () =
      Operator_authorization.is_current actor
      && P.Principal.has_scope principal View_session_transcript
    in
    let authorize (current : Agent_session.Session_state.t) =
      if
        admitted ()
        && Authorization.session_creator_visible_to
             principal
             ~creator:current.identity.creating_principal
      then Ok ()
      else Error (denied ())
    in
    let open Result.Let_syntax in
    if not (admitted ())
    then Error (denied ())
    else (
      let%bind result =
        Recovery_source_host.with_observed_source
          t
          session
          ~authorize
          ~f:(fun _handle ~observation ~current ~check_owner ->
            let module O = Agent_session.Session_actor.Resource_observation in
            let list () =
              O.list_recovery_windows observation ~actor ~generation ~state page
            in
            let result = list () in
            let%map _ = current () |> Result.map_error ~f:(fun _ -> Source.Denied) in
            Result.map result ~f:(fun accepted ->
              let check () =
                let%bind () =
                  check_owner () |> Result.map_error ~f:(fun _ -> denied ())
                in
                let%bind latest =
                  O.check_recovery_current observation
                  |> Result.map_error ~f:(fun _ -> denied ())
                in
                let%bind () = authorize latest in
                let%bind observed = list () in
                let same_row
                      (first : P.Recovery_query.Summary.t)
                      (second : P.Recovery_query.Summary.t)
                  =
                  P.Recovery_window.Scope.equal first.scope second.scope
                  && P.Recovery_query.State.equal first.state second.state
                in
                if
                  List.equal same_row accepted.items observed.items
                  && Option.equal
                       P.Page.Cursor.equal
                       accepted.next_cursor
                       observed.next_cursor
                then Ok ()
                else Error (denied ())
              in
              on_release check;
              accepted))
        |> Result.map_error ~f:(fun _ -> denied ())
      in
      result)
  ;;

  let query t ~access ?authorize_view ?cursor ?on_release query =
    Recovery_history_host.query
      t.store
      ~now:(fun () -> Eio.Time.Mono.now (Eio.Stdenv.mono_clock t.env))
      ~max_payload_bytes:t.limits.max_journal_payload
      ~with_source:(Recovery_source_host.with_observed_source t)
      ~access
      ?authorize_view
      ?cursor
      ?on_release
      query
  ;;

  let read_selected_text
        t
        ?on_release
        ~allow_canonical_append
        ~authorize
        selection
        ~view
        ~part
        ~start
        ~stop
        ?max_bytes
        ()
    =
    let citation =
      match selection with
      | Text.Canonical citation | Prepared { citation; _ } -> citation
    in
    let source =
      P.Recovery_window.Citation.scope citation |> P.Recovery_window.Scope.session
    in
    let authorize = authorize selection view in
    let checkpoint = source_checkpoint t in
    let open Result.Let_syntax in
    let%bind range =
      Recovery_source_host.with_observed_source
        t
        source
        ~authorize
        ~f:(fun handle ~observation ~current ~check_owner ->
          Source.with_allowance ~checkpoint t.store ~handle ~f:(fun allowance ->
            let%bind item =
              Text.resolve
                ~allowance
                t.store
                ~handle
                ~current:(fun _ _ -> current ())
                ~max_frame_bytes:t.limits.max_journal_payload
                ~max_payload_bytes:t.limits.max_journal_payload
                selection
                ~view
            in
            let%bind selected =
              List.find (Text.parts item) ~f:(fun candidate ->
                Int.equal candidate.index part)
              |> Result.of_option ~error:Source.Unavailable
            in
            let range = P.History_text.read ?max_bytes selected ~start ~stop in
            checkpoint ();
            let%map accepted =
              current () |> Result.map_error ~f:(fun _ -> Source.Denied)
            in
            let still_selected =
              match allow_canonical_append, selection, view with
              | true, Text.Canonical citation, Text.Ordinary ->
                Agent_session.Recovery_ordinary_selection.check accepted citation
                |> Result.ok
                |> Option.value ~default:(fun _ -> false)
              | _ -> phys_equal accepted
            in
            Result.map range ~f:(fun slice ->
              Option.iter on_release ~f:(fun register ->
                register (fun () ->
                  let denied () =
                    P.Error.create
                      Permission_denied
                      ~message:"recovery text authority expired"
                      ~retryable:false
                      ()
                  in
                  let%bind () =
                    check_owner () |> Result.map_error ~f:(fun _ -> denied ())
                  in
                  let%bind latest =
                    Agent_session.Session_actor.Resource_observation
                    .check_recovery_current
                      observation
                    |> Result.map_error ~f:(fun _ -> denied ())
                  in
                  (* The slice was read under this immutable source snapshot. A change
                     between preparation and delivery requires a fresh bounded read. *)
                  if
                    still_selected latest
                    && Agent_store.Session_store.retained_lifecycle_available
                         t.store
                         handle
                  then authorize latest
                  else Error (denied ())));
              slice)))
      |> Result.map_error ~f:(fun e -> Source e)
    in
    Result.map_error range ~f:(fun e -> Range e)
  ;;

  let read_text t ?on_release ~authorize selection ~view ~part ~start ~stop ?max_bytes () =
    read_selected_text
      t
      ?on_release
      ~allow_canonical_append:false
      ~authorize
      selection
      ~view
      ~part
      ~start
      ~stop
      ?max_bytes
      ()
  ;;
end

module Successor_guidance = struct
  module A = Agent_session
  module P = Agent_protocol
  module Ref = A.Recovery_rollover_hint_ref
  module Guidance = A.Recovery_successor_guidance
  module Observation = A.Session_actor.Resource_observation
  module Catalog = Recovery_notes.Catalog
  module Delivery = Inference_runtime.Protected_delivery

  let denied () = A.Recovery_note_share.unavailable ()
  let require ok = if ok then Ok () else Error (denied ())

  let guard t source ~refresh =
    Inference_runtime.Submission_guard.create_scoped
      ~leases:[ recovery_source_lease t source ]
      ~refresh:(fun () ->
        let check = refresh () in
        fun () -> if not (check ()) then raise (Delivery.Rejected Unavailable))
  ;;

  let note reference content guard =
    let open Result.Let_syntax in
    let text = Catalog.Content.to_string content in
    let%bind part = P.History_text.create ~index:0 ~text in
    let%bind slice =
      P.History_text.read part ~start:0 ~stop:(String.length text) ~max_bytes:4096
    in
    Guidance.fragment
      ~reference
      ~text:slice.text
      ~more:(Option.is_some slice.next_offset)
      ~guard
  ;;

  let local t owner ~authorize reference selection =
    let open Result.Let_syntax in
    let read (state : A.Session_state.t) =
      let%bind catalog = Result.of_option state.recovery_notes ~error:(denied ()) in
      let%bind () = require (P.Session_ref.equal owner (Catalog.owner catalog)) in
      Catalog.read catalog selection |> Result.map_error ~f:(fun _ -> denied ())
    in
    Recovery_source_host.with_observed_source
      t
      owner
      ~authorize
      ~f:(fun _handle ~observation ~current ~check_owner ->
        let body =
          let%bind state = current () in
          let%bind content = read state in
          let refresh () () =
            Result.is_ok
              (let%bind () = check_owner () in
               let%bind latest = Observation.check_recovery_current observation in
               let%bind () = authorize latest in
               Result.map (read latest) ~f:ignore)
          in
          note reference content (guard t owner ~refresh)
        in
        Result.map_error body ~f:(fun _ -> A.Recovery_source_reader.Denied))
    |> Result.map_error ~f:(fun _ -> denied ())
  ;;

  let shared t recipient ~operation_id reference share =
    let source = A.Recovery_note_share.Reference.source share in
    with_recovery_note_operation_selection
      t
      ~recipient
      ~operation_id
      share
      ~prepare:(fun ~get ~recheck ->
        let%bind.Result content = get () in
        note reference content (guard t source ~refresh:recheck))
  ;;

  let canonical t owner ~authorize reference (range : P.Recovery_text_range.t) =
    let open Result.Let_syntax in
    let%bind () =
      require (P.Session_ref.equal owner (P.Recovery_text_range.session range))
    in
    let check = ref None in
    let%bind slice =
      Recovery_history.read_selected_text
        t
        ~on_release:(fun release -> check := Some release)
        ~allow_canonical_append:true
        ~authorize:(fun _ _ -> authorize)
        (Canonical range.citation)
        ~view:Ordinary
        ~part:range.part
        ~start:range.start
        ~stop:range.stop
        ~max_bytes:range.max_bytes
        ()
      |> Result.map_error ~f:(fun _ -> denied ())
    in
    let%bind release = Result.of_option !check ~error:(denied ()) in
    Guidance.fragment
      ~reference
      ~text:slice.text
      ~more:(Option.is_some slice.next_offset)
      ~guard:(guard t owner ~refresh:(fun () () -> Result.is_ok (release ())))
  ;;

  let create
        t
        actor_ref
        ~(input : A.Operation_worker.Input.t)
        ~(capabilities : A.Operation_worker.Capabilities.t)
    =
    Guidance.create ~select:(fun () ->
      let open Result.Let_syntax in
      let%bind witness =
        Result.of_option capabilities.successor_hint_references ~error:(denied ())
      in
      let%bind () = require (Ref.Witness.check_current witness) in
      let%bind original = capabilities.original_agent_actor () in
      let%bind original = Result.of_option original ~error:(denied ()) in
      let%bind actor = extension_actor actor_ref in
      let%bind entry =
        Session_registry.find t.registry input.session_id
        |> Result.of_option ~error:(denied ())
      in
      let%bind () = require (phys_equal actor entry.actor) in
      let%bind owner = recovery_share_session t entry in
      let principal = Operator_authorization.principal original in
      let authorize (state : A.Session_state.t) =
        let%bind () = check_recovery_source_owner t entry ~session:owner () in
        require
          (Ref.Witness.check_current witness
           && Operator_authorization.is_current original
           && P.Principal.has_scope principal View_session_transcript
           && P.Id.Session.equal input.session_id state.identity.session_id
           && Int.equal input.session_generation state.identity.generation
           && Authorization.session_creator_visible_to
                principal
                ~creator:state.identity.creating_principal)
      in
      let%bind observation = A.Session_actor.observe_resource_state actor in
      let check () = Result.bind (Observation.check_current observation) ~f:authorize in
      let%bind () = check () in
      let resolve reference =
        let%bind () = check () in
        match reference with
        | Ref.Local_note selection -> local t owner ~authorize reference selection
        | Shared_note share ->
          shared t entry ~operation_id:input.operation.id reference share
        | Canonical_text range -> canonical t owner ~authorize reference range
      in
      Ok
        ( Ref.Witness.references witness
        , guard t owner ~refresh:(fun () () -> Result.is_ok (check ()))
        , resolve ))
  ;;
end

module Recovery_assets = struct
  module P = Agent_protocol
  module A = Agent_session
  module Asset = A.Recovery_asset
  module Source = A.Recovery_source_reader
  module Actor = A.Session_actor
  module Observation = Actor.Resource_observation

  let denied = Recovery_source_host.denied

  type authorize = A.Session_state.t -> (unit, P.Error.t) result

  let create_asset t ~handle =
    Asset.create
      t.blob_store
      ~sessions:t.store
      ~handle
      ~max_frame_bytes:t.limits.max_journal_payload
  ;;

  let with_source t citation ~authorize ~f =
    let source =
      P.Recovery_window.Citation.scope citation |> P.Recovery_window.Scope.session
    in
    Recovery_source_host.with_source
      t
      source
      ~authorize
      ~f:(fun handle ~observation:_ ~current ->
        let%bind.Result asset = create_asset t ~handle in
        f asset ~current)
  ;;

  let read t ~sw ~authorize citation ~part ~max_bytes =
    with_source t citation ~authorize ~f:(fun asset ~current ->
      Asset.read asset ~sw ~current citation ~part ~max_bytes)
  ;;

  type read_error =
    | Source of Source.error
    | Request of P.Error.t

  let read_chunk t ~sw ~authorize ~on_release (request : P.Recovery_asset_read.t) =
    let module Wire = P.Recovery_asset_read in
    let module Reference = Agent_store.Recovery_asset_reference in
    let source = Wire.session request in
    let open Result.Let_syntax in
    let%bind projected =
      Recovery_source_host.with_observed_source
        t
        source
        ~authorize
        ~f:(fun handle ~observation ~current ~check_owner ->
          let%bind asset = create_asset t ~handle in
          let%bind (reference, original), selection_current =
            Asset.read_ordinary
              asset
              ~sw
              ~current
              request.citation
              ~part:request.part
              ~max_bytes:Wire.max_original_bytes
          in
          let%bind () =
            if
              P.Recovery_window.Citation.equal
                request.citation
                (Reference.citation reference)
              && Int.equal request.part (Reference.part reference)
            then Ok ()
            else Error Source.Corrupt
          in
          let blob = Reference.blob reference in
          let%map kind =
            match blob.kind with
            | Image -> Ok Wire.Reply.Image
            | File -> Ok Wire.Reply.Document
            | Audio | Binary -> Error Source.Unsupported
          in
          Result.map
            (Wire.Reply.of_verified_original
               request
               ~kind
               ~media_type:blob.media_type
               ~sha256:blob.digest
               original)
            ~f:(fun chunk ->
              on_release (fun () ->
                let%bind () = check_owner () in
                let%bind latest = Observation.check_recovery_current observation in
                let%bind () = authorize latest in
                if
                  Agent_store.Session_store.retained_lifecycle_available t.store handle
                  && selection_current latest
                then Ok ()
                else Error (denied ()));
              chunk))
      |> Result.map_error ~f:(fun e -> Source e)
    in
    Result.map_error projected ~f:(fun e -> Request e)
  ;;

  let resume t ~sw ~authorize citation ~part ~max_bytes =
    with_source t citation ~authorize ~f:(fun asset ~current ->
      Asset.resume asset ~sw ~current citation ~part ~max_bytes)
  ;;

  let publish_inline t ~sw ~authorize citation ~part ~principal ~now ~max_bytes =
    with_source t citation ~authorize ~f:(fun asset ~current ->
      Asset.publish_inline asset ~sw ~current citation ~part ~principal ~now ~max_bytes)
  ;;

  let publish_converted_file t ~sw ~authorize ~principal ~now ~max_bytes attribution =
    let citation = Asset.Attribution.citation attribution in
    with_source t citation ~authorize ~f:(fun asset ~current ->
      Asset.publish_converted_file
        asset
        ~sw
        ~current
        ~principal
        ~now
        ~max_bytes
        attribution)
  ;;

  module Capture = Chat_response.Converter_asset_capture
  module Submission = Recovery_asset_submission

  let submission_max_bytes = 1_048_576

  let adopt_installed t ~sw ~actor ~attachment_id ~connection_current scope =
    let module Receipt = A.Recovery_installed_originals in
    let module Scope = P.Recovery_window.Scope in
    let module Ledger = A.Recovery_window_ledger in
    let module Original = Agent_store.Installed_document_originals.Entry in
    let open Result.Let_syntax in
    let session = Scope.session scope in
    let generation = Scope.generation scope in
    let principal = Operator_authorization.principal actor in
    let clock = Eio.Stdenv.mono_clock t.env in
    let started = Eio.Time.Mono.now clock in
    let within_deadline () =
      Mtime.Span.compare
        (Mtime.span started (Eio.Time.Mono.now clock))
        (Mtime.Span.of_uint64_ns 5_000_000_000L)
      < 0
    in
    let authorize (state : A.Session_state.t) =
      let%bind () =
        if
          within_deadline ()
          && connection_current ()
          && Operator_authorization.is_current actor
          && P.Principal.has_scope principal Send_messages
          && P.Principal.has_scope principal View_session_transcript
          && Authorization.session_creator_visible_to
               principal
               ~creator:state.identity.creating_principal
        then Ok ()
        else Error (denied ())
      in
      let%bind () =
        A.Writer_attachment.require_recovery_owner
          state
          ~principal:principal.id
          ~attachment_id
          ~now:(fun () -> now t)
      in
      match
        state.runtime_initialization, state.active_operation, state.recovery_windows
      with
      | Ready, None, Some ledger
        when Scope.equal scope (Ledger.Window.scope (Ledger.active ledger)) -> Ok ()
      | _ -> Error (denied ())
    in
    Recovery_source_host.with_source
      t
      session
      ~authorize
      ~f:(fun handle ~observation:_ ~current ->
        let%bind state = current () |> Result.map_error ~f:(fun _ -> Source.Denied) in
        match state.recovery_installed_originals with
        | None -> Ok ()
        | Some receipt ->
          let definition = Receipt.definition receipt in
          let revision = Receipt.revision receipt in
          if
            not
              (Receipt.belongs_to receipt ~owner:session ~generation
               && Option.exists
                    state.spec.prompt_definition_id
                    ~f:(P.Id.Prompt_definition.equal definition)
               && P.Id.Prompt_revision.equal revision state.spec.prompt_revision_id)
          then Error Source.Stale
          else (
            let max_bytes =
              Int64.min
                (Int64.of_int Agent_store.Prompt_program_bundle.max_payload_bytes)
                (Agent_store.Blob_store.max_upload_bytes t.blob_store)
              |> Int64.to_int_exn
            in
            let max_frame_bytes = t.limits.max_journal_payload in
            (* Bound combined original reads and publication attempts. A rejected
               larger entry leaves room for any later entry that still fits. *)
            let remaining_body_bytes = ref (2 * max_bytes) in
            let unavailable_bodies = Hash_set.create (module String) in
            let%bind asset =
              Asset.create t.blob_store ~sessions:t.store ~handle ~max_frame_bytes
            in
            let transfer (binding : Receipt.Binding.t) citation =
              let%bind () =
                if !remaining_body_bytes > 0 then Ok () else Error Source.Limit
              in
              let%bind row =
                Source.read
                  t.store
                  ~handle
                  ~current
                  ~max_frame_bytes
                  citation
                  ~project:(fun row -> Ok row)
              in
              let selected = ref None in
              let admit entry =
                let length = Original.byte_length entry in
                let digest = Original.sha256 entry in
                if
                  length > !remaining_body_bytes
                  || Hash_set.mem unavailable_bodies digest
                  || not (within_deadline ())
                then false
                else (
                  remaining_body_bytes := !remaining_body_bytes - length;
                  selected := Some digest;
                  true)
              in
              (* The catalog lends a lexical check for the exact configured
                 revision. The target actor is already borrowed, so neither
                 check waits on a mailbox or a catalog lock at the writer. *)
              let outcome =
                A.Prompt_catalog.with_installed_original
                  ~admit
                  t.prompts
                  ~definition
                  ~revision
                  ~occurrence:binding.original
                  ~max_bytes
                  ~authorize:(fun () -> Result.map (current ()) ~f:ignore)
                  ~checkpoint:Eio.Fiber.check
                  ~f:(fun ~check entry original ->
                    let combined () =
                      let%bind () = check () in
                      current ()
                    in
                    Ok
                      (let%bind attribution =
                         Asset.Attribution.create
                           citation
                           ~part:binding.part
                           ~row
                           ~media_type:(Original.media_type entry)
                           ~original
                       in
                       Asset.publish_converted_file
                         asset
                         ~sw
                         ~current:combined
                         ~principal:principal.id
                         ~now:(now t)
                         ~max_bytes
                         attribution
                       |> Result.map ~f:ignore))
              in
              match outcome with
              | Ok outcome -> outcome
              | Error error ->
                (* A failed original read must never make all neighboring
                   occurrences of that damaged body spend the same budget. *)
                Option.iter !selected ~f:(Hash_set.add unavailable_bodies);
                Error
                  (match error.P.Error.code with
                   | Permission_denied -> Source.Denied
                   | Resource_limit -> Source.Limit
                   | _ -> Source.Unavailable)
            in
            let adopt (binding : Receipt.Binding.t) =
              let%bind citation =
                P.Recovery_window.Citation.create
                  scope
                  ~occurrence:binding.row
                  ~version:(P.Recovery_item_version.canonical binding.revision)
                |> Result.map_error ~f:(fun _ -> Source.Corrupt)
              in
              let%bind recorded =
                Asset.has_recorded_file_commit asset ~current citation ~part:binding.part
              in
              if recorded then Ok () else transfer binding citation
            in
            List.fold (Receipt.bindings receipt) ~init:(Ok ()) ~f:(fun prior binding ->
              let outcome = adopt binding in
              match prior with
              | Ok () -> outcome
              | Error _ -> prior)))
  ;;

  let submit_originals t ~authorize ~principal reservation row originals =
    let authorize state =
      if Submission.idle state then authorize state else Error (denied ())
    in
    let clock = Eio.Stdenv.mono_clock t.env in
    let timeout = Eio.Time.Timeout.seconds clock 120. in
    Eio.Fiber.fork ~sw:t.sw (fun () ->
      Exn.protect
        ~finally:(fun () -> Submission.release t.recovery_asset_submissions reservation)
        ~f:(fun () ->
          try
            match
              Eio.Time.Timeout.run_exn timeout (fun () -> Submission.await reservation)
            with
            | None -> ()
            | Some citation ->
              Eio.Switch.run (fun sw ->
                with_source t citation ~authorize ~f:(fun asset ~current ->
                  List.iter originals ~f:(fun original ->
                    let now = now t in
                    let result =
                      match original with
                      | Capture.Local_image { part } ->
                        Asset.publish_inline
                          asset
                          ~sw
                          ~current
                          citation
                          ~part
                          ~principal
                          ~now
                          ~max_bytes:submission_max_bytes
                      | Local_document { part; media_type; contents } ->
                        let open Result.Let_syntax in
                        let%bind attribution =
                          Asset.Attribution.create
                            citation
                            ~part
                            ~row
                            ~media_type
                            ~original:contents
                        in
                        Asset.publish_converted_file
                          asset
                          ~sw
                          ~current
                          ~principal
                          ~now
                          ~max_bytes:submission_max_bytes
                          attribution
                    in
                    ignore
                      (result
                       : (Agent_store.Recovery_asset_reference.t, Source.error) result));
                  Ok ())
                |> ignore)
          with
          | Eio.Time.Timeout | Eio.Io _ -> ()))
  ;;

  let with_submission
        t
        ~(entry : Session_registry.entry)
        ~actor
        ~attachment_id
        ~connection_current
        ~f
    =
    let select () =
      let open Result.Let_syntax in
      let%bind handle = Result.of_option entry.store_handle ~error:(denied ()) in
      let%bind observation = Actor.observe_resource_state entry.actor in
      let original = Observation.state observation in
      let principal = Operator_authorization.principal actor in
      let session_id = original.identity.session_id in
      let session =
        P.Session_ref.create
          ~server_id:(Agent_store.Session_store.server_id t.store)
          ~session_id
      in
      let clock = Eio.Stdenv.mono_clock t.env in
      let deadline =
        Mtime.add_span
          (Eio.Time.Mono.now clock)
          (Mtime.Span.of_uint64_ns 120_000_000_000L)
      in
      let authorize state =
        let%bind () =
          if
            connection_current ()
            && Operator_authorization.is_current actor
            && P.Principal.has_scope principal Send_messages
            && Option.exists deadline ~f:(fun deadline ->
              Mtime.is_earlier (Eio.Time.Mono.now clock) ~than:deadline)
          then check_recovery_source_owner t entry ~session ()
          else Error (denied ())
        in
        let%bind _ = Observation.check_current observation in
        let%bind () =
          A.Writer_attachment.require_recovery_owner
            state
            ~principal:principal.id
            ~attachment_id
            ~now:(fun () -> now t)
        in
        match state.recovery_windows with
        | Some ledger
          when P.Session_ref.equal (A.Recovery_window_ledger.owner ledger) session ->
          Ok ()
        | Some _ | None -> Error (denied ())
      in
      let%map () = authorize original in
      handle, authorize, observation, principal.id
    in
    match select () with
    | Error _ -> f None
    | Ok (handle, authorize, observation, principal) ->
      (match Submission.reserve t.recovery_asset_submissions ~handle ~authorize with
       | None -> f None
       | Some reservation ->
         let armed = ref false in
         let capture =
           Capture.create
             ~max_parts:8
             ~max_bytes:submission_max_bytes
             ~is_current:(fun () ->
               Result.bind (Observation.check_current observation) ~f:authorize
               |> Result.is_ok)
         in
         let arm row =
           let originals = Capture.take capture in
           if (not (List.is_empty originals)) && Submission.arm reservation row
           then (
             submit_originals t ~authorize ~principal reservation row originals;
             armed := true)
         in
         Exn.protect
           ~finally:(fun () ->
             if not !armed
             then Submission.release t.recovery_asset_submissions reservation)
           ~f:(fun () ->
             match f (Some (capture, arm)) with
             | result ->
               if Result.is_error result then armed := false;
               result
             | exception exn ->
               armed := false;
               Exn.raise_with_original_backtrace
                 exn
                 (Stdlib.Printexc.get_raw_backtrace ())))
  ;;
end

module Recovery_note_shares = struct
  module A = Agent_session
  module Actor = A.Session_actor.Recovery_note_shares
  module P = Agent_protocol
  module S = Agent_store.Session_store
  module Share = A.Recovery_note_share

  let unavailable () = Error (Share.unavailable ())
  let hide_denial result = Result.map_error result ~f:(fun _ -> Share.unavailable ())
  let session = recovery_share_session
  let check_owner = check_recovery_source_owner

  let management_revision t ~(source : Session_registry.entry) ~access =
    let open Result.Let_syntax in
    let%bind session = session t source in
    Actor.management_revision
      source.actor
      ~access
      ~check_owner:(check_owner t source ~session)
  ;;

  let inspect_management t ~(source : Session_registry.entry) ~access path =
    let open Result.Let_syntax in
    let%bind session = session t source in
    Actor.inspect_management
      source.actor
      ~access
      ~check_owner:(check_owner t source ~session)
      path
  ;;

  let check_management_now t ~(source : Session_registry.entry) ~access =
    let open Result.Let_syntax in
    let%bind session = session t source in
    Actor.check_management_now
      source.actor
      ~access
      ~check_owner:(check_owner t source ~session)
  ;;

  let create t ~(source : Session_registry.entry) ~access ~recipient ~key request =
    let open Result.Let_syntax in
    let%bind source_session = session t source in
    let source_owner = check_owner t source ~session:source_session in
    let%bind _ =
      Actor.management_revision source.actor ~access ~check_owner:source_owner
    in
    if
      (not (P.Id.Server.equal (S.server_id t.store) (P.Session_ref.server_id recipient)))
      || P.Session_ref.equal source_session recipient
    then unavailable ()
    else (
      let%bind target =
        Session_registry.with_loaded_read
          t.registry
          (P.Session_ref.session_id recipient)
          (fun (entry : Session_registry.entry) ->
             Actor.establish_target
               entry.actor
               ~check_owner:(check_owner t entry ~session:recipient))
        |> hide_denial
      in
      Actor.create source.actor ~access ~check_owner:source_owner ~target ~key request)
  ;;

  let revoke t ~(source : Session_registry.entry) ~access ~key request =
    let open Result.Let_syntax in
    let%bind session = session t source in
    Actor.revoke
      source.actor
      ~access
      ~check_owner:(check_owner t source ~session)
      ~key
      request
  ;;

  let with_reader_disclosure t ~(recipient : Session_registry.entry) ~reader reference ~f =
    let open Result.Let_syntax in
    let source = Share.Reference.source reference in
    let%bind recipient_session = session t recipient |> hide_denial in
    if
      (not (P.Id.Server.equal (S.server_id t.store) (P.Session_ref.server_id source)))
      || P.Session_ref.equal recipient_session source
    then unavailable ()
    else (
      let%bind reader =
        reader
          recipient.actor
          ~check_owner:(check_owner t recipient ~session:recipient_session)
        |> hide_denial
      in
      let%bind result =
        with_recovery_note_source t ~source ~reader reference ~f:(fun disclosure ->
          Ok (f disclosure))
        |> hide_denial
      in
      result)
  ;;

  let with_disclosure t ~recipient ~access reference ~f =
    with_reader_disclosure
      t
      ~recipient
      ~reader:(fun actor ~check_owner -> Actor.reader actor ~access ~check_owner)
      reference
      ~f
  ;;

  let prepare_selected_read t ~(recipient : Session_registry.entry) ~access reference =
    let open Result.Let_syntax in
    let source = Share.Reference.source reference in
    let source_id = P.Session_ref.session_id source in
    let%bind recipient_session = session t recipient |> hide_denial in
    let%bind reader =
      Actor.reader_for_selected_operator
        recipient.actor
        ~access
        ~check_owner:(check_owner t recipient ~session:recipient_session)
      |> hide_denial
    in
    if
      (not (P.Id.Server.equal (S.server_id t.store) (P.Session_ref.server_id source)))
      || P.Session_ref.equal source recipient_session
    then unavailable ()
    else (
      let prepare () =
        match Session_registry.find t.registry source_id with
        | Some entry ->
          let%map disclosure =
            Actor.select
              entry.actor
              ~check_owner:(check_owner t entry ~session:source)
              ~reader
              reference
          in
          fun () -> Actor.materialize disclosure
        | None ->
          let%map disclosure, current =
            Session_registry.read_indexed_checked t.registry source_id ~f:(fun indexed ->
              let%bind state = read_indexed_recovery_notes t indexed in
              let observed = Agent_session.Session_state.summary state in
              if
                P.Id.Session.equal observed.id source_id
                && Int.equal observed.generation indexed.session.generation
                && Int64.equal observed.revision indexed.session.revision
              then
                Actor.select_indexed
                  state
                  ~owner:source
                  ~reader
                  ~now:(fun () -> now t)
                  reference
              else unavailable ())
          in
          fun () ->
            let%bind () = current () in
            Actor.materialize disclosure
      in
      let timeout = Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock t.env) 5. in
      try Eio.Time.Timeout.run_exn timeout prepare |> hide_denial with
      | Eio.Time.Timeout -> unavailable ())
  ;;

  let with_operation_disclosure t ~recipient ~operation_id reference ~f =
    with_reader_disclosure
      t
      ~recipient
      ~reader:(fun actor ~check_owner ->
        Actor.reader_for_delivery actor ~operation_id ~check_owner)
      reference
      ~f
  ;;

  module Delivery = Inference_runtime.Protected_delivery

  let source_custody = recovery_note_source_custody

  type operation_delivery = A.Recovery_note_native_service.delivery =
    { custody : Delivery.custody
    ; materialize : unit -> (History_entry.Payload.Output.t, Delivery.error) result
    ; refresh : scope:Transcript.Scope.t -> unit -> bool
    }

  let prepare_operation_delivery t ~recipient ~operation_id reference ~render =
    prepare_recovery_note_operation_delivery
      t
      ~recipient
      ~operation_id
      reference
      ~admit:(fun _ -> Ok ())
      ~render:(fun content -> Ok (render content))
  ;;
end

let qualify_metadata_target t entry =
  let module S = Agent_store.Session_store in
  let open Result.Let_syntax in
  let qualify () =
    let%bind () =
      Recovery_work.jobs
        entry
        ~max_count:t.limits.job_result_recovery_max_count
        ~max_total_bytes:t.limits.job_result_recovery_max_bytes
    in
    let%bind () = Recovery_work.schedules entry ~startup_time:(now t) in
    let%bind handle =
      Result.of_option
        entry.Session_registry.store_handle
        ~error:(unavailable Internal_error "recovered target has no owned Handle")
    in
    let%bind indexed =
      Agent_store.Session_index.find_checked
        (S.session_index t.store)
        (S.Handle.session_id handle)
      |> Result.map_error ~f:protocol_of_store
      |> Result.bind ~f:(fun value ->
        Result.of_option value ~error:(unavailable Session_not_found "target disappeared"))
    in
    let%map current =
      S.current_lifecycle t.store handle ~current_entry:indexed
      |> Result.map_error ~f:protocol_of_store
    in
    entry, current
  in
  match qualify () with
  | Ok _ as success -> success
  | Error error as failure ->
    Session_registry.rollback_recovered
      t.registry
      ~primary:(Session_registry.Cleanup_failure.rejected error)
      [ entry ];
    failure
  | exception exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    Session_registry.rollback_recovered
      t.registry
      ~primary:(Session_registry.Cleanup_failure.raised exn backtrace)
      [ entry ];
    Exn.raise_with_original_backtrace exn backtrace
;;

type metadata_target_purpose =
  | Recurrence_metadata
  | Native_metadata of Agent_session.Runtime_source_owner.Identity.t

let acquire_metadata_target t ~purpose ~session ~check_state =
  let module A = Agent_session in
  let module P = Agent_protocol in
  let module S = Agent_store.Session_store in
  let module R = Session_registry in
  let open Result.Let_syntax in
  let%bind () =
    if P.Id.Server.equal (P.Session_ref.server_id session) (S.server_id t.store)
    then Ok ()
    else Error (unavailable Invalid_request "recurrence target belongs to another host")
  in
  let check_loaded entry =
    let check_owner () =
      match purpose with
      | Recurrence_metadata -> check_registered_entry t entry ~session
      | Native_metadata source_owner ->
        if
          R.blocks_native_metadata_read t.registry entry
          || not
               (Option.exists
                  (A.Session_actor.runtime_source_owner_identity entry.R.actor)
                  ~f:(A.Runtime_source_owner.Identity.equal source_owner))
        then Error (unavailable Conflict "native metadata owner is unavailable")
        else check_registered_owner t entry ~session
    in
    let%bind () = check_owner () in
    let%bind state = A.Session_actor.state entry.R.actor in
    let%bind () = check_state state in
    let%map () = check_owner () in
    entry, state
  in
  match purpose, R.find t.registry (P.Session_ref.session_id session) with
  | Native_metadata _, Some entry -> check_loaded entry
  | Recurrence_metadata, Some entry ->
    let%bind _ = check_loaded entry in
    check_loaded entry
  | (Recurrence_metadata | Native_metadata _), None ->
    let%bind entry =
      R.with_lifecycle t.registry (P.Session_ref.session_id session) (fun reservation ->
        match R.Lifecycle_reservation.target reservation with
        | Absent -> Error (unavailable Session_not_found "recurrence target is absent")
        | Loaded entry ->
          let%bind state = Agent_session.Session_actor.state entry.actor in
          let%map () = check_state state in
          entry
        | Indexed indexed ->
          let%bind handle =
            S.open_session
              t.store
              ~sw:t.sw
              ~actor_lock_nonce:(P.Id.Transaction.create () |> P.Id.Transaction.to_string)
              indexed.session.id
            |> Result.map_error ~f:protocol_of_store
          in
          let recovered = ref None in
          R.acquire_indexed_target
            t.registry
            reservation
            ~store:t.store
            ~handle
            ~authorize:(fun _summary ->
              let%bind state =
                match !recovered with
                | None -> read_owned_session t handle
                | Some entry -> Agent_session.Session_actor.state entry.R.actor
              in
              check_state state)
            ~recover:(fun () ->
              let%bind entry =
                recover_open_handle
                  ~purpose:Metadata_target_recovery
                  ~prepare_parent_policy:(fun () ->
                    Recovery_parent.create
                      ~store:t.store
                      ~registry:t.registry
                      ~max_depth:t.limits.delegation_max_depth
                      ~read_owned:(read_owned_session t)
                      ~authorize_independent:(authorize_independent t)
                    |> Result.map ~f:(fun retained -> Retained_unselected retained))
                  t
                  handle
              in
              let%map entry, current = qualify_metadata_target t entry in
              recovered := Some entry;
              entry, current))
    in
    check_loaded entry
;;

(* The checked Actor state is observation data for the path walker. Resource
   admission still checks the original authority. *)
let acquire_native_metadata_target t session_id =
  let module A = Agent_session in
  let module P = Agent_protocol in
  let source_owner = A.Runtime_source_owner.identity t.runtime_source_owner in
  acquire_metadata_target
    t
    ~purpose:(Native_metadata source_owner)
    ~session:
      (P.Session_ref.create
         ~server_id:(Agent_store.Session_store.server_id t.store)
         ~session_id)
    ~check_state:(fun state ->
      if
        P.Id.Session.equal
          state.Agent_session.Session_state.identity.session_id
          session_id
      then Ok ()
      else Error (unavailable Permission_denied "native metadata target changed identity"))
;;

let with_authored_target_capabilities
      t
      (entry : Session_registry.entry)
      ~actor
      ~authorize
      ~prepare
      ~verify
  =
  let module A = Agent_session in
  let module P = Agent_protocol in
  let module S = Agent_store.Session_store in
  let open Result.Let_syntax in
  let%bind handle =
    Result.of_option
      entry.store_handle
      ~error:
        (unavailable Invalid_state "authored preview requires an owned session Handle")
  in
  let session =
    P.Session_ref.create
      ~server_id:(S.server_id t.store)
      ~session_id:(S.Handle.session_id handle)
  in
  let check_read () =
    let%bind () = check_registered_entry t entry ~session in
    if
      Operator_authorization.is_current actor
      && P.Principal.has_scope
           (Operator_authorization.principal actor)
           View_session_transcript
    then Ok ()
    else
      Error
        (unavailable Permission_denied "authored preview original read authority expired")
  in
  let read () =
    let%bind () = check_read () in
    let%bind state = A.Session_actor.state entry.actor in
    let%bind () = authorize state in
    let%map () = check_read () in
    state
  in
  let%bind _ = read () in
  Runtime_owner.with_loaded_source_capabilities_reported
    entry.runtime
    ~source_owner:t.runtime_source_owner
    (fun public ->
       let%bind before = read () in
       let module Guard = struct
         exception Denied of P.Error.t
       end
       in
       let checkpoint () =
         Eio.Fiber.check ();
         match check_read () with
         | Ok () -> ()
         | Error error -> raise (Guard.Denied error)
       in
       let captured =
         try prepare ~state:before ~public ~checkpoint with
         | Guard.Denied error -> Error error
       in
       let%bind captured = captured in
       let%bind current = read () in
       let spec state =
         A.Session_state_document.project_spec
           state.A.Session_state.spec
           ~workspace:A.Workspace_instance.to_jsonaf
       in
       let%bind () =
         if
           P.Id.Session.equal before.identity.session_id current.identity.session_id
           && Int.equal before.identity.generation current.identity.generation
           && Int64.equal before.stop_epoch current.stop_epoch
           && Document_schema.Json.equal (spec before) (spec current)
         then Ok ()
         else
           Error
             (unavailable Conflict "authored preview source or parent selectors changed")
       in
       let%bind () = verify ~public captured in
       let%map () = check_read () in
       captured)
  |> Runtime_owner.Scope_outcome.resume
;;

let preview_recurrence_authored_target t entry ~actor ~authorize ~name ~mode =
  let module A = Agent_session in
  let open Result.Let_syntax in
  with_authored_target_capabilities
    t
    entry
    ~actor
    ~authorize
    ~prepare:(fun ~state ~public ~checkpoint ->
      Recurrence_authored_source.capture
        t.authored_resources
        ~state
        ~public
        ~name
        ~mode
        ~checkpoint)
    ~verify:(fun ~public target ->
      let%bind prepared = Authored_resources.find t.authored_resources ~public ~name in
      match A.Recurrence_target.view target with
      | Fresh_child { artifact; source_kind = Authored_tool selector; _ } ->
        Recurrence_authored_source.check_artifact
          prepared
          ~selector
          ~artifact:(Agent_store.Captured_prompt_artifact.value artifact)
      | Fresh_child { source_kind = Artifact; _ } | Existing_session _ ->
        Error
          (unavailable Invalid_state "authored preview returned another source family"))
;;

let recover_owned_session t handle ~actor =
  recover_open_handle
    ~original_actor:actor
    ~prepare_parent_policy:(fun () ->
      Recovery_parent.create
        ~store:t.store
        ~registry:t.registry
        ~max_depth:t.limits.delegation_max_depth
        ~read_owned:(read_owned_session t)
        ~authorize_independent:(authorize_independent t)
      |> Result.map ~f:(fun retained -> Retained_unselected retained))
    t
    handle
;;

let recover_index_entry_with_selection t ~selection ?before_recovery index_entry =
  let session_id = index_entry.Agent_store.Session_index.Entry.session.id in
  let handle_result =
    Agent_store.Session_store.open_session
      t.store
      ~sw:t.sw
      ~actor_lock_nonce:
        (Agent_protocol.Id.Transaction.create ()
         |> Agent_protocol.Id.Transaction.to_string)
      session_id
    |> Result.map_error ~f:protocol_of_store
  in
  match handle_result with
  | Error _ as failure -> failure
  | Ok handle ->
    let before_recovery =
      Option.map before_recovery ~f:(fun check handle ->
        check handle ~read_state:(fun () ->
          (* Establish the exact incarnation before seed reconciliation or tail
             repair. Ordinary recovery then validates archives and source. *)
          read_owned_session_with_archives
            ~check_source:false
            t
            handle
            Defer_archive_reads))
    in
    recover_open_handle_with_selection ~selection ?before_recovery t handle
;;

module Recovery_note_delivery = struct
  module W = Agent_protocol.Recovery_note_delivery_control

  type 'a checked = 'a Recovery_note_delivery_service.checked

  let service t =
    match t.recovery_note_delivery with
    | Some service -> service
    | None ->
      let service =
        Recovery_note_delivery_service.create
          ~env:t.env
          ~store:t.store
          ~registry:t.registry
          ~now:(fun () -> now t)
          ~recover_target:
            (recover_index_entry_with_selection
               t
               ~selection:(Explicit_recovery Metadata_target_recovery))
          ~read_indexed:(read_indexed_recovery_notes t)
          ~check_registered_owner:(check_recovery_source_owner t)
      in
      t.recovery_note_delivery <- Some service;
      service
  ;;

  let observe t = Recovery_note_delivery_service.observe (service t)
  let deliver t = Recovery_note_delivery_service.deliver (service t)
  let issued t = Recovery_note_delivery_service.issued (service t)
  let received t = Recovery_note_delivery_service.received (service t)
end

let recover_registered_session t ?before_recovery index_entry =
  recover_index_entry_with_selection
    t
    ~selection:Registered_recovery
    ?before_recovery
    index_entry
;;

let recover_session t index_entry =
  recover_index_entry_with_selection t ~selection:Ordinary_entry_recovery index_entry
  |> Result.map ~f:Session_registry.Recovered.entry
;;

let checkpoint_recovered_index t entry =
  match entry.Session_registry.store_handle with
  | None -> Error (corrupt "recovered durable session has no store handle")
  | Some handle ->
    Agent_session.Session_actor.checkpoint entry.actor ~persist:(fun state ->
      persist_metadata t handle state |> Result.map_error ~f:protocol_of_store)
;;

let complete_index_recovery t entries =
  if not (Agent_store.Session_store.index_was_rebuilt t.store)
  then Ok ()
  else
    let open Result.Let_syntax in
    let%bind () =
      List.fold_result entries ~init:() ~f:(fun () entry ->
        checkpoint_recovered_index t entry)
    in
    Agent_store.Session_store.complete_index_recovery t.store
    |> Result.map_error ~f:protocol_of_store
;;

let index_requires_load entry =
  Agent_store.Session_archive_record.Admission.equal
    entry.Agent_store.Session_index.Entry.admission
    Automatic
  &&
  let session = entry.Agent_store.Session_index.Entry.session in
  Agent_protocol.Session.equal_desired_state session.desired_state Running
  || entry.runnable_job_count > 0
  || entry.deliverable_job_count > 0
  || Option.is_some entry.earliest_schedule_due
  || Option.is_some entry.owner_grace_deadline
  || entry.pending_initial_start
;;

(* Rebuild archived and gated projections under the actual store lock without
   constructing an actor, repairing a tail or granting execution admission. *)
let rebuild_retained_projection t indexed =
  let open Result.Let_syntax in
  Eio.Switch.run (fun sw ->
    let%bind handle =
      Agent_store.Session_store.open_session
        t.store
        ~sw
        ~actor_lock_nonce:
          (Agent_protocol.Id.Transaction.create ()
           |> Agent_protocol.Id.Transaction.to_string)
        indexed.Agent_store.Session_index.Entry.session.id
      |> Result.map_error ~f:protocol_of_store
    in
    let reconcile () =
      let%bind state = read_owned_session t handle in
      Agent_store.Session_store.write_metadata
        ~entry:(index_entry state)
        t.store
        handle
        (metadata state)
      |> Result.map_error ~f:protocol_of_store
    in
    Session_registry.with_recovery_handle t.registry ~store:t.store handle reconcile)
;;

let rebuild_index_projections t =
  let open Result.Let_syntax in
  if not (Agent_store.Session_store.index_was_rebuilt t.store)
  then Ok ()
  else (
    let%bind entries =
      Agent_store.Session_store.list_sessions_checked t.store
      |> Result.map_error ~f:protocol_of_store
    in
    List.fold_result entries ~init:() ~f:(fun () entry ->
      rebuild_retained_projection t entry))
;;

let recover_sessions t =
  let open Result.Let_syntax in
  let%bind all =
    Agent_store.Session_store.list_sessions_checked t.store
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind () =
    if not (Agent_store.Session_store.index_was_rebuilt t.store)
    then Ok ()
    else
      List.fold_result all ~init:() ~f:(fun () indexed ->
        if
          (not indexed.Agent_store.Session_index.Entry.archived)
          && Agent_store.Session_archive_record.Admission.equal
               indexed.admission
               Automatic
        then Ok ()
        else rebuild_retained_projection t indexed)
  in
  let all =
    all
    |> List.filter ~f:(fun entry ->
      (not entry.Agent_store.Session_index.Entry.archived)
      && Agent_store.Session_archive_record.Admission.equal entry.admission Automatic)
  in
  let indexed =
    all
    |> List.filter ~f:(fun entry ->
      Agent_store.Session_store.index_was_rebuilt t.store || index_requires_load entry)
  in
  let%bind records =
    Agent_store.Delegation_store.with_records
      (Agent_store.Session_store.delegations t.store)
      ~max_records:t.limits.delegation_recovery_max_count
      ~max_bytes:t.limits.delegation_recovery_max_bytes
      ~f:(fun records -> Ok records)
    |> Result.map_error ~f:protocol_of_store
  in
  let entries =
    String.Map.of_alist_exn
      (List.map all ~f:(fun entry ->
         ( Agent_protocol.Id.Session.to_string
             entry.Agent_store.Session_index.Entry.session.id
         , entry )))
  in
  let parents =
    String.Map.of_alist_exn
      (List.map records ~f:(fun record ->
         ( Agent_protocol.Id.Session.to_string
             record.Agent_store.Delegation_store.admission.child_session_id
         , record.key.parent_session_id )))
  in
  let visiting = Hash_set.create (module String) in
  let heights = Hashtbl.create (module String) in
  let ordered = ref [] in
  let rec visit depth id =
    let key = Agent_protocol.Id.Session.to_string id in
    if depth > t.limits.delegation_max_depth || Hash_set.mem visiting key
    then
      Error (corrupt "generated recovery ancestry is cyclic or exceeds its depth limit")
    else (
      match Hashtbl.find heights key with
      | Some height ->
        if height > t.limits.delegation_max_depth - depth
        then Error (corrupt "generated recovery ancestry exceeds its depth limit")
        else Ok height
      | None ->
        (match Map.find entries key with
         | None -> Error (corrupt "generated recovery requires a missing parent session")
         | Some entry ->
           Hash_set.add visiting key;
           let%bind height =
             match entry.session.spec.prompt, entry.session.desired_state with
             | Generated _, (Running | Stopped) ->
               (match Map.find parents key with
                | None ->
                  Error
                    (corrupt "generated recovery requires a private delegation record")
                | Some parent ->
                  (match Map.mem entries (Agent_protocol.Id.Session.to_string parent) with
                   | true -> Result.map (visit (depth + 1) parent) ~f:(( + ) 1)
                   | false -> Ok 0))
             | _ -> Ok 0
           in
           Hash_set.remove visiting key;
           Hashtbl.set heights ~key ~data:height;
           ordered := entry :: !ordered;
           Ok height))
  in
  let%bind () =
    List.fold_result indexed ~init:() ~f:(fun () entry ->
      Result.map (visit 0 entry.session.id) ~f:ignore)
  in
  let rollback primary recovered =
    Session_registry.rollback_recovered t.registry ~primary (List.map recovered ~f:snd)
  in
  let rec loop recovered = function
    | [] -> Ok (List.rev_map recovered ~f:snd)
    | index_entry :: rest ->
      let pending = ref None in
      let step () =
        let open Result.Let_syntax in
        let%bind recovered_entry = recover_registered_session t index_entry in
        let entry = Session_registry.Recovered.entry recovered_entry in
        pending := Some entry;
        let id = index_entry.session.id in
        let%map () =
          Session_registry.add_recovered t.registry ~session_id:id recovered_entry
        in
        (id, entry) :: recovered
      in
      let owned () =
        Option.value_map !pending ~default:recovered ~f:(fun entry ->
          (index_entry.session.id, entry) :: recovered)
      in
      let next =
        match step () with
        | Ok next -> Ok next
        | Error error as failure ->
          rollback (Session_registry.Cleanup_failure.rejected error) (owned ());
          failure
        | exception exn ->
          let backtrace = Stdlib.Printexc.get_raw_backtrace () in
          rollback (Session_registry.Cleanup_failure.raised exn backtrace) (owned ());
          Exn.raise_with_original_backtrace exn backtrace
      in
      (match next with
       | Ok next -> loop next rest
       | Error _ as failure -> failure)
  in
  loop [] (List.rev !ordered)
;;

let initialize_generated_layout t state ~staging_directory =
  let module Store = Agent_store in
  let open Result.Let_syntax in
  let%bind journal =
    Store.Journal.create
      ~env:t.env
      ~directory:(Filename.concat staging_directory "journal")
      ~max_payload_length:t.limits.max_journal_payload
      ~max_segment_bytes:t.limits.max_segment_bytes
      ~max_segment_frames:t.limits.max_segment_frames
  in
  let%bind writer =
    Store.Commit_writer.create
      ~sw:t.sw
      ~journal
      ~session_id:state.Agent_session.Session_state.identity.session_id
      ~next_transaction_sequence:1L
      ~previous_transaction_hash:None
      ~queue_capacity:t.limits.commit_queue_capacity
  in
  Exn.protect
    ~finally:(fun () -> Store.Commit_writer.close writer)
    ~f:(fun () ->
      let persistence =
        Agent_session.Session_persistence.create
          ~pending_archive:None
          ~before_commit:None
          ~retention_preflight:None
          ~limits:t.journal_document_limits
          ~archive_limits:t.document_limits
          ~restored:(Agent_session.Session_persistence.Restored.authored state)
          ~archive:(fun _ _ -> Error (corrupt "creation cannot archive history"))
          ~command_accepted:(fun _ _ -> ())
          ~writer
          ~durability:Flush
          ~previous_transaction_hash:None
      in
      let%bind transition =
        commit_creation t persistence state ~command_audit:None
        |> Result.map_error ~f:(fun error -> Store.Store_error.Corrupt error.message)
      in
      let state = transition.Agent_session.Session_transition.state in
      let%bind _ =
        Agent_session.Session_persistence.install_snapshot_at
          persistence
          ~env:t.env
          ~directory:(Filename.concat staging_directory "snapshot")
          ~max_payload_length:t.limits.snapshot_payload_limit
          ~transaction_hash:
            (Agent_session.Session_persistence.transaction_hash persistence)
          state
      in
      let%bind () =
        Store.Durable_file.sync_directory ~env:t.env ~path:staging_directory
      in
      Store.Session_store.Initial_projection.create
        ~metadata:(metadata state)
        ~entry:(index_entry state))
;;

let with_generated_creation_lock ?(protect = true) t f =
  let outcome =
    Eio.Mutex.use_rw ~protect t.generated_creation_mutex (fun () ->
      try Ok (f ()) with
      | exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ()))
  in
  match outcome with
  | Ok result -> result
  | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
;;

let workspace_retained t (state : Agent_session.Session_state.t) =
  let module Key = struct
    module T = struct
      type t = Agent_protocol.Id.Session.t [@@deriving compare, sexp]
    end

    include T
    include Comparator.Make (T)
  end
  in
  let module D = Agent_store.Delegation_store in
  let module P = Agent_protocol in
  D.with_records
    (Agent_store.Session_store.delegations t.store)
    ~max_records:t.limits.delegation_recovery_max_count
    ~max_bytes:t.limits.delegation_recovery_max_bytes
    ~f:(fun records ->
      (* Initial metadata precedes linking; clearing the pending-start bit follows
         runtime resource admission. Read index hints conservatively, without
         entering another actor while workspace maintenance holds this owner. *)
      let index = Agent_store.Session_store.session_index t.store in
      let open Result.Let_syntax in
      let%bind entries = Agent_store.Session_index.list_checked index in
      let by_id =
        Map.of_alist_exn
          (module Key)
          (List.map entries ~f:(fun entry ->
             entry.Agent_store.Session_index.Entry.session.id, entry))
      in
      Ok
        (List.exists records ~f:(fun record ->
           match record.D.stage, record.revocation, record.admission.lifetime with
           | Linked, None, Independent _ ->
             (match Map.find by_id record.admission.child_session_id with
              | Some entry ->
                (not entry.archived)
                && Agent_store.Session_archive_record.Admission.equal
                     entry.admission
                     Automatic
                && (entry.pending_initial_start
                    || P.Session.equal_desired_state entry.session.desired_state Running)
                && Option.equal
                     P.Id.Prompt_revision.equal
                     entry.session.prompt_revision
                     (Some record.admission.revision_id)
                && Option.equal
                     P.Id.Workspace_instance.equal
                     entry.session.workspace_instance
                     (Some state.spec.workspace_instance.id)
              | None -> false)
           | _ -> false)))
  |> Result.map_error ~f:protocol_of_store
;;

let load_independent_ancestors t reference =
  let open Result.Let_syntax in
  (* Run outside the registry loader mutex: stopped ancestors may have been
         evicted while this independent child was stopped. Load actors only;
         resource construction remains deferred to the child scope. *)
  let rec load_ancestors visited reference =
    let module D = Agent_store.Delegation_store in
    let%bind () =
      match
        List.length visited < t.limits.delegation_max_depth
        && not
             (List.mem
                visited
                reference.D.Reference.child_session_id
                ~equal:Agent_protocol.Id.Session.equal)
      with
      | true -> Ok ()
      | false ->
        Error
          (unavailable
             Permission_denied
             "delegation.ancestry_limit: invalid start ancestry")
    in
    let%bind record =
      D.resolve (Agent_store.Session_store.delegations t.store) reference
      |> Result.map_error ~f:protocol_of_store
    in
    let%bind () =
      match record.stage, record.revocation with
      | Linked, None -> Ok ()
      | _ ->
        Error
          (unavailable
             Permission_denied
             "delegation.not_linked: start ancestry is unlinked or revoked")
    in
    let%bind () = authorize_independent t record in
    let parent_id = record.key.parent_session_id in
    let%bind current =
      match Session_registry.find t.registry parent_id with
      | Some parent ->
        (* Snapshot retention permits committed metadata reads on its exact
           tuple. The Actor call may yield, so check that tuple on both sides. *)
        let check () =
          Session_registry.check_native_metadata_publication t.registry parent
        in
        let%bind () = check () in
        let%bind state = Agent_session.Session_actor.state parent.actor in
        let%map () = check () in
        state
      | None ->
        let%bind parent = Session_registry.load t.registry parent_id in
        Agent_session.Session_actor.state parent.actor
    in
    match current.spec.delegation with
    | None -> Ok ()
    | Some ancestor -> load_ancestors (reference.child_session_id :: visited) ancestor
  in
  let%bind admission =
    Agent_store.Delegation_store.resolve
      (Agent_store.Session_store.delegations t.store)
      reference
    |> Result.map_error ~f:protocol_of_store
  in
  match admission.admission.lifetime with
  | Owned | Invocation_owned _ -> Ok ()
  | Independent _ -> load_ancestors [] reference
;;

let prepare_session_start t entry =
  with_generated_creation_lock t (fun () ->
    let open Result.Let_syntax in
    let%bind state = Agent_session.Session_actor.state entry.Session_registry.actor in
    let%bind () =
      match state.spec.delegation with
      | None -> Ok ()
      | Some reference ->
        let%bind () = load_independent_ancestors t reference in
        let%bind parent, record = generated_parent_record t state in
        (match record.admission.lifetime with
         | Independent _ ->
           let%bind eligibility =
             prepare_independent_eligibility t ~parent ~check_request:(fun () -> Ok ())
           in
           let fingerprint =
             Independent_eligibility.fingerprint_state eligibility ~owner:parent.runtime
           in
           let%bind _ =
             generated_parent_with_fingerprint
               ~check_stop_epoch:false
               ~fingerprint
               t
               state
           in
           recheck_independent_eligibility t eligibility
         | Owned | Invocation_owned _ ->
           let%bind () =
             check_loaded_generated_parent
               ~check_stop_epoch:false
               ~fingerprint:(parent_authority_fingerprint t)
               t
               state
               ~parent
               ~record
           in
           let%bind current = Agent_session.Session_actor.state parent.actor in
           (match
              Option.equal Int64.equal state.parent_stop_epoch (Some current.stop_epoch)
            with
            | true -> Ok ()
            | false ->
              Delegation_lifecycle.stop_owned
                ~parent_stop_epoch:current.stop_epoch
                ~clock:(Eio.Stdenv.clock t.env)
                ~delegations:(Agent_store.Session_store.delegations t.store)
                ~reference
                ~actor:entry.actor
                ~runtime:entry.runtime
                ()
              |> Result.map ~f:ignore))
    in
    match Inference.Selection.view state.spec.inference_target with
    | Captured _ -> Ok ()
    | Unresolved ->
      let%bind migrate =
        Result.of_option
          t.inference_policy.migrate_inference_target
          ~error:
            (unavailable
               Migration_required
               "execution requires an explicitly approved persisted inference target")
      in
      let%bind target =
        migrate state.spec
        |> Result.map_error ~f:(fun error ->
          unavailable
            Migration_required
            (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
      in
      Agent_session.Session_actor.capture_inference_target
        entry.actor
        ~target
        ~limits:t.journal_document_limits
      |> Result.map ~f:ignore)
;;

let resume_generated_initial_start t entry =
  let module A = Agent_session.Session_actor in
  let module D = Agent_store.Delegation_store in
  let open Result.Let_syntax in
  let%bind state = A.state entry.Session_registry.actor in
  match state.pending_initial_start, state.spec.delegation with
  | false, _ -> Ok ()
  | true, None -> Error (corrupt "generated initial start has no delegation")
  | true, Some reference ->
    (* A temporarily queued or compacting ancestor must not turn a durable start
       request into a permanent failure. Terminal loss of authority is different. *)
    let rec ready ?eligibility depth ~require_execution reference =
      let%bind () =
        match depth < t.limits.delegation_max_depth with
        | true -> Ok ()
        | false ->
          Error
            (unavailable
               Permission_denied
               "initial start exceeds delegation ancestry limit")
      in
      let%bind record =
        D.resolve (Agent_store.Session_store.delegations t.store) reference
        |> Result.map_error ~f:protocol_of_store
      in
      match record.stage, record.revocation with
      | _, Some _ ->
        Error (unavailable Permission_denied "initial start delegation was revoked")
      | (Reserved | Artifact_installed | Child_installed), None -> Ok false
      | Linked, None ->
        let%bind () = authorize_independent t record in
        let%bind () =
          Option.value_map eligibility ~default:(Ok ()) ~f:(fun eligibility ->
            Independent_eligibility.check_record eligibility record)
        in
        let require_execution =
          match record.admission.lifetime with
          | Owned | Invocation_owned _ -> require_execution
          | Independent _ -> false
        in
        let%bind parent =
          Session_registry.find t.registry record.key.parent_session_id
          |> Result.of_option
               ~error:
                 (unavailable Permission_denied "initial start parent is unavailable")
        in
        let check_parent_state (current : Agent_session.Session_state.t) =
          let%bind () =
            Agent_session.Delegation_authority.check_invocation_owner record current
          in
          if
            require_execution
            && depth = 0
            && not
                 (Int64.equal
                    current.stop_epoch
                    (Option.value record.admission.parent_stop_epoch ~default:0L))
          then
            Error
              (unavailable
                 Permission_denied
                 "initial start parent stopped after admission")
          else Ok ()
        in
        let%bind current = A.state parent.actor in
        let%bind () = check_parent_state current in
        let%bind eligibility, current =
          match eligibility, record.admission.lifetime with
          | None, Independent _ ->
            let%bind prepared =
              prepare_independent_eligibility t ~parent ~check_request:(fun () ->
                let%bind current = A.state parent.actor in
                check_parent_state current)
            in
            let%bind () = recheck_independent_eligibility t prepared in
            let%bind current = A.state parent.actor in
            let%map () = check_parent_state current in
            Some prepared, current
          | Some _, _ | None, (Owned | Invocation_owned _) -> Ok (eligibility, current)
        in
        let%bind fingerprint =
          match eligibility with
          | None -> parent_authority_fingerprint t current
          | Some eligibility ->
            Independent_eligibility.fingerprint_state
              eligibility
              ~owner:parent.runtime
              current
        in
        let ready_parent () =
          match current.spec.delegation with
          | Some ancestor -> ready ?eligibility (depth + 1) ~require_execution ancestor
          | None ->
            let%map () =
              Option.value_map
                eligibility
                ~default:(Ok ())
                ~f:check_independent_eligibility_current
            in
            true
        in
        (match
           ( require_execution
           , ( current.lifecycle.desired
             , current.halted
             , current.failure
             , String.equal fingerprint record.admission.authority_sha256 ) )
         with
         | false, (_, _, _, true) -> ready_parent ()
         | true, (Running, false, None, true) ->
           (match current.lifecycle.observed with
            | Idle | Running_turn _ | Waiting_for_permission _ -> ready_parent ()
            | Stopped
            | Queued_for_slot
            | Starting
            | Recovering
            | Compacting _
            | Stopping
            | Failed _ -> Ok false)
         | _ ->
           Error (unavailable Permission_denied "initial start parent authority ended"))
    in
    let attempt () =
      let%bind () = load_independent_ancestors t reference in
      let%bind is_ready = ready 0 ~require_execution:true reference in
      match is_ready with
      | false -> Ok ()
      | true ->
        let%bind () = Runtime_owner.ensure_loaded entry.runtime in
        let%bind still_ready = ready 0 ~require_execution:true reference in
        (match still_ready with
         | false -> Ok ()
         | true ->
           A.start_initial_delegated
             ?expected_parent_stop_epoch:state.parent_stop_epoch
             entry.actor
             ~reference
           |> Result.map ~f:ignore)
    in
    (match attempt () with
     | Ok () -> Ok ()
     | Error failure
       when failure.retryable
            ||
            match failure.code with
            | Persistence_error | Journal_corrupt | Interrupted | Server_shutting_down ->
              true
            | _ -> false -> Error failure
     | Error failure ->
       (* Authority may have become temporarily unavailable while runtime loading
          yielded. Leave that intent pending instead of recording a terminal error. *)
       (match ready 0 ~require_execution:true reference with
        | Ok false -> Ok ()
        | Ok true | Error _ ->
          A.fail_initial_delegated entry.actor ~reference failure |> Result.map ~f:ignore))
;;

let resume_generated_initial_starts t =
  with_generated_creation_lock ~protect:false t (fun () ->
    match Agent_store.Session_store.list_sessions_checked t.store with
    | Error _ -> () (* Failed projection availability grants no automatic start. *)
    | Ok entries ->
      entries
      |> List.filter ~f:(fun entry ->
        entry.Agent_store.Session_index.Entry.pending_initial_start
        && (not entry.archived)
        && Agent_store.Session_archive_record.Admission.equal entry.admission Automatic)
      |> List.iter ~f:(fun indexed ->
        let entry =
          match Session_registry.find t.registry indexed.session.id with
          | Some entry -> Ok (Some entry)
          | None ->
            let open Result.Let_syntax in
            let module D = Agent_store.Delegation_store in
            (* A lost link acknowledgement may close a new actor before registry
             publication. Publish only a privately linked durable child here;
             unlinked creation stages remain unavailable to the scheduler. *)
            let%bind linked =
              D.with_records
                (Agent_store.Session_store.delegations t.store)
                ~max_records:t.limits.delegation_recovery_max_count
                ~max_bytes:t.limits.delegation_recovery_max_bytes
                ~f:(fun records ->
                  Ok
                    (List.exists records ~f:(fun record ->
                       D.equal_stage record.D.stage Linked
                       && Agent_protocol.Id.Session.equal
                            record.admission.child_session_id
                            indexed.session.id
                       && Option.equal
                            Agent_protocol.Id.Prompt_revision.equal
                            indexed.session.prompt_revision
                            (Some record.admission.revision_id))))
              |> Result.map_error ~f:protocol_of_store
            in
            (match linked with
             | false -> Ok None
             | true ->
               Session_registry.index t.registry indexed;
               Session_registry.load t.registry indexed.session.id
               |> Result.map ~f:Option.some)
        in
        match entry with
        | Error _ | Ok None -> ()
        | Ok (Some entry) ->
          ignore
            (resume_generated_initial_start t entry
             : (unit, Agent_protocol.Error.t) result)))
;;

let resume_selected_initial_starts t =
  let module A = Agent_session.Session_actor in
  let module D = Agent_store.Delegation_store in
  let open Result.Let_syntax in
  let rec ancestry_selected depth reference =
    if depth >= t.limits.delegation_max_depth
    then Error (corrupt "selected initial-start ancestry exceeds depth limit")
    else (
      let%bind record =
        D.resolve (Agent_store.Session_store.delegations t.store) reference
        |> Result.map_error ~f:protocol_of_store
      in
      match Session_registry.find t.registry record.key.parent_session_id with
      | None -> Ok false
      | Some parent when not (Session_registry.execution_selected t.registry parent) ->
        Ok false
      | Some parent ->
        let%bind state = A.state parent.actor in
        (match state.spec.delegation with
         | None -> Ok true
         | Some ancestor -> ancestry_selected (depth + 1) ancestor))
  in
  let resume entry =
    let%bind state = A.state entry.Session_registry.actor in
    match state.pending_initial_start, state.spec.delegation with
    | false, _ -> Ok ()
    | true, None -> resume_generated_initial_start t entry
    | true, Some reference ->
      let%bind selected = ancestry_selected 0 reference in
      if selected then resume_generated_initial_start t entry else Ok ()
  in
  with_generated_creation_lock ~protect:false t (fun () ->
    List.iter (Session_registry.execution_entries t.registry) ~f:(fun entry ->
      ignore (resume entry : (unit, Agent_protocol.Error.t) Result.t)))
;;

(* Source-specific admission runs under the parent's runtime lease. Everything
   after it uses the same durable reservation, child layout and publication path.
   These callbacks are host-owned, never supplied by a model or protocol client. *)
type child_creation_source =
  { artifact : Agent_store.Prompt_artifact_store.Artifact.t
  ; config : Chat_response.Config.t
  ; capability_pins : (string * string) list
  ; authored_tool : Agent_store.Delegation_store.Admission.authored_tool option
  ; request_sha256 : string
  ; install :
      artifacts:Agent_store.Prompt_artifact_store.t
      -> record:Agent_store.Delegation_store.record
      -> (Agent_store.Delegation_store.record, Agent_protocol.Error.t) result
  ; initial_history :
      session_id:Agent_protocol.Id.Session.t
      -> (History_entry.t list * int, Agent_protocol.Error.t) result
  }

let register_child_origin_frontier t parent ~bound ~record ~native_callback ~check_parent =
  let module A = Agent_session.Session_actor in
  let open Result.Let_syntax in
  let reference = Agent_store.Delegation_store.reference record in
  match bound, record.Agent_store.Delegation_store.admission.goal_origin with
  | None, None ->
    (* Historical lower omission remains Unknown. Retain the original ordinary
       creation/recovery path; never synthesize a new origin or positive slot. *)
    Ok None
  | Some _, None -> Error (unavailable Conflict "new child birth has no frozen origin")
  | (None | Some _), Some _ ->
    let%bind reservation =
      match bound with
      | Some bound ->
        A.observe_child_origin_reservation
          parent.Session_registry.actor
          ~source_owner:t.runtime_source_owner
          ~bound
          ~reference
      | None ->
        A.observe_retained_child_origin_reservation
          parent.actor
          ~source_owner:t.runtime_source_owner
          ~reference
    in
    let%map () =
      A.register_child_origin_reservation
        parent.actor
        ~reservation
        ~native_callback
        ~check_parent
    in
    Some reservation
;;

let import_child_origin_snapshot
      t
      parent
      child
      ~reservation
      ~native_callback
      ~check_parent
      ~before_init
  =
  let module A = Agent_session.Session_actor in
  let open Result.Let_syntax in
  match reservation with
  | None -> Ok ()
  | Some reservation ->
    let%bind () =
      if
        Option.exists
          parent.Session_registry.store_handle
          ~f:(Agent_store.Session_store.owns_handle t.store)
        && Option.exists
             child.Session_registry.store_handle
             ~f:(Agent_store.Session_store.owns_handle t.store)
        && Runtime_owner.belongs_to_actor parent.runtime parent.actor
        && Runtime_owner.belongs_to_actor child.runtime child.actor
      then Ok ()
      else Error (unavailable Conflict "child snapshot lost actual Factory allocation")
    in
    let%bind () =
      if not before_init
      then Ok ()
      else (
        let%bind state = A.state child.Session_registry.actor in
        if
          Agent_protocol.Session.equal_desired_state state.lifecycle.desired Stopped
          && not (Runtime_owner.is_loaded child.runtime)
        then Ok ()
        else
          Error
            (unavailable
               Conflict
               "new child accounting must be observed before runtime activation"))
    in
    let%bind observation = A.observe_child_origin_usage child.actor ~reservation in
    let%map _ =
      A.import_child_origin_usage
        parent.Session_registry.actor
        ~reservation
        ~observation
        ~native_callback
        ~check_parent
    in
    ()
;;

(* Private creation-only bridge. [child] is the actual allocation retained by
   with_uninstalled_recovery_entry; no caller-supplied public entry reaches here.
   Parent/child authority remains the existing creation policy and native borrow.
   The new ACK records only an Unobserved immutable immediate-child association. *)
let register_installed_child ?native_callback t parent child ~reference ~check_parent =
  let module S = Agent_store.Session_store in
  let module P = Agent_protocol in
  let module A = Agent_session.Session_actor in
  let open Result.Let_syntax in
  let%bind () =
    match parent.Session_registry.store_handle, child.Session_registry.store_handle with
    | Some parent_handle, Some child_handle
      when S.owns_handle t.store parent_handle
           && S.owns_handle t.store child_handle
           && P.Id.Session.equal
                (S.Handle.session_id parent_handle)
                reference.Agent_store.Delegation_store.Reference.key.parent_session_id
           && P.Id.Session.equal
                (S.Handle.session_id child_handle)
                reference.child_session_id
           && Runtime_owner.belongs_to_actor parent.runtime parent.actor
           && Runtime_owner.belongs_to_actor child.runtime child.actor ->
      check_registered_owner
        t
        parent
        ~session:
          (P.Session_ref.create
             ~server_id:(S.server_id t.store)
             ~session_id:(S.Handle.session_id parent_handle))
    | (Some _ | None), (Some _ | None) ->
      Error (unavailable Conflict "installed child lost its actual Factory allocation")
  in
  let%bind record =
    Agent_store.Delegation_store.resolve (S.delegations t.store) reference
    |> Result.map_error ~f:protocol_of_store
  in
  match record.admission.goal_origin with
  | Some _ ->
    (* The pre-initializer parent frontier already owns this exact slot. Refresh
       original permission through the retained external observation, then finite
       no-op consume; do not re-enter the legacy post-install Store handlers. *)
    register_child_origin_frontier
      t
      parent
      ~bound:None
      ~record
      ~native_callback
      ~check_parent
    |> Result.map ~f:ignore
  | None ->
    let%bind proof =
      A.observe_child_installation
        child.actor
        ~source_owner:t.runtime_source_owner
        ~reference
    in
    A.register_child_installation
      ?native_callback
      parent.actor
      ~source_owner:t.runtime_source_owner
      ~child:proof
      ~check_parent
      ~max_children:t.limits.delegation_recovery_max_count
      ~max_encoded_bytes:t.limits.delegation_recovery_max_bytes
;;

(* Called only under the actual parent's existing runtime lease. The callback
   is installed from that runtime's original Delegation_authority, not from DATA. *)
let prepare_native_child_origin t parent runtime borrowed ~capabilities =
  let module A = Agent_session.Session_actor in
  let module N = Agent_session.Native_tool_invocation in
  let module C = Chat_response.Tool_capability in
  let open Result.Let_syntax in
  let context = (N.borrowed_invocation borrowed).context in
  let%bind binding =
    C.find capabilities ~name:context.tool_name
    |> Result.map_error ~f:(fun error -> unavailable Permission_denied error.C.message)
  in
  let%bind admission = N.Admission.capture borrowed ~binding in
  let%bind state = A.state parent.Session_registry.actor in
  let%bind ancestry =
    match state.spec.delegation, runtime.Agent_session.Runtime_builder.check_ancestry with
    | None, _ -> Ok None
    | Some _, Some check -> Result.map (check ()) ~f:Option.some
    | Some _, None ->
      Error
        (unavailable
           Permission_denied
           "delegated child creation has no retained ancestry owner")
  in
  A.prepare_native_child_origin
    parent.actor
    ~source_owner:t.runtime_source_owner
    ~admission
    ~binding
    ~ancestry
;;

let validate_child_goal_origin (state : Agent_session.Session_state.t) record =
  let module G = Agent_session.Goal_descendants in
  let open Result.Let_syntax in
  let%bind () =
    if
      Agent_store.Delegation_store.equal_stage
        record.Agent_store.Delegation_store.stage
        Linked
      || Agent_protocol.Session.equal_desired_state state.lifecycle.desired Stopped
    then Ok ()
    else Error (corrupt "unlinked child cannot recover into an active runtime")
  in
  match
    record.Agent_store.Delegation_store.admission.goal_origin, state.goal_descendants
  with
  | None, None -> Ok ()
  | None, Some accounting when Option.is_none (G.origin accounting) -> Ok ()
  | Some expected, Some accounting
    when Option.exists
           (G.origin accounting)
           ~f:(Agent_store.Delegation_goal_origin.equal expected) -> Ok ()
  | None, Some _ | Some _, (None | Some _) ->
    Error (corrupt "child descendant accounting differs from its frozen lower origin")
;;

let check_child_pre_link_runtime record (entry : Session_registry.entry) =
  if
    Agent_store.Delegation_store.equal_stage
      record.Agent_store.Delegation_store.stage
      Linked
    || not (Runtime_owner.is_loaded entry.runtime)
  then Ok ()
  else Error (corrupt "unlinked child already has a loaded runtime")
;;

type manual_child_admission =
  { check_current : unit -> (unit, Agent_protocol.Error.t) result
  ; check_state : Agent_session.Session_state.t -> (unit, Agent_protocol.Error.t) result
  ; reserving : unit -> unit
  }

let create_delegated_session
      ?(start_immediately = false)
      ?(lifetime = Owned)
      ?invocation_owner
      ?native_callback
      ?origin_preparation
      ?manual_admission
      t
      ~parent_session_id
      ~idempotency_key
      ~display_name
      ~prepare_source
  =
  let module P = Agent_protocol in
  let module A = Agent_session.Session_actor in
  let module State = Agent_session.Session_state in
  let module C = Chat_response.Tool_capability in
  let module D = Agent_store.Delegation_store in
  let module S = Agent_store.Session_store in
  let open Result.Let_syntax in
  let run () =
    let%bind borrowed_parent =
      if not (Session_registry.lifecycle_reserved t.registry parent_session_id)
      then Ok None
      else (
        let conflict = unavailable Conflict "parent lifecycle is reserved" in
        match native_callback, Session_registry.find t.registry parent_session_id with
        | Some borrowed, Some parent
          when t.qualify_chatml_extensions
               && not (Session_registry.blocks_owned_execution t.registry parent) ->
          let module Native = Agent_session.Native_tool_invocation in
          let context = (Native.borrowed_invocation borrowed).context in
          if P.Id.Session.equal context.session_id parent_session_id
          then (
            let session =
              P.Session_ref.create
                ~server_id:(S.server_id t.store)
                ~session_id:parent_session_id
            in
            let proof =
              let%bind () = check_registered_owner t parent ~session in
              let%bind selected = Native.borrowed_capabilities borrowed in
              let%bind binding =
                C.find selected ~name:context.tool_name
                |> Result.map_error ~f:(fun _ -> conflict)
              in
              let%bind () = Native.require_native_admission borrowed ~binding in
              let%map () = Native.check_borrowed_effect_current borrowed in
              Some parent
            in
            Result.map_error proof ~f:(fun _ -> conflict))
          else Error conflict
        | (Some _ | None), (Some _ | None) -> Error conflict)
    in
    let%bind admitted_lifetime = requested_lifetime t lifetime in
    let%bind admitted_lifetime =
      match admitted_lifetime, invocation_owner with
      | lifetime, None -> Ok lifetime
      | D.Admission.Owned, Some invocation_id ->
        Ok (D.Admission.Invocation_owned { invocation_id })
      | (Invocation_owned _ | Independent _), Some _ ->
        Error
          (unavailable
             Invalid_request
             "one-off ownership cannot be combined with independent lifetime")
    in
    let%bind parent =
      match
        ( t.qualify_chatml_extensions
        , Option.first_some
            borrowed_parent
            (Session_registry.find t.registry parent_session_id) )
      with
      | true, Some parent -> Ok parent
      | _ ->
        Error (unavailable Invalid_state "generated creation requires a qualified parent")
    in
    let with_resources f =
      match invocation_owner, native_callback with
      | None, None -> Runtime_owner.with_background_runtime parent.runtime f
      | None, Some borrowed ->
        let invocation =
          Agent_session.Native_tool_invocation.borrowed_invocation borrowed
        in
        Runtime_owner.with_execution_runtime
          parent.runtime
          ~owner:(Agent_protocol.Job.Invocation invocation.context.id)
          f
      | Some invocation_id, _ ->
        Runtime_owner.with_execution_runtime
          parent.runtime
          ~owner:(Agent_protocol.Job.Invocation invocation_id)
          f
    in
    with_resources (fun runtime ->
      let%bind before = A.state parent.actor in
      let%bind moderator =
        parent_moderation_source_for_state before ~read:(fun () ->
          Agent_session.Runtime_builder.moderation_source runtime)
      in
      let%bind authority_sha256 =
        Agent_session.Delegation_authority.fingerprint ?moderator before
      in
      let check_immediate_parent ~fingerprint (current : State.t) =
        (* Publication calls this from the actor checkpoint. The runtime lease
           retains the captured immutable policy source; never reacquire its owner
           here, since the idle scheduler may hold it while waiting for this actor. *)
        let%bind () =
          Option.value_map manual_admission ~default:(Ok ()) ~f:(fun admission ->
            admission.check_state current)
        in
        let%bind fingerprint = fingerprint current in
        let%bind () =
          match invocation_owner with
          | None -> Ok ()
          | Some id ->
            (match
               List.find current.invocations ~f:(fun invocation ->
                 P.Id.Invocation.equal invocation.P.Invocation.context.id id)
             with
             | Some { status = Dispatching; _ } -> Ok ()
             | _ ->
               Error
                 (unavailable Permission_denied "one-off invoking tool call has ended"))
        in
        match current.State.lifecycle.desired, current.halted, current.failure with
        | Running, false, None
          when String.equal fingerprint authority_sha256
               && Int64.equal current.stop_epoch before.stop_epoch -> Ok ()
        | _ ->
          Error
            (unavailable Permission_denied "parent no longer permits generated creation")
      in
      let strict_fingerprint =
        Agent_session.Delegation_authority.fingerprint ?moderator
      in
      let%bind () = check_immediate_parent ~fingerprint:strict_fingerprint before in
      let check_native () =
        let%bind () =
          Option.value_map manual_admission ~default:(Ok ()) ~f:(fun admission ->
            admission.check_current ())
        in
        Option.value_map
          native_callback
          ~default:(Ok ())
          ~f:Agent_session.Native_tool_invocation.check_borrowed_effect_current
      in
      let check_request () =
        let%bind () = check_native () in
        let%bind current = A.state parent.actor in
        let%bind () = check_immediate_parent ~fingerprint:strict_fingerprint current in
        check_native ()
      in
      let check_ancestry eligibility =
        let%bind () = recheck_independent_eligibility t eligibility in
        check_native ()
      in
      let%bind eligibility =
        match lifetime with
        | Owned -> Ok None
        | Independent ->
          let%bind eligibility =
            prepare_independent_eligibility
              ?retained_sources:runtime.retained_ancestor_sources
              t
              ~parent
              ~check_request
          in
          let%map () = check_ancestry eligibility in
          Some eligibility
      in
      let check_publication () =
        let%bind () = check_native () in
        Option.value_map
          eligibility
          ~default:(Ok ())
          ~f:Independent_eligibility.check_reservations
      in
      let check_parent_facts current =
        match eligibility with
        | None -> check_immediate_parent ~fingerprint:strict_fingerprint current
        | Some eligibility ->
          let%bind () = Independent_eligibility.check_current eligibility in
          check_immediate_parent
            ~fingerprint:
              (Independent_eligibility.fingerprint_state
                 eligibility
                 ~owner:parent.runtime)
            current
      in
      let check_parent current =
        let%bind () = check_publication () in
        check_parent_facts current
      in
      let recheck_eligibility () =
        match eligibility with
        | None -> check_native ()
        | Some eligibility ->
          let%bind () = check_request () in
          check_ancestry eligibility
      in
      let%bind principal_id =
        Result.of_option
          before.identity.creating_principal
          ~error:
            (unavailable Permission_denied "generated creation needs a durable principal")
      in
      let%bind native =
        Result.of_option
          runtime.Agent_session.Runtime_builder.native_runtime
          ~error:(unavailable Invalid_state "parent native resources are unavailable")
      in
      let%bind capabilities =
        Lazy.force native.capabilities
        |> Result.map_error ~f:(fun error ->
          unavailable Permission_denied error.C.message)
      in
      (* Resolve the actual durable scoped key before a source callback can read
         current files. Existing authored admission must restore its recorded
         artifact; it cannot select a newer File revision on retry. *)
      let key : D.Key.t =
        { parent_session_id
        ; parent_generation = before.identity.generation
        ; principal_id
        ; idempotency_key
        }
      in
      let ledger = S.delegations t.store in
      let%bind existing = D.find ledger key |> Result.map_error ~f:protocol_of_store in
      let%bind () =
        match existing with
        | Some { revocation = Some _; _ } ->
          Error (unavailable Permission_denied "generated admission was revoked")
        | None | Some { revocation = None; _ } -> Ok ()
      in
      let%bind bound, child_session_id, transaction_id, goal_origin =
        match existing with
        | Some _ when Option.is_some manual_admission ->
          Error (unavailable Conflict "fresh Run already has an original child")
        | Some record ->
          Ok
            ( None
            , record.admission.child_session_id
            , record.admission.transaction_id
            , record.admission.goal_origin )
        | None ->
          let%bind preparation =
            match origin_preparation, native_callback with
            | Some preparation, _ -> Ok preparation
            | None, Some borrowed ->
              prepare_native_child_origin t parent runtime borrowed ~capabilities
            | None, None ->
              A.prepare_unrelated_child_origin
                parent.actor
                ~source_owner:t.runtime_source_owner
          in
          let child_session_id = P.Id.Session.create () in
          let transaction_id = P.Id.Transaction.create () in
          let%map bound =
            A.bind_child_origin
              parent.actor
              ~preparation
              ~key
              ~child_session_id
              ~transaction_id
          in
          ( Some bound
          , child_session_id
          , transaction_id
          , Some (A.Child_origin.Bound.origin bound) )
      in
      let%bind source = prepare_source ~runtime ~capabilities ~existing in
      let artifact = source.artifact in
      let%bind parent_target =
        match Inference.Selection.view before.spec.inference_target with
        | Captured target -> Ok target
        | Unresolved ->
          Error
            (unavailable
               Migration_required
               "child creation requires the parent's explicit inference migration")
      in
      let%bind inference_target =
        Chat_response.Inference_config.apply_overrides
          parent_target
          source.config
          ~limits:t.document_limits
        |> Result.map_error ~f:(fun error ->
          unavailable
            Invalid_request
            (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
      in
      let execution_host, liveness =
        match manual_admission, before.spec.protocol.execution_host with
        | Some _, Embedded -> P.Session.Embedded, P.Session.Process_bound
        | _ -> Daemon, Detached
      in
      let%bind protocol =
        P.Session.Spec.create
          ~execution_host
          ~prompt:(Generated artifact.revision_id)
          ~workspace:before.spec.protocol.workspace
          ~liveness
          ~persistence:Durable
          ~permission_profile:before.spec.permission_profile
          ~start_immediately
          ?display_name
          ~labels:[]
          ()
      in
      let candidate : D.Admission.t =
        { child_session_id
        ; revision_id = artifact.revision_id
        ; transaction_id
        ; manifest_sha256 = artifact.manifest_sha256
        ; parent_revision_id = before.spec.prompt_revision_id
        ; parent_stop_epoch = Some before.stop_epoch
        ; authored_tool = source.authored_tool
        ; goal_origin
        ; captured_recurrence = None
        ; authority_sha256
        ; capability_pins = source.capability_pins
        ; lifetime = admitted_lifetime
        ; created_at = artifact.created_at
        ; inference_target = Some inference_target
        }
      in
      Eio.Fiber.check ();
      let%bind () = recheck_eligibility () in
      Eio.Cancel.protect (fun () ->
        let module Guard = struct
          exception Denied of P.Error.t
        end
        in
        let before_write =
          Option.map manual_admission ~f:(fun admission () ->
            match admission.check_current () with
            | Ok () -> admission.reserving ()
            | Error error -> raise (Guard.Denied error))
        in
        let%bind reservation =
          try
            D.reserve
              ?before_write
              ledger
              ~key
              ~request_sha256:source.request_sha256
              ~admission:candidate
              ~max_records:t.limits.delegation_recovery_max_count
              ~max_bytes:t.limits.delegation_recovery_max_bytes
            |> Result.map_error ~f:protocol_of_store
          with
          | Guard.Denied error -> Error error
        in
        let%bind record =
          match reservation with
          | Replay _ when Option.is_some manual_admission ->
            Error (unavailable Conflict "fresh Run already has an original child")
          | (New record | Replay record) when Option.is_none record.revocation ->
            Ok record
          | New _ | Replay _ ->
            Error (unavailable Permission_denied "generated admission was revoked")
          | Conflict _ ->
            Error (unavailable Conflict "generated creation key has different inputs")
        in
        let%bind () =
          match record.stage with
          | Linked -> Ok ()
          | Reserved | Artifact_installed | Child_installed ->
            (match
               Int64.equal
                 before.stop_epoch
                 (Option.value record.admission.parent_stop_epoch ~default:0L)
             with
             | true -> Ok ()
             | false ->
               let%bind _ =
                 D.revoke_unfinished ledger record Parent_stopped
                 |> Result.map_error ~f:protocol_of_store
               in
               Error
                 (unavailable
                    Permission_denied
                    "parent stopped since generated creation admission"))
        in
        let%bind () =
          match
            ( record.admission.lifetime
            , String.equal record.admission.authority_sha256 authority_sha256 )
          with
          | (Owned | Invocation_owned _ | Independent _), true ->
            authorize_independent t record
          | _ ->
            Error (unavailable Permission_denied "reserved parent authority has changed")
        in
        (* Lower reserve is now durable; parent frontier must ACK before source
           installation, child physical initialization, recovery or publication. *)
        let%bind birth_reservation =
          register_child_origin_frontier
            t
            parent
            ~bound
            ~record
            ~native_callback
            ~check_parent
        in
        let%bind artifacts =
          Agent_store.Prompt_artifact_store.create
            ~env:t.env
            ~root:(Agent_store.Data_root.prompt_artifacts_path (S.data_root t.store))
          |> Result.map_error ~f:protocol_of_store
        in
        let%bind () = recheck_eligibility () in
        let%bind record = source.install ~artifacts ~record in
        let reference = D.reference record in
        let child_id = record.admission.child_session_id in
        let verify (state : State.t) =
          match state.State.spec.delegation with
          | Some actual when D.Reference.equal reference actual ->
            let%bind () = validate_child_goal_origin state record in
            validate_delegated_target state record
          | _ -> Error (corrupt "generated child does not match its creation reservation")
        in
        let%bind entry, fresh =
          match Session_registry.find t.registry child_id with
          | Some entry ->
            let%bind () = check_child_pre_link_runtime record entry in
            let%map () = A.state entry.actor |> Result.bind ~f:verify in
            entry, false
          | None ->
            let actor_lock_nonce =
              P.Id.Transaction.create () |> P.Id.Transaction.to_string
            in
            let%bind handle =
              match S.open_session t.store ~sw:t.sw ~actor_lock_nonce child_id with
              | Ok handle -> Ok handle
              | Error (Missing _)
                when D.equal_stage record.stage Child_installed
                     || D.equal_stage record.stage Linked ->
                Error
                  (unavailable
                     Session_not_found
                     "retained generated child is no longer available")
              | Error (Missing _) ->
                let%bind history, next = source.initial_history ~session_id:child_id in
                let%bind inference_target =
                  (match record.admission.inference_target with
                   | Some target ->
                     Inference.Selection.captured target ~limits:t.document_limits
                   | None -> Inference.Selection.unresolved ~limits:t.document_limits)
                  |> Result.map_error ~f:(fun error ->
                    unavailable
                      Invalid_state
                      (Sexp.to_string_hum (Inference.Request.Error.sexp_of_t error)))
                in
                let initial =
                  State.create
                    ~identity:
                      { session_id = child_id
                      ; display_name
                      ; creating_principal = Some principal_id
                      ; created_at = record.admission.created_at
                      ; updated_at = record.admission.created_at
                      ; labels = []
                      ; generation = 0
                      ; metadata_revision = 0L
                      ; organization = Agent_protocol.Session_organization.Values.empty
                      }
                    ~spec:
                      { before.spec with
                        protocol =
                          { protocol with
                            prompt = Generated record.admission.revision_id
                          }
                      ; prompt_definition_id = None
                      ; prompt_revision_id = record.admission.revision_id
                      ; configuration_revision = 0L
                      ; inference_target
                      ; delegation = Some reference
                      ; quota_key = None
                      }
                    ~initial_history:
                      (List.map history ~f:Agent_session.History_codec.to_protocol)
                in
                let initial =
                  { initial with
                    lifecycle = { desired = Stopped; observed = Stopped }
                  ; pending_initial_start = start_immediately
                  ; parent_stop_epoch =
                      Some (Option.value record.admission.parent_stop_epoch ~default:0L)
                  ; conversation =
                      { initial.conversation with
                        next_history_sequence = Int64.of_int next
                      ; reserved_history_through = Int64.of_int next
                      }
                  }
                in
                let%bind initial =
                  initialize_child_accounting
                    t
                    ~goal_origin:record.admission.goal_origin
                    initial
                in
                let%bind () = State.validate initial in
                S.create_session_initialized
                  t.store
                  ~sw:t.sw
                  ~transaction_id:record.admission.transaction_id
                  ~actor_lock_nonce
                  ~initialize:(initialize_generated_layout t initial)
                |> Result.map_error ~f:protocol_of_store
              | Error error -> Error (protocol_of_store error)
            in
            (match
               let%bind archived =
                 S.is_archived t.store handle |> Result.map_error ~f:protocol_of_store
               in
               let%bind () =
                 match archived with
                 | false -> Ok ()
                 | true ->
                   Error
                     (unavailable
                        Session_not_found
                        "retained generated child is archived")
               in
               let%bind initial = initial_recovery_state t handle in
               let%bind () = verify initial in
               let%map entry = recover_open_handle t handle in
               entry, true
             with
             | Ok _ as success -> success
             | Error _ as failure ->
               close_unretained_handle_after_failure t handle;
               failure)
        in
        let publication () =
          let%bind () =
            Agent_store.Durable_file.sync_directory
              ~env:t.env
              ~path:(Agent_store.Data_root.sessions_path (S.data_root t.store))
            |> Result.map_error ~f:protocol_of_store
          in
          let%bind () = recheck_eligibility () in
          let%bind record =
            D.advance ledger record Child_installed
            |> Result.map_error ~f:protocol_of_store
          in
          let%bind () =
            register_installed_child
              ?native_callback
              t
              parent
              entry
              ~reference
              ~check_parent
          in
          let%bind () = recheck_eligibility () in
          A.checkpoint parent.actor ~persist:(fun current ->
            (* A transient reservation is not a permanent authority change. *)
            let%bind () = check_publication () in
            match check_parent_facts current with
            | Ok () ->
              D.advance ledger record Linked
              |> Result.map ~f:ignore
              |> Result.map_error ~f:protocol_of_store
            | Error error ->
              let reason =
                match current.lifecycle.desired with
                | _ when not (Int64.equal current.stop_epoch before.stop_epoch) ->
                  D.Parent_stopped
                | Stopped -> D.Parent_stopped
                | Running -> Authority_changed
              in
              let%bind _ =
                D.revoke_unfinished ledger record reason
                |> Result.map_error ~f:protocol_of_store
              in
              Error error)
        in
        with_uninstalled_recovery_entry
          t
          entry
          ~session_id:child_id
          ~fresh
          (fun ~installed ->
             let%bind () =
               import_child_origin_snapshot
                 t
                 parent
                 entry
                 ~reservation:birth_reservation
                 ~native_callback
                 ~check_parent
                 ~before_init:(not (D.equal_stage record.stage Linked))
             in
             let%bind () = publication () in
             let%bind () =
               match fresh with
               | false -> Ok ()
               | true -> Session_registry.add t.registry ~session_id:child_id entry
             in
             let%bind () = installed () in
             let%map () = resume_generated_initial_start t entry in
             entry)))
  in
  (* Serialize the exact key while fresh source acquisition remains cancellable.
     Reservation and durable publication have their own protected phase above. *)
  with_generated_creation_lock ~protect:false t run
;;

module Recurrence_child = struct
  type t =
    { session : Agent_protocol.Session_ref.t
    ; reference : Agent_store.Delegation_store.Reference.t
    }

  let session t = t.session
  let reference t = t.reference
end

module Recurrence_effect_guard = struct
  (* Existing owner checkpoints return unit. This private bridge preserves a
     typed denial without classifying arbitrary callback/cancellation failures. *)
  exception Denied of Agent_protocol.Error.t

  let run check f =
    let checkpoint () =
      Eio.Fiber.check ();
      match check () with
      | Ok () -> ()
      | Error error -> raise (Denied error)
    in
    try
      checkpoint ();
      f checkpoint
    with
    | Denied error -> Error error
  ;;
end

let create_recurrence_child t ~parent ~permit =
  let module P = Agent_protocol in
  let module A = Agent_session in
  let module Actor = A.Session_actor in
  let module Checked = Actor.Recurrence_creation.Checked in
  let module R = A.Recurrence_child_reservation in
  let module D = Agent_store.Delegation_store in
  let module S = Agent_store.Session_store in
  let module Artifact = Agent_store.Prompt_artifact_store in
  let module Parent = A.Recurrence_target.Parent in
  let open Result.Let_syntax in
  let row = Actor.Recurrence_creation.reservation permit in
  let parent_session =
    R.occurrence row
    |> A.Recurrence_identity.Occurrence.definition
    |> A.Recurrence_identity.Definition.controller
  in
  let parent_id = P.Session_ref.session_id parent_session in
  let run () =
    with_catalog_admission t ~f:(fun () ->
      let%bind () = check_registered_entry t parent ~session:parent_session in
      let refresh () =
        let%bind checked = Actor.check_recurrence_creation parent.actor permit in
        let%bind state = Actor.state parent.actor in
        let definition = Checked.definition checked in
        let%bind () =
          match A.Recurrence_target.view (A.Recurrence_definition.target definition) with
          | Existing_session _ ->
            Error
              (unavailable
                 Invalid_request
                 "recurrence child requires captured fresh target")
          | Fresh_child
              { artifact = _; definition; parent = captured; mode = _; source_kind = _ }
            ->
            let%bind profile =
              permission_profile t (Parent.permission_profile captured)
            in
            let workspace = Parent.workspace captured in
            let workspace_allowed =
              Option.exists workspace.definition_id ~f:(fun id ->
                Option.is_some (Catalogs.find_workspace t.catalogs id)
                && A.Prompt_definition.allows_workspace definition id)
            in
            if
              t.qualify_chatml_extensions
              && definition.enabled
              && P.Principal.has_scope (Checked.principal checked) Create_sessions
              && (not (Session_registry.lifecycle_reserved t.registry parent_id))
              && workspace_allowed
              && Recurrence_parent_configuration.matches captured state.spec
              && String.equal
                   profile.revision_digest
                   (Parent.permission_profile_digest captured)
            then Ok ()
            else
              Error
                (unavailable
                   Permission_denied
                   "captured recurrence selectors no longer match current \
                    host/controller policy")
        in
        let%map () = Checked.check_current checked in
        checked, state
      in
      let%bind checked, before = refresh () in
      let definition = Checked.definition checked in
      let%bind artifact, captured_definition, captured_parent, source_kind =
        match A.Recurrence_target.view (A.Recurrence_definition.target definition) with
        | Fresh_child { artifact; definition; parent; mode = _; source_kind } ->
          Ok
            ( Agent_store.Captured_prompt_artifact.value artifact
            , definition
            , parent
            , source_kind )
        | Existing_session _ ->
          Error (unavailable Invalid_request "recurrence target is not a fresh child")
      in
      Runtime_owner.with_loaded_runtime parent.runtime (fun runtime ->
        let%bind native =
          Result.of_option
            runtime.A.Runtime_builder.native_runtime
            ~error:
              (unavailable
                 Invalid_state
                 "recurrence parent native bindings are unavailable")
        in
        let%bind capabilities =
          Lazy.force native.capabilities
          |> Result.map_error ~f:(fun error ->
            unavailable Permission_denied error.Chat_response.Tool_capability.message)
        in
        let%bind selected =
          match source_kind with
          | Artifact -> Ok capabilities
          | Authored_tool selector ->
            let%bind prepared =
              Authored_resources.find
                t.authored_resources
                ~public:capabilities
                ~name:selector.name
            in
            let%bind () =
              Recurrence_authored_source.check_artifact prepared ~selector ~artifact
            in
            Recurrence_authored_source.capabilities prepared
        in
        let%bind _ =
          Chat_response.Background_request.rebind_capabilities
            ~pins:(Parent.capability_pins captured_parent)
            ~capabilities:selected
        in
        let source_fingerprint = Chat_response.Tool_capability.fingerprint selected in
        let refresh () =
          let%bind checked, state = refresh () in
          let%bind current =
            match source_kind with
            | Artifact -> Ok capabilities
            | Authored_tool selector ->
              let%bind prepared =
                Authored_resources.find
                  t.authored_resources
                  ~public:capabilities
                  ~name:selector.name
              in
              let%bind () =
                if
                  String.equal
                    selector.source_sha256
                    (A.Authored_agent_source.fingerprint prepared.source)
                then Ok ()
                else
                  Error
                    (unavailable
                       Permission_denied
                       "captured authored source changed before child publication")
              in
              Recurrence_authored_source.capabilities prepared
          in
          let%bind () =
            if
              String.equal
                source_fingerprint
                (Chat_response.Tool_capability.fingerprint current)
            then Ok ()
            else
              Error
                (unavailable
                   Permission_denied
                   "captured child resource selection changed")
          in
          let%bind _ =
            Chat_response.Background_request.rebind_capabilities
              ~pins:(Parent.capability_pins captured_parent)
              ~capabilities:current
          in
          let%map () = Checked.check_current checked in
          checked, state
        in
        let%bind moderator =
          match before.moderator, before.lifecycle.desired with
          | None, _ -> Ok None
          | Some _, Stopped ->
            Error
              (unavailable
                 Permission_denied
                 "stopped parent moderation cannot be activated for a child")
          | Some _, Running ->
            let module M = Chat_response.Moderator_manager in
            (match runtime.moderator_manager with
             | Some manager when Option.is_some (M.extension_definition manager) ->
               Ok (M.invocation_observer manager)
             | None | Some _ ->
               Error
                 (unavailable
                    Permission_denied
                    "loaded parent moderation source is unavailable"))
        in
        let%bind authority_sha256 =
          A.Delegation_authority.fingerprint ?moderator before
        in
        let%bind () =
          A.Workspace_resolver.verify_available
            ~env:t.env
            (Parent.workspace captured_parent)
          |> Result.map_error ~f:protocol_of_store
        in
        let%bind artifacts =
          Artifact.open_existing
            ~env:t.env
            ~root:(Agent_store.Data_root.prompt_artifacts_path (S.data_root t.store))
          |> Result.map_error ~f:protocol_of_store
        in
        let%bind config =
          A.Prompt_revision_builder.captured_config
            ?content_limits:t.content_limits
            ~logical_tree:(Artifact.materialized_tree artifacts artifact.revision_id)
            artifact
          |> Result.map_error ~f:(fun diagnostics ->
            unavailable
              Prompt_unavailable
              (List.map
                 diagnostics
                 ~f:(fun (diagnostic : A.Prompt_revision_builder.Diagnostic.t) ->
                   diagnostic.message)
               |> String.concat ~sep:"\n"))
        in
        let%bind parent_target =
          match Inference.Selection.view (Parent.inference_selection captured_parent) with
          | Captured target -> Ok target
          | Unresolved ->
            Error
              (unavailable
                 Migration_required
                 "captured recurrence inference target is unresolved")
        in
        let%bind target =
          Chat_response.Inference_config.apply_overrides
            parent_target
            config
            ~limits:t.document_limits
          |> Result.map_error ~f:(fun error ->
            unavailable
              Invalid_request
              (Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error)))
        in
        let%bind inference_target =
          Inference.Selection.captured target ~limits:t.document_limits
          |> Result.map_error ~f:(fun error ->
            unavailable
              Invalid_request
              (Sexp.to_string_hum (Inference.Request.Error.sexp_of_t error)))
        in
        let%bind protocol =
          P.Session.Spec.create
            ~execution_host:Daemon
            ~prompt:(Generated artifact.revision_id)
            ~workspace:before.spec.protocol.workspace
            ~liveness:Detached
            ~persistence:Durable
            ~permission_profile:(Parent.permission_profile captured_parent)
            ~start_immediately:false
            ~display_name:captured_definition.config_name
            ~labels:[]
            ()
        in
        let initial_spec : A.Session_state.Spec.t =
          { protocol
          ; prompt_definition_id = None
          ; root_invocation =
              A.Recurrence_child_origin.root_invocation_for_source
                ~source_kind
                captured_definition
          ; prompt_revision_id = artifact.revision_id
          ; configuration_revision = 0L
          ; inference_target
          ; delegation = None
          ; workspace_instance = Parent.workspace captured_parent
          ; permission_profile = Parent.permission_profile captured_parent
          ; permission_profile_digest = Parent.permission_profile_digest captured_parent
          ; runtime_policy = Parent.runtime_policy captured_parent
          ; quota_key = None
          }
        in
        let%bind captured_recurrence =
          A.Recurrence_child_origin.create definition ~reservation:row ~initial_spec
        in
        let%bind key = R.delegation_key row in
        let ledger = S.delegations t.store in
        let%bind existing = D.find ledger key |> Result.map_error ~f:protocol_of_store in
        let%bind bound, goal_origin =
          match existing with
          | Some record ->
            let%bind origin = A.Recurrence_child_origin.of_record record in
            let%map () =
              A.Recurrence_child_origin.validate_definition origin definition
            in
            None, record.admission.goal_origin
          | None ->
            let%bind ancestry =
              match
                A.Recurrence_definition.goal_binding definition, before.spec.delegation
              with
              | Unbound, _ | Controller_goal _, None -> Ok None
              | Controller_goal _, Some _ ->
                (match runtime.check_ancestry with
                 | Some check -> Result.map (check ()) ~f:Option.some
                 | None ->
                   Error
                     (unavailable
                        Permission_denied
                        "Goal-bound recurrence creation requires actual ancestry"))
            in
            let%map bound =
              Actor.bind_recurrence_child_origin
                parent.actor
                ~source_owner:t.runtime_source_owner
                ~permit
                ~ancestry
            in
            Some bound, Some (Actor.Child_origin.Bound.origin bound)
        in
        let admission : D.Admission.t =
          { child_session_id = R.child_session_id row
          ; revision_id = R.artifact_revision_id row
          ; transaction_id = R.transaction_id row
          ; manifest_sha256 = R.manifest_sha256 row
          ; parent_revision_id = before.spec.prompt_revision_id
          ; parent_stop_epoch = Some before.stop_epoch
          ; authority_sha256
          ; authored_tool = None
          ; goal_origin
          ; captured_recurrence = Some captured_recurrence
          ; capability_pins = Parent.capability_pins captured_parent
          ; lifetime = Owned
          ; created_at = now t
          ; inference_target = Some target
          }
        in
        let%bind checked, _ = refresh () in
        let%bind () = Checked.check_current checked in
        let reserve ?before_write () =
          D.reserve
            ?before_write
            ledger
            ~key
            ~request_sha256:(R.request_sha256 row)
            ~admission
            ~max_records:t.limits.delegation_recovery_max_count
            ~max_bytes:t.limits.delegation_recovery_max_bytes
          |> Result.map_error ~f:protocol_of_store
        in
        let%bind reservation =
          match A.Recurrence_definition.goal_binding definition with
          | Unbound -> reserve ()
          | Controller_goal _ ->
            Recurrence_effect_guard.run
              (fun () -> Checked.check_current checked)
              (fun before_write -> reserve ~before_write ())
        in
        let%bind record =
          match reservation with
          | (New record | Replay record) when Option.is_none record.revocation ->
            Ok record
          | New _ | Replay _ ->
            Error
              (unavailable Permission_denied "recurrence child delegation was revoked")
          | Conflict _ ->
            Error
              (unavailable
                 Conflict
                 "recurrence child reservation has different captured inputs")
        in
        let%bind origin = A.Recurrence_child_origin.of_record record in
        let%bind () = A.Recurrence_child_origin.validate_definition origin definition in
        let%bind checked, observed = refresh () in
        let check_parent state =
          if phys_equal state observed
          then Checked.check_current checked
          else Error (unavailable Conflict "recurrence child parent snapshot changed")
        in
        let%bind birth_reservation =
          register_child_origin_frontier
            t
            parent
            ~bound
            ~record
            ~native_callback:None
            ~check_parent
        in
        let reference = D.reference record in
        (* Capacity only: this does not publish a link or prove child existence. *)
        let%bind _ = A.Recurrence_child_association.create ~reservation:row ~reference in
        let initial =
          A.Session_state.create
            ~identity:
              { session_id = record.admission.child_session_id
              ; display_name = protocol.display_name
              ; creating_principal = Some (R.principal_id row)
              ; created_at = record.admission.created_at
              ; updated_at = record.admission.created_at
              ; labels = []
              ; generation = 0
              ; metadata_revision = 0L
              ; organization = P.Session_organization.Values.empty
              }
            ~spec:{ initial_spec with delegation = Some reference }
            ~initial_history:[]
        in
        let initial =
          { initial with
            lifecycle = { desired = Stopped; observed = Stopped }
          ; runtime_initialization = Pending { fresh_history = true }
          ; pending_initial_start = false
          ; parent_stop_epoch = record.admission.parent_stop_epoch
          }
        in
        let%bind initial =
          initialize_child_accounting t ~goal_origin:record.admission.goal_origin initial
        in
        let%bind () = A.Session_state.validate initial in
        let%bind () = A.Recurrence_child_origin.validate_initial_state origin initial in
        let%bind checked, _ = refresh () in
        let%bind installed_artifact =
          Recurrence_effect_guard.run
            (fun () -> Checked.check_current checked)
            (fun checkpoint ->
               Artifact.install_or_reuse
                 artifacts
                 ~transaction_id:record.admission.transaction_id
                 artifact
                 ~checkpoint
               |> Result.map_error ~f:protocol_of_store)
        in
        let%bind () =
          if
            String.equal
              installed_artifact.manifest_sha256
              record.admission.manifest_sha256
          then Ok ()
          else
            Error
              (unavailable
                 Conflict
                 "installed recurrence artifact is a different exact publication")
        in
        let%bind _ =
          A.Captured_recurrence_source.restore
            ~artifact_store:artifacts
            ~content_limits:t.content_limits
            ~record
            ~state:initial
            ~checkpoint:Eio.Fiber.check
        in
        let%bind checked, _ = refresh () in
        let%bind () = Checked.check_current checked in
        let%bind record =
          D.advance ledger record Artifact_installed
          |> Result.map_error ~f:protocol_of_store
        in
        let child_id = record.admission.child_session_id in
        let verify state =
          let%bind () = A.Session_state.validate state in
          let%bind () = validate_child_goal_origin state record in
          A.Recurrence_child_origin.validate_initial_state origin state
        in
        let%bind entry, fresh =
          match Session_registry.find t.registry child_id with
          | Some entry ->
            let%bind () = check_child_pre_link_runtime record entry in
            let%map () = Actor.state entry.actor |> Result.bind ~f:verify in
            entry, false
          | None ->
            let actor_lock_nonce =
              P.Id.Transaction.create () |> P.Id.Transaction.to_string
            in
            let%bind handle =
              match S.open_session t.store ~sw:t.sw ~actor_lock_nonce child_id with
              | Ok handle -> Ok handle
              | Error (Missing _)
                when D.equal_stage record.stage Child_installed
                     || D.equal_stage record.stage Linked ->
                Error
                  (unavailable
                     Session_not_found
                     "retained recurrence child is no longer available")
              | Error (Missing _) ->
                let%bind checked, _ = refresh () in
                Recurrence_effect_guard.run
                  (fun () -> Checked.check_current checked)
                  (fun checkpoint ->
                     S.create_session_initialized
                       ~before_publish:checkpoint
                       t.store
                       ~sw:t.sw
                       ~transaction_id:record.admission.transaction_id
                       ~actor_lock_nonce
                       ~initialize:(fun ~staging_directory ->
                         checkpoint ();
                         let%bind.Result projection =
                           initialize_generated_layout t initial ~staging_directory
                         in
                         checkpoint ();
                         Ok projection)
                     |> Result.map_error ~f:protocol_of_store)
              | Error error -> Error (protocol_of_store error)
            in
            let recover () =
              let%bind archived =
                S.is_archived t.store handle |> Result.map_error ~f:protocol_of_store
              in
              let%bind () =
                if archived
                then Error (unavailable Session_not_found "recurrence child is archived")
                else Ok ()
              in
              let%bind state = initial_recovery_state t handle in
              let%bind () = verify state in
              let%map entry = recover_open_handle t handle in
              entry, true
            in
            (match recover () with
             | Ok _ as result -> result
             | Error _ as result ->
               close_unretained_handle_after_failure t handle;
               result
             | exception exn ->
               let backtrace = Stdlib.Printexc.get_raw_backtrace () in
               close_unretained_handle_after_failure t handle;
               Exn.raise_with_original_backtrace exn backtrace)
        in
        with_uninstalled_recovery_entry
          t
          entry
          ~session_id:child_id
          ~fresh
          (fun ~installed ->
             let%bind checked, observed = refresh () in
             let check_import_parent state =
               if phys_equal state observed
               then Checked.check_current checked
               else
                 Error (unavailable Conflict "recurrence child snapshot parent changed")
             in
             let%bind () =
               import_child_origin_snapshot
                 t
                 parent
                 entry
                 ~reservation:birth_reservation
                 ~native_callback:None
                 ~check_parent:check_import_parent
                 ~before_init:(not (D.equal_stage record.stage Linked))
             in
             let%bind checked, _ = refresh () in
             let%bind () = Checked.check_current checked in
             let%bind record =
               D.advance ledger record Child_installed
               |> Result.map_error ~f:protocol_of_store
             in
             let%bind proof =
               Actor.verify_recurrence_child entry.actor ~reservation:row
             in
             let%bind _ =
               Actor.link_recurrence_child
                 parent.actor
                 ~permit
                 ~child:proof
                 ~max_children:t.limits.delegation_recovery_max_count
                 ~max_encoded_bytes:t.limits.delegation_recovery_max_bytes
             in
             let%bind checked, _ = refresh () in
             let%bind () = Actor.Recurrence_child_link.check_current proof in
             let%bind () = Checked.check_current checked in
             let%bind _ =
               D.advance ledger record Linked |> Result.map_error ~f:protocol_of_store
             in
             let%bind checked, _ = refresh () in
             let%bind () = Actor.Recurrence_child_link.check_current proof in
             let%bind () = Checked.check_current checked in
             let%bind () =
               if fresh
               then Session_registry.add t.registry ~session_id:child_id entry
               else Ok ()
             in
             let%map () = installed () in
             let child : Recurrence_child.t =
               { session =
                   P.Session_ref.create
                     ~server_id:(S.server_id t.store)
                     ~session_id:child_id
               ; reference
               }
             in
             child)))
  in
  with_generated_creation_lock ~protect:false t run
;;

let create_generated_session_internal
      ?native_callback
      ?origin_preparation
      ?(start_immediately = false)
      ?(lifetime = Owned)
      t
      ~parent_session_id
      ~idempotency_key
      ~display_name
      definition
  =
  let module G = Agent_session.Generated_definition in
  let module C = Chat_response.Tool_capability in
  let open Result.Let_syntax in
  let prepare_source ~runtime:_ ~capabilities ~existing:_ =
    let%map () =
      C.references
        (Chat_response.Generated_admission.capabilities (G.admission definition))
      |> List.fold_result ~init:() ~f:(fun () reference ->
        C.resolve capabilities ~id:reference.id ~fingerprint:reference.fingerprint
        |> Result.map ~f:ignore
        |> Result.map_error ~f:(fun error ->
          unavailable Permission_denied error.C.message))
    in
    let request_sha256 =
      [%sexp
        (if start_immediately
         then "ochat.generated-create.running.v1"
         else "ochat.generated-create.stopped.v1"
         : string)
      , (Chat_response.Generated_admission.source_fingerprint (G.admission definition)
         : string)
      , (G.capability_pins definition : (string * string) list)
      , (display_name : string option)]
      |> Sexp.to_string_mach
      |> Chatmd_shell_spec.Source_ref.digest
    in
    let request_sha256 =
      match lifetime with
      | Owned -> request_sha256
      | Independent ->
        [%sexp
          ("ochat.generated-create.independent.v1" : string), (request_sha256 : string)]
        |> Sexp.to_string_mach
        |> Chatmd_shell_spec.Source_ref.digest
    in
    { artifact = G.artifact definition
    ; config =
        Chat_response.Config.of_elements
          (Chat_response.Generated_admission.elements (G.admission definition))
    ; capability_pins = G.capability_pins definition
    ; authored_tool = None
    ; request_sha256
    ; initial_history = G.initial_history definition
    ; install =
        (fun ~artifacts ~record ->
          let diagnostics errors =
            unavailable
              Prompt_unavailable
              (List.map errors ~f:Chatmd_shell_spec.Diagnostic.to_string
               |> String.concat ~sep:"\n")
          in
          let%bind rebound =
            G.with_identity
              definition
              ~revision_id:record.Agent_store.Delegation_store.admission.revision_id
              ~created_at:record.admission.created_at
            |> Result.map_error ~f:diagnostics
          in
          G.install_reserved
            ~delegations:(Agent_store.Session_store.delegations t.store)
            ~reservation:record
            ~artifact_store:artifacts
            rebound
          |> Result.map_error ~f:diagnostics)
    }
  in
  create_delegated_session
    ~start_immediately
    ~lifetime
    ?native_callback
    ?origin_preparation
    t
    ~parent_session_id
    ~idempotency_key
    ~display_name
    ~prepare_source
;;

let create_generated_session
      ?start_immediately
      ?lifetime
      t
      ~parent_session_id
      ~idempotency_key
      ~display_name
      definition
  =
  create_generated_session_internal
    ?start_immediately
    ?lifetime
    t
    ~parent_session_id
    ~idempotency_key
    ~display_name
    definition
;;

let create_authored_session
      ?native_callback
      ?invocation_owner
      t
      ~parent_session_id
      ~idempotency_key
      prepared
  =
  let module P = Agent_protocol in
  let module B = Agent_session.Runtime_builder in
  let module Source = Agent_session.Authored_agent_source in
  let module C = Chat_response.Tool_capability in
  let open Result.Let_syntax in
  let prepare_source ~runtime:_ ~capabilities ~existing =
    let module D = Agent_store.Delegation_store in
    let module Revision = Agent_session.Prompt_revision in
    let module Child = Agent_session.Prompt_child_source in
    let source = prepared.B.source in
    let name = (Source.identity source).tool_name in
    let%bind current =
      Authored_resources.find t.authored_resources ~public:capabilities ~name
    in
    let%bind private_capabilities =
      Lazy.force current.resources.native.capabilities
      |> Result.map_error ~f:(fun error -> unavailable Permission_denied error.C.message)
    in
    let%bind expected =
      Lazy.force prepared.resources.native.capabilities
      |> Result.map_error ~f:(fun error -> unavailable Permission_denied error.C.message)
    in
    let%bind () =
      if
        String.equal (Source.fingerprint source) (Source.fingerprint current.source)
        && String.equal (C.fingerprint private_capabilities) (C.fingerprint expected)
      then Ok ()
      else
        Error
          (unavailable Permission_denied "authored source or private resources changed")
    in
    let%bind capability_pins =
      Chat_response.Background_request.capability_pins private_capabilities
    in
    let request_sha256 =
      [%sexp
        ("ochat.authored-create.running.v1" : string)
      , (Source.fingerprint source : string)
      , (capability_pins : (string * string) list)]
      |> Sexp.to_string_mach
      |> Chatmd_shell_spec.Source_ref.digest
    in
    (* Original wrapper/private authority stays fixed. Selected executable bytes
       are separate admission fields; edits do not change a retry's request. *)
    let validate_record (record : D.record) =
      match record.admission.authored_tool with
      | Some origin
        when String.equal origin.name name
             && String.equal origin.source_sha256 (Source.fingerprint source)
             && String.equal record.request_sha256 request_sha256
             && List.equal
                  (fun (name, pin) (other_name, other_pin) ->
                     String.equal name other_name && String.equal pin other_pin)
                  record.admission.capability_pins
                  capability_pins -> Ok ()
      | None | Some _ ->
        Error (unavailable Conflict "authored creation key has different original inputs")
    in
    let%bind artifacts =
      Agent_store.Prompt_artifact_store.create
        ~env:t.env
        ~root:
          (Agent_store.Data_root.prompt_artifacts_path
             (Agent_store.Session_store.data_root t.store))
      |> Result.map_error ~f:protocol_of_store
    in
    let%bind selected =
      match existing with
      | Some record ->
        let%bind () = validate_record record in
        let%map revision = restore_authored_code t ~artifacts ~source record in
        Some revision
      | None ->
        (match Source.defining_reference source, t.script_preparation with
         | None, _ -> Ok None
         | Some _, None ->
           Error
             (unavailable
                Invalid_state
                "authored child requires script preparation policy")
         | Some reference, Some _policy ->
           let original_parent = Source.defining_revision source in
           let%bind parent, reference, recorded =
             match Agent_session.Script_tool_calls.native_services_scope () with
             | Active services ->
               let%bind recorded =
                 Agent_session.Script_tool_calls.agent_artifact services
               in
               let%bind binding =
                 C.find capabilities ~name
                 |> Result.map_error ~f:(fun error ->
                   unavailable Permission_denied error.C.message)
               in
               let%bind implementation =
                 C.native_implementation binding
                 |> Result.of_option
                      ~error:
                        (unavailable Permission_denied "authored wrapper is not native")
               in
               let%map context =
                 Agent_session.Script_tool_calls.agent_source_context
                   services
                   ~defining_revision:original_parent
                   ~implementation
               in
               (match context with
                | None -> original_parent, reference, recorded
                | Some context ->
                  ( Agent_session.Agent_source_code_view.Context.revision context
                  , Agent_session.Agent_source_code_view.Context.reference context
                  , recorded ))
             | Expired ->
               Error (unavailable Permission_denied "authored source services expired")
             | Unbound -> Ok (original_parent, reference, None)
           in
           let%bind binding =
             source_binding t ~source_lease:current.resources.source_lease
           in
           let%bind child =
             select_authored_code
               t
               ~binding
               ~parent
               ~reference
               ~recorded
               ~checkpoint:Eio.Fiber.check
           in
           Ok (Some (Child.revision child)))
    in
    let%bind artifact, elements =
      match selected with
      | Some revision -> Ok (Revision.artifact revision, Revision.elements revision)
      | None ->
        let%map artifact =
          Source.artifact
            source
            ~revision_id:(P.Id.Prompt_revision.create ())
            ~created_at:(now t)
          |> Result.map_error ~f:protocol_of_store
        in
        artifact, Revision.elements prepared.revision
    in
    let%map _ =
      Chat_response.Initial_prompt_history.create ~session_id:parent_session_id elements
    in
    { artifact
    ; config = Chat_response.Config.of_elements elements
    ; capability_pins
    ; authored_tool = Some { name; source_sha256 = Source.fingerprint source }
    ; request_sha256
    ; initial_history =
        (fun ~session_id ->
          Chat_response.Initial_prompt_history.create ~session_id elements)
    ; install =
        (fun ~artifacts ~record ->
          match selected with
          | None ->
            Source.install_reserved
              ~delegations:(Agent_store.Session_store.delegations t.store)
              ~reservation:record
              ~artifact_store:artifacts
              ~capability_pins
              source
          | Some _ ->
            let ledger = Agent_store.Session_store.delegations t.store in
            let%bind current =
              D.resolve ledger (D.reference record)
              |> Result.map_error ~f:protocol_of_store
            in
            let%bind () = validate_record current in
            let%bind _ = restore_authored_code t ~artifacts ~source current in
            D.advance ledger current Artifact_installed
            |> Result.map_error ~f:protocol_of_store)
    }
  in
  create_delegated_session
    ~start_immediately:true
    ~lifetime:Owned
    ?invocation_owner
    ?native_callback
    t
    ~parent_session_id
    ~idempotency_key
    ~display_name:None
    ~prepare_source
;;

let supports_fresh_authored_runs t = t.qualify_chatml_extensions

let check_fresh_parent t ~actor ~parent ~owns_writer ~attachment_id state =
  let module P = Agent_protocol in
  let module A = Agent_session in
  let open Result.Let_syntax in
  let principal = Operator_authorization.principal actor in
  let%bind () =
    if
      Operator_authorization.is_current actor
      && P.Principal.has_scope principal View_session_transcript
      && P.Principal.has_scope principal Create_sessions
      && P.Principal.has_scope principal Send_messages
      && Option.exists
           state.A.Session_state.identity.creating_principal
           ~f:(P.Id.Principal.equal principal.id)
      && Authorization.session_visible_to principal (A.Session_state.summary state)
      && owns_writer ()
    then Ok ()
    else
      Error (unavailable Permission_denied "fresh Run requires the current parent writer")
  in
  let%bind () =
    if
      P.Id.Server.equal
        (P.Session_ref.server_id parent.P.Fresh_run.Parent.session)
        (Agent_store.Session_store.server_id t.store)
      && P.Id.Session.equal
           (P.Session_ref.session_id parent.session)
           state.identity.session_id
      && Int.equal parent.generation state.identity.generation
    then Ok ()
    else Error (unavailable Conflict "fresh Run parent has changed")
  in
  let%bind writer =
    A.Writer_attachment.require state ~attachment_id ~now:(fun () -> now t)
  in
  match writer.owner_lease, state.lifecycle.desired, state.halted, state.failure with
  | Some lease, Running, false, None
    when Option.exists lease.principal_id ~f:(P.Id.Principal.equal principal.id) -> Ok ()
  | None, Running, false, None -> Ok ()
  | _ -> Error (unavailable Permission_denied "fresh Run parent no longer admits work")
;;

let fresh_run_offers t entry ~actor ~parent ~attachment_id ~owns_writer =
  let module P = Agent_protocol in
  let module C = Chat_response.Tool_capability in
  let open Result.Let_syntax in
  let authorize = check_fresh_parent t ~actor ~parent ~attachment_id ~owns_writer in
  with_authored_target_capabilities
    t
    entry
    ~actor
    ~authorize
    ~prepare:(fun ~state ~public ~checkpoint ->
      let candidates =
        C.references public
        |> List.map ~f:(fun binding -> binding.C.name)
        |> List.sort ~compare:String.compare
      in
      let capture worker mode =
        Fresh_run_source.capture
          t.authored_resources
          ~parent
          ~state
          ~public
          ~worker
          ~mode
          ~checkpoint
      in
      let%map _, offers =
        List.fold_result candidates ~init:(0, []) ~f:(fun initial worker ->
          List.fold_result
            [ P.Run.Mode.Single_turn; Workflow ]
            ~init:initial
            ~f:(fun (count, offers) mode ->
              match capture worker mode with
              | Ok (offer, _) when count < P.Fresh_run.max_offers ->
                Ok (count + 1, offer :: offers)
              | Ok _ ->
                Error (unavailable Resource_limit "too many eligible authored workers")
              | Error { code = Invalid_request | Permission_denied | Invalid_state; _ } ->
                Ok (count, offers)
              | Error error -> Error error))
      in
      List.rev offers)
    ~verify:(fun ~public:_ _ -> Ok ())
;;

let create_fresh_run_child
      t
      (entry : Session_registry.entry)
      ~actor
      ~(intent : Agent_protocol.Fresh_run.Intent.t)
      ~attachment_id
      ~owns_writer
      ~reserving
  =
  let module P = Agent_protocol in
  let module A = Agent_session in
  let module Source = A.Authored_agent_source in
  let module D = Agent_store.Delegation_store in
  let module S = Agent_store.Session_store in
  let module Observation = A.Session_actor.Resource_observation in
  let open Result.Let_syntax in
  let offered = intent.offer in
  let parent = offered.parent in
  let parent_session_id = P.Session_ref.session_id parent.session in
  let principal = Operator_authorization.principal actor in
  let%bind original =
    Fresh_run_source.delegation_key
      (P.Fresh_run.Receipt_query.of_intent intent)
      ~principal:principal.id
  in
  let%bind observed = A.Session_actor.observe_resource_state entry.actor in
  let check_state state =
    let%bind () = check_registered_owner t entry ~session:parent.session in
    let%bind () = check_fresh_parent t ~actor ~parent ~owns_writer ~attachment_id state in
    if P.Id.Prompt_revision.equal offered.parent_revision state.spec.prompt_revision_id
    then Ok ()
    else Error (unavailable Conflict "fresh Run parent source revision changed")
  in
  let check_current () =
    let%bind state = Observation.check_current observed in
    check_state state
  in
  let%bind () = check_current () in
  let manual_admission = { check_current; check_state; reserving } in
  let prepare_source ~runtime:_ ~capabilities ~existing =
    let%bind () =
      match existing with
      | None -> Ok ()
      | Some _ -> Error (unavailable Conflict "fresh Run already has an original child")
    in
    let%bind state = Observation.check_current observed in
    let%bind () = check_state state in
    Recurrence_effect_guard.run check_current (fun checkpoint ->
      let%bind current, target =
        Fresh_run_source.capture
          t.authored_resources
          ~parent
          ~state
          ~public:capabilities
          ~worker:offered.worker
          ~mode:offered.mode
          ~checkpoint
      in
      let%bind artifact, selector, parent_selection =
        match
          P.Fresh_run.Offer.equal offered current, A.Recurrence_target.view target
        with
        | true, Fresh_child { artifact; source_kind = Authored_tool selector; parent; _ }
          -> Ok (Agent_store.Captured_prompt_artifact.value artifact, selector, parent)
        | _ ->
          Error (unavailable Conflict "fresh Run offered source or host policy changed")
      in
      let%bind prepared =
        Authored_resources.find
          t.authored_resources
          ~public:capabilities
          ~name:offered.worker
      in
      let%bind () =
        Recurrence_authored_source.check_artifact prepared ~selector ~artifact
      in
      let elements = A.Prompt_revision.elements prepared.revision in
      let capability_pins = A.Recurrence_target.Parent.capability_pins parent_selection in
      let%map _ =
        Chat_response.Initial_prompt_history.create ~session_id:parent_session_id elements
      in
      { artifact
      ; config = Chat_response.Config.of_elements elements
      ; capability_pins
      ; authored_tool =
          Some { name = selector.name; source_sha256 = selector.source_sha256 }
      ; request_sha256 = P.Fresh_run.Intent.digest intent
      ; initial_history =
          (fun ~session_id ->
            Chat_response.Initial_prompt_history.create ~session_id elements)
      ; install =
          (fun ~artifacts ~record ->
            let%bind () = check_current () in
            Source.install_reserved
              ~delegations:(S.delegations t.store)
              ~reservation:record
              ~artifact_store:artifacts
              ~capability_pins
              prepared.source)
      })
  in
  let%map child =
    create_delegated_session
      ~manual_admission
      t
      ~parent_session_id
      ~idempotency_key:original.D.Key.idempotency_key
      ~display_name:None
      ~prepare_source
  in
  child, check_current
;;

let reconcile_generated_creations t =
  let module P = Agent_protocol in
  let module A = Agent_session.Session_actor in
  let module State = Agent_session.Session_state in
  let module Authority = Agent_session.Delegation_authority in
  let module G = Agent_session.Generated_definition in
  let module D = Agent_store.Delegation_store in
  let module S = Agent_store.Session_store in
  let module Artifacts = Agent_store.Prompt_artifact_store in
  let open Result.Let_syntax in
  let ledger = S.delegations t.store in
  let%bind records =
    D.with_records
      ledger
      ~max_records:t.limits.delegation_recovery_max_count
      ~max_bytes:t.limits.delegation_recovery_max_bytes
      ~f:(fun records -> Ok records)
    |> Result.map_error ~f:protocol_of_store
  in
  let revoke record reason =
    D.revoke_unfinished ledger record reason
    |> Result.map ~f:ignore
    |> Result.map_error ~f:protocol_of_store
  in
  let native_capabilities (runtime : Agent_session.Runtime_builder.t) =
    match runtime.native_runtime with
    | None ->
      Error
        (unavailable Invalid_state "generated recovery needs qualified parent resources")
    | Some native ->
      Lazy.force native.capabilities
      |> Result.map_error ~f:(fun error ->
        unavailable Permission_denied error.Chat_response.Tool_capability.message)
  in
  let loaded id =
    Session_registry.find t.registry id
    |> Result.of_option
         ~error:(unavailable Permission_denied "delegation ancestor is unavailable")
  in
  let host ~parent_id ~(runtime : Agent_session.Runtime_builder.t) ~current
    : Authority.host
    =
    { state = (fun id -> Result.bind (loaded id) ~f:(fun entry -> A.state entry.actor))
    ; resolve =
        (fun reference ->
          D.resolve ledger reference |> Result.map_error ~f:protocol_of_store)
    ; capabilities =
        (fun id ->
          match P.Id.Session.equal id parent_id, runtime.ancestor_capabilities with
          | true, _ -> Ok current
          | false, Some bindings -> bindings.for_execution id
          | false, None ->
            Error
              (unavailable
                 Permission_denied
                 "delegation.resources_unavailable: recovery ancestor bindings are not \
                  retained"))
    }
  in
  let with_recovery_parent
        (parent : Session_registry.entry)
        ~(before : State.t)
        (record : D.record)
        f
    =
    let independent =
      match record.admission.lifetime with
      | Independent _ -> true
      | Owned | Invocation_owned _ -> false
    in
    let%bind moderator =
      if independent
      then Ok None
      else parent_moderation_source t before.identity.session_id
    in
    let strict_fingerprint = Authority.fingerprint ?moderator in
    let eligible fingerprint =
      String.equal fingerprint record.admission.authority_sha256
    in
    let%bind strict_current =
      if independent then Ok true else Result.map (strict_fingerprint before) ~f:eligible
    in
    if not strict_current
    then revoke record Authority_changed
    else
      Runtime_owner.with_background_runtime parent.runtime (fun runtime ->
        let check_request () =
          let%bind current = A.state parent.actor in
          let%bind () = Authority.check_invocation_owner record current in
          match current.lifecycle.desired, current.halted, current.failure with
          | Running, false, None when Int64.equal current.stop_epoch before.stop_epoch ->
            Ok ()
          | (Running | Stopped), _, _ ->
            Error (unavailable Permission_denied "recovery parent authority changed")
        in
        let%bind eligibility =
          if independent
          then (
            let%map eligibility =
              prepare_independent_eligibility
                ?retained_sources:runtime.retained_ancestor_sources
                t
                ~parent
                ~check_request
            in
            Some eligibility)
          else Ok None
        in
        let fingerprint_from_current state =
          match eligibility with
          | None -> strict_fingerprint state
          | Some eligibility ->
            let%bind () = check_independent_eligibility_current eligibility in
            Independent_eligibility.fingerprint_state
              eligibility
              ~owner:parent.runtime
              state
        in
        let recheck_eligibility () =
          match eligibility with
          | None -> Ok ()
          | Some eligibility ->
            let%bind () = check_request () in
            recheck_independent_eligibility t eligibility
        in
        let%bind fingerprint =
          match eligibility with
          | None -> strict_fingerprint before
          | Some _ ->
            let%bind current = A.state parent.actor in
            fingerprint_from_current current
        in
        if eligible fingerprint
        then (
          let%bind () = recheck_eligibility () in
          f ~fingerprint ~fingerprint_from_current ~recheck_eligibility runtime)
        else revoke record Authority_changed)
  in
  List.fold_result records ~init:() ~f:(fun () record ->
    match record.D.admission.captured_recurrence with
    | Some _ ->
      (* Captured occurrence custody remains protected until a freshly authorized
         controller permit reconciles the reciprocal association. Legacy generated
         recovery must not initialize the parent or manufacture that link. *)
      Ok ()
    | None ->
      let%bind () =
        D.discard_uninstalled_staging ledger record
        |> Result.map_error ~f:protocol_of_store
      in
      (match record.D.stage, record.revocation with
       | Linked, _ | _, Some _ -> Ok ()
       | (Reserved | Artifact_installed | Child_installed), None ->
         (match authorize_independent t record with
          | Error _ -> revoke record Authority_changed
          | Ok () ->
            (match Session_registry.load t.registry record.key.parent_session_id with
             | Error { code = Session_not_found; _ } -> revoke record Parent_deleted
             | Error _ as failure -> failure
             | Ok parent ->
               let%bind before = A.state parent.actor in
               if Result.is_error (Authority.check_invocation_owner record before)
               then revoke record Admission_failed
               else (
                 match
                   ( before.lifecycle.desired
                   , before.lifecycle.observed
                   , before.halted
                   , before.failure )
                 with
                 | _
                   when not
                          (Int64.equal
                             before.stop_epoch
                             (Option.value record.admission.parent_stop_epoch ~default:0L))
                   -> revoke record Parent_stopped
                 | Stopped, _, _, _ -> revoke record Parent_stopped
                 | Running, _, true, _ | Running, _, _, Some _ ->
                   revoke record Authority_changed
                 | ( Running
                   , ( Stopped
                     | Queued_for_slot
                     | Starting
                     | Recovering
                     | Compacting _
                     | Stopping
                     | Failed _ )
                   , false
                   , None ) -> Ok ()
                 | ( Running
                   , (Idle | Running_turn _ | Waiting_for_permission _)
                   , false
                   , None ) ->
                   with_recovery_parent
                     parent
                     ~before
                     record
                     (fun
                         ~fingerprint
                          ~fingerprint_from_current
                          ~recheck_eligibility
                          runtime
                        ->
                        let%bind current = native_capabilities runtime in
                        let%bind artifacts =
                          Artifacts.create
                            ~env:t.env
                            ~root:
                              (Agent_store.Data_root.prompt_artifacts_path
                                 (S.data_root t.store))
                          |> Result.map_error ~f:protocol_of_store
                        in
                        match
                          ( Artifacts.exists artifacts record.admission.revision_id
                          , record.stage )
                        with
                        | false, Reserved -> Ok ()
                        | false, _ ->
                          Error
                            (corrupt "unfinished delegation lost its installed artifact")
                        | true, _ ->
                          let diagnostics errors =
                            unavailable
                              Prompt_unavailable
                              (List.map errors ~f:Chatmd_shell_spec.Diagnostic.to_string
                               |> String.concat ~sep:"\n")
                          in
                          (match
                             match record.admission.authored_tool with
                             | Some _ ->
                               Authored_resources.resolve
                                 t.authored_resources
                                 record
                                 ~public:current
                             | None ->
                               Chat_response.Background_request.rebind_capabilities
                                 ~pins:record.admission.capability_pins
                                 ~capabilities:current
                           with
                           | Error _ -> revoke record Authority_changed
                           | Ok selected ->
                             let%bind _ =
                               match record.admission.authored_tool with
                               | Some _ ->
                                 restore_authored_selection
                                   t
                                   ~artifacts
                                   ~public:current
                                   record
                               | None ->
                                 G.load_artifact
                                   ~artifact_store:artifacts
                                   ~revision_id:record.admission.revision_id
                                   ~manifest_sha256:record.admission.manifest_sha256
                                 |> Result.map_error ~f:diagnostics
                             in
                             let%bind () = recheck_eligibility () in
                             let%bind record =
                               D.advance ledger record Artifact_installed
                               |> Result.map_error ~f:protocol_of_store
                             in
                             let%bind () =
                               D.discard_uninstalled_staging ledger record
                               |> Result.map_error ~f:protocol_of_store
                             in
                             let reference = D.reference record in
                             let check_parent state =
                               let%bind fingerprint = fingerprint_from_current state in
                               let%bind () =
                                 Authority.check_invocation_owner record state
                               in
                               if
                                 String.equal
                                   fingerprint
                                   record.admission.authority_sha256
                                 && Int64.equal state.stop_epoch before.stop_epoch
                                 && (not state.halted)
                                 && Option.is_none state.failure
                               then Ok ()
                               else
                                 Error
                                   (unavailable
                                      Permission_denied
                                      "recovery parent authority changed")
                             in
                             let%bind birth_reservation =
                               register_child_origin_frontier
                                 t
                                 parent
                                 ~bound:None
                                 ~record
                                 ~native_callback:None
                                 ~check_parent
                             in
                             let child_id = record.admission.child_session_id in
                             let verify (state : State.t) =
                               match state.spec.delegation, state.lifecycle.desired with
                               | Some actual, Stopped
                                 when D.Reference.equal reference actual ->
                                 let%bind () = validate_child_goal_origin state record in
                                 validate_delegated_target state record
                               | _ ->
                                 Error
                                   (corrupt
                                      "unfinished generated child has an invalid \
                                       identity or running state")
                             in
                             let%bind child =
                               match Session_registry.find t.registry child_id with
                               | Some entry ->
                                 let%map () = check_child_pre_link_runtime record entry in
                                 Some (entry, false)
                               | None ->
                                 (match
                                    S.open_session
                                      t.store
                                      ~sw:t.sw
                                      ~actor_lock_nonce:
                                        (P.Id.Transaction.create ()
                                         |> P.Id.Transaction.to_string)
                                      child_id
                                  with
                                  | Error (Missing _) -> Ok None
                                  | Error error -> Error (protocol_of_store error)
                                  | Ok handle ->
                                    let result =
                                      let%bind archived =
                                        S.is_archived t.store handle
                                        |> Result.map_error ~f:protocol_of_store
                                      in
                                      match archived with
                                      | true -> Ok None
                                      | false ->
                                        let%bind initial =
                                          initial_recovery_state t handle
                                        in
                                        let%bind () = verify initial in
                                        let%map entry = recover_open_handle t handle in
                                        Some (entry, true)
                                    in
                                    (match result with
                                     | Ok (Some _) -> result
                                     | Ok None | Error _ ->
                                       close_unretained_handle_after_failure t handle;
                                       result))
                             in
                             (match child with
                              | None ->
                                (match record.stage with
                                 | Child_installed -> revoke record Admission_failed
                                 | Reserved | Artifact_installed -> Ok ()
                                 | Linked -> assert false)
                              | Some (child, fresh) ->
                                with_uninstalled_recovery_entry
                                  t
                                  child
                                  ~session_id:child_id
                                  ~fresh
                                  (fun ~installed ->
                                     let%bind state = A.state child.actor in
                                     let%bind () = verify state in
                                     let%bind () =
                                       import_child_origin_snapshot
                                         t
                                         parent
                                         child
                                         ~reservation:birth_reservation
                                         ~native_callback:None
                                         ~check_parent
                                         ~before_init:
                                           (not (D.equal_stage record.stage Linked))
                                     in
                                     let%bind () =
                                       match record.admission.authored_tool with
                                       | Some _ ->
                                         restore_authored_selection
                                           t
                                           ~artifacts
                                           ~public:current
                                           record
                                         |> Result.map ~f:ignore
                                       | None ->
                                         G.restore
                                           ?limits:
                                             (Option.map
                                                t.authoring_validation_host
                                                ~f:
                                                  Chat_response.Authoring_validation
                                                  .compilation_limits)
                                           ?source_limits:
                                             (Option.map
                                                t.authoring_validation_host
                                                ~f:
                                                  Chat_response.Authoring_validation
                                                  .bundle_limits)
                                           ?catalog:
                                             (Option.bind
                                                t.authoring_validation_host
                                                ~f:
                                                  Chat_response.Authoring_validation
                                                  .delegated_catalog)
                                           ~env:t.env
                                           ~artifact_store:artifacts
                                           ~revision_id:record.admission.revision_id
                                           ~manifest_sha256:
                                             record.admission.manifest_sha256
                                           ~current_capabilities:(fun () -> current)
                                           ~pins:record.admission.capability_pins
                                           ()
                                         |> Result.map_error ~f:diagnostics
                                         |> Result.map ~f:ignore
                                     in
                                     let authority =
                                       Authority.create
                                         ~source_owner:t.runtime_source_owner
                                         ~authored_capabilities:
                                           (Authored_resources.resolve
                                              t.authored_resources)
                                         ~max_depth:t.limits.delegation_max_depth
                                         ~moderation_current:(fun edge ~expected ->
                                           if
                                             P.Id.Session.equal
                                               expected.identity.session_id
                                               record.key.parent_session_id
                                           then (
                                             let%bind () =
                                               Authority.check_invocation_owner
                                                 edge
                                                 expected
                                             in
                                             parent_moderation_source_for_state
                                               expected
                                               ~read:(fun () ->
                                                 Agent_session.Runtime_builder
                                                 .moderation_source
                                                   runtime))
                                           else native_current_moderation t edge ~expected)
                                         ~authorize_independent:(authorize_independent t)
                                         ~host:
                                           (host
                                              ~parent_id:record.key.parent_session_id
                                              ~runtime
                                              ~current)
                                         ~reference
                                         ~capabilities:selected
                                         ()
                                     in
                                     let%bind profile =
                                       permission_profile_revision
                                         t
                                         state.spec.permission_profile_digest
                                     in
                                     let%bind () =
                                       Authority.check_preparation
                                         authority
                                         ~session_id:child_id
                                         ~revision_id:state.spec.prompt_revision_id
                                         ~manifest_sha256:record.admission.manifest_sha256
                                         ~permission_profile:profile
                                     in
                                     let%bind () =
                                       Agent_store.Durable_file.sync_directory
                                         ~env:t.env
                                         ~path:
                                           (Agent_store.Data_root.sessions_path
                                              (S.data_root t.store))
                                       |> Result.map_error ~f:protocol_of_store
                                     in
                                     let%bind () = recheck_eligibility () in
                                     let%bind record =
                                       D.advance ledger record Child_installed
                                       |> Result.map_error ~f:protocol_of_store
                                     in
                                     let check_parent latest =
                                       let%bind latest_fingerprint =
                                         fingerprint_from_current latest
                                       in
                                       match
                                         ( latest.State.lifecycle.desired
                                         , latest.halted
                                         , latest.failure )
                                       with
                                       | Running, false, None
                                         when String.equal fingerprint latest_fingerprint
                                              && Int64.equal
                                                   latest.stop_epoch
                                                   before.stop_epoch -> Ok ()
                                       | (Running | Stopped), _, _ ->
                                         Error
                                           (unavailable
                                              Permission_denied
                                              "recovered child parent authority changed")
                                     in
                                     let%bind () =
                                       register_installed_child
                                         t
                                         parent
                                         child
                                         ~reference
                                         ~check_parent
                                     in
                                     let%bind () =
                                       A.checkpoint parent.actor ~persist:(fun latest ->
                                         let%bind latest_fingerprint =
                                           fingerprint_from_current latest
                                         in
                                         match
                                           ( latest.lifecycle.desired
                                           , latest.halted
                                           , latest.failure )
                                         with
                                         | Running, false, None
                                           when String.equal
                                                  fingerprint
                                                  latest_fingerprint
                                                && Int64.equal
                                                     latest.stop_epoch
                                                     before.stop_epoch ->
                                           D.advance ledger record Linked
                                           |> Result.map ~f:ignore
                                           |> Result.map_error ~f:protocol_of_store
                                         | Stopped, _, _ -> revoke record Parent_stopped
                                         | _
                                           when not
                                                  (Int64.equal
                                                     latest.stop_epoch
                                                     before.stop_epoch) ->
                                           revoke record Parent_stopped
                                         | _ -> revoke record Authority_changed)
                                     in
                                     let%bind () =
                                       match fresh with
                                       | false -> Ok ()
                                       | true ->
                                         Session_registry.add
                                           t.registry
                                           ~session_id:child_id
                                           child
                                     in
                                     installed ())))))))))
;;

let managed_child_access t borrowed child_id =
  let module N = Agent_session.Native_tool_invocation in
  let module A = Agent_session.Session_actor in
  let module D = Agent_store.Delegation_store in
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let denied () = unavailable Permission_denied "managed child is unavailable" in
  let context = (N.borrowed_invocation borrowed).context in
  let%bind _ = N.borrowed_capabilities borrowed in
  let%bind parent =
    Session_registry.find t.registry context.session_id
    |> Result.of_option ~error:(denied ())
  in
  let parent_state () =
    let%bind state = A.state parent.actor in
    match state.spec.protocol.persistence, state.identity.creating_principal with
    | Durable, Some principal when Int.equal state.identity.generation context.generation
      -> Ok (state, principal)
    | _ -> Error (denied ())
  in
  let%bind initial_parent, principal = parent_state () in
  let ledger = Agent_store.Session_store.delegations t.store in
  (* Prove relationship before loading any supplied ID. Drop the ledger lock
     before actor/runtime access; even a foreign-ID probe cannot initialize a
     session or recover its stored work. *)
  let%bind record =
    D.with_records
      ledger
      ~max_records:t.limits.delegation_recovery_max_count
      ~max_bytes:t.limits.delegation_recovery_max_bytes
      ~f:(fun records ->
        Ok
          (List.find records ~f:(fun record ->
             P.Id.Session.equal record.D.admission.child_session_id child_id
             && P.Id.Session.equal record.key.parent_session_id context.session_id
             && Int.equal record.key.parent_generation context.generation
             && P.Id.Principal.equal record.key.principal_id principal)))
    |> Result.map_error ~f:protocol_of_store
    |> Result.bind ~f:(Result.of_option ~error:(denied ()))
  in
  let reference = D.reference record in
  let%bind () =
    match record.admission.lifetime with
    | Invocation_owned { invocation_id }
      when not (P.Id.Invocation.equal invocation_id context.id) -> Error (denied ())
    | Owned | Invocation_owned _ | Independent _ -> Ok ()
  in
  let validate_parent state =
    let%bind current =
      D.resolve ledger reference |> Result.map_error ~f:protocol_of_store
    in
    let%bind () =
      match current.stage, current.revocation with
      | Linked, None -> authorize_independent t current
      | _ -> Error (denied ())
    in
    let%bind fingerprint = parent_authority_fingerprint t state in
    match String.equal fingerprint current.admission.authority_sha256 with
    | true -> Ok ()
    | false -> Error (denied ())
  in
  let%bind () = validate_parent initial_parent in
  Ok
    (fun (child : Session_registry.entry) ->
      let%bind child_state = A.state child.actor in
      let%bind () =
        match child_state.spec.delegation with
        | Some actual
          when D.Reference.equal actual reference
               && P.Id.Prompt_revision.equal
                    child_state.spec.prompt_revision_id
                    reference.revision_id -> Ok ()
        | _ -> Error (denied ())
      in
      let%bind final_parent, final_principal = parent_state () in
      let%bind () =
        match P.Id.Principal.equal principal final_principal with
        | true -> validate_parent final_parent
        | false -> Error (denied ())
      in
      let%bind _ = N.borrowed_capabilities borrowed in
      (* Native/parent checks may yield. Refresh the private child's revocation
         after those waits, before returning even bounded metadata. *)
      let%bind current =
        D.resolve ledger reference |> Result.map_error ~f:protocol_of_store
      in
      let%map () =
        match current.stage, current.revocation with
        | Linked, None -> authorize_independent t current
        | _ -> Error (denied ())
      in
      child, child_state)
;;

let managed_child t borrowed child_id =
  let open Result.Let_syntax in
  let%bind validate = managed_child_access t borrowed child_id in
  (* Authorization is a bounded read: wait for overlapping lifecycle/read
     admission, then revalidate under exclusion. Release before later work. *)
  Session_registry.with_loaded_read t.registry child_id validate
;;

let managed_status t borrowed child_id =
  managed_child t borrowed child_id
  |> Result.map ~f:(fun (_, state) ->
    Agent_session.Managed_session_service.status_json state)
  |> Result.map_error ~f:(fun _ ->
    Agent_protocol.Invocation.
      { code = "agent.management.denied"
      ; message = "The child session is unavailable to this caller."
      ; retryable = false
      ; details = `Null
      })
;;

let managed_send t borrowed child_id ~key ~message =
  let module P = Agent_protocol in
  let module M = Agent_session.Managed_submission in
  let module D = Agent_store.Delegation_store in
  let module A = Agent_session.Session_actor in
  let open Result.Let_syntax in
  let protocol result =
    Result.map_error result ~f:(fun error ->
      P.Invocation.
        { code = "agent.send." ^ P.Error.code_to_string error.P.Error.code
        ; message =
            "The message could not be admitted. Reuse its original key for any retry."
        ; retryable = error.retryable
        ; details = `Null
        })
  in
  let authorize () =
    managed_child t borrowed child_id
    |> Result.map_error ~f:(fun _ ->
      P.Invocation.
        { code = "agent.management.denied"
        ; message = "The child session is unavailable to this caller."
        ; retryable = false
        ; details = `Null
        })
  in
  let%bind child, initial = authorize () in
  let%bind reference =
    initial.spec.delegation
    |> Result.of_option
         ~error:(unavailable Permission_denied "missing child relationship")
    |> protocol
  in
  let request_sha256 =
    [%sexp ("ochat.managed-send.plain.v1" : string), (message : string)]
    |> Sexp.to_string_mach
    |> Chatmd_shell_spec.Source_ref.digest
  in
  let scoped =
    Option.bind initial.goal_descendants ~f:Agent_session.Goal_descendants.origin
    |> Option.exists ~f:(fun origin ->
      not (List.is_empty (Agent_store.Delegation_goal_origin.scopes origin)))
  in
  let%bind receipt =
    match
      List.find initial.managed_submissions ~f:(fun receipt ->
        D.Reference.equal receipt.M.reference reference
        && P.Idempotency_key.equal receipt.key key)
    with
    | Some receipt ->
      (match String.equal request_sha256 receipt.request_sha256, receipt.status with
       | false, _ -> Error (unavailable Conflict "managed send input changed") |> protocol
       | true, Suspended_rollover _ when scoped ->
         let%bind entry =
           List.find initial.conversation.canonical_history ~f:(fun entry ->
             P.History.Id.equal entry.id receipt.history_id)
           |> Result.of_option
                ~error:(unavailable Conflict "managed input is unavailable")
           |> protocol
         in
         A.submit_managed_message_native
           child.actor
           ~borrowed
           ~reference
           ~key
           ~request_sha256
           ~generation:initial.identity.generation
           ~max_receipts:t.limits.managed_submission_max_count
           entry
         |> protocol
       | true, _ -> Ok receipt)
    | None ->
      let%bind () =
        match
          String.is_empty (String.strip message), t.limits.managed_message_max_bytes
        with
        | true, _ -> Error (unavailable Invalid_request "message is empty") |> protocol
        | false, Some maximum when maximum < 1 || String.length message > maximum ->
          Error (unavailable Invalid_request "message exceeds host limit") |> protocol
        | false, _ -> Ok ()
      in
      let%bind () =
        match initial.lifecycle.desired with
        | Running -> Ok ()
        | Stopped -> Error (unavailable Invalid_state "child is stopped") |> protocol
      in
      let%bind id =
        Agent_session.History_id_source.allocate child.history_ids |> protocol
      in
      let%bind entry =
        Runtime_owner.parse_user_content
          child.runtime
          ~id
          { kind = Plain_text; text = message; attachments = [] }
        |> protocol
      in
      let%bind _, current = authorize () in
      let%bind () =
        match
          Int.equal initial.identity.generation current.identity.generation
          && Option.exists current.spec.delegation ~f:(D.Reference.equal reference)
        with
        | true -> Ok ()
        | false ->
          Error (unavailable Conflict "child generation changed during send") |> protocol
      in
      A.submit_managed_message_native
        child.actor
        ~borrowed
        ~reference
        ~key
        ~request_sha256
        ~generation:current.identity.generation
        ~max_receipts:t.limits.managed_submission_max_count
        (Agent_session.History_codec.to_protocol entry)
      |> protocol
  in
  let%map _ = authorize () in
  M.to_json receipt
;;

let managed_read t borrowed child_id ~receipt_id ~cursor ~limit =
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let denied _ =
    P.Invocation.
      { code = "agent.management.denied"
      ; message = "The child session is unavailable to this caller."
      ; retryable = false
      ; details = `Null
      }
  in
  let%bind validate =
    managed_child_access t borrowed child_id |> Result.map_error ~f:denied
  in
  let%bind result =
    Session_registry.with_loaded_read t.registry child_id (fun child ->
      let%bind _, state = validate child in
      let result =
        let open Result.Let_syntax in
        let%bind history_epoch =
          Agent_session.Durable_event_log.history_epoch
            child.durable_events
            ~through_sequence:state.counters.event_sequence
        in
        Managed_output_page.read
          t.managed_output_cursors
          ~state
          ~receipt_id
          ~cursor
          ~history_epoch
          ~limit
          ~max_bytes:t.limits.managed_output_page_max_bytes
      in
      let%bind _, current = validate child in
      let result =
        match
          Int.equal current.identity.generation state.identity.generation
          && Int.equal
               current.conversation.compaction_generation
               state.conversation.compaction_generation
        with
        | true -> result
        | false ->
          Error
            (P.Error.create
               Snapshot_required
               ~message:
                 "The session changed while reading output; request a fresh snapshot."
               ~retryable:false
               ~data:(`Object [ "snapshot_required", `True ])
               ())
      in
      Ok result)
    |> Result.map_error ~f:denied
  in
  Result.map_error result ~f:(fun error ->
    P.Invocation.
      { code = "agent.read." ^ P.Error.code_to_string error.P.Error.code
      ; message = error.message
      ; retryable = error.retryable
      ; details = error.data
      })
;;

let managed_wait t borrowed child_id ~target ~timeout_ms =
  let module P = Agent_protocol in
  let module M = Agent_session.Managed_submission in
  let module S = Agent_session.Managed_session_service in
  let open Result.Let_syntax in
  let fail code message details =
    P.Invocation.{ code; message; retryable = false; details }
  in
  let authorize () =
    managed_child t borrowed child_id
    |> Result.map_error ~f:(fun _ ->
      fail
        "agent.management.denied"
        "The child session is unavailable to this caller."
        `Null)
  in
  let%bind child, initial = authorize () in
  let%bind () =
    match timeout_ms >= 0 && timeout_ms <= 30000 with
    | true -> Ok ()
    | false ->
      Error
        (fail
           "agent.wait.invalid_request"
           "timeout_ms must be between 0 and 30000."
           `Null)
  in
  let clock = Eio.Stdenv.mono_clock t.env in
  let started = Eio.Time.Mono.now clock in
  let remaining () =
    (Float.of_int timeout_ms /. 1000.)
    -. ((Mtime.span started (Eio.Time.Mono.now clock) |> Mtime.Span.to_float_ns) /. 1e9)
  in
  let same_generation state =
    match
      Int.equal
        initial.identity.generation
        state.Agent_session.Session_state.identity.generation
    with
    | true -> Ok ()
    | false ->
      Error
        (fail
           "agent.wait.snapshot_required"
           "The child generation changed while waiting; request a fresh snapshot."
           (`Object [ "snapshot_required", `True ]))
  in
  let receipt state id =
    List.find state.Agent_session.Session_state.managed_submissions ~f:(fun receipt ->
      P.History.Id.equal receipt.M.history_id id)
    |> Result.of_option
         ~error:
           (fail "agent.wait.not_found" "The submission receipt is unavailable." `Null)
  in
  let rec loop () =
    (* Capture before the snapshot. A commit between the read and await resolves
       this same promise, avoiding a lost wakeup without retaining actor locks. *)
    let changed = Agent_session.Durable_event_log.changed child.durable_events in
    let%bind _, state = authorize () in
    let%bind () = same_generation state in
    let%bind ready, selected_receipt, cursor =
      match target with
      | S.Receipt id ->
        let%map receipt = receipt state id in
        let ready =
          match receipt.status with
          | Terminal _ -> Some "receipt_terminal"
          | Deferred | Ready | Suspended_rollover _ | Assigned _ -> None
        in
        ready, M.to_json receipt, `Null
      | S.Output { cursor; receipt_id } ->
        let%map page =
          managed_read t borrowed child_id ~receipt_id ~cursor:(Some cursor) ~limit:1
          |> Result.map_error ~f:(fun error ->
            match String.chop_prefix error.P.Invocation.code ~prefix:"agent.read." with
            | None -> error
            | Some code -> { error with code = "agent.wait." ^ code })
        in
        let available =
          match Jsonaf.member_exn "items" page with
          | `Array (_ :: _) -> Some "output_available"
          | _ -> None
        in
        available, Jsonaf.member_exn "receipt" page, P.Page.Cursor.to_json cursor
    in
    let%bind _, current = authorize () in
    let%bind () = same_generation current in
    let left = remaining () in
    match ready, Float.(left <= 0.) with
    | Some _, _ | None, true ->
      let reason = Option.value ready ~default:"timeout" in
      Ok
        (`Object
            [ "version", `Number "1"
            ; "session_id", P.Id.Session.to_json child_id
            ; "reason", `String reason
            ; "receipt", selected_receipt
            ; "cursor", cursor
            ; "status", S.status_json current
            ])
    | None, false ->
      (* Child commits wake immediately. A bounded heartbeat revalidates parent
         authority/revocation even when the child emits no events. Neither branch
         runs on the actor; cancellation propagates and never stops the child. *)
      Eio.Fiber.first
        (fun () -> Eio.Promise.await changed)
        (fun () -> Eio.Time.Mono.sleep clock (Float.min left 0.25));
      loop ()
  in
  loop ()
;;

let managed_stop t borrowed child_id ~key ~mode =
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let authorize () =
    managed_child t borrowed child_id
    |> Result.map_error ~f:(fun _ ->
      P.Invocation.
        { code = "agent.management.denied"
        ; message = "The child session is unavailable to this caller."
        ; retryable = false
        ; details = `Null
        })
  in
  let%bind child, initial = authorize () in
  let%bind receipt =
    match initial.spec.delegation with
    | None ->
      Error
        P.Invocation.
          { code = "agent.management.denied"
          ; message = "The child session is unavailable to this caller."
          ; retryable = false
          ; details = `Null
          }
    | Some reference ->
      Agent_session.Session_actor.stop_managed
        child.actor
        ~reference
        ~key
        ~mode
        ~generation:initial.identity.generation
        ~max_receipts:t.limits.managed_stop_max_count
      |> Result.map_error ~f:(fun error ->
        P.Invocation.
          { code = "agent.stop." ^ P.Error.code_to_string error.P.Error.code
          ; message =
              "The stop request could not be admitted. Reuse its original key and mode \
               for retries."
          ; retryable = error.retryable
          ; details = `Null
          })
  in
  let%map _, current = authorize () in
  let progress =
    match
      ( Int.equal receipt.generation current.identity.generation
        && Int64.equal receipt.stop_epoch current.stop_epoch
      , current.lifecycle.desired
      , current.lifecycle.observed )
    with
    | true, Stopped, Stopped -> "stopped"
    | true, Stopped, _ -> "stopping"
    | _ -> "superseded"
  in
  `Object
    [ "version", `Number "1"
    ; "receipt", Agent_session.Managed_stop.to_json receipt
    ; "progress", `String progress
    ; "status", Agent_session.Managed_session_service.status_json current
    ]
;;

let authored_protocol result =
  let module P = Agent_protocol in
  Result.map_error result ~f:(fun error ->
    P.Invocation.
      { code = "agent.authored." ^ P.Error.code_to_string error.P.Error.code
      ; message = "The authored specialist is unavailable to this caller."
      ; retryable = error.retryable
      ; details = `Null
      })
;;

let authored_one_off t prepared borrowed ~input =
  let module N = Agent_session.Native_tool_invocation in
  let module A = Agent_session.Session_actor in
  let module P = Agent_protocol in
  let module M = Agent_session.Managed_submission in
  let open Result.Let_syntax in
  let context = (N.borrowed_invocation borrowed).context in
  let%bind key =
    Agent_session.Authored_agent_call.invocation_key borrowed "one_off_create"
  in
  (* This call owns execution, not the retained audit record. Cancellation or a
     failed result must join its descendants and resources before the caller's
     borrowed scope ends. Recovery independently checks the durable invocation
     lifetime, so a crash cannot turn the child into a continuing agent. *)
  Exn.protect
    ~finally:(fun () ->
      Eio.Cancel.protect (fun () ->
        let module D = Agent_store.Delegation_store in
        let ledger = Agent_store.Session_store.delegations t.store in
        (* Install cleanup before creation. Its durable key also covers a child
           published before cancellation interrupted the creation acknowledgement.
           Partial, unpublished layouts have no running registry entry. Never
           load or activate such a layout merely to clean up this invocation. *)
        let result =
          let%bind records =
            D.with_records
              ledger
              ~max_records:t.limits.delegation_recovery_max_count
              ~max_bytes:t.limits.delegation_recovery_max_bytes
              ~f:(fun records ->
                Ok
                  (List.filter records ~f:(fun record ->
                     P.Id.Session.equal record.D.key.parent_session_id context.session_id
                     && Int.equal record.key.parent_generation context.generation
                     && P.Idempotency_key.equal record.key.idempotency_key key
                     &&
                     match record.admission.lifetime with
                     | Invocation_owned { invocation_id } ->
                       P.Id.Invocation.equal invocation_id context.id
                     | Owned | Independent _ -> false)))
            |> Result.map_error ~f:protocol_of_store
          in
          List.fold_result records ~init:() ~f:(fun () record ->
            match Session_registry.find t.registry record.admission.child_session_id with
            | None -> Ok ()
            | Some child ->
              Delegation_lifecycle.stop_owned
                ~clock:(Eio.Stdenv.clock t.env)
                ~delegations:ledger
                ~reference:(D.reference record)
                ~actor:child.actor
                ~runtime:child.runtime
                ()
              |> Result.map ~f:ignore)
        in
        match result with
        | Ok () -> ()
        | Error error ->
          raise_s [%sexp "one-off child cleanup failed", (error : P.Error.t)]))
    ~f:(fun () ->
      let%bind child =
        create_authored_session
          ~native_callback:borrowed
          ~invocation_owner:context.id
          t
          ~parent_session_id:context.session_id
          ~idempotency_key:key
          prepared
        |> authored_protocol
      in
      let%bind initial = A.state child.actor |> authored_protocol in
      let child_id = initial.identity.session_id in
      let%bind key =
        Agent_session.Authored_agent_call.invocation_key borrowed "one_off_send"
      in
      let%bind receipt = managed_send t borrowed child_id ~key ~message:input in
      let%bind receipt_id =
        let%bind fields = P.Json_codec.fields receipt |> authored_protocol in
        P.Json_codec.required_as fields "receipt_id" P.History.Id.of_json
        |> authored_protocol
      in
      let rec await () =
        let%bind _ =
          managed_wait t borrowed child_id ~target:(Receipt receipt_id) ~timeout_ms:30000
        in
        let%bind _, state = managed_child t borrowed child_id |> authored_protocol in
        match
          List.find state.managed_submissions ~f:(fun receipt ->
            P.History.Id.equal receipt.M.history_id receipt_id)
        with
        | Some { status = Terminal _; _ } -> Ok state
        | Some { status = Deferred | Ready | Suspended_rollover _ | Assigned _; _ } ->
          await ()
        | None ->
          Error (unavailable Invalid_state "one-off submission receipt was lost")
          |> authored_protocol
      in
      let%bind state = await () in
      let%bind answer =
        Managed_output_page.completed_answer ~state ~receipt_id |> authored_protocol
      in
      let%bind _, latest = managed_child t borrowed child_id |> authored_protocol in
      let%bind current_answer =
        Managed_output_page.completed_answer ~state:latest ~receipt_id
        |> authored_protocol
      in
      match
        Int.equal state.identity.generation latest.identity.generation
        && Int.equal
             state.conversation.compaction_generation
             latest.conversation.compaction_generation
        && String.equal answer current_answer
      with
      | true -> Ok (`String answer)
      | false ->
        Error (unavailable Conflict "one-off output changed before disclosure")
        |> authored_protocol)
;;

let authored_call_services t prepared borrowed =
  let module P = Agent_protocol in
  let module N = Agent_session.Native_tool_invocation in
  let module Source = Agent_session.Authored_agent_source in
  let open Result.Let_syntax in
  let protocol = authored_protocol in
  let source = prepared.Agent_session.Runtime_builder.source in
  let name = (Source.identity source).tool_name in
  let check borrowed =
    let%bind public = N.borrowed_capabilities borrowed |> protocol in
    let%bind current =
      Authored_resources.find t.authored_resources ~public ~name |> protocol
    in
    match
      String.equal (Source.fingerprint current.source) (Source.fingerprint source)
    with
    | true -> Ok ()
    | false ->
      Error
        P.Invocation.
          { code = "agent.authored.source_changed"
          ; message = "The authored specialist definition changed."
          ; retryable = false
          ; details = `Null
          }
  in
  let%map () = check borrowed in
  let host : Agent_session.Authored_agent_call.host =
    { create =
        (fun borrowed ~key ->
          let%bind () = check borrowed in
          let context = (N.borrowed_invocation borrowed).context in
          let%bind child =
            create_authored_session
              ~native_callback:borrowed
              t
              ~parent_session_id:context.session_id
              ~idempotency_key:key
              prepared
            |> protocol
          in
          let%bind () = check borrowed in
          let%map state = Agent_session.Session_actor.state child.actor |> protocol in
          state.identity.session_id)
    ; validate =
        (fun borrowed child_id ->
          let%bind () = check borrowed in
          let%bind _, state = managed_child t borrowed child_id |> protocol in
          let%bind reference =
            Result.of_option
              state.spec.delegation
              ~error:(unavailable Permission_denied "authored child has no admission")
            |> protocol
          in
          let%bind record =
            Agent_store.Delegation_store.resolve
              (Agent_store.Session_store.delegations t.store)
              reference
            |> Result.map_error ~f:protocol_of_store
            |> protocol
          in
          let%bind () =
            match record.admission.lifetime with
            | Invocation_owned _ ->
              Error (unavailable Permission_denied "one-off sessions cannot be continued")
              |> protocol
            | Owned | Independent _ -> Ok ()
          in
          let%bind () =
            match record.admission.authored_tool with
            | Some origin
              when String.equal origin.name name
                   && String.equal origin.source_sha256 (Source.fingerprint source) ->
              Ok ()
            | _ ->
              Error
                (unavailable
                   Permission_denied
                   "child belongs to another authored declaration")
              |> protocol
          in
          check borrowed)
    ; one_off =
        (fun borrowed ~input ->
          let%bind () = check borrowed in
          let%bind answer = authored_one_off t prepared borrowed ~input in
          let%map () = check borrowed in
          answer)
    }
  in
  host, t.managed_sessions
;;

let import_child_usage t ~parent ~child ~actor ~authorize_parent ~authorize_child =
  let module P = Agent_protocol in
  let module S = Agent_store.Session_store in
  let module A = Agent_session.Session_actor in
  let open Result.Let_syntax in
  let association entry =
    match entry.Session_registry.store_handle with
    | None -> Error (unavailable Conflict "child usage requires an actual Store owner")
    | Some handle ->
      check_registered_owner
        t
        entry
        ~session:
          (P.Session_ref.create
             ~server_id:(S.server_id t.store)
             ~session_id:(S.Handle.session_id handle))
  in
  let%bind () = association parent in
  let%bind () = association child in
  let%bind parent_state = A.state parent.actor in
  let%bind () =
    Agent_session.Recurrence_command_admission.check_read
      actor
      ~authorize:authorize_parent
      parent_state
  in
  let%bind child_state = A.state child.actor in
  let%bind reference =
    Result.of_option
      child_state.spec.delegation
      ~error:(unavailable Conflict "child usage requires its actual delegation reference")
  in
  let%bind () =
    if P.Id.Session.equal reference.key.parent_session_id parent_state.identity.session_id
    then Ok ()
    else Error (unavailable Permission_denied "child usage belongs to another parent")
  in
  let%bind observation =
    A.observe_child_usage
      child.actor
      ~source_owner:t.runtime_source_owner
      ~actor
      ~authorize:(fun state ->
        let%bind () = association child in
        authorize_child state)
      ~reference
  in
  let%bind () = association parent in
  let%bind () = association child in
  A.import_child_usage
    parent.actor
    ~source_owner:t.runtime_source_owner
    ~actor
    ~authorize:(fun state ->
      let%bind () = association parent in
      authorize_parent state)
    ~observation
    ~max_children:t.limits.delegation_recovery_max_count
    ~max_encoded_bytes:t.limits.delegation_recovery_max_bytes
;;

let create_from_native t borrowed (request : Agent_session.Generated_session_request.t) =
  let module Q = Agent_session.Generated_session_request in
  let module N = Agent_session.Native_tool_invocation in
  let module C = Chat_response.Tool_capability in
  let module G = Agent_session.Generated_definition in
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let failure error =
    P.Invocation.
      { code = "agent.create." ^ P.Error.code_to_string error.P.Error.code
      ; message = "The child session could not be admitted."
      ; retryable = error.retryable
      ; details = `Null
      }
  in
  let protocol result = Result.map_error result ~f:failure in
  let context = (N.borrowed_invocation borrowed).context in
  let%bind ceiling = N.borrowed_capabilities borrowed |> protocol in
  let%bind parent =
    Session_registry.find t.registry context.session_id
    |> Result.of_option
         ~error:(failure (unavailable Permission_denied "invoking parent is unavailable"))
  in
  let%bind state = Agent_session.Session_actor.state parent.actor |> protocol in
  let%bind () =
    match state.spec.protocol.persistence with
    | Transient ->
      Error
        P.Invocation.
          { code = "capability_unavailable"
          ; message =
              "Persisted child creation requires a durable Ochat host. Use a daemon or \
               durable embedded session."
          ; retryable = false
          ; details = `Null
          }
    | Durable -> Ok ()
  in
  let%bind () =
    match Int.equal state.identity.generation context.generation with
    | true -> Ok ()
    | false ->
      Error (failure (unavailable Permission_denied "invoking parent generation changed"))
  in
  let capability result =
    Result.map_error result ~f:(fun error ->
      P.Invocation.
        { code = error.C.code
        ; message = "Requested tools exceed the invoking capability scope."
        ; retryable = false
        ; details = `Null
        })
  in
  let%bind selected = C.select ceiling ~names:request.tools |> capability in
  let%bind origin_preparation =
    let%bind principal_id =
      Result.of_option
        state.identity.creating_principal
        ~error:
          (failure
             (unavailable
                Permission_denied
                "generated creation needs a durable principal"))
    in
    let key : Agent_store.Delegation_store.Key.t =
      { parent_session_id = context.session_id
      ; parent_generation = context.generation
      ; principal_id
      ; idempotency_key = request.idempotency_key
      }
    in
    let%bind existing =
      Agent_store.Delegation_store.find
        (Agent_store.Session_store.delegations t.store)
        key
      |> Result.map_error ~f:(fun error -> failure (protocol_of_store error))
    in
    match existing with
    | Some { revocation = Some _; _ } ->
      Error (failure (unavailable Permission_denied "generated admission was revoked"))
    | Some { revocation = None; _ } -> Ok None
    | None ->
      Runtime_owner.with_execution_runtime
        parent.runtime
        ~owner:(P.Job.Invocation context.id)
        (fun runtime ->
           prepare_native_child_origin t parent runtime borrowed ~capabilities:ceiling)
      |> Result.map ~f:Option.some
      |> protocol
  in
  let%bind definition =
    G.prepare
      ?limits:
        (Option.map
           t.authoring_validation_host
           ~f:Chat_response.Authoring_validation.compilation_limits)
      ~env:t.env
      ~dir:
        Eio.Path.(
          Eio.Stdenv.fs t.env / state.spec.workspace_instance.canonical_root.native_path)
      ?catalog:
        (Option.bind
           t.authoring_validation_host
           ~f:Chat_response.Authoring_validation.delegated_catalog)
      ~revision_id:(P.Id.Prompt_revision.create ())
      ~created_at:(now t)
      ~current_capabilities:(fun () -> selected)
      ~references:(C.references selected)
      request.bundle
    |> Result.map_error ~f:(fun diagnostics ->
      P.Invocation.
        { code = "agent.create.invalid_definition"
        ; message = "The generated ChatMD definition could not be prepared."
        ; retryable = false
        ; details =
            `Object
              [ ( "diagnostics"
                , `Array
                    (List.map diagnostics ~f:Chatmd_shell_spec.Diagnostic.jsonaf_of_t) )
              ]
        })
  in
  let%bind current = N.borrowed_capabilities borrowed |> protocol in
  let%bind () =
    List.fold_result (C.references selected) ~init:() ~f:(fun () reference ->
      C.resolve current ~id:reference.id ~fingerprint:reference.fingerprint
      |> capability
      |> Result.map ~f:ignore)
  in
  let lifetime =
    match request.lifetime with
    | Q.Owned -> Owned
    | Independent -> Independent
  in
  let%bind child =
    create_generated_session_internal
      ~native_callback:borrowed
      ?origin_preparation
      t
      ~lifetime
      ~start_immediately:request.start_immediately
      ~parent_session_id:context.session_id
      ~idempotency_key:request.idempotency_key
      ~display_name:request.display_name
      definition
    |> protocol
  in
  let%bind _ = N.borrowed_capabilities borrowed |> protocol in
  let%map state = Agent_session.Session_actor.state child.actor |> protocol in
  Q.
    { session = Agent_session.Session_state.summary state
    ; parent_session_id = context.session_id
    ; tools =
        List.map
          (C.references
             (Chat_response.Generated_admission.capabilities (G.admission definition)))
          ~f:(fun reference -> reference.name)
    }
;;

let check_recurrence_original actor =
  let principal = Operator_authorization.principal actor in
  if
    Operator_authorization.is_current actor
    && Agent_protocol.Principal.has_scope principal Send_messages
    && Agent_protocol.Principal.has_scope principal View_session_transcript
  then Ok ()
  else
    Error (unavailable Permission_denied "recurrence target original authority expired")
;;

let check_recurrence_target_state ~session ~actor ~authorize state =
  let open Result.Let_syntax in
  let%bind () = check_recurrence_original actor in
  let%bind () =
    if
      Agent_protocol.Id.Session.equal
        (Agent_protocol.Session_ref.session_id session)
        state.Agent_session.Session_state.identity.session_id
    then Ok ()
    else Error (unavailable Conflict "recurrence target state belongs to another session")
  in
  let%bind () = authorize state in
  check_recurrence_original actor
;;

let acquire_recurrence_target t ~session ~actor ~authorize =
  let open Result.Let_syntax in
  let%bind () = check_recurrence_original actor in
  acquire_metadata_target
    t
    ~purpose:Recurrence_metadata
    ~session
    ~check_state:(check_recurrence_target_state ~session ~actor ~authorize)
  |> Result.map ~f:fst
;;

module Recurrence_source_preview = struct
  type t =
    { source : Agent_protocol.Run_source.t
    ; expected_revision : int64
    }

  let source t = t.source
  let expected_revision t = t.expected_revision
end

let preview_recurrence_source_with_parent t entry ~actor ~authorize ~with_parent =
  let module A = Agent_session in
  let module S = A.Runtime_builder.Source in
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let%bind handle =
    Result.of_option
      entry.Session_registry.store_handle
      ~error:(unavailable Invalid_state "recurrence source requires an owned Handle")
  in
  let session =
    P.Session_ref.create
      ~server_id:(Agent_store.Session_store.server_id t.store)
      ~session_id:(Agent_store.Session_store.Handle.session_id handle)
  in
  let check state =
    let%bind () = check_registered_entry t entry ~session in
    check_recurrence_target_state ~session ~actor ~authorize state
  in
  let%bind before = A.Session_actor.state entry.actor in
  let%bind () = check before in
  let%bind selected =
    with_selected_source
      t
      entry
      ~with_parent
      ~with_source:(fun source f -> f source)
      ~check_selected:(fun source -> S.validate_target source before)
      (fun source ->
         let%map () = S.validate_target source before in
         source)
  in
  (* All source/parent resource scopes have joined before any proposal escapes. *)
  let%bind after = A.Session_actor.state entry.actor in
  let%bind () = check after in
  let%bind () = S.validate_target selected after in
  let%bind () =
    if
      Int64.equal before.counters.revision after.counters.revision
      && Int.equal before.identity.generation after.identity.generation
    then Ok ()
    else Error (unavailable Conflict "recurrence target changed during source preview")
  in
  let%bind observer =
    match S.moderator selected with
    | Legacy observer | Extension observer -> Ok observer
    | No_moderator ->
      Error (unavailable Invalid_state "recurrence source has no moderator")
  in
  let%bind index = A.Run_admission.prepare_source_index after ~observer in
  let%map source =
    A.Run_source_installation.captured
      (A.Run_state.installation index)
      ~generation:after.identity.generation
  in
  { Recurrence_source_preview.source; expected_revision = after.counters.revision }
;;

let preview_recurrence_source t entry ~actor ~authorize =
  preview_recurrence_source_with_parent
    t
    entry
    ~actor
    ~authorize
    ~with_parent:(fun owner ~reference:_ ~target:_ f ->
      Runtime_owner.with_loaded_source_capabilities_reported
        owner
        ~source_owner:t.runtime_source_owner
        f
      |> Runtime_owner.Scope_outcome.resume)
;;

(* Native services invoke this closure only inside the same actual registered
   invoking session's native dispatch. *)
exception Recurrence_capture_rejected of Agent_protocol.Error.t

let recurrence_service t (profile : Agent_session.Permission_policy.t) actor_ref =
  let module A = Agent_session in
  let module Actor = A.Session_actor in
  let module Admission = A.Recurrence_native_admission in
  let module Query = A.Recurrence_query in
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let session id =
    P.Session_ref.create
      ~server_id:(Agent_store.Session_store.server_id t.store)
      ~session_id:id
  in
  let state () = Result.bind (extension_actor actor_ref) ~f:Actor.state in
  let pure admission (state : A.Session_state.t) =
    let%bind () =
      Admission.check_now admission state ~effect_kind:(Admission.effect_kind admission)
    in
    if
      String.equal
        profile.A.Permission_policy.revision_digest
        state.A.Session_state.spec.permission_profile_digest
    then Ok ()
    else Error (unavailable Permission_denied "recurrence native profile changed")
  in
  let registered admission =
    let%bind actor = extension_actor actor_ref in
    let%bind state = Actor.state actor in
    let%bind () = pure admission state in
    let%bind entry =
      Session_registry.find t.registry state.identity.session_id
      |> Result.of_option
           ~error:
             (unavailable Session_not_found "invoking recurrence controller is absent")
    in
    let%bind () =
      if phys_equal entry.actor actor
      then Ok ()
      else
        Error (unavailable Permission_denied "recurrence native controller was replaced")
    in
    let%map () =
      check_registered_owner t entry ~session:(session state.identity.session_id)
    in
    entry, state
  in
  let recheck admission services entry =
    let%bind () =
      A.Script_tool_calls.check_current_metadata_admission
        services
        (Admission.invocation admission)
        (Admission.binding admission)
    in
    let%bind actual, current = registered admission in
    if
      phys_equal actual.actor entry.Session_registry.actor
      && phys_equal actual.runtime entry.runtime
    then Ok current
    else Error (unavailable Permission_denied "recurrence invoking owner changed")
  in
  let begin_call admission =
    let%bind services =
      A.Script_tool_calls.current_native_services ()
      |> Result.map_error ~f:P.Error.invalid_request
    in
    let%bind entry, _ = registered admission in
    let%map current = recheck admission services entry in
    services, entry, current
  in
  let target_visible admission controller_state summary =
    let%bind () = pure admission controller_state in
    let principal = Operator_authorization.principal (Admission.actor admission) in
    if
      P.Principal.has_scope principal View_session_transcript
      && Authorization.session_visible_to principal summary
    then Ok ()
    else
      Error (unavailable Permission_denied "recurrence target is not currently visible")
  in
  A.Recurrence_service.create
    ~state
    ~query:(fun ~admission ~request ->
      let%bind services, entry, controller_state = begin_call admission in
      let read () =
        Actor.query_recurrences
          entry.actor
          ~actor:(Admission.actor admission)
          ~authorize:(pure admission)
          ~request
      in
      let%bind observed = read () in
      let read_target target =
        let%bind () =
          if
            P.Id.Server.equal
              (P.Session_ref.server_id target)
              (Agent_store.Session_store.server_id t.store)
          then Ok ()
          else
            Error
              (unavailable Invalid_request "recurrence target belongs to another host")
        in
        Session_registry.read_state
          t.registry
          ~authorize:(target_visible admission controller_state)
          (P.Session_ref.session_id target)
      in
      let%bind json = Query.render observed ~read_target in
      (* All Actor/registration IO precedes the final yielding host guard. *)
      let%bind actual, current = registered admission in
      let%bind () =
        if phys_equal actual.actor entry.actor && phys_equal actual.runtime entry.runtime
        then Ok ()
        else Error (unavailable Permission_denied "recurrence invoking owner changed")
      in
      let%bind final = read () in
      let%bind () =
        A.Script_tool_calls.check_current_metadata_admission
          services
          (Admission.invocation admission)
          (Admission.binding admission)
      in
      (* Pure checks only from here through disclosure. Target data remains
         a separately authorized historical snapshot, not an atomic live view. *)
      let%bind () = pure admission current in
      let%bind () = Query.check_current final in
      if Query.Basis.equal (Query.basis observed) (Query.basis final)
      then Ok json
      else Error (unavailable Conflict "recurrence controller changed during target read"))
    ~capture_target:(fun ~admission ~target ->
      let%bind services, entry, before = begin_call admission in
      let checkpoint () =
        Eio.Fiber.check ();
        match recheck admission services entry with
        | Ok _ -> ()
        | Error error -> raise (Recurrence_capture_rejected error)
      in
      let%bind captured =
        match target with
        | A.Recurrence_native_request.Target.Authored_child { name; mode } ->
          let%bind () =
            if
              P.Principal.has_scope
                (Operator_authorization.principal (Admission.actor admission))
                View_session_transcript
            then Ok ()
            else
              Error
                (unavailable
                   Permission_denied
                   "recurrence source capture requires transcript-read authority")
          in
          let%bind public = Admission.capabilities admission in
          (try
             Recurrence_authored_source.capture
               t.authored_resources
               ~state:before
               ~public
               ~name
               ~mode
               ~checkpoint
           with
           | Recurrence_capture_rejected error -> Error error)
        | Existing_session { session = target_session; input } ->
          let original = Admission.actor admission in
          let authorize target_state =
            target_visible admission before (A.Session_state.summary target_state)
          in
          let%bind target_entry =
            acquire_recurrence_target t ~session:target_session ~actor:original ~authorize
          in
          let%bind preview =
            preview_recurrence_source_with_parent
              t
              target_entry
              ~actor:original
              ~authorize
              ~with_parent:(fun owner ~reference:_ ~target:_ f ->
                if phys_equal owner entry.runtime
                then (
                  let%bind _ = recheck admission services entry in
                  let%bind capabilities = Admission.capabilities admission in
                  let%bind source = f capabilities in
                  let%map _ = recheck admission services entry in
                  source)
                else
                  Runtime_owner.with_loaded_source_capabilities_reported
                    owner
                    ~source_owner:t.runtime_source_owner
                    f
                  |> Runtime_owner.Scope_outcome.resume)
          in
          let%bind current = Actor.state target_entry.actor in
          let%bind () = check_registered_entry t target_entry ~session:target_session in
          let%bind () = authorize current in
          if
            Int64.equal
              current.counters.revision
              preview.Recurrence_source_preview.expected_revision
          then
            A.Recurrence_target.create_existing
              ~session:target_session
              ~source:preview.source
              ~configuration_revision:current.spec.configuration_revision
              ~input
          else Error (unavailable Conflict "recurrence target changed after preview")
      in
      let%bind after = recheck admission services entry in
      if Int64.equal before.counters.revision after.counters.revision
      then Ok captured
      else Error (unavailable Conflict "recurrence controller changed during capture"))
    ~apply:(fun ~admission ~request ->
      let%bind services, entry, _state = begin_call admission in
      (* Original Run authorization can yield before the final refresh. Check
         the same registered tuple again, then leave the inherited host check
         last before enqueue. The Actor authorizer itself remains non-yielding. *)
      let refresh () =
        let%bind actual, _ = registered admission in
        let%bind () =
          if
            phys_equal actual.actor entry.actor
            && phys_equal actual.runtime entry.runtime
            && Option.equal phys_equal actual.store_handle entry.store_handle
          then Ok ()
          else Error (unavailable Permission_denied "recurrence invoking owner changed")
        in
        A.Script_tool_calls.check_current_metadata_admission
          services
          (Admission.invocation admission)
          (Admission.binding admission)
      in
      let authorize current =
        let%bind () = pure admission current in
        if
          current.halted
          || Option.is_some current.failure
          || P.Session.equal_desired_state current.lifecycle.desired Stopped
          || Option.exists current.active_operation ~f:(fun operation ->
            match operation.P.Operation.state with
            | Cancelling | Cancelled | Failed _ | Interrupted _ -> true
            | Starting | Running | Completed -> false)
        then Error (unavailable Permission_denied "recurrence native owner has stopped")
        else Ok ()
      in
      (* This is already-admitted metadata work. The Actor repeats exact local
         original/binding/generation/profile/stop checks at its writer boundary.
         Cross-Actor inherited policy was checked immediately before submission;
         it is not an atomic global policy transaction across writer IO. Stored
         recurrence metadata grants no future launch/target authority. Return a
         real ACK directly rather than concealing it with post-ACK rejection. *)
      Actor.recurrence_native_command entry.actor ~admission ~authorize ~refresh ~request)
;;

let goal_metadata_service t (profile : Agent_session.Permission_policy.t) actor_ref =
  let module A = Agent_session in
  let module Actor = A.Session_actor in
  let module Admission = A.Goal_native_admission in
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let authorize
        (invocation : P.Invocation.t)
        principal_id
        actor
        (state : A.Session_state.t)
    =
    if
      Operator_authorization.is_current actor
      && P.Id.Principal.equal (Operator_authorization.principal actor).id principal_id
      && P.Id.Session.equal invocation.context.session_id state.identity.session_id
      && Int.equal invocation.context.generation state.identity.generation
      && String.equal
           profile.A.Permission_policy.revision_digest
           state.spec.permission_profile_digest
      && (not state.halted)
      && Option.is_none state.failure
      && not
           (Option.exists state.active_operation ~f:(fun operation ->
              match operation.P.Operation.state with
              | Cancelling | Cancelled | Failed _ | Interrupted _ -> true
              | Starting | Running | Completed -> false))
    then Ok ()
    else
      Error
        (unavailable Permission_denied "Goal metadata invoking owner changed or stopped")
  in
  let with_actor effect_kind admission f =
    let%bind actor = extension_actor actor_ref in
    let%bind current = Actor.state actor in
    let%bind () = Admission.check_now admission current ~effect_kind in
    let invocation = Admission.invocation admission in
    let original = Admission.actor admission in
    (* The native token ends before Invocation completion. Later checks use the
       exact transferred command custody supplied by the Actor, not that token. *)
    let authorize = authorize invocation (Operator_authorization.principal original).id in
    let%bind () = authorize original current in
    f actor authorize
  in
  A.Goal_native_metadata_service.create
    ~get:(fun ~admission ~goal_id ->
      with_actor Get admission (fun actor authorize ->
        let%bind current = Actor.native_goal_state actor ~admission ~authorize in
        let session =
          P.Session_ref.create
            ~server_id:(Agent_store.Session_store.server_id t.store)
            ~session_id:current.identity.session_id
        in
        let%bind view = A.Goal_native_metadata_view.capture current ~session ~goal_id in
        A.Goal_native_metadata_view.to_json view))
    ~create_goal:(fun ~admission ~request ->
      with_actor Create admission (fun actor authorize ->
        Actor.stage_native_goal_create actor ~admission ~authorize ~request))
    ~start:(fun ~admission ~request ->
      with_actor Start admission (fun actor authorize ->
        Actor.stage_native_goal_start actor ~admission ~authorize ~request))
    ~resume:(fun ~admission ~request ->
      with_actor Resume admission (fun actor authorize ->
        Actor.stage_native_goal_resume actor ~admission ~authorize ~request))
    ~control:(fun ~admission ~request ->
      let effect_kind =
        match P.Goal_native_control_request.mutation request with
        | Hold _ -> Admission.Effect.Hold
        | Abandon _ -> Abandon
      in
      with_actor effect_kind admission (fun actor authorize ->
        Actor.stage_native_goal_control actor ~admission ~authorize ~request))
    ~edit:(fun ~admission ~request ->
      let effect_kind =
        match P.Goal_edit.mutation request with
        | Revise_objective _ -> Admission.Effect.Objective
        | Record_progress _ -> Progress
      in
      with_actor effect_kind admission (fun actor authorize ->
        Actor.stage_native_goal_edit actor ~admission ~authorize ~edit:request))
;;

let create
      ~sw
      ~env
      ~store
      ~registry
      ~idempotency_store
      ~blob_store
      ~prompts
      ~workspaces
      ~permission_profiles
      ~manifest_grants
      ~quota_manager
      ~job_capacity
      ~tool_dir
      ~home
      ~inference_policy
      ~interactive_permission_responder
      ~context_capacity_host
      ~local_recovery_host
      ~qualify_chatml_extensions
      ~session_helpers
      ~independent_lifetime_policy
      ~chatml_runtime_policy
      ~authoring_validation_host
      ~script_preparation
      ~content_limits
      ~child_sources
      ~recurrence_planning_host
      ~durability
      ~limits
  =
  let authoring_validation_host =
    match qualify_chatml_extensions with
    | false -> authoring_validation_host
    | true ->
      Agent_session.Authoring_runtime.configure_host
        ?host:authoring_validation_host
        ~policy:execution_request_policy
        ()
      |> Result.ok_or_failwith
      |> Option.some
  in
  let catalogs = Catalogs.create ~workspaces ~permission_profiles ~manifest_grants in
  let bundle_limits =
    Option.value_map
      authoring_validation_host
      ~default:Chatmd_source_bundle.default_limits
      ~f:Chat_response.Authoring_validation.bundle_limits
  in
  let document_limits =
    Agent_session.Persistence_codec.limits ~max_bytes:limits.snapshot_payload_limit
    |> Result.map_error ~f:(fun e ->
      Sexp.to_string_hum (Document_schema.Error.sexp_of_t e))
    |> Result.ok_or_failwith
  in
  let recovery_cpu =
    Agent_session.Session_recovery_cpu.create
      ~domain_mgr:(Eio.Stdenv.domain_mgr env)
      ~limits:document_limits
  in
  let rec t =
    { sw
    ; env
    ; store
    ; registry
    ; runtime_source_owner = Agent_session.Runtime_source_owner.create ()
    ; authored_resources = Authored_resources.create ()
    ; native_metadata_target =
        (fun session_id -> acquire_native_metadata_target t session_id)
    ; authored_services =
        (fun prepared borrowed -> authored_call_services t prepared borrowed)
    ; recurrence_service =
        (fun profile actor_ref -> recurrence_service t profile actor_ref)
    ; goal_metadata_service =
        (fun profile actor_ref -> goal_metadata_service t profile actor_ref)
    ; successor_guidance = (fun actor_ref -> Successor_guidance.create t actor_ref)
    ; recovery_history_service =
        (fun actor_ref -> recovery_history_native_service t actor_ref)
    ; protected_source_authority =
        Inference_runtime.Protected_delivery.Lease.Authority.create ()
    ; recovery_note_delivery = None
    ; recovery_asset_submissions = Recovery_asset_submission.create ()
    ; generated_creation_mutex = Eio.Mutex.create ()
    ; idempotency_store
    ; blob_store
    ; prompts
    ; catalogs
    ; quota_manager
    ; job_capacity
    ; tool_dir
    ; home
    ; inference_policy
    ; interactive_permission_responder
    ; context_capacity_host
    ; local_recovery_host
    ; qualify_chatml_extensions
    ; session_helpers
    ; independent_lifetime_policy
    ; chatml_runtime_policy
    ; authoring_validation_host
    ; instruction_sources = None
    ; script_preparation
    ; content_limits
    ; child_sources
    ; recurrence_planning_host
    ; durability
    ; limits
    ; document_limits
    ; recovery_cpu
    ; journal_document_limits =
        Agent_session.Persistence_codec.limits ~max_bytes:limits.max_journal_payload
        |> Result.map_error ~f:(fun e ->
          Sexp.to_string_hum (Document_schema.Error.sexp_of_t e))
        |> Result.ok_or_failwith
    ; generated_creation =
        { limits = bundle_limits
        ; create = (fun borrowed request -> create_from_native t borrowed request)
        }
    ; managed_output_cursors = Managed_output_cursor.create ()
    ; managed_sessions =
        { status = (fun borrowed child_id -> managed_status t borrowed child_id)
        ; send =
            (fun borrowed child_id ~key ~message ->
              managed_send t borrowed child_id ~key ~message)
        ; read =
            (fun borrowed child_id ~receipt_id ~cursor ~limit ->
              managed_read t borrowed child_id ~receipt_id ~cursor ~limit)
        ; wait =
            (fun borrowed child_id ~target ~timeout_ms ->
              managed_wait t borrowed child_id ~target ~timeout_ms)
        ; stop =
            (fun borrowed child_id ~key ~mode ->
              managed_stop t borrowed child_id ~key ~mode)
        }
    }
  in
  t
;;

let validate_session_removal t (state : Agent_session.Session_state.t) =
  let module D = Agent_store.Delegation_store in
  let session_id = state.identity.session_id in
  let open Result.Let_syntax in
  let%bind loaded_runtime_ids =
    List.fold_result (Session_registry.entries t.registry) ~init:[] ~f:(fun ids entry ->
      if Runtime_owner.is_loaded entry.Session_registry.runtime
      then (
        let%map state = Agent_session.Session_actor.state entry.actor in
        state.Agent_session.Session_state.identity.session_id :: ids)
      else Ok ids)
  in
  with_generated_creation_lock t (fun () ->
    let open Result.Let_syntax in
    let%bind live =
      D.with_records
        (Agent_store.Session_store.delegations t.store)
        ~max_records:t.limits.delegation_recovery_max_count
        ~max_bytes:t.limits.delegation_recovery_max_bytes
        ~f:(fun records ->
          let open Result.Let_syntax in
          let%bind indexed = Agent_store.Session_store.list_sessions_checked t.store in
          let still_live record =
            let child_id = record.D.admission.child_session_id in
            let child =
              List.find indexed ~f:(fun entry ->
                Agent_protocol.Id.Session.equal
                  entry.Agent_store.Session_index.Entry.session.id
                  child_id)
            in
            Option.is_none record.revocation
            || Option.exists child ~f:(fun child ->
              Agent_protocol.Session.equal_desired_state
                child.session.desired_state
                Running
              || Option.is_some child.session.active_operation
              || child.pending_initial_start
              || child.runnable_job_count > 0
              || child.deliverable_job_count > 0
              || Option.is_some child.earliest_schedule_due)
            || ((not (Agent_protocol.Id.Session.equal child_id session_id))
                && List.mem
                     loaded_runtime_ids
                     child_id
                     ~equal:Agent_protocol.Id.Session.equal)
          in
          Ok
            (List.exists records ~f:(fun record ->
               (Agent_protocol.Id.Session.equal record.D.key.parent_session_id session_id
                || Agent_protocol.Id.Session.equal
                     record.admission.child_session_id
                     session_id)
               && still_live record)))
      |> Result.map_error ~f:protocol_of_store
    in
    if live
    then Error (unavailable Conflict "session has a live durable delegation obligation")
    else Ok ())
;;

module Seed_recovery_limits = Session_seed_recovery.Limits

module Seed_outcome = struct
  type t =
    | Created of Session_registry.entry
    | Rejected of Agent_protocol.Error.t
    | Uncertain of Agent_protocol.Error.t
end

let seed_definition t id =
  match Agent_session.Prompt_catalog.find t.prompts id with
  | None -> Error (unavailable Prompt_not_found "seed definition is absent")
  | Some entry -> Ok entry.definition
;;

let seed_from_recipe
      t
      recipe
      ~principal
      ~request
      ~command_audit
      ~attempted
      ~retained_source
      ~checkpoint
  =
  let open Result.Let_syntax in
  let%bind candidate =
    Session_seed_layout.prepare
      recipe
      ~env:t.env
      ~store:t.store
      ~principal
      ~request
      ~command_audit
      ~timestamp:(now t)
      ~limits:t.journal_document_limits
      ~max_work_steps:(Document_schema.Limits.max_nodes t.document_limits)
      ~checkpoint
  in
  checkpoint ();
  let%bind () =
    match retained_source with
    | None -> Ok ()
    | Some (handle, current) ->
      if Agent_store.Session_store.Lifecycle.Current.is_current current handle
      then Ok ()
      else Error (unavailable Conflict "seed retained source changed during admission")
  in
  let physical_roots =
    Catalogs.workspace_definitions t.catalogs
    |> List.filter_map ~f:(fun definition ->
      checkpoint ();
      match definition.Agent_session.Workspace_definition.source with
      | Physical { configured_root } -> Some configured_root
      | Temporary _ -> None)
  in
  attempted := true;
  let%bind handle, state =
    Session_seed_layout.install candidate ~sw:t.sw ~physical_roots ~checkpoint
    |> Result.map_error ~f:protocol_of_store
  in
  match
    finish_unloaded_creation
      ~retain_initial_proof:true
      t
      handle
      state
      ~command_audit:(Some command_audit)
  with
  | Ok _ as success -> success
  | Error _ as failure ->
    close_unretained_handle_after_failure t handle;
    failure
  | exception exn ->
    let backtrace = Backtrace.Exn.most_recent () in
    close_unretained_handle_after_failure t handle;
    Exn.raise_with_original_backtrace exn backtrace
;;

let seed_session t ~principal ~request ~command_audit ~checkpoint =
  let module P = Agent_protocol in
  let module S = Agent_session in
  let module R = P.Session_seed.Request in
  let attempted = ref false in
  let admit () =
    let open Result.Let_syntax in
    if not (P.Principal.has_scope principal Create_sessions)
    then Error (unavailable Permission_denied "seed creation scope is required")
    else
      with_seed_work
        ~max_work_steps:(Document_schema.Limits.max_nodes t.document_limits)
        ~checkpoint
        (fun checkpoint ->
           let%bind audit =
             Agent_store.Idempotency_store.Command_audit.decode command_audit
             |> Result.map_error ~f:protocol_of_store
           in
           let%bind digest =
             P.Json_codec.canonical_string (R.to_json request)
             |> Result.map ~f:(fun encoded ->
               Digestif.SHA256.(digest_string encoded |> to_hex))
           in
           let%bind () =
             if
               audit.protected_record
               && Option.is_none audit.key.session_id
               && String.equal audit.key.method_name "session.seed"
               && P.Id.Principal.equal audit.key.principal_id principal.id
               && P.Idempotency_key.equal
                    audit.key.idempotency_key
                    (R.idempotency_key request)
               && String.equal audit.request_digest digest
             then Ok ()
             else Error (unavailable Invalid_request "seed original audit differs")
           in
           let%bind () =
             match
               Agent_store.Idempotency_store.lookup
                 t.idempotency_store
                 ~key:audit.key
                 ~request_digest:audit.request_digest
             with
             | Replay
                 { retention = Protected
                 ; outcome = Pending
                 ; accepted_transaction_sequence = None
                 ; _
                 } -> Ok ()
             | Missing | Conflict _ | Replay _ ->
               Error
                 (unavailable
                    Invalid_state
                    "seed creation requires its actual original protected Pending receipt")
           in
           checkpoint ();
           with_catalog_admission t ~f:(fun () ->
             let create ?(retained_source = None) recipe =
               seed_from_recipe
                 t
                 recipe
                 ~principal
                 ~request
                 ~command_audit
                 ~attempted
                 ~retained_source
                 ~checkpoint
             in
             let select definition =
               let%bind workspace =
                 resolve_workspace_definition t definition (R.spec request).workspace
               in
               let%map profile =
                 permission_profile t definition.S.Prompt_definition.permission_profile
               in
               workspace, profile
             in
             match R.code request with
             | Catalog { definition_id; expected_revision } ->
               let%bind definition, revision = resolve_prompt t (Catalog definition_id) in
               let%bind () =
                 if
                   P.Id.Prompt_revision.equal
                     expected_revision
                     (S.Prompt_revision.id revision)
                 then Ok ()
                 else Error (unavailable Conflict "seed catalog revision changed")
               in
               let%bind workspace, profile = select definition in
               let%bind target =
                 t.inference_policy.capture_inference_target
                   ~prompt_revision_id:(S.Prompt_revision.id revision)
                   ~config:
                     (Chat_response.Config.of_elements
                        (S.Prompt_revision.elements revision))
                 |> Result.map_error ~f:(fun error ->
                   unavailable
                     Invalid_state
                     (Sexp.to_string_hum
                        (Inference_runtime.Preparation_error.sexp_of_t error)))
               in
               let%bind inference_target =
                 Inference.Selection.captured target ~limits:t.document_limits
                 |> Result.map_error ~f:(fun error ->
                   unavailable
                     Invalid_request
                     (Sexp.to_string_hum (Inference.Request.Error.sexp_of_t error)))
               in
               let%bind recipe =
                 Session_seed_admission.catalog
                   request
                   ~definition
                   ~revision
                   ~workspace
                   ~profile
                   ~inference_target
                   ~checkpoint
               in
               create recipe
             | Retained expected ->
               let reference = P.Session_lifecycle.Expected.reference expected in
               let%bind () =
                 if
                   P.Id.Server.equal
                     (P.Session_ref.server_id reference)
                     (Agent_store.Session_store.server_id t.store)
                 then Ok ()
                 else
                   Error
                     (unavailable Invalid_request "seed source belongs to another host")
               in
               let retained =
                 Retained_session.create
                   ~store:t.store
                   ~registry:t.registry
                   ~read_owned:(read_owned_session t)
               in
               Retained_session.with_state
                 retained
                 ~session_id:(P.Session_ref.session_id reference)
                 ~authorize:(fun summary ->
                   if
                     P.Principal.has_scope principal View_session_transcript
                     && Authorization.session_visible_to principal summary
                   then Ok ()
                   else Error (unavailable Permission_denied "seed source is not visible"))
                 ~f:(fun handle state ->
                   let%bind lifecycle =
                     Agent_store.Session_store.read_lifecycle t.store handle
                     |> Result.map_error ~f:protocol_of_store
                   in
                   let%bind () =
                     if
                       state.identity.generation
                       = P.Session_lifecycle.Expected.generation expected
                       && Int64.equal
                            state.counters.revision
                            (P.Session_lifecycle.Expected.session_revision expected)
                       && P.Session_lifecycle.Revision.equal
                            (Agent_store.Session_archive_record.revision
                               (Agent_store.Session_store.Lifecycle.Observation.value
                                  lifecycle))
                            (P.Session_lifecycle.Expected.lifecycle_revision expected)
                     then Ok ()
                     else Error (unavailable Conflict "seed retained anchor changed")
                   in
                   let%bind definition_id =
                     Result.of_option
                       state.spec.prompt_definition_id
                       ~error:
                         (unavailable
                            Invalid_request
                            "retained seed has no catalog definition")
                   in
                   let%bind definition = seed_definition t definition_id in
                   let%bind workspace, current_profile = select definition in
                   let%bind current =
                     Agent_store.Session_store.current_lifecycle
                       t.store
                       handle
                       ~current_entry:(index_entry state)
                     |> Result.map_error ~f:protocol_of_store
                   in
                   let%bind recipe =
                     Session_seed_admission.retained
                       request
                       ~state
                       ~definition
                       ~workspace
                       ~current_profile
                       ~checkpoint
                   in
                   create ~retained_source:(Some (handle, current)) recipe)))
  in
  match admit () with
  | Ok entry -> Seed_outcome.Created entry
  | Error error ->
    if !attempted then Seed_outcome.Uncertain error else Seed_outcome.Rejected error
;;

let reconcile_seed_creations t ~limits ~checkpoint =
  Session_seed_recovery.reconcile (seed_recovery t) ~limits ~checkpoint
;;

let check_execution_selection t entry =
  if Session_registry.execution_selected t.registry entry
  then Ok ()
  else Error (unavailable Conflict "recurrence entry is not selected for execution")
;;

let check_execution_selected_owner t entry ~session =
  let open Result.Let_syntax in
  let%bind () = check_registered_owner t entry ~session in
  check_execution_selection t entry
;;

let check_execution_selected_entry t entry ~session =
  let open Result.Let_syntax in
  let%bind () = check_registered_entry t entry ~session in
  check_execution_selection t entry
;;

let check_recurrence_controller_selection t entry ~session =
  let open Result.Let_syntax in
  let%bind reserved = registered_entry_reservation t entry ~session in
  let%bind () = check_execution_selection t entry in
  if reserved
  then
    Error
      (Agent_protocol.Error.create
         Conflict
         ~message:"recurrence controller has a concurrent lifecycle reservation"
         ~retryable:true
         ())
  else Ok ()
;;

let read_recurrence_state t ~session ~actor ~authorize =
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let check summary =
    let%bind () = check_recurrence_original actor in
    let%bind () =
      if
        P.Id.Server.equal
          (P.Session_ref.server_id session)
          (Agent_store.Session_store.server_id t.store)
        && P.Id.Session.equal (P.Session_ref.session_id session) summary.P.Session.id
      then Ok ()
      else
        Error (unavailable Invalid_request "recurrence read belongs to another session")
    in
    let%bind () = authorize summary in
    check_recurrence_original actor
  in
  let%bind () = check_recurrence_original actor in
  let%bind () =
    if
      P.Id.Server.equal
        (P.Session_ref.server_id session)
        (Agent_store.Session_store.server_id t.store)
    then Ok ()
    else Error (unavailable Invalid_request "recurrence read belongs to another host")
  in
  let%bind state =
    Session_registry.read_state
      t.registry
      ~authorize:check
      (P.Session_ref.session_id session)
  in
  let%map () = check (Agent_session.Session_state.summary state) in
  state
;;

let acquire_recurrence_child ?(fresh_goal = false) t ~parent ~actor ~authorize ~occurrence
  =
  let module A = Agent_session in
  let module P = Agent_protocol in
  let module D = Agent_store.Delegation_store in
  let module R = A.Recurrence_child_reservation in
  let open Result.Let_syntax in
  let parent_session =
    A.Recurrence_identity.Occurrence.definition occurrence
    |> A.Recurrence_identity.Definition.controller
  in
  let facts () =
    let%bind () = check_recurrence_original actor in
    let%bind () = check_registered_entry t parent ~session:parent_session in
    let%bind state = A.Session_actor.state parent.Session_registry.actor in
    let entries =
      Option.value_map
        state.recurrence_catalog
        ~default:[]
        ~f:A.Recurrence_catalog.entries
    in
    let%bind entry =
      List.find entries ~f:(fun entry ->
        P.Id.Recurrence.equal
          (A.Recurrence_entry.id entry)
          (A.Recurrence_identity.Occurrence.definition occurrence
           |> A.Recurrence_identity.Definition.recurrence_id))
      |> Result.of_option
           ~error:(unavailable Conflict "captured occurrence is not retained")
    in
    let%bind definition =
      List.find (A.Recurrence_entry.definitions entry) ~f:(fun definition ->
        A.Recurrence_identity.Definition.equal
          (A.Recurrence_definition.key definition)
          (A.Recurrence_identity.Occurrence.definition occurrence))
      |> Result.of_option
           ~error:(unavailable Conflict "captured definition is not retained")
    in
    let%bind () = authorize state definition in
    let%bind () =
      match fresh_goal, A.Recurrence_definition.goal_binding definition with
      | false, _ | true, Unbound -> Ok ()
      | true, Controller_goal binding ->
        A.Recurrence_goal_capture.check_current
          binding
          state
          ~owner:parent_session
          ~source:(A.Recurrence_definition.source definition)
          ~now:(now t)
    in
    let%bind frontier = A.Recurrence_entry.frontier entry in
    let%bind reservation =
      List.find (A.Recurrence_frontier.protected_children frontier) ~f:(fun row ->
        A.Recurrence_identity.Occurrence.equal occurrence (R.occurrence row))
      |> Result.of_option
           ~error:(unavailable Conflict "captured reservation is not retained")
    in
    let%bind association =
      List.find (A.Recurrence_frontier.child_associations frontier) ~f:(fun row ->
        A.Recurrence_identity.Occurrence.equal
          occurrence
          (A.Recurrence_child_association.occurrence row))
      |> Result.of_option ~error:(unavailable Conflict "captured child is not linked")
    in
    let%bind () = A.Recurrence_child_association.validate association ~reservation in
    let reference = A.Recurrence_child_association.reference association in
    let%bind record =
      D.resolve (Agent_store.Session_store.delegations t.store) reference
      |> Result.map_error ~f:protocol_of_store
    in
    let%bind () =
      if D.equal_stage record.stage Linked
      then Ok ()
      else Error (unavailable Conflict "captured child has no actual linked publication")
    in
    let%bind origin = A.Recurrence_child_origin.of_record record in
    let%bind () = A.Recurrence_child_origin.validate_definition origin definition in
    let%bind () =
      if R.equal reservation (A.Recurrence_child_origin.reservation origin)
      then Ok ()
      else Error (unavailable Conflict "captured record has another reservation")
    in
    let%bind () = check_recurrence_original actor in
    let%map () = check_registered_entry t parent ~session:parent_session in
    reference, record, origin, state, definition
  in
  let%bind reference, _, origin, parent_state, definition = facts () in
  let session =
    P.Session_ref.create
      ~server_id:(Agent_store.Session_store.server_id t.store)
      ~session_id:reference.child_session_id
  in
  let verify state =
    let%bind () = check_recurrence_original actor in
    let%bind () = authorize parent_state definition in
    A.Recurrence_child_origin.validate_source origin state
  in
  let%bind entry = acquire_recurrence_target t ~session ~actor ~authorize:verify in
  let%bind state = A.Session_actor.state entry.Session_registry.actor in
  let%bind current, record, origin, _, _ = facts () in
  let%bind () =
    if D.Reference.equal reference current
    then Ok ()
    else Error (unavailable Conflict "captured child association changed")
  in
  let%bind () = A.Recurrence_child_origin.validate_source origin state in
  let%bind artifact_store =
    Agent_store.Prompt_artifact_store.open_existing
      ~env:t.env
      ~root:
        (Agent_store.Data_root.prompt_artifacts_path
           (Agent_store.Session_store.data_root t.store))
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind _ =
    A.Captured_recurrence_source.restore
      ~artifact_store
      ~content_limits:t.content_limits
      ~record
      ~state
      ~checkpoint:Eio.Fiber.check
  in
  let%bind final_reference, final_record, _, _, _ = facts () in
  let%bind () =
    if D.Reference.equal reference final_reference && D.equal_record record final_record
    then Ok ()
    else Error (unavailable Conflict "captured record changed during recovery")
  in
  let%map () = check_registered_entry t entry ~session in
  { Recurrence_child.session; reference }, entry
;;

let select_existing_goal_source t entry ~parent_cleanup ~prepare ~check_selected f =
  let module Scope = Runtime_owner.Scope_outcome in
  with_selected_source
    t
    entry
    ~with_parent:(fun owner ~reference:_ ~target:_ f ->
      parent_cleanup := Deferred_parent_cleanup.Awaiting_report;
      let outcome =
        Runtime_owner.with_loaded_source_capabilities_reported
          owner
          ~source_owner:t.runtime_source_owner
          f
      in
      parent_cleanup := Reported (Scope.cleanup outcome);
      Scope.resume outcome)
    ~with_source:(fun source f -> Result.bind (prepare source) ~f)
    ~check_selected
    f
;;

let finish_existing_goal_source ~outcome ~parent_cleanup ~preparation ~end_preparation =
  let module Scope = Runtime_owner.Scope_outcome in
  let cleanup =
    match parent_cleanup with
    | Deferred_parent_cleanup.Not_acquired -> Scope.cleanup outcome
    | Reported parent -> Scope.Cleanup.combine parent (Scope.cleanup outcome)
    | Awaiting_report ->
      Scope.Cleanup.combine
        (Scope.Cleanup.failed
           (Protocol
              (unavailable
                 Internal_error
                 "Goal parent source cleanup report is unavailable")))
        (Scope.cleanup outcome)
  in
  match preparation with
  | None -> cleanup
  | Some preparation ->
    (* Actual target/parent reporters have returned before factual Actor close.
       Missing or failed cleanup is never promoted to joined by this close. *)
    let closed =
      Eio.Cancel.protect (fun () ->
        try Ok (end_preparation preparation) with
        | exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ()))
    in
    (match closed with
     | Ok (Ok ()) -> cleanup
     | Ok (Error failure) ->
       Scope.Cleanup.combine cleanup (Scope.Cleanup.failed (Protocol failure))
     | Error (exn, backtrace) ->
       Scope.Cleanup.combine cleanup (Scope.Cleanup.failed (Raised (exn, backtrace))))
;;

let resume_existing_goal_source outcome cleanup =
  let module Scope = Runtime_owner.Scope_outcome in
  match Scope.resume outcome with
  | Error _ as failure -> failure
  | Ok _ as result ->
    (match Scope.Cleanup.status cleanup with
     | Never_acquired | Joined -> result
     | Failed (Protocol failure, _) -> Error failure
     | Failed (Raised (exn, backtrace), _) ->
       Exn.raise_with_original_backtrace exn backtrace)
;;

module Goal_resume_source = struct
  module Decision = Runtime_owner.Goal_resume_source.Decision

  type 'a t =
    { outcome : 'a Decision.t Runtime_owner.Scope_outcome.t
    ; receipt : Agent_session.Goal_command_receipt.t option
    ; cleanup : Runtime_owner.Scope_outcome.Cleanup.t
    }

  let receipt t = t.receipt
  let cleanup t = t.cleanup
  let result t = resume_existing_goal_source t.outcome t.cleanup
end

module Goal_resume_issuer = struct
  type t =
    | Operator of
        { actor : Operator_authorization.t
        ; authorize :
            Agent_session.Session_state.t -> (unit, Agent_protocol.Error.t) result
        ; request : Agent_session.Goal_resume_request.t
        }
    | Native of Agent_session.Session_actor.Goal_native_resume.Selection.t
end

let with_goal_resume_issued_source_reported
      t
      (entry : Session_registry.entry)
      ~issuer
      ~session
      f
  =
  let module Actor = Agent_session.Session_actor in
  let module Scope = Runtime_owner.Scope_outcome in
  let module Source = Runtime_owner.Goal_resume_source in
  let open Result.Let_syntax in
  let%bind () = check_registered_entry t entry ~session in
  let%bind () =
    if Runtime_owner.belongs_to_actor entry.runtime entry.actor
    then Ok ()
    else Error (unavailable Invalid_state "source runtime belongs to another Actor")
  in
  let parent_cleanup = ref Deferred_parent_cleanup.Not_acquired in
  let report =
    let with_source =
      match issuer with
      | Goal_resume_issuer.Operator { actor; authorize; request } ->
        Runtime_owner.with_goal_resume_source_reported
          entry.runtime
          ~source_owner:t.runtime_source_owner
          ~actor
          ~authorize
          ~session
          ~request
      | Native selection ->
        Runtime_owner.with_native_goal_resume_source_reported
          entry.runtime
          ~source_owner:t.runtime_source_owner
          ~selection
    in
    with_source (fun stage ->
      select_existing_goal_source
        t
        entry
        ~parent_cleanup
        ~prepare:(fun source -> Source.prepare stage ~source)
        ~check_selected:Runtime_owner.Prepared_goal_continuation.check_basis
        f)
  in
  let outcome = Source.Report.outcome report in
  let cleanup =
    finish_existing_goal_source
      ~outcome
      ~parent_cleanup:!parent_cleanup
      ~preparation:(Source.Report.preparation report)
      ~end_preparation:(fun preparation ->
        Actor.end_goal_continuation_preparation entry.actor ~preparation)
  in
  let receipt =
    match Source.Report.preparation report with
    | Some preparation -> Actor.Goal_continuation.Preparation.receipt preparation
    | None ->
      (match Scope.primary outcome with
       | Returned (Ok (Source.Decision.Retained receipt)) -> Some receipt
       | Returned (Ok (Fresh _) | Error _) | Raised _ -> None)
  in
  Ok { Goal_resume_source.outcome; receipt; cleanup }
;;

let with_goal_resume_source_reported t entry ~actor ~authorize ~session ~request f =
  with_goal_resume_issued_source_reported
    t
    entry
    ~session
    ~issuer:(Goal_resume_issuer.Operator { actor; authorize; request })
    f
;;

let with_native_goal_start_source t ~entry ~selection f =
  let open Result.Let_syntax in
  let session =
    Agent_session.Session_actor.Goal_native_start.Selection.session selection
  in
  let%bind () = check_registered_entry t entry ~session in
  with_deferred_run_source
    t
    entry
    ~observation:(Deferred_observation.Native_goal_start selection)
    ~with_source_stage:
      (Runtime_owner.with_native_goal_start_source_reported
         entry.Session_registry.runtime
         ~source_owner:t.runtime_source_owner
         ~selection)
    (fun source -> f (Runtime_owner.Deferred_source.preparation source))
;;

let with_native_goal_resume_source_reported t entry ~selection f =
  let session =
    Agent_session.Session_actor.Goal_native_resume.Selection.session selection
  in
  with_goal_resume_issued_source_reported
    t
    entry
    ~session
    ~issuer:(Goal_resume_issuer.Native selection)
    f
;;

let with_goal_execution_source t (entry : Session_registry.entry) ~with_stage f =
  let module Actor = Agent_session.Session_actor in
  let module Source = Runtime_owner.Goal_execution_source in
  let open Result.Let_syntax in
  let%bind state = Actor.state entry.actor in
  let session =
    Agent_protocol.Session_ref.create
      ~server_id:(Agent_store.Session_store.server_id t.store)
      ~session_id:state.identity.session_id
  in
  let%bind () = check_registered_owner t entry ~session in
  let%bind () =
    if Runtime_owner.belongs_to_actor entry.runtime entry.actor
    then Ok ()
    else Error (unavailable Invalid_state "source runtime belongs to another Actor")
  in
  let parent_cleanup = ref Deferred_parent_cleanup.Not_acquired in
  let report =
    with_stage (fun stage ->
      select_existing_goal_source
        t
        entry
        ~parent_cleanup
        ~prepare:(fun source -> Source.prepare stage ~source)
        ~check_selected:Runtime_owner.Prepared_goal_execution.check_basis
        (fun prepared ->
           let%bind execution =
             Actor.prepare_goal_execution_runtime
               entry.actor
               ~binding:(Runtime_owner.Prepared_goal_execution.binding prepared)
           in
           f prepared execution))
  in
  let outcome = Source.Report.outcome report in
  let cleanup =
    finish_existing_goal_source
      ~outcome
      ~parent_cleanup:!parent_cleanup
      ~preparation:(Source.Report.preparation report)
      ~end_preparation:(fun preparation ->
        Actor.end_goal_execution_runtime_preparation entry.actor ~preparation)
  in
  resume_existing_goal_source outcome cleanup
;;

let with_goal_job_runtime t (entry : Session_registry.entry) ~owner f =
  let module Actor = Agent_session.Session_actor in
  let open Result.Let_syntax in
  let%bind state = Actor.state entry.actor in
  let session =
    Agent_protocol.Session_ref.create
      ~server_id:(Agent_store.Session_store.server_id t.store)
      ~session_id:state.identity.session_id
  in
  let%bind () = check_registered_owner t entry ~session in
  let%bind () =
    match Actor.Job_runtime_owner.attribution owner with
    | Goal -> Actor.check_job_runtime_owner entry.actor ~owner
    | Ordinary ->
      Error
        (unavailable Invalid_request "ordinary Job requires its ordinary runtime path")
  in
  let%bind reused = Runtime_owner.with_loaded_goal_job_runtime entry.runtime ~owner f in
  match reused with
  | Reused result -> Ok (Runtime_owner.Construction_result.Built result)
  | No_runtime ->
    let%bind decision =
      with_goal_execution_source
        t
        entry
        ~with_stage:
          (Runtime_owner.with_goal_job_source_reported
             entry.runtime
             ~source_owner:t.runtime_source_owner
             ~owner)
        (fun prepared execution ->
           Runtime_owner.with_goal_job_runtime entry.runtime ~prepared ~execution f)
    in
    (match decision with
     | Fresh result -> Ok result
     | No_work | Suspended_goal _ ->
       Error
         (unavailable
            Invalid_state
            "claimed Job source did not retain its actual execution"))
;;

let execute_background_job t (entry : Session_registry.entry) job =
  let module Actor = Agent_session.Session_actor in
  let open Result.Let_syntax in
  let%bind state = Actor.state entry.actor in
  let session =
    Agent_protocol.Session_ref.create
      ~server_id:(Agent_store.Session_store.server_id t.store)
      ~session_id:state.identity.session_id
  in
  let%bind () = check_registered_owner t entry ~session in
  let%bind request =
    Runtime_owner.Background_job.prepare ~policy:execution_request_policy job
  in
  if
    Agent_protocol.Timestamp.compare
      (Runtime_owner.Background_job.deadline request)
      (now t)
    <= 0
  then Ok (Runtime_owner.Completed Agent_protocol.Completion.Expired)
  else
    Actor.with_job_execution
      entry.actor
      ~job_id:job.Agent_protocol.Job.id
      ~generation:job.generation
      ~attempt:job.attempt
      ~deadline:(Some (Runtime_owner.Background_job.deadline request))
      (fun execution ->
         match Actor.Job_runtime_owner.attribution execution.runtime_owner with
         | Ordinary ->
           Runtime_owner.execute_background_job_in_scope entry.runtime ~execution ~request
         | Goal ->
           let%bind result =
             with_goal_job_runtime t entry ~owner:execution.runtime_owner (fun runtime ->
               Runtime_owner.execute_background_job_runtime
                 entry.runtime
                 ~runtime
                 ~execution
                 ~request)
           in
           (match result with
            | Runtime_owner.Construction_result.Built outcome -> Ok outcome
            | Callback_completed _ ->
              Error
                (unavailable
                   Invalid_state
                   "Goal callback completed construction before Job execution")))
;;

module Goal_wake_result = struct
  type t =
    | No_work
    | Suspended_goal of Agent_session.Goal_execution_selection.Suspension.t
    | Handed_off of Agent_session.Session_actor.Goal_execution_runtime.Wake_result.t
    | Controlled of Agent_session.Session_actor.Goal_callback_control.t
end

let deliver_goal_wake t (entry : Session_registry.entry) ~wake =
  let open Result.Let_syntax in
  let%map decision =
    with_goal_execution_source
      t
      entry
      ~with_stage:
        (Runtime_owner.with_goal_wake_source_reported
           entry.runtime
           ~source_owner:t.runtime_source_owner
           ~wake)
      (fun prepared execution ->
         Runtime_owner.run_goal_wake_runtime
           entry.runtime
           ~prepared
           ~execution
           ~notification_policy:execution_request_policy
           ~max_notifications:t.limits.notifications.max_per_source)
  in
  match decision with
  | No_work -> Goal_wake_result.No_work
  | Suspended_goal suspension -> Suspended_goal suspension
  | Fresh
      (Agent_session.Session_actor.Goal_execution_runtime.Wake_result.Controlled control)
    -> Controlled control
  | Fresh ((Queued _ | Started _ | Waiting _ | Settled _) as result) -> Handed_off result
;;

let drain_idle_moderator t (entry : Session_registry.entry) =
  let module Actor = Agent_session.Session_actor in
  let open Result.Let_syntax in
  let%bind state = Actor.state entry.actor in
  let session =
    Agent_protocol.Session_ref.create
      ~server_id:(Agent_store.Session_store.server_id t.store)
      ~session_id:state.identity.session_id
  in
  let%bind () = check_registered_entry t entry ~session in
  let%bind () = Actor.reconcile_goal_wake_authority entry.actor ~request:Idle in
  let%bind selection = Actor.select_goal_runtime_wake entry.actor ~request:Idle in
  match selection with
  | Ordinary -> Runtime_owner.drain_idle_moderator entry.runtime
  | No_work | Suspended_goal _ -> Ok false
  | Wake wake ->
    let%map result = deliver_goal_wake t entry ~wake in
    (match result with
     | No_work | Suspended_goal _ -> false
     | Handed_off _ | Controlled _ -> true)
;;
