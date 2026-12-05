open! Core

type create_session =
  command_audit:Document_schema.Document.t option
  -> principal:Agent_protocol.Principal.t
  -> Agent_protocol.Session.Create_request.t
  -> (Session_registry.entry, Agent_protocol.Error.t) result

type create_session_authenticated =
  command_audit:Document_schema.Document.t option
  -> actor:Operator_authorization.t
  -> Agent_protocol.Session.Create_request.t
  -> (Session_registry.entry, Agent_protocol.Error.t) result

type goal_read =
  actor:Operator_authorization.t
  -> context:Connection_context.t
  -> Agent_protocol.Goal_query.Request.t
  -> (Agent_protocol.Goal_query.Result.t, Agent_protocol.Error.t) result

type goal_operator =
  actor:Operator_authorization.t
  -> context:Connection_context.t
  -> Agent_protocol.Goal_control.Request.t
  -> (Agent_protocol.Goal_control.Result.t, Agent_protocol.Error.t) result

type recurrence_read =
  actor:Operator_authorization.t
  -> context:Connection_context.t
  -> Agent_protocol.Recurrence_query.Request.t
  -> (Agent_protocol.Recurrence_query.Result.t, Agent_protocol.Error.t) result

type recurrence_operator =
  { execute :
      actor:Operator_authorization.t
      -> context:Connection_context.t
      -> Agent_protocol.Recurrence_control.Request.t
      -> (Agent_protocol.Recurrence_control.Result.t, Agent_protocol.Error.t) result
  ; check_disclosure :
      actor:Operator_authorization.t
      -> context:Connection_context.t
      -> Agent_protocol.Recurrence_control.Request.t
      -> (unit, Agent_protocol.Error.t) result
  }

type t =
  { sw : Eio.Switch.t
  ; env : Eio_unix.Stdenv.base
  ; registry : Session_registry.t
  ; prompts : Agent_session.Prompt_catalog.t
  ; workspaces : Agent_session.Workspace_catalog.t
  ; start_queue : Agent_session.Start_queue.t
  ; idempotency_store : Agent_store.Idempotency_store.t
  ; provider_operator : Provider_operator_port.t option
  ; configuration_choices : Configuration_choices.t option
  ; dependency_administration : Dependency_administration.t option
  ; dependency_receipts : Dependency_update_receipt.t
  ; seed_factory : Session_factory.t option
  ; seed_receipts : Session_seed_command.t option
  ; seed_recovery_limits : Session_factory.Seed_recovery_limits.t
  ; idempotency_mutex : Eio.Mutex.t
  ; search_cache : Search_cache.t
  ; search_cursors : Search_cursor.t
  ; pagination : Pagination.t
  ; audit_store : Agent_store.Audit_store.t
  ; blob_store : Agent_store.Blob_store.t
  ; session_store : Agent_store.Session_store.t
  ; authoring : Authoring_installation.t option
  ; goal_read : goal_read option
  ; recurrence_read : recurrence_read option
  ; goal_operator : goal_operator option
  ; recurrence_operator : recurrence_operator option
  ; lifecycle_service : Session_lifecycle_service.t
  ; retained : Retained_session.t
  ; archive_payload_limit : int
  ; initialize :
      principal:Agent_protocol.Principal.t
      -> Agent_protocol.Initialize.Request.t
      -> (Agent_protocol.Initialize.Response.t, Agent_protocol.Error.t) result
  ; ping : Agent_protocol.Ping.Request.t -> Agent_protocol.Ping.Response.t
  ; server_info : unit -> Agent_protocol.Method_result.Server_info.t
  ; server_health : Agent_protocol.Health.Request.t -> Agent_protocol.Health.Response.t
  ; cancel_job : actor:Agent_session.Session_actor.t -> job:Agent_protocol.Job.t -> unit
  ; create_session : create_session
  ; create_session_authenticated : create_session_authenticated option
  ; prepare_session_start :
      Session_registry.entry -> (unit, Agent_protocol.Error.t) result
  ; workspace_retained :
      Agent_session.Session_state.t -> (bool, Agent_protocol.Error.t) result
  ; prepare_administration :
      Session_registry.entry
      -> previous:Agent_session.Session_state.t
      -> Agent_session.Session_state.t
      -> fresh_history:bool
      -> (Agent_session.Session_state.t, Agent_protocol.Error.t) result
  }

let create
      ~sw
      ~env
      ~registry
      ~prompts
      ~workspaces
      ~start_queue
      ~idempotency_store
      ~audit_store
      ~blob_store
      ~session_store
      ~authoring
      ~goal_read
      ~recurrence_read
      ~goal_operator
      ~recurrence_operator
      ~lifecycle_service
      ~retained
      ~archive_payload_limit
      ~initialize
      ~ping
      ~server_info
      ~server_health
      ~cancel_job
      ~create_session
      ~create_session_authenticated
      ~seed_factory
      ~seed_recovery_limits
      ~prepare_session_start
      ~workspace_retained
      ~provider_operator
      ~configuration_choices
      ~dependency_administration
      ~prepare_administration
  =
  let idempotency_mutex = Eio.Mutex.create () in
  let dependency_receipts =
    Dependency_update_receipt.create
      ~store:idempotency_store
      ~mutex:idempotency_mutex
      ~now:(fun () ->
        Eio.Time.now (Eio.Stdenv.clock env)
        |> Time_ns.Span.of_sec
        |> Time_ns.of_span_since_epoch
        |> Agent_protocol.Timestamp.of_time_ns)
  in
  let seed_receipts =
    Option.map seed_factory ~f:(fun factory ->
      Session_seed_command.create
        ~factory
        ~registry
        ~store:idempotency_store
        ~mutex:idempotency_mutex
        ~now:(fun () ->
          Eio.Time.now (Eio.Stdenv.clock env)
          |> Time_ns.Span.of_sec
          |> Time_ns.of_span_since_epoch
          |> Agent_protocol.Timestamp.of_time_ns))
  in
  let module Authoring_features = Agent_protocol.Authoring.Features in
  let semantic_extensions =
    [ Authoring_features.binding_navigation
    ; Authoring_features.authored_type_at
    ; Authoring_features.diagnostic_repairs
    ; Authoring_features.configured_exports
    ]
  in
  let authoring_features =
    [ Authoring_features.core
    ; Authoring_features.root_recovery
    ; Authoring_features.bundle
    ; Authoring_features.semantic
    ; Authoring_features.lexical
    ; Authoring_features.assistance
    ]
    @ semantic_extensions
  in
  let installed_authoring =
    Option.value_map authoring ~default:[] ~f:Authoring_installation.available_features
  in
  let operator_features =
    [ ( Agent_protocol.Provider_operator.observed_feature
      , Option.exists provider_operator ~f:Provider_operator_port.supports_observed )
    ; Agent_protocol.History_budget.feature, true
    ; Agent_protocol.Session_configuration_options.feature, Option.is_some seed_factory
    ; Agent_protocol.Session.Upgrade_prompt_request.current_catalog_feature, true
    ; Agent_protocol.Session_lifecycle.Observed_attach.feature, true
    ; Agent_protocol.Session_lifecycle.Retained_delete.feature, true
    ; Agent_protocol.Recovery_query.Features.windows, Option.is_some seed_factory
    ; Agent_protocol.Recovery_history_request.feature, Option.is_some seed_factory
    ; Agent_protocol.Recovery_text_range.feature, Option.is_some seed_factory
    ; Agent_protocol.Recovery_asset_read.feature, Option.is_some seed_factory
    ; Agent_protocol.Recovery_rollover_control.feature, Option.is_some seed_factory
    ; ( Agent_protocol.Recovery_rollover_control.checkpoint_feature
      , Option.is_some seed_factory )
    ; Agent_protocol.Recovery_context_facts.feature, Option.is_some seed_factory
    ; Agent_protocol.Recovery_followup.feature, Option.is_some seed_factory
    ; Agent_protocol.Recovery_note_read.feature, Option.is_some seed_factory
    ; Agent_protocol.Recovery_note_shared_read.feature, Option.is_some seed_factory
    ; Agent_protocol.Recovery_note_share_control.feature, Option.is_some seed_factory
    ; Agent_protocol.Recovery_note_delivery_control.feature, Option.is_some seed_factory
    ; Agent_protocol.Run_wake.Operator_input.feature, true
    ; Agent_protocol.Goal_query.Features.inspect, Option.is_some goal_read
    ; Agent_protocol.Goal_control.Features.control, Option.is_some goal_operator
    ; Agent_protocol.Goal_operator_input.feature, Option.is_some goal_operator
    ; ( Agent_protocol.Fresh_run.feature
      , Option.exists seed_factory ~f:Session_factory.supports_fresh_authored_runs )
    ; Agent_protocol.Recurrence_query.Features.inspect, Option.is_some recurrence_read
    ; ( Agent_protocol.Recurrence_control.Features.control
      , Option.is_some recurrence_operator )
    ; ( Agent_protocol.Recurrence_control.Features.acknowledgement
      , Option.is_some recurrence_operator )
    ]
  in
  let installed_operator_features =
    List.filter_map operator_features ~f:(fun (feature, installed) ->
      Option.some_if installed feature)
  in
  let base_features features =
    List.filter features ~f:(fun feature ->
      (not (List.mem authoring_features feature ~equal:String.equal))
      && (not (List.Assoc.mem operator_features feature ~equal:String.equal))
      && (Option.is_some seed_factory || not (String.equal feature "sessions.seed")))
  in
  let initialize ~principal request =
    initialize ~principal request
    |> Result.bind ~f:(fun (response : Agent_protocol.Initialize.Response.t) ->
      let requested =
        List.filter installed_authoring ~f:(fun feature ->
          List.mem
            request.Agent_protocol.Initialize.Request.features
            feature
            ~equal:String.equal)
      in
      let selected feature = List.mem requested feature ~equal:String.equal in
      let requested =
        if not (selected Authoring_features.core)
        then List.filter requested ~f:(String.equal Authoring_features.bundle)
        else if selected Authoring_features.semantic
        then requested
        else
          List.filter requested ~f:(fun feature ->
            not (List.mem semantic_extensions feature ~equal:String.equal))
      in
      let bounded_history =
        List.mem
          request.features
          Agent_protocol.History_budget.feature
          ~equal:String.equal
        && Int.min response.limits.max_event_bytes request.max_inbound_event_bytes
           >= 2_048
      in
      let operator_features =
        List.filter installed_operator_features ~f:(fun feature ->
          List.mem request.features feature ~equal:String.equal
          && ((not
                 (String.equal
                    feature
                    Agent_protocol.Recurrence_control.Features.acknowledgement))
              || List.mem
                   request.features
                   Agent_protocol.Recurrence_control.Features.control
                   ~equal:String.equal)
          && (bounded_history
              || not
                   (String.equal feature Agent_protocol.History_budget.feature
                    || String.equal
                         feature
                         Agent_protocol.Session_lifecycle.Observed_attach.feature)))
      in
      let limits =
        if
          List.mem
            operator_features
            Agent_protocol.History_budget.feature
            ~equal:String.equal
        then
          { response.limits with
            max_event_bytes =
              Int.min response.limits.max_event_bytes request.max_inbound_event_bytes
          }
        else response.limits
      in
      Agent_protocol.Initialize.Response.create
        ~protocol_name:response.protocol_name
        ~selected_version:response.selected_version
        ~implementation:response.implementation
        ~server_id:response.server_id
        ~enabled_features:
          (base_features response.enabled_features @ requested @ operator_features)
        ~extensions:response.extensions
        ~principal:response.principal
        ~limits
        ~event_retention:response.event_retention
        ~timing:response.timing
        ~server_time:response.server_time)
  in
  let server_info () =
    let (info : Agent_protocol.Method_result.Server_info.t) = server_info () in
    { info with
      features =
        base_features info.features @ installed_authoring @ installed_operator_features
    }
  in
  { sw
  ; env
  ; registry
  ; prompts
  ; workspaces
  ; start_queue
  ; idempotency_store
  ; provider_operator
  ; configuration_choices
  ; idempotency_mutex
  ; dependency_administration
  ; dependency_receipts
  ; seed_factory
  ; seed_receipts
  ; seed_recovery_limits
  ; search_cache =
      Search_cache.create ()
      |> Result.map_error ~f:(fun error -> error.Agent_protocol.Error.message)
      |> Result.ok_or_failwith
  ; search_cursors = Search_cursor.create ()
  ; pagination = Pagination.create ()
  ; audit_store
  ; blob_store
  ; session_store
  ; authoring
  ; goal_read
  ; recurrence_read
  ; goal_operator
  ; recurrence_operator
  ; lifecycle_service
  ; retained
  ; archive_payload_limit
  ; initialize
  ; ping
  ; server_info
  ; server_health
  ; cancel_job
  ; create_session
  ; create_session_authenticated
  ; prepare_session_start
  ; workspace_retained
  ; prepare_administration
  }
;;

let error code message = Agent_protocol.Error.create code ~message ~retryable:false ()

let persistence_error failure =
  match failure with
  | Agent_store.Store_error.Admission_capacity _ ->
    Agent_store.Store_error.to_protocol_error failure
  | Locked _
  | Missing _
  | Schema_too_new _
  | Migration_required _
  | Document _
  | Framing _
  | Corrupt _
  | Io _ ->
    Agent_protocol.Error.create
      Persistence_error
      ~message:(Sexp.to_string_hum ([%sexp_of: Agent_store.Store_error.t] failure))
      ~retryable:true
      ()
;;

let workspace_unavailable failure =
  Agent_protocol.Error.create
    Workspace_unavailable
    ~message:(Sexp.to_string_hum ([%sexp_of: Agent_store.Store_error.t] failure))
    ~retryable:false
    ()
;;

let now t =
  Eio.Time.now (Eio.Stdenv.clock t.env)
  |> Time_ns.Span.of_sec
  |> Time_ns.of_span_since_epoch
  |> Agent_protocol.Timestamp.of_time_ns
;;

let workspace_lease_mode = function
  | Agent_session.Workspace_definition.Read_only | Shared_write ->
    Some Agent_session.Workspace_lease.Shared
  | Exclusive -> Some Agent_session.Workspace_lease.Exclusive
;;

let canonical_path path =
  try Eio_posix.Low_level.realpath path with
  | _ -> path
;;

let physical_workspace_roots t =
  Agent_session.Workspace_catalog.definitions t.workspaces
  |> List.filter_map ~f:(fun definition ->
    match definition.Agent_session.Workspace_definition.source with
    | Physical { configured_root } -> Some (canonical_path configured_root)
    | Temporary _ -> None)
;;

let cleanup_context t entry instance =
  let open Result.Let_syntax in
  let%bind handle =
    entry.Session_registry.store_handle
    |> Result.of_option ~error:(error Invalid_state "session has no durable workspace")
  in
  let path = instance.Agent_session.Workspace_instance.canonical_root.native_path in
  let%bind managed_root, expected_path =
    match instance.source_kind with
    | Temporary Agent_session.Workspace_definition.Session_dir ->
      Ok
        ( Agent_store.Session_store.Handle.directory handle
        , Agent_store.Session_store.Handle.workspace_directory handle )
    | Temporary System_tmp ->
      let expected_name = Agent_protocol.Id.Workspace_instance.to_string instance.id in
      if String.equal (Filename.basename path) expected_name
      then Ok (Filename.dirname path, path)
      else Error (error Invalid_state "system temporary workspace identity is invalid")
    | Physical | Current -> Error (error Invalid_state "workspace is not temporary")
  in
  let data_root =
    Agent_store.Session_store.data_root t.session_store
    |> Agent_store.Data_root.path
    |> canonical_path
  in
  let protected_roots =
    Agent_session.Workspace_cleanup.
      { data_root
      ; physical_workspaces = physical_workspace_roots t
      ; managed_roots = [ canonical_path managed_root ]
      }
  in
  Ok (handle, protected_roots, canonical_path expected_path)
;;

let has_active_workspace_lease entry ~conflict_domain:_ =
  Option.value_map
    entry.Session_registry.capacity
    ~default:false
    ~f:Session_capacity.is_acquired
;;

let cleanup_temporary t entry (state : Agent_session.Session_state.t) ~event =
  let instance = state.Agent_session.Session_state.spec.workspace_instance in
  match state.spec.delegation, instance.source_kind with
  | Some _, _ | None, (Physical | Current) -> Ok instance
  | None, Temporary _ ->
    let open Result.Let_syntax in
    let%bind _handle, protected_roots, expected_path = cleanup_context t entry instance in
    Agent_session.Workspace_cleanup.cleanup
      ~env:t.env
      ~protected_roots
      ~expected_path
      ~has_active_lease:(has_active_workspace_lease entry)
      ~event
      ~now:(now t)
      instance
    |> Result.map_error ~f:persistence_error
;;

let remove_temporary t entry (state : Agent_session.Session_state.t) =
  let instance = state.Agent_session.Session_state.spec.workspace_instance in
  let open Result.Let_syntax in
  let%bind _handle, protected_roots, expected_path = cleanup_context t entry instance in
  Agent_session.Workspace_cleanup.remove
    ~env:t.env
    ~protected_roots
    ~expected_path
    ~has_active_lease:(has_active_workspace_lease entry)
    ~now:(now t)
    instance
  |> Result.map_error ~f:persistence_error
;;

let workspace_definition t instance =
  let open Result.Let_syntax in
  let%bind definition_id =
    instance.Agent_session.Workspace_instance.definition_id
    |> Result.of_option ~error:(error Invalid_state "workspace has no definition")
  in
  Agent_session.Workspace_catalog.find t.workspaces definition_id
  |> Result.of_option ~error:(error Workspace_not_found "workspace is not in the catalog")
;;

let resolve_replacement t entry instance =
  let open Result.Let_syntax in
  let%bind handle =
    entry.Session_registry.store_handle
    |> Result.of_option ~error:(error Invalid_state "session has no durable workspace")
  in
  let%bind definition = workspace_definition t instance in
  Agent_session.Workspace_resolver.resolve
    ~env:t.env
    ~instance_id:(Agent_protocol.Id.Workspace_instance.create ())
    ~session_directory:(Agent_store.Session_store.Handle.directory handle)
    definition
  |> Result.map_error ~f:persistence_error
;;

let update_workspace_capacity entry instance =
  match entry.Session_registry.capacity with
  | None -> Ok ()
  | Some capacity ->
    Session_capacity.replace_workspace
      capacity
      ~conflict_domain:instance.Agent_session.Workspace_instance.conflict_domain
      ~workspace_lease_mode:(workspace_lease_mode instance.access)
    |> Result.map_error ~f:(error Invalid_state)
;;

let install_replacement entry instance =
  let open Result.Let_syntax in
  let%bind session =
    Agent_session.Session_actor.replace_workspace entry.Session_registry.actor instance
  in
  let%map () = update_workspace_capacity entry instance in
  session
;;

let replacement_temporary t entry state =
  let open Result.Let_syntax in
  let%bind removed = remove_temporary t entry state in
  resolve_replacement t entry removed
;;

let cleanup_stopped_workspace t entry =
  let open Result.Let_syntax in
  let%bind cleaned =
    Runtime_owner.with_unloaded entry.Session_registry.runtime (fun () ->
      let%bind state = Agent_session.Session_actor.state entry.actor in
      let%bind retained = t.workspace_retained state in
      match retained with
      | true -> Ok (Agent_session.Session_state.summary state)
      | false ->
        let original = state.spec.workspace_instance in
        let%bind cleaned =
          cleanup_temporary
            t
            entry
            state
            ~event:Agent_session.Workspace_cleanup.Session_stop
        in
        (match cleaned.cleanup_completion with
         | None -> Ok (Agent_session.Session_state.summary state)
         | Some _ ->
           let%bind replacement = resolve_replacement t entry original in
           install_replacement entry replacement))
  in
  match cleaned with
  | Some session -> Ok session
  | None ->
    Agent_session.Session_actor.state entry.actor
    |> Result.map ~f:Agent_session.Session_state.summary
;;

type idempotency =
  { session_id : Agent_protocol.Id.Session.t option
  ; key : Agent_protocol.Idempotency_key.t
  ; retention : Agent_store.Idempotency_store.retention
  }

let standard session_id key =
  Some { session_id; key; retention = Agent_store.Idempotency_store.Standard }
;;

let protected session_id key =
  Some { session_id; key; retention = Agent_store.Idempotency_store.Protected }
;;

let idempotency = function
  (* Ingress owns durable per-registration receipts and rechecks current
     authority on every retry. The generic response cache must not bypass it. *)
  | Agent_protocol.Command.Provider_setup _
  | Provider_status _
  | Provider_login_begin _
  | Provider_login_challenge _
  | Provider_login_cancel _
  | Provider_logout _
  | Provider_select _
  | Provider_configure_environment _
  | Provider_observed _ -> None
  | Agent_protocol.Command.Ingress_submit _ -> None
  (* Instruction receipts live in the sole selection transaction. Re-enter its
     current operator/source checks on every retry; do not cache this response. *)
  | Agent_protocol.Command.Instructions _ -> None
  (* Goal writers reconcile their exact receipts at the canonical owner. The
     general command journal cannot authorize their replay or fabricate absence. *)
  | Agent_protocol.Command.Recovery_enable _
  | Recovery_windows _
  | Recovery_history _
  | Recovery_range _
  | Recovery_asset_read _
  | Recovery_context_facts _
  | Recovery_status _
  | Recovery_rollover _
  | Recovery_checkpoint_rollover _
  | Recovery_followup _
  | Recovery_owned_notes _
  | Recovery_note_shared_read _
  | Recovery_note_delivery _
  | Recovery_note_shares _
  | Goal_query _
  | Goal_control _
  | Recurrence_query _
  | Recurrence_control _
  | Session_run_fresh_query _
  | Session_run_fresh_start _
  | Authoring _ -> None
  | Agent_protocol.Command.Session_seed request ->
    protected None (Agent_protocol.Session_seed.Request.idempotency_key request)
  | Agent_protocol.Command.Session_create request ->
    standard None request.Agent_protocol.Session.Create_request.idempotency_key
  | Session_attach request -> standard (Some request.session_id) request.idempotency_key
  | Session_attach_observed request ->
    let reference = Agent_protocol.Session_lifecycle.Observed_attach.reference request in
    standard
      (Some (Agent_protocol.Session_ref.session_id reference))
      request.idempotency_key
  | Session_detach request -> standard (Some request.session_id) request.idempotency_key
  | Session_renew_owner request ->
    standard (Some request.session_id) request.idempotency_key
  | Session_start request -> standard (Some request.session_id) request.idempotency_key
  | Session_update_organization request ->
    standard (Some request.session_id) request.idempotency_key
  | Session_update_metadata request ->
    standard (Some request.session_id) request.idempotency_key
  | Session_stop request -> standard (Some request.session_id) request.idempotency_key
  | Session_cancel_operation request ->
    standard (Some request.session_id) request.idempotency_key
  | Session_configuration_update request ->
    protected (Some request.session_id) request.idempotency_key
  | Session_run_start request -> protected (Some request.session_id) request.key
  | Prompt_dependencies_update request ->
    protected
      None
      (Agent_protocol.Prompt_dependency_selection.Update_request.idempotency_key request)
  | Session_send_message request ->
    protected (Some request.session_id) request.idempotency_key
  | Session_cancel_pending_input request ->
    protected (Some request.session_id) request.idempotency_key
  | Session_replace_pending_input request ->
    protected (Some request.target.session_id) request.target.idempotency_key
  | Session_compact request -> protected (Some request.session_id) request.idempotency_key
  | Session_edit_history request ->
    protected (Some request.session_id) request.idempotency_key
  | Session_continue_history request ->
    protected (Some request.session_id) request.idempotency_key
  | Session_delete_history request ->
    protected (Some request.session_id) request.idempotency_key
  | Session_reset request -> protected (Some request.session_id) request.idempotency_key
  | Session_rebuild request -> protected (Some request.session_id) request.idempotency_key
  | Session_upgrade_prompt request ->
    protected (Some request.session_id) request.idempotency_key
  | Session_delete request -> protected (Some request.session_id) request.idempotency_key
  | Session_retained_delete request ->
    let reference = Agent_protocol.Session_lifecycle.Retained_delete.reference request in
    protected
      (Some (Agent_protocol.Session_ref.session_id reference))
      request.idempotency_key
  | Session_restore request | Session_resume request ->
    let expected = Agent_protocol.Session_lifecycle.Request.expected request in
    protected
      (Some
         (Agent_protocol.Session_ref.session_id
            (Agent_protocol.Session_lifecycle.Expected.reference expected)))
      (Agent_protocol.Session_lifecycle.Request.idempotency_key request)
  | Permission_respond request ->
    standard (Some request.session_id) request.idempotency_key
  | Grant_revoke request -> standard (Some request.session_id) request.idempotency_key
  | Job_cancel request -> protected (Some request.session_id) request.idempotency_key
  | Schedule_create request -> protected (Some request.session_id) request.idempotency_key
  | Schedule_cancel request -> protected (Some request.session_id) request.idempotency_key
  | Protocol_initialize _
  | Command_receipt _
  | Protocol_ping _
  | Server_info
  | Server_health _
  | Prompt_list _
  | Prompt_get _
  | Prompt_dependencies_status
  | Workspace_list _
  | Workspace_get _
  | Blob_read _
  | Project_create _
  | Project_get _
  | Project_list _
  | Project_update _
  | Project_delete _
  | Collection_create _
  | Collection_get _
  | Collection_list _
  | Collection_update _
  | Collection_delete _
  | Activity_list _
  | Session_work _
  | Session_search _
  | Session_search_navigate _
  | Session_runs _
  | Session_run _
  | Session_pending_inputs _
  | Session_pending_input _
  | Session_list _
  | Session_get _
  | Session_configuration_get _
  | Session_configuration_options _
  | Session_inference_summary _
  | Session_inference_observations _
  | Session_export _
  | Permission_list _
  | Grant_list _
  | Audit_read _
  | Job_list _
  | Job_get _
  | Schedule_list _
  | Schedule_get _ -> None
;;

let request_digest command =
  Agent_protocol.Command.params command
  |> Agent_protocol.Json_codec.canonical_string
  |> Result.map ~f:(fun encoded ->
    Digestif.SHA256.digest_string encoded |> Digestif.SHA256.to_hex)
;;

let expiration now =
  Agent_protocol.Timestamp.to_time_ns now
  |> Fn.flip Time_ns.add (Time_ns.Span.of_day 1.)
  |> Agent_protocol.Timestamp.of_time_ns
;;

let idempotency_key principal command (identity : idempotency) =
  Agent_store.Idempotency_store.Key.
    { principal_id = principal.Agent_protocol.Principal.id
    ; session_id = identity.session_id
    ; method_name = Agent_protocol.Command.method_name command
    ; idempotency_key = identity.key
    }
;;

let replay_outcome command = function
  | Agent_store.Idempotency_store.Pending ->
    Error
      (Agent_protocol.Error.create
         Interrupted
         ~message:
           "the original command outcome is unknown; duplicate execution is suppressed"
         ~retryable:false
         ())
  | Agent_store.Idempotency_store.Success json ->
    Agent_protocol.Method_result.of_json
      ~method_:(Agent_protocol.Command.method_name command)
      json
  | Failure error -> Error error
;;

let audit_read_error = function
  | Agent_store.Store_error.Corrupt message
    when String.is_prefix message ~prefix:"audit cursor" ->
    Agent_protocol.Error.invalid_request message
  | failure -> persistence_error failure
;;

let pending_record ?(remove = false) t key digest retention =
  let module I = Agent_store.Idempotency_store in
  let now = now t in
  let record = if remove then I.record_remove else I.record in
  record
    t.idempotency_store
    { key
    ; request_digest = digest
    ; accepted_transaction_sequence = None
    ; outcome = Pending
    ; created_at = now
    ; expires_at = Some (expiration now)
    ; retention
    }
  |> Result.map_error ~f:persistence_error
;;

let store_outcome t key digest result =
  let outcome =
    match result with
    | Ok value ->
      Agent_store.Idempotency_store.Success (Agent_protocol.Method_result.to_json value)
    | Error failure -> Failure failure
  in
  Agent_store.Idempotency_store.complete
    t.idempotency_store
    ~key
    ~request_digest:digest
    ~accepted_transaction_sequence:None
    ~outcome
  |> Result.map_error ~f:persistence_error
  |> Result.bind ~f:(fun _ -> result)
;;

let with_idempotency_owner t context command identity ~admit ~complete =
  (* A locally cancelled post-commit source suffix is an expected command
     outcome. Release the shared receipt mutex before preserving that exception,
     keeping its actual acknowledgement and later mutation admission usable. *)
  let run () =
    let open Result.Let_syntax in
    let principal = Connection_context.principal context in
    let key = idempotency_key principal command identity in
    let%bind digest = request_digest command in
    match
      Agent_store.Idempotency_store.lookup t.idempotency_store ~key ~request_digest:digest
    with
    | Replay record -> replay_outcome command record.outcome
    | Conflict _ ->
      Error (error Idempotency_conflict "idempotency key was used for another request")
    | Missing ->
      admit (fun execute ->
        let%bind _ = pending_record t key digest identity.retention in
        let%bind command_audit =
          Agent_store.Idempotency_store.Command_audit.
            { key
            ; request_digest = digest
            ; protected_record =
                (match identity.retention with
                 | Standard -> false
                 | Protected -> true)
            }
          |> Agent_store.Idempotency_store.Command_audit.encode
          |> Result.map_error ~f:persistence_error
        in
        complete ~key ~digest (execute (Some command_audit)))
  in
  match
    Eio.Mutex.use_rw ~protect:true t.idempotency_mutex (fun () ->
      match run () with
      | result -> Ok result
      | exception (Eio.Cancel.Cancelled _ as exn) ->
        Error (exn, Stdlib.Printexc.get_raw_backtrace ()))
  with
  | Ok result -> result
  | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
;;

let handle_idempotent t context command identity ~admit =
  with_idempotency_owner
    t
    context
    command
    identity
    ~admit
    ~complete:(fun ~key ~digest result -> store_outcome t key digest result)
;;

let mutation session =
  Agent_protocol.Mutation_result.
    { revision = session.Agent_protocol.Session.revision
    ; latest_event_sequence = session.latest_event_sequence
    }
;;

let session_mutation session =
  Agent_protocol.Method_result.Session_mutation.{ session; mutation = mutation session }
;;

let actor_command command_audit ~plain ~audited =
  match command_audit with
  | None -> plain ()
  | Some command_audit -> audited command_audit
;;

let find_entry t session_id = Session_registry.load t.registry session_id

let principal_is_admin principal =
  Agent_protocol.Principal.has_scope principal Administer_configuration
;;

let session_visible_to = Authorization.session_visible_to

let state_visible_to principal state =
  session_visible_to principal (Agent_session.Session_state.summary state)
;;

let find_visible_entry t context session_id =
  (* Visible lookup is a bounded read. Release its reservation before attachment,
     subscriptions or downstream work; writable admission remains fail-fast. *)
  Session_registry.with_loaded_read t.registry session_id (fun entry ->
    let open Result.Let_syntax in
    let%bind state = Agent_session.Session_actor.state entry.actor in
    if state_visible_to (Connection_context.principal context) state
    then Ok (entry, state)
    else Error (error Permission_denied "session is not visible to this principal"))
;;

let require_connection_attachment context ~session_id ~attachment_id =
  if Connection_context.owns_attachment context ~session_id ~attachment_id
  then Ok ()
  else Error (error Permission_denied "attachment is not owned by this connection")
;;

let with_retained_artifact t context ~session_id ~attachment_id f =
  let open Result.Let_syntax in
  let%bind () =
    match attachment_id with
    | None -> Ok ()
    | Some attachment_id ->
      require_connection_attachment context ~session_id ~attachment_id
  in
  let principal = Connection_context.principal context in
  Retained_session.with_state
    t.retained
    ~session_id
    ~authorize:(fun summary ->
      if session_visible_to principal summary
      then Ok ()
      else Error (error Permission_denied "session is not visible to this principal"))
    ~f:(fun handle state ->
      let%bind () =
        match attachment_id with
        | None -> Ok ()
        | Some attachment_id ->
          if
            Option.is_some (Session_registry.find t.registry session_id)
            && List.exists
                 state.Agent_session.Session_state.attachments
                 ~f:(fun attachment ->
                   Agent_protocol.Id.Attachment.equal attachment.id attachment_id)
          then Ok ()
          else Error (error Permission_denied "attachment is no longer current")
      in
      f handle state)
;;

let require_connection_writer context attachment_id =
  Connection_context.attachments context
  |> List.find ~f:(fun (attachment : Agent_protocol.Session.Attachment.t) ->
    Agent_protocol.Id.Attachment.compare attachment.id attachment_id = 0)
  |> function
  | Some (attachment : Agent_protocol.Session.Attachment.t) ->
    (match attachment.mode with
     | Agent_protocol.Session.Read_only ->
       Error (error Permission_denied "read-only attachment cannot mutate the session")
     | Read_write | Owner_read_write -> Ok ())
  | None -> Error (error Permission_denied "attachment is not owned by this connection")
;;

let page _limit items = Agent_protocol.Page.{ items; next_cursor = None }

let prompt_available = function
  | Agent_session.Prompt_catalog.Ready _ -> true
  | Unavailable _ | Disabled -> false
;;

let handle_prompt_list t request =
  let items =
    Agent_session.Prompt_catalog.entries t.prompts
    |> List.filter ~f:(fun entry ->
      Option.value_map
        request.Agent_protocol.Prompt.List_request.enabled
        ~default:true
        ~f:(Bool.equal entry.definition.enabled)
      && Option.value_map
           request.available
           ~default:true
           ~f:(Bool.equal (prompt_available entry.availability)))
    |> List.map ~f:Catalog_projection.prompt
  in
  Ok (Agent_protocol.Method_result.Prompt_list (page request.page.limit items))
;;

let handle_prompt_get t request =
  Agent_session.Prompt_catalog.find
    t.prompts
    request.Agent_protocol.Prompt.Get_request.prompt_id
  |> Option.map ~f:Catalog_projection.prompt
  |> Result.of_option ~error:(error Prompt_not_found "prompt is not in the catalog")
  |> Result.map ~f:(fun prompt -> Agent_protocol.Method_result.Prompt_get prompt)
;;

let workspace_matches request definition =
  let projection = Catalog_projection.workspace definition in
  Option.value_map
    request.Agent_protocol.Workspace.List_request.kind
    ~default:true
    ~f:(fun kind -> Agent_protocol.Workspace.equal_kind kind projection.kind)
  && Option.value_map request.access ~default:true ~f:(fun access ->
    Agent_protocol.Workspace.equal_access access projection.access)
  && Option.value_map request.available ~default:true ~f:Fn.id
;;

let handle_workspace_list t request =
  let items =
    Agent_session.Workspace_catalog.definitions t.workspaces
    |> List.filter ~f:(workspace_matches request)
    |> List.map ~f:Catalog_projection.workspace
  in
  Ok (Agent_protocol.Method_result.Workspace_list (page request.page.limit items))
;;

let handle_workspace_get t request =
  Agent_session.Workspace_catalog.find
    t.workspaces
    request.Agent_protocol.Workspace.Get_request.workspace_id
  |> Option.map ~f:Catalog_projection.workspace
  |> Result.of_option ~error:(error Workspace_not_found "workspace is not in the catalog")
  |> Result.map ~f:(fun workspace -> Agent_protocol.Method_result.Workspace_get workspace)
;;

let handle_blob_read t context (request : Agent_protocol.Blob.Read_request.t) =
  with_retained_artifact
    t
    context
    ~session_id:request.session_id
    ~attachment_id:request.attachment_id
    (fun store_handle _state ->
       let open Result.Let_syntax in
       let%bind handle =
         Agent_store.Blob_store.open_session t.blob_store store_handle request.blob_id
         |> Result.map_error ~f:persistence_error
       in
       let%bind metadata =
         Agent_store.Blob_store.Handle.metadata_checked handle
         |> Result.map_error ~f:persistence_error
       in
       let blob = metadata.blob in
       let%bind () =
         if
           Principal_projection.can_read_blob
             (Connection_context.principal context)
             metadata
         then Ok ()
         else Error (error Permission_denied "blob requires additional principal scopes")
       in
       if Int64.(request.offset > blob.byte_length)
       then Error (error Invalid_request "blob read offset exceeds the blob length")
       else (
         let%map data =
           Agent_store.Blob_store.read_range
             t.blob_store
             ~sw:t.sw
             handle
             ~offset:request.offset
             ~max_bytes:request.max_bytes
           |> Result.map_error ~f:persistence_error
         in
         let next_offset = Int64.(request.offset + of_int (String.length data)) in
         Agent_protocol.Method_result.Blob_read
           { blob
           ; offset = request.offset
           ; next_offset
           ; data_base64 = Base64.encode_exn data
           ; eof = Int64.equal next_offset blob.byte_length
           }))
;;

let bounded_history_cap context =
  Result.of_option
    (Connection_context.bounded_history_cap context)
    ~error:(error Incompatible_protocol "bounded session history was not negotiated")
;;

let require_observed_attach context =
  let module P = Agent_protocol in
  if
    Option.exists
      (Connection_context.authoring_negotiation context)
      ~f:(fun negotiation ->
        Connection_context.Authoring_negotiation.selected
          negotiation
          P.Session_lifecycle.Observed_attach.feature)
  then bounded_history_cap context |> Result.map ~f:ignore
  else
    Error (error Incompatible_protocol "observed lifecycle attachment was not negotiated")
;;

let retained_authorization t ~actor context request =
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let reference = P.Session_lifecycle.Retained_delete.reference request in
  if
    not
      (P.Id.Server.equal
         (P.Session_ref.server_id reference)
         (Agent_store.Session_store.server_id t.session_store))
  then Error (error Invalid_request "retained lifecycle target belongs to another host")
  else (
    let%bind negotiation =
      Connection_context.authoring_negotiation context
      |> Option.filter ~f:(fun negotiation ->
        Connection_context.Authoring_negotiation.selected
          negotiation
          P.Session_lifecycle.Retained_delete.feature)
      |> Result.of_option
           ~error:(error Incompatible_protocol "retained lifecycle was not negotiated")
    in
    let check () =
      if not (Operator_authorization.is_current actor)
      then
        Error
          (error Permission_denied "retained lifecycle authority expired or was revoked")
      else if not (Connection_context.current_authoring_negotiation context negotiation)
      then Error (error Interrupted "retained lifecycle initialization changed")
      else Ok ()
    in
    let%map () = check () in
    check)
;;

let stream_failure context attachment subscriber =
  Agent_session.Subscriber.close subscriber;
  let error = error Snapshot_required "session event stream requires a fresh snapshot" in
  Connection_context.publish_notification
    context
    (Agent_protocol.Stream_error.create
       ~session_id:attachment.Agent_protocol.Session.Attachment.session_id
       ~attachment_id:attachment.id
       error
     |> Agent_protocol.Stream_error.to_notification)
;;

let rec forward_subscriber context ~attachment ~bounded ~after_sequence subscriber =
  let principal = Connection_context.principal context in
  let owns () =
    Connection_context.owns_attachment
      context
      ~session_id:attachment.Agent_protocol.Session.Attachment.session_id
      ~attachment_id:attachment.id
  in
  let publish ~bounded envelope =
    if not (owns ())
    then false
    else (
      match bounded with
      | None ->
        Connection_context.publish_notification context envelope;
        true
      | Some _ ->
        (match bounded_history_cap context with
         | Error _ -> false
         | Ok cap ->
           if not (Subscribed_history_response.fits_envelope ~frame:cap envelope)
           then false
           else (
             Connection_context.publish_notification context envelope;
             true)))
  in
  match Agent_session.Subscriber.take subscriber with
  | None -> ()
  | Some _ when not (owns ()) -> Agent_session.Subscriber.close subscriber
  | Some (Error _) -> stream_failure context attachment subscriber
  | Some (Ok (Durable event))
    when Option.exists after_sequence ~f:(fun sequence ->
           Int64.(event.sequence <= sequence)) ->
    forward_subscriber context ~attachment ~bounded ~after_sequence subscriber
  | Some (Ok (Durable event)) ->
    let projected =
      match bounded with
      | None ->
        Result.map (Principal_projection.durable principal event) ~f:(fun event ->
          event, None)
      | Some (budget, deferred) ->
        Result.map
          (Principal_projection.bounded_durable principal budget ~deferred event)
          ~f:(fun (event, deferred) -> event, Some (budget, deferred))
    in
    (match projected with
     | Error _ -> stream_failure context attachment subscriber
     | Ok (event, bounded) ->
       if publish ~bounded (Agent_protocol.Public.Durable.to_notification event)
       then forward_subscriber context ~attachment ~bounded ~after_sequence subscriber
       else stream_failure context attachment subscriber)
  | Some (Ok (Recoverable event)) ->
    Option.iter (Principal_projection.recoverable principal event) ~f:(fun event ->
      (* Recoverable events can be omitted. Durability and the next committed
         projection are independent of these lossy updates. *)
      ignore
        (publish ~bounded (Agent_protocol.Event.Recoverable.to_notification event) : bool));
    forward_subscriber context ~attachment ~bounded ~after_sequence subscriber
;;

let with_attachment_reservation context ~subscribe ~history_budget f =
  let subscription =
    match subscribe, history_budget with
    | false, _ -> Connection_context.Unsubscribed
    | true, None -> Legacy_subscription
    | true, Some _ -> Bounded_subscription
  in
  let%bind.Result reservation =
    Connection_context.reserve_attachment context ~subscription
  in
  Exn.protect
    ~f:(fun () -> f reservation)
    ~finally:(fun () ->
      Connection_context.release_attachment_reservation context reservation)
;;

let attach_entry
      ?(prepare_snapshot = Result.return)
      t
      context
      entry
      ~reservation
      ~command_audit
      ~mode
      ~subscribe
      ~after_sequence
      ~reclaim_token
      ~history_budget
  =
  let open Result.Let_syntax in
  let%bind bounded =
    match history_budget with
    | None -> Ok None
    | Some requested ->
      if not subscribe
      then
        Error (error Invalid_request "bounded history requires a subscribed attachment")
      else (
        let%map frame = bounded_history_cap context in
        Some (frame, requested))
  in
  let principal_id = (Connection_context.principal context).id in
  let admitted_replay = ref None in
  let attached =
    match bounded with
    | Some (frame, requested) ->
      Agent_session.Session_actor.attach_checked_with_snapshot
        entry.Session_registry.actor
        ?command_audit
        ~principal_id:(Some principal_id)
        ~reclaim_token
        ~mode
        ~admit:(fun attachment snapshot ~reclaim_token ->
          let%bind snapshot = prepare_snapshot snapshot in
          let%map admitted =
            Subscribed_history_response.attach
              (Connection_context.principal context)
              ~frame
              ~requested
              attachment
              snapshot
              ~reclaim_token
          in
          admitted_replay := Some admitted)
        ()
    | None ->
      actor_command
        command_audit
        ~plain:(fun () ->
          Agent_session.Session_actor.attach_with_snapshot
            entry.Session_registry.actor
            ~principal_id:(Some principal_id)
            ~reclaim_token
            ~mode
            ~subscribe)
        ~audited:(fun command_audit ->
          Agent_session.Session_actor.attach_with_snapshot_and_command_audit
            entry.actor
            ~command_audit
            ~principal_id:(Some principal_id)
            ~reclaim_token
            ~mode
            ~subscribe)
  in
  match attached with
  | Error _ as failure -> failure
  | Ok (attachment, subscriber, snapshot, issued_reclaim_token) ->
    let replay, bounded =
      match bounded, !admitted_replay, after_sequence with
      | Some _, Some { replay; budget; deferred }, _ -> replay, Some (budget, deferred)
      | Some _, None, _ | None, Some _, _ ->
        invalid_arg "checked attachment did not produce its admitted snapshot"
      | None, None, None -> Agent_protocol.Method_result.Attach.Snapshot snapshot, None
      | None, None, Some after_sequence ->
        (match
           Agent_session.Durable_event_log.replay
             entry.durable_events
             ~after_sequence
             ~through_sequence:snapshot.latest_event_sequence
         with
         | Available events -> Events events, None
         | Snapshot_required -> Snapshot snapshot, None)
    in
    Connection_context.register_reserved_attachment
      context
      reservation
      ?history_budget:(Option.map bounded ~f:fst)
      attachment;
    let after_sequence =
      Option.map bounded ~f:(fun _ -> snapshot.latest_event_sequence)
    in
    Option.iter subscriber ~f:(fun subscriber ->
      Eio.Fiber.fork ~sw:t.sw (fun () ->
        forward_subscriber context ~attachment ~bounded ~after_sequence subscriber));
    Ok
      Agent_protocol.Method_result.Attach.
        { attachment
        ; replay
        ; latest_event_sequence = snapshot.latest_event_sequence
        ; reclaim_token = issued_reclaim_token
        }
;;

let check_original_agent_actor = function
  | None -> Ok ()
  | Some actor ->
    if Operator_authorization.is_current actor
    then Ok ()
    else Error (error Permission_denied "agent execution authentication expired")
;;

let handle_session_create t ~agent_actor context command_audit request =
  let open Result.Let_syntax in
  let%bind () = check_original_agent_actor agent_actor in
  let%bind () =
    match
      request.Agent_protocol.Session.Create_request.requested_mode, request.subscribe
    with
    | None, true ->
      Error (error Invalid_request "subscribe requires a requested attachment mode")
    | None, false -> Ok ()
    | Some _, _ -> Ok ()
  in
  let create reservation =
    let%bind entry =
      match agent_actor, t.create_session_authenticated with
      | Some actor, Some create -> create ~command_audit ~actor request
      | None, _ ->
        t.create_session
          ~command_audit
          ~principal:(Connection_context.principal context)
          request
      | Some _, None ->
        Error (error Invalid_state "authenticated session initialization is unavailable")
    in
    let%bind state = Agent_session.Session_actor.state entry.actor in
    let%bind () =
      Session_registry.add t.registry ~session_id:state.identity.session_id entry
    in
    let%bind attachment =
      match request.requested_mode, reservation with
      | None, None -> Ok None
      | Some mode, Some reservation ->
        Result.map
          (attach_entry
             t
             context
             entry
             ~reservation
             ~command_audit:None
             ~mode
             ~subscribe:request.subscribe
             ~after_sequence:None
             ~reclaim_token:None
             ~history_budget:None)
          ~f:Option.some
      | None, Some _ | Some _, None ->
        invalid_arg "session creation attachment reservation mismatch"
    in
    let%map state = Agent_session.Session_actor.state entry.actor in
    let session = Agent_session.Session_state.summary state in
    Agent_protocol.Method_result.Session_create
      { session; mutation = mutation session; attachment }
  in
  match request.requested_mode with
  | None -> create None
  | Some _ ->
    with_attachment_reservation
      context
      ~subscribe:request.subscribe
      ~history_budget:None
      (fun reservation -> create (Some reservation))
;;

let read_catalog t context (request : Agent_protocol.Session.List_request.t) =
  let principal = Connection_context.principal context in
  let open Result.Let_syntax in
  let%bind indexed_entries =
    Agent_store.Session_store.list_sessions_checked t.session_store
    |> Result.map_error ~f:persistence_error
  in
  let%bind entries = Session_registry.catalog t.registry ~now:(now t) ~indexed_entries in
  let%bind organization =
    Agent_store.Organization_store.snapshot_checked
      (Agent_store.Session_store.organizations t.session_store)
    |> Result.map_error ~f:persistence_error
  in
  let projection = Organization_membership_projection.create organization in
  let%bind () =
    Organization_membership_projection.authorize_query
      projection
      ~principal
      request.organization
  in
  let%bind sessions =
    entries
    |> List.filter ~f:(fun entry ->
      session_visible_to principal entry.Agent_protocol.Session_catalog.session)
    |> List.map ~f:(fun entry ->
      let%map effective_organization =
        Organization_membership_projection.effective
          projection
          ~principal
          entry.session.organization
      in
      { entry with Agent_protocol.Session_catalog.effective_organization })
    |> Result.all
  in
  let sessions =
    sessions
    |> List.filter ~f:(Session_catalog_policy.matches request)
    |> List.filter ~f:(fun entry ->
      Agent_protocol.Session_organization.Query.matches
        request.organization
        ~effective:entry.effective_organization)
    |> List.sort ~compare:(Session_catalog_policy.compare request.sort)
  in
  Ok (projection, sessions)
;;

let handle_session_list t context (request : Agent_protocol.Session.List_request.t) =
  let open Result.Let_syntax in
  let%bind projection, sessions = read_catalog t context request in
  let%map page =
    Pagination.session_catalog
      t.pagination
      (Connection_context.principal context)
      request
      ~host_id:(Organization_membership_projection.host_id projection)
      ~organization_revision:(Organization_membership_projection.revision projection)
      sessions
  in
  Agent_protocol.Method_result.Session_list page
;;

let activity_service t context ~at =
  let principal = Connection_context.principal context in
  Activity_service.create
    ~server_id:(Agent_store.Session_store.server_id t.session_store)
    ~principal
    ~now:at
    ~read:(fun session_id ->
      Session_registry.read_observation
        t.registry
        session_id
        ~now:at
        ~authorize:(fun summary ->
          if session_visible_to principal summary
          then Ok ()
          else Error (error Permission_denied "session is not visible to this principal")))
;;

let handle_activity_list t context (request : Agent_protocol.Activity_query.t) =
  let open Result.Let_syntax in
  let%bind () =
    if
      Agent_protocol.Id.Server.equal
        request.server_id
        (Agent_store.Session_store.server_id t.session_store)
    then Ok ()
    else Error (error Invalid_request "activity query names another host")
  in
  let%bind projection, catalog = read_catalog t context request.catalog in
  let%bind rows =
    Activity_service.observe (activity_service t context ~at:(now t)) request ~catalog
  in
  let%map page =
    Pagination.activity
      t.pagination
      (Connection_context.principal context)
      request
      ~organization_revision:(Organization_membership_projection.revision projection)
      rows
  in
  Agent_protocol.Method_result.Activity_list page
;;

let handle_session_work t context (request : Agent_protocol.Session_work.Query.t) =
  let open Result.Let_syntax in
  let%bind rows =
    Activity_service.work (activity_service t context ~at:(now t)) request
  in
  let%map page =
    Pagination.work t.pagination (Connection_context.principal context) request rows
  in
  Agent_protocol.Method_result.Session_work page
;;

let subscribed_history_request (request : Agent_protocol.Session.Get_request.t) =
  match request.history with
  | Some { position = Subscribed page; _ } -> Some page
  | Some { position = Tail _ | After _ | Before _ | Cursor _; _ } | None -> None
;;

let authorize_subscribed_history
      context
      session_id
      (request : Agent_protocol.History.Window_request.subscribed)
  =
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let%bind _ = bounded_history_cap context in
  let principal = Connection_context.principal context in
  if not (P.Principal.has_scope principal View_session_transcript)
  then Error (error Permission_denied "reading history requires transcript access")
  else (
    match
      Connection_context.attachment_history_budget
        context
        ~session_id
        ~attachment_id:request.attachment_id
    with
    | Some budget when P.History_budget.equal request.budget budget -> Ok ()
    | Some _ | None ->
      Error
        (error
           Permission_denied
           "bounded history attachment or budget is not owned by this connection"))
;;

let handle_legacy_session_get t context request =
  let open Result.Let_syntax in
  let principal = Connection_context.principal context in
  let session_id = request.Agent_protocol.Session.Get_request.session_id in
  let%bind observation =
    Session_registry.read_observation
      t.registry
      session_id
      ~now:(now t)
      ~authorize:(fun summary ->
        if session_visible_to principal summary
        then Ok ()
        else Error (error Permission_denied "session is not visible"))
  in
  let snapshot = observation.Activity_service.Observation.snapshot in
  let summary = snapshot.Agent_protocol.Snapshot.session in
  let%bind indexed =
    Agent_store.Session_index.find_checked
      (Agent_store.Session_store.session_index t.session_store)
      session_id
    |> Result.map_error ~f:persistence_error
  in
  let%bind indexed =
    Result.of_option indexed ~error:(error Session_not_found "session does not exist")
  in
  let%bind expected =
    Agent_protocol.Session_lifecycle.Expected.create
      ~reference:
        (Agent_protocol.Session_ref.create
           ~server_id:(Agent_store.Session_store.server_id t.session_store)
           ~session_id)
      ~generation:summary.generation
      ~session_revision:summary.revision
      ~lifecycle_revision:indexed.lifecycle_revision
  in
  let%bind lifecycle =
    Agent_protocol.Session_lifecycle.Observation.create
      ~expected
      ~status:(if indexed.archived then Archived else Active)
      ~admission:indexed.admission
  in
  let snapshot = { snapshot with Agent_protocol.Snapshot.lifecycle = Some lifecycle } in
  let%map snapshot = Pagination.history t.pagination principal request snapshot in
  Agent_protocol.Method_result.Session_get snapshot
;;

let handle_session_get
      t
      ~on_release
      context
      (request : Agent_protocol.Session.Get_request.t)
  =
  match subscribed_history_request request with
  | None -> handle_legacy_session_get t context request
  | Some page ->
    let module P = Agent_protocol in
    let open Result.Let_syntax in
    let check () = authorize_subscribed_history context request.session_id page in
    let%bind () = check () in
    let%bind snapshot =
      Session_registry.with_loaded_read t.registry request.session_id (fun entry ->
        let%bind state, snapshot = Agent_session.Session_actor.observe entry.actor in
        if
          session_visible_to (Connection_context.principal context) snapshot.session
          && List.exists state.attachments ~f:(fun attachment ->
            P.Id.Attachment.equal attachment.id page.attachment_id)
        then Ok snapshot
        else Error (error Permission_denied "session or attachment is no longer current"))
    in
    on_release check;
    Ok (P.Method_result.Session_get snapshot)
;;

let read_visible_state t context session_id =
  let principal = Connection_context.principal context in
  Session_registry.read_state t.registry session_id ~authorize:(fun summary ->
    if session_visible_to principal summary
    then Ok ()
    else Error (error Permission_denied "session is not visible to this principal"))
;;

let search_service t context =
  Search_service.create
    ~server_id:(Agent_store.Session_store.server_id t.session_store)
    ~principal:(Connection_context.principal context)
    ~cache:t.search_cache
    ~cursors:t.search_cursors
    ~read_catalog:(fun query ->
      let open Result.Let_syntax in
      let%map projection, sessions = read_catalog t context query in
      Search_service.Catalog.
        { organization_revision = Organization_membership_projection.revision projection
        ; sessions
        })
    ~read_state:(read_visible_state t context)
;;

let handle_session_search t context request =
  Result.map
    (Search_service.query (search_service t context) request)
    ~f:(fun page -> Agent_protocol.Method_result.Session_search page)
;;

(* History mutations require a still-loaded actor owned by this attachment.
   Checking a stale connection must never invoke the activating durable loader. *)
let with_attached_writer t context ~session_id ~attachment_id f =
  let open Result.Let_syntax in
  let%bind () = require_connection_attachment context ~session_id ~attachment_id in
  let%bind () = require_connection_writer context attachment_id in
  let%bind entry =
    match Session_registry.find t.registry session_id with
    | Some entry -> Ok entry
    | None -> Error (error Lease_stale "attachment is stale; attach to the session again")
  in
  let%bind () = Agent_session.Session_actor.authorize_writer entry.actor ~attachment_id in
  f entry
;;

let recovery_window_operator t context actor =
  Recovery_window_operator.create
    t.seed_factory
    ~context
    ~actor
    ~registry:t.registry
    ~server_id:(Agent_store.Session_store.server_id t.session_store)
;;

let pending_service t context =
  Pending_service.create
    (Connection_context.principal context)
    ~read:(read_visible_state t context)
    ~pagination:t.pagination
;;

let run_read_service t ~actor context =
  let module Negotiation = Connection_context.Authoring_negotiation in
  let open Result.Let_syntax in
  let checkpoint_feature =
    Option.filter (Connection_context.authoring_negotiation context) ~f:(fun lease ->
      Negotiation.selected lease Agent_protocol.Run_wake.Operator_input.feature)
  in
  let current () =
    if not (Operator_authorization.is_current actor)
    then Error (error Permission_denied "run inspection authority expired or was revoked")
    else if
      Option.exists checkpoint_feature ~f:(fun lease ->
        not (Connection_context.current_authoring_negotiation context lease))
    then Error (error Incompatible_protocol "run inspection feature selection changed")
    else Ok ()
  in
  let%bind () = current () in
  let read session_id =
    let%bind () = current () in
    let%bind state = read_visible_state t context session_id in
    let%map () = current () in
    state
  in
  Run_read_service.create
    ~operator_input_checkpoint:(Option.is_some checkpoint_feature)
    (Connection_context.principal context)
    ~server_id:(Agent_store.Session_store.server_id t.session_store)
    ~read
    ~pagination:t.pagination
;;

let handle_runs t ~actor context (request : Agent_protocol.Run_query.Request.t) =
  let open Result.Let_syntax in
  let%bind () =
    if request.page.limit > (t.server_info ()).limits.max_page_size
    then Error (error Invalid_request "run page exceeds the advertised page limit")
    else Ok ()
  in
  let%bind service = run_read_service t ~actor context in
  let%map page = Run_read_service.list service request in
  Agent_protocol.Method_result.Session_runs page
;;

let handle_run t ~actor context request =
  let open Result.Let_syntax in
  let%bind service = run_read_service t ~actor context in
  let%map outcome = Run_read_service.lookup service request in
  Agent_protocol.Method_result.Session_run outcome
;;

let handle_pending_inputs t context (request : Agent_protocol.Pending_query.Request.t) =
  let open Result.Let_syntax in
  let%bind () =
    if request.page.limit > (t.server_info ()).limits.max_page_size
    then Error (error Invalid_request "pending page exceeds the advertised page limit")
    else Ok ()
  in
  let%bind service = pending_service t context in
  let%map view = Pending_service.list service request in
  Agent_protocol.Method_result.Session_pending_inputs view
;;

let handle_pending_input t context request =
  let open Result.Let_syntax in
  let%bind service = pending_service t context in
  let%map outcome = Pending_service.lookup service request in
  Agent_protocol.Method_result.Session_pending_input outcome
;;

let require_pending_transcript context =
  if
    Agent_protocol.Principal.has_scope
      (Connection_context.principal context)
      View_session_transcript
  then Ok ()
  else
    Error
      (error Permission_denied "pending controls require current transcript visibility")
;;

let handle_cancel_pending
      t
      context
      command_audit
      (request : Agent_protocol.Pending_control.Cancel_request.t)
  =
  let open Result.Let_syntax in
  let%bind () = require_pending_transcript context in
  with_attached_writer
    t
    context
    ~session_id:request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let principal = Connection_context.principal context in
       let%map result =
         Agent_session.Session_actor.cancel_pending
           entry.actor
           ?command_audit
           ~principal:principal.id
           ~project:(Principal_projection.pending_history_entry principal)
           request
       in
       Agent_protocol.Method_result.Session_cancel_pending_input result)
;;

let handle_replace_pending
      t
      context
      command_audit
      (request : Agent_protocol.Pending_control.Replace_request.t)
  =
  let open Result.Let_syntax in
  let%bind () = require_pending_transcript context in
  with_attached_writer
    t
    context
    ~session_id:request.target.session_id
    ~attachment_id:request.target.attachment_id
    (fun entry ->
       let principal = Connection_context.principal context in
       let%map result =
         Agent_session.Session_actor.replace_pending
           entry.actor
           ?command_audit
           ~principal:principal.id
           ~project:(Principal_projection.pending_history_entry principal)
           request
       in
       Agent_protocol.Method_result.Session_replace_pending_input result)
;;

let handle_inference_summary
      t
      context
      (request : Agent_protocol.Inference_query.Summary_request.t)
  =
  let open Result.Let_syntax in
  let%map state = read_visible_state t context request.session_id in
  Agent_protocol.Method_result.Session_inference_summary
    (Agent_session.Inference_ledger.summary state.inference_ledger)
;;

let handle_inference_observations
      t
      context
      budget
      (request : Agent_protocol.Inference_query.Request.t)
  =
  let module Q = Agent_protocol.Inference_query in
  let module L = Agent_session.Inference_ledger in
  let open Result.Let_syntax in
  let%bind _ =
    Q.Request.create
      ~session_id:request.session_id
      ~page:request.page
      ~include_configuration:request.include_configuration
      ~include_diagnostics:request.include_diagnostics
  in
  let%bind () =
    if request.page.limit > (t.server_info ()).limits.max_page_size
    then Error (error Invalid_request "inference page exceeds the advertised page limit")
    else Ok ()
  in
  let%bind state = read_visible_state t context request.session_id in
  let ledger = state.inference_ledger in
  let%bind binding =
    Pagination.Inference.binding
      ~principal:(Connection_context.principal context)
      ~request
      ~generation:state.identity.generation
      ~accounting_revision:(L.revision ledger)
  in
  let%bind after = Pagination.Inference.after t.pagination binding request.page.cursor in
  let ordinal row = L.Handle.ordinal (L.Row.handle row) in
  let rows =
    L.rows ledger
    |> List.filter ~f:(fun row -> Int64.(ordinal row > after))
    |> List.sort ~compare:(fun a b -> Int64.compare (ordinal a) (ordinal b))
  in
  let%bind builder =
    Q.Response.Builder.create
      ~summary:(L.summary ledger)
      ~max_bytes:(Inference_query_budget.max_result_bytes budget)
  in
  let rec append builder remaining rows =
    match remaining, rows with
    | 0, _ | _, [] -> Q.Response.Builder.finish builder
    | _, row :: rest ->
      let%bind next_cursor =
        match rest with
        | [] -> Ok None
        | _ :: _ ->
          Pagination.Inference.cursor t.pagination binding ~after_ordinal:(ordinal row)
          |> Result.map ~f:Option.some
      in
      let row =
        L.row_view
          row
          ~include_configuration:request.include_configuration
          ~include_diagnostics:request.include_diagnostics
      in
      let%bind added = Q.Response.Builder.add builder row ~next_cursor in
      (match added with
       | None -> Q.Response.Builder.finish builder
       | Some builder -> append builder (remaining - 1) rest)
  in
  let%map response = append builder request.page.limit rows in
  Agent_protocol.Method_result.Session_inference_observations response
;;

let handle_session_attach t context command_audit request =
  let open Result.Let_syntax in
  let%bind entry, _ =
    find_visible_entry t context request.Agent_protocol.Session.Attach_request.session_id
  in
  let%map attachment =
    with_attachment_reservation
      context
      ~subscribe:request.subscribe
      ~history_budget:request.history_budget
      (fun reservation ->
         attach_entry
           t
           context
           entry
           ~reservation
           ~command_audit
           ~mode:request.requested_mode
           ~subscribe:request.subscribe
           ~after_sequence:request.after_sequence
           ~reclaim_token:request.reclaim_token
           ~history_budget:request.history_budget)
  in
  Agent_protocol.Method_result.Session_attach attachment
;;

let observed_attach_guard t context request =
  Observed_session_attach.create
    ~store:t.session_store
    ~principal:(Connection_context.principal context)
    request
;;

let handle_session_attach_observed
      t
      context
      command_audit
      (request : Agent_protocol.Session_lifecycle.Observed_attach.t)
  =
  let module Guard = Observed_session_attach in
  let open Result.Let_syntax in
  let%bind guard = observed_attach_guard t context request in
  let history_budget = Some request.history_budget in
  let%map attachment =
    with_attachment_reservation
      context
      ~subscribe:true
      ~history_budget
      (fun reservation ->
         let%bind () = require_observed_attach context in
         Session_registry.with_observed_attach
           t.registry
           (Guard.session_id guard)
           ~check_indexed:(Guard.check_indexed guard)
           ~before_recovery:(Guard.before_recovery guard)
           (fun entry ->
              let%bind () = Guard.check_loaded guard entry in
              attach_entry
                ~prepare_snapshot:(Guard.prepare_snapshot guard)
                t
                context
                entry
                ~reservation
                ~command_audit
                ~mode:
                  (Agent_protocol.Session_lifecycle.Observed_attach.Mode.attachment_mode
                     request.mode)
                ~subscribe:true
                ~after_sequence:None
                ~reclaim_token:None
                ~history_budget))
  in
  Agent_protocol.Method_result.Session_attach_observed attachment
;;

let authorize_observed_attach t context request =
  let open Result.Let_syntax in
  let%bind () = require_observed_attach context in
  let%bind guard = observed_attach_guard t context request in
  Observed_session_attach.authorize_visible guard
;;

let admit_session_detach
      t
      context
      (request : Agent_protocol.Session.Detach_request.t)
      claim
  =
  let open Result.Let_syntax in
  let%bind () =
    require_connection_attachment
      context
      ~session_id:request.session_id
      ~attachment_id:request.attachment_id
  in
  (* Keep the loaded owner reserved from the fresh receipt claim through its
     completion. Contention before admission leaves this key available for retry. *)
  Session_registry.with_loaded_lifecycle t.registry request.session_id (fun entry ->
    claim (fun command_audit ->
      let%bind () =
        require_connection_attachment
          context
          ~session_id:request.session_id
          ~attachment_id:request.attachment_id
      in
      let%bind () =
        actor_command
          command_audit
          ~plain:(fun () ->
            Agent_session.Session_actor.detach entry.actor request.attachment_id)
          ~audited:(fun command_audit ->
            Agent_session.Session_actor.detach_with_command_audit
              entry.actor
              ~command_audit
              request.attachment_id)
      in
      Connection_context.remove_attachment context request.attachment_id;
      let%map state = Agent_session.Session_actor.state entry.actor in
      Agent_protocol.Method_result.Session_detach
        (mutation (Agent_session.Session_state.summary state))))
;;

let handle_session_renew_owner t context command_audit request =
  let open Result.Let_syntax in
  let%bind () =
    require_connection_attachment
      context
      ~session_id:request.Agent_protocol.Session.Renew_owner_request.session_id
      ~attachment_id:request.attachment_id
  in
  let%bind entry = find_entry t request.session_id in
  let%map lease, session =
    actor_command
      command_audit
      ~plain:(fun () ->
        Agent_session.Session_actor.renew_owner
          entry.actor
          ~attachment_id:request.attachment_id
          ~lease_generation:request.lease_generation)
      ~audited:(fun command_audit ->
        Agent_session.Session_actor.renew_owner_with_command_audit
          entry.actor
          ~command_audit
          ~attachment_id:request.attachment_id
          ~lease_generation:request.lease_generation)
  in
  Agent_protocol.Method_result.Session_renew_owner (lease, mutation session)
;;

(* Borrowed only by one fresh command execution; never cached. Physical identity
   deliberately checks the actual registry-owned Entry capability after yielding
   Pending persistence, rather than equality of its session projection. *)
module Prepared_writer = struct
  type t =
    { entry : Session_registry.entry
    ; session_id : Agent_protocol.Id.Session.t
    ; attachment_id : Agent_protocol.Id.Attachment.t
    }

  let create entry ~session_id ~attachment_id = { entry; session_id; attachment_id }

  let entry t ~registry ~session_id ~attachment_id =
    if
      (not (Agent_protocol.Id.Session.equal t.session_id session_id))
      || not (Agent_protocol.Id.Attachment.equal t.attachment_id attachment_id)
    then Error (error Invalid_state "prepared writer does not match the command")
    else (
      match Session_registry.find registry session_id with
      | Some current when phys_equal current t.entry -> Ok current
      | Some _ | None ->
        Error (error Invalid_state "prepared writer owner is no longer current"))
  ;;
end

let with_writer t ?prepared_writer context ~session_id ~attachment_id f =
  let open Result.Let_syntax in
  let%bind () = require_connection_attachment context ~session_id ~attachment_id in
  let%bind entry =
    match prepared_writer with
    | None -> find_entry t session_id
    | Some writer ->
      Prepared_writer.entry writer ~registry:t.registry ~session_id ~attachment_id
  in
  let%bind () = Agent_session.Session_actor.authorize_writer entry.actor ~attachment_id in
  f entry
;;

let rec handle_session_start t ~agent_actor ?prepared_writer context command_audit request
  =
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Session.Start_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let open Result.Let_syntax in
       let%bind () = check_original_agent_actor agent_actor in
       let%bind () = t.prepare_session_start entry in
       let%bind state = Agent_session.Session_actor.state entry.actor in
       let%bind () =
         Agent_session.Workspace_resolver.verify_available
           ~env:t.env
           state.spec.workspace_instance
         |> Result.map_error ~f:workspace_unavailable
       in
       match state.lifecycle.observed, entry.capacity with
       | Queued_for_slot, _ ->
         Ok
           (Agent_protocol.Method_result.Session_start
              (session_mutation (Agent_session.Session_state.summary state)))
       | _, None ->
         let%bind () =
           match agent_actor with
           | None -> Runtime_owner.ensure_loaded entry.runtime
           | Some actor -> Runtime_owner.ensure_loaded_authenticated entry.runtime ~actor
         in
         actor_command
           command_audit
           ~plain:(fun () ->
             Agent_session.Session_actor.start
               ?actor:agent_actor
               ?expected_parent_stop_epoch:state.parent_stop_epoch
               entry.actor
               ~attachment_id:request.attachment_id)
           ~audited:(fun command_audit ->
             Agent_session.Session_actor.start_with_command_audit
               ?actor:agent_actor
               ?expected_parent_stop_epoch:state.parent_stop_epoch
               entry.actor
               ~command_audit
               ~attachment_id:request.attachment_id)
         |> Result.map ~f:(fun session ->
           Agent_protocol.Method_result.Session_start (session_mutation session))
       | _, Some capacity ->
         handle_capacity_start t ~agent_actor entry capacity command_audit request)

and enqueue_start t (state : Agent_session.Session_state.t) =
  let open Result.Let_syntax in
  let%bind quota_key =
    state.Agent_session.Session_state.spec.quota_key
    |> Result.of_option ~error:(error Invalid_state "session has no quota key")
  in
  Agent_session.Start_queue.enqueue
    t.start_queue
    { session_id = state.identity.session_id
    ; accepted_command_sequence = state.counters.revision
    ; quota_key
    ; created_at = now t
    }

and queue_capacity_start t entry command_audit request =
  let open Result.Let_syntax in
  let%bind session =
    actor_command
      command_audit
      ~plain:(fun () ->
        Agent_session.Session_actor.queue_start
          entry.Session_registry.actor
          ~attachment_id:request.Agent_protocol.Session.Start_request.attachment_id)
      ~audited:(fun command_audit ->
        Agent_session.Session_actor.queue_start_with_command_audit
          entry.actor
          ~command_audit
          ~attachment_id:request.attachment_id)
  in
  let%bind state = Agent_session.Session_actor.state entry.actor in
  let%map () = enqueue_start t state in
  Agent_protocol.Method_result.Session_start (session_mutation session)

and acquired_capacity_start
      ~agent_actor
      entry
      capacity
      command_audit
      request
      ~newly_acquired
  =
  let started =
    let open Result.Let_syntax in
    let%bind () =
      match agent_actor with
      | None -> Runtime_owner.ensure_loaded entry.Session_registry.runtime
      | Some actor ->
        Runtime_owner.ensure_loaded_authenticated entry.Session_registry.runtime ~actor
    in
    actor_command
      command_audit
      ~plain:(fun () ->
        Agent_session.Session_actor.start
          ?actor:agent_actor
          entry.actor
          ~attachment_id:request.Agent_protocol.Session.Start_request.attachment_id)
      ~audited:(fun command_audit ->
        Agent_session.Session_actor.start_with_command_audit
          ?actor:agent_actor
          entry.actor
          ~command_audit
          ~attachment_id:request.attachment_id)
  in
  match started with
  | Error _ as failure ->
    if newly_acquired then Session_capacity.release capacity;
    failure
  | Ok session ->
    Session_capacity.runtime_ready capacity;
    Ok (Agent_protocol.Method_result.Session_start (session_mutation session))

and handle_capacity_start t ~agent_actor entry capacity command_audit request =
  match
    Session_capacity.try_acquire
      capacity
      ~queue_if_limited:request.Agent_protocol.Session.Start_request.queue_if_limited
  with
  | Acquired ->
    acquired_capacity_start
      ~agent_actor
      entry
      capacity
      command_audit
      request
      ~newly_acquired:true
  | Already_acquired ->
    acquired_capacity_start
      ~agent_actor
      entry
      capacity
      command_audit
      request
      ~newly_acquired:false
  | Queue_required _ -> queue_capacity_start t entry command_audit request
  | Rejected error -> Error error
;;

let handle_session_update_organization t ?prepared_writer context command_audit request =
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Session_organization.Request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let open Result.Let_syntax in
       let%map session =
         Agent_session.Session_actor.update_organization
           entry.actor
           ?command_audit
           ~principal:(Connection_context.principal context)
           request
       in
       Agent_protocol.Method_result.Session_update_organization (session_mutation session))
;;

let authorize_organization_mutation t principal = function
  | Agent_protocol.Command.Session_update_organization request ->
    Agent_store.Organization_store.authorize_membership
      (Agent_store.Session_store.organizations t.session_store)
      ~principal
      ~host_id:request.host_id
      ~references:
        (Agent_protocol.Session_organization.Patch.requested_groups request.patch)
  | _ -> Ok ()
;;

let handle_session_update_metadata
      t
      ?prepared_writer
      context
      command_audit
      (request : Agent_protocol.Session_metadata.Request.t)
  =
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let open Result.Let_syntax in
       let%map session =
         Agent_session.Session_actor.update_metadata
           entry.actor
           ?command_audit
           ~attachment_id:request.attachment_id
           ~expected_metadata_revision:request.expected_metadata_revision
           ~patch:request.patch
           ()
       in
       Agent_protocol.Method_result.Session_update_metadata (session_mutation session))
;;

let handle_session_stop t ?prepared_writer context command_audit request =
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Session.Stop_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       ignore (Agent_session.Start_queue.cancel t.start_queue request.session_id : bool);
       let open Result.Let_syntax in
       let%bind session =
         actor_command
           command_audit
           ~plain:(fun () ->
             Agent_session.Session_actor.stop
               entry.actor
               ~attachment_id:request.attachment_id
               ~mode:request.mode)
           ~audited:(fun command_audit ->
             Agent_session.Session_actor.stop_with_command_audit
               entry.actor
               ~command_audit
               ~attachment_id:request.attachment_id
               ~mode:request.mode)
       in
       let%bind () =
         match session.observed_state with
         | Agent_protocol.Session.Stopped -> Runtime_owner.unload_and_wait entry.runtime
         | Queued_for_slot
         | Starting
         | Recovering
         | Idle
         | Running_turn _
         | Compacting _
         | Waiting_for_permission _
         | Stopping
         | Failed _ -> Ok ()
       in
       let%map session = cleanup_stopped_workspace t entry in
       Agent_protocol.Method_result.Session_stop (session_mutation session))
;;

let handle_session_cancel_operation t ?prepared_writer context command_audit request =
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Session.Cancel_operation_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       actor_command
         command_audit
         ~plain:(fun () ->
           Agent_session.Session_actor.cancel_operation
             entry.actor
             ~attachment_id:request.attachment_id
             ~operation_id:request.operation_id)
         ~audited:(fun command_audit ->
           Agent_session.Session_actor.cancel_operation_with_command_audit
             entry.actor
             ~command_audit
             ~attachment_id:request.attachment_id
             ~operation_id:request.operation_id)
       |> Result.map ~f:(fun session ->
         Agent_protocol.Method_result.Session_cancel_operation (session_mutation session)))
;;

let handle_edit_history
      t
      context
      command_audit
      (request : Agent_protocol.History_edit.Edit_request.t)
  =
  with_attached_writer
    t
    context
    ~session_id:request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       Agent_session.Session_actor.edit_history entry.actor ?command_audit request
       |> Result.map
            ~f:(fun (result : Agent_session.Session_actor.History_edit_result.t) ->
              let mutation = (session_mutation result.session).mutation in
              Agent_protocol.Method_result.Session_edit_history
                { session = result.session
                ; mutation
                ; history_id = result.history_id
                ; content_revision = result.content_revision
                ; archived_revision = result.archived_revision
                ; continuation = result.continuation
                }))
;;

let handle_continue_history
      t
      context
      command_audit
      (request : Agent_protocol.History_edit.Continue_request.t)
  =
  with_attached_writer
    t
    context
    ~session_id:request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       Agent_session.Session_actor.continue_history entry.actor ?command_audit request
       |> Result.map
            ~f:
              (fun
                (result : Agent_session.Session_actor.History_continuation_result.t) ->
              let mutation = (session_mutation result.session).mutation in
              Agent_protocol.Method_result.Session_continue_history
                { session = result.session; mutation; continuation = result.continuation }))
;;

let handle_delete_history t ?prepared_writer context command_audit request =
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Session.Delete_history_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       Agent_session.Session_actor.delete_history
         entry.actor
         ?command_audit
         ~attachment_id:request.attachment_id
         ~expected_revision:request.expected_revision
         request.history_id
       |> Result.map ~f:(fun session ->
         Agent_protocol.Method_result.Session_delete_history (session_mutation session)))
;;

let handle_session_compact t ~agent_actor ?prepared_writer context command_audit request =
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Session.Compact_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       actor_command
         command_audit
         ~plain:(fun () ->
           (match agent_actor with
            | None -> Agent_session.Session_actor.compact entry.actor
            | Some actor ->
              Agent_session.Session_actor.compact_authenticated entry.actor ~actor)
             ~attachment_id:request.attachment_id
             ~expected_revision:request.expected_revision)
         ~audited:(fun command_audit ->
           (match agent_actor with
            | None -> Agent_session.Session_actor.compact_with_command_audit entry.actor
            | Some actor ->
              Agent_session.Session_actor.compact_authenticated_with_command_audit
                entry.actor
                ~actor)
             ~command_audit
             ~attachment_id:request.attachment_id
             ~expected_revision:request.expected_revision)
       |> Result.map ~f:(fun session ->
         Agent_protocol.Method_result.Session_compact (session_mutation session)))
;;

let configuration_projection principal value =
  if Agent_protocol.Principal.has_scope principal Diagnostics
  then Ok value
  else Agent_session.Configuration_transition.redact_identity value
;;

let handle_configuration_get t context request =
  let open Result.Let_syntax in
  let principal = Connection_context.principal context in
  let%bind state =
    Session_registry.read_state
      t.registry
      request.Agent_protocol.Session_configuration.Get_request.session_id
      ~authorize:(fun summary ->
        if session_visible_to principal summary
        then Ok ()
        else Error (error Permission_denied "session is not visible"))
  in
  let%bind view =
    match Session_registry.find t.registry state.identity.session_id with
    | Some entry -> Agent_session.Session_actor.configuration entry.actor
    | None ->
      let%map selected =
        match Inference.Selection.view state.spec.inference_target with
        | Unresolved -> Ok None
        | Captured target ->
          Result.map
            (Agent_session.Configuration_transition.safe_view target)
            ~f:Option.some
      in
      Agent_protocol.Session_configuration.
        { revision = state.spec.configuration_revision
        ; selected
        ; capture = None
        ; pending = false
        }
  in
  let%map view = configuration_projection principal view in
  Agent_protocol.Method_result.Session_configuration_get view
;;

let handle_configuration_options
      t
      ~on_release
      ~actor
      ~agent_actor
      context
      (request : Agent_protocol.Session_configuration_options.Request.t)
  =
  let module P = Agent_protocol in
  let module S = Agent_session in
  let module Observation = S.Session_actor.Resource_observation in
  let open Result.Let_syntax in
  let principal = Connection_context.principal context in
  let%bind lease =
    match Connection_context.authoring_negotiation context with
    | Some lease
      when Connection_context.Authoring_negotiation.selected
             lease
             P.Session_configuration_options.feature -> Ok lease
    | Some _ | None ->
      Error
        (error Incompatible_protocol "session configuration options were not negotiated")
  in
  let check_authority () =
    let%bind () =
      if
        Operator_authorization.is_current actor
        && Connection_context.current_authoring_negotiation context lease
      then Ok ()
      else
        Error
          (error Permission_denied "configuration observation is no longer authorized")
    in
    require_connection_attachment
      context
      ~session_id:request.session_id
      ~attachment_id:request.attachment_id
  in
  let%bind () = check_authority () in
  let%bind factory =
    Result.of_option
      t.seed_factory
      ~error:(error Incompatible_protocol "session configuration options are unavailable")
  in
  let%bind entry =
    Result.of_option
      (Session_registry.find t.registry request.session_id)
      ~error:(error Lease_stale "attachment is stale; attach to the session again")
  in
  let%bind observation = S.Session_actor.observe_resource_state entry.actor in
  let visible state =
    if
      state_visible_to principal state
      && List.exists state.S.Session_state.attachments ~f:(fun attachment ->
        P.Id.Attachment.equal attachment.id request.attachment_id)
    then Ok ()
    else Error (error Permission_denied "session or attachment is no longer visible")
  in
  let current_state () =
    let%bind () = check_authority () in
    let%bind current = Observation.check_current observation in
    let%bind () =
      match Session_registry.find t.registry request.session_id with
      | Some current when phys_equal current.actor entry.actor -> Ok ()
      | Some _ | None -> Error (error Conflict "session configuration attachment changed")
    in
    let%map () = visible current in
    current
  in
  let state = Observation.state observation in
  let%bind () = visible state in
  let now () =
    Eio.Time.now (Eio.Stdenv.clock t.env)
    |> Time_ns.Span.of_sec
    |> Time_ns.of_span_since_epoch
    |> P.Timestamp.of_time_ns
  in
  let can_edit state =
    P.Principal.has_scope principal Send_messages
    && Result.is_ok
         (S.Writer_attachment.require state ~attachment_id:request.attachment_id ~now)
  in
  let readiness target =
    match t.provider_operator, agent_actor with
    | Some provider, Some actor ->
      Provider_operator_port.configuration_readiness provider ~actor target
    | _ -> P.Session_configuration_options.Unknown, fun () -> true
  in
  let%map options, check =
    Configuration_options_service.observe
      ~request
      ~state
      ~current_state
      ~can_edit
      ~declarations:t.configuration_choices
      ~policy:(Session_factory.configuration_policy factory)
      ~readiness
  in
  on_release check;
  P.Method_result.Session_configuration_options options
;;

let handle_configuration_update
      t
      ?prepared_writer
      context
      command_audit
      (request : Agent_protocol.Session_configuration.Update_request.t)
  =
  let open Result.Let_syntax in
  let principal = Connection_context.principal context in
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let%bind view =
         Agent_session.Session_actor.update_configuration
           entry.actor
           ?command_audit
           request
       in
       let%map view = configuration_projection principal view in
       Agent_protocol.Method_result.Session_configuration_update view)
;;

let handle_run_start t ~actor context command_audit (request : Agent_protocol.Run_start.t)
  =
  with_attached_writer
    t
    context
    ~session_id:request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let service =
         Run_start_service.create
           ~server_id:(Agent_store.Session_store.server_id t.session_store)
           ~authorize:(fun actor state ->
             let principal = Operator_authorization.principal actor in
             if
               Agent_protocol.Principal.has_scope principal Send_messages
               && state_visible_to principal state
             then Ok ()
             else Error (error Permission_denied "run admission is no longer authorized"))
       in
       Ok (Run_start_service.start service ~actor ~entry ~request ~command_audit))
  |> function
  | Ok outcome -> outcome
  | Error failure -> Agent_session.Run_admission_outcome.Rejected failure
;;

let run_start_result = function
  | Agent_session.Run_admission_outcome.Admitted receipt ->
    Ok (Agent_protocol.Method_result.Session_run_start receipt)
  | Rejected failure | Uncertain failure -> Error failure
;;

let handle_send_message
      t
      ~actor
      ~agent_actor
      ?prepared_writer
      context
      command_audit
      request
  =
  let open Result.Let_syntax in
  let%bind () = check_original_agent_actor agent_actor in
  let content = request.Agent_protocol.Session.Send_message_request.content in
  let%bind () =
    if String.is_empty (String.strip content.text)
    then Error (error Invalid_request "message text must be nonempty")
    else Ok ()
  in
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let%bind () = require_connection_writer context request.attachment_id in
       let submit asset_submission =
         let asset_capture = Option.map asset_submission ~f:fst in
         let%bind history_entry =
           Runtime_owner.with_loaded_runtime entry.runtime (fun runtime ->
             let%bind history_id =
               Agent_session.History_id_source.allocate entry.history_ids
             in
             runtime.parse_user_content ?asset_capture ~id:history_id content)
         in
         let history_entry = Agent_session.History_codec.to_protocol history_entry in
         Option.iter asset_submission ~f:(fun (_, arm) -> arm history_entry);
         let%bind submission =
           actor_command
             command_audit
             ~plain:(fun () ->
               match agent_actor with
               | Some actor ->
                 Agent_session.Session_actor.submit_message_authenticated
                   entry.actor
                   ~actor
                   ~timing:request.timing
                   ~attachment_id:request.attachment_id
                   history_entry
               | None ->
                 Agent_session.Session_actor.submit_message
                   entry.actor
                   ~submitting_principal:(Connection_context.principal context).id
                   ~timing:request.timing
                   ~attachment_id:request.attachment_id
                   history_entry)
             ~audited:(fun command_audit ->
               match agent_actor with
               | Some actor ->
                 Agent_session.Session_actor
                 .submit_message_authenticated_with_command_audit
                   entry.actor
                   ~actor
                   ~command_audit
                   ~timing:request.timing
                   ~attachment_id:request.attachment_id
                   history_entry
               | None ->
                 Agent_session.Session_actor.submit_message_with_command_audit
                   entry.actor
                   ~submitting_principal:(Connection_context.principal context).id
                   ~command_audit
                   ~timing:request.timing
                   ~attachment_id:request.attachment_id
                   history_entry)
         in
         Ok
           (Agent_protocol.Method_result.Session_send_message
              { history_id = submission.history_id
              ; disposition = submission.disposition
              ; operation_id = submission.operation_id
              ; mutation = mutation submission.session
              })
       in
       match content.kind, t.seed_factory with
       | Chatmd, Some factory ->
         Session_factory.Recovery_assets.with_submission
           factory
           ~entry
           ~actor
           ~attachment_id:request.attachment_id
           ~connection_current:(fun () ->
             Connection_context.owns_attachment
               context
               ~session_id:request.session_id
               ~attachment_id:request.attachment_id)
           ~f:submit
       | (Plain_text | Chatmd), _ -> submit None)
;;

let render_export request snapshot entries =
  match request.Agent_protocol.Session.Export_request.format with
  | Json ->
    Ok
      ( "application/json"
      , "session.json"
      , `Object
          [ "snapshot", Agent_protocol.Public.Snapshot.to_json snapshot
          ; "history", `Array (List.map entries ~f:Agent_protocol.Public.History.to_json)
          ]
        |> Jsonaf.to_string )
  | Chatmd ->
    Ok
      ( "text/markdown; charset=utf-8"
      , "session.chatmd"
      , Agent_session.Chatmd_export.render_public entries )
;;

let create_export_blob
      t
      principal
      session_id
      store_handle
      ~media_type
      ~display_name
      content
  =
  let open Result.Let_syntax in
  let id = Agent_protocol.Id.Blob.create () in
  let%bind upload =
    Agent_store.Blob_store.begin_upload
      t.blob_store
      ~sw:t.sw
      ~id
      ~creating_principal:principal.Agent_protocol.Principal.id
      ~target_session:(Some session_id)
      ~kind:File
      ~media_type
      ~display_name:(Some display_name)
      ~allowed_use:(Principal_projection.export_use principal)
      ~created_at:(now t)
      ~expires_at:None
    |> Result.map_error ~f:persistence_error
  in
  let%bind () =
    Agent_store.Blob_store.write_string upload content
    |> Result.map_error ~f:persistence_error
  in
  let%bind handle =
    Agent_store.Blob_store.finish upload ~expected_digest:None
    |> Result.map_error ~f:persistence_error
  in
  Agent_store.Blob_store.adopt t.blob_store store_handle handle
  |> Result.map_error ~f:persistence_error
;;

let export_snapshot t handle state revision =
  let open Result.Let_syntax in
  match revision with
  | None -> Ok (Agent_session.Session_state.snapshot ~now:(now t) state)
  | Some revision
    when Int64.equal revision state.Agent_session.Session_state.counters.revision ->
    Ok (Agent_session.Session_state.snapshot ~now:state.identity.updated_at state)
  | Some revision ->
    let%bind reference =
      List.find state.conversation.compaction_archives ~f:(fun archive ->
        Int64.equal archive.revision revision)
      |> Result.of_option
           ~error:(error Conflict "requested revision has no retained archive")
    in
    let%map archived =
      Agent_session.Compaction_archive.read
        ~env:t.env
        ~handle
        ~max_payload_length:t.archive_payload_limit
        reference
    in
    Agent_session.Session_state.snapshot ~now:archived.identity.updated_at archived
;;

let handle_session_export t context (request : Agent_protocol.Session.Export_request.t) =
  with_retained_artifact
    t
    context
    ~session_id:request.session_id
    ~attachment_id:request.attachment_id
    (fun store_handle state ->
       let open Result.Let_syntax in
       let%bind snapshot = export_snapshot t store_handle state request.revision in
       let%bind snapshot =
         Pagination.history
           t.pagination
           (Connection_context.principal context)
           { session_id = request.session_id; history = request.history }
           snapshot
       in
       let%bind snapshot =
         Principal_projection.snapshot (Connection_context.principal context) snapshot
       in
       let projected = Agent_protocol.Public.Snapshot.fields snapshot in
       let entries =
         if Option.exists request.history ~f:(fun history -> history.effective)
         then
           Option.value_map projected.effective_history ~default:[] ~f:(fun window ->
             window.entries)
         else projected.canonical_history.entries
       in
       let%bind media_type, display_name, content =
         render_export request snapshot entries
       in
       let%bind handle =
         create_export_blob
           t
           (Connection_context.principal context)
           request.session_id
           store_handle
           ~media_type
           ~display_name
           content
       in
       let%map metadata =
         Agent_store.Blob_store.Handle.metadata_checked handle
         |> Result.map_error ~f:persistence_error
       in
       Agent_protocol.Method_result.Session_export
         { blob = metadata.blob
         ; session_revision = projected.revision
         ; latest_event_sequence = projected.latest_event_sequence
         })
;;

let validate_stopped_revision state expected_revision =
  if
    not
      (Int64.equal expected_revision state.Agent_session.Session_state.counters.revision)
  then Error (error Conflict "session revision does not match")
  else if Option.is_some state.active_operation
  then Error (error Conflict "session has an active foreground operation")
  else (
    match state.lifecycle.observed with
    | Agent_protocol.Session.Stopped -> Ok ()
    | Queued_for_slot
    | Starting
    | Recovering
    | Idle
    | Running_turn _
    | Compacting _
    | Waiting_for_permission _
    | Stopping
    | Failed _ ->
      Error (error Invalid_state "administrative mutation requires a stopped session"))
;;

let reset_cache t entry =
  match entry.Session_registry.store_handle with
  | None -> Error (error Invalid_state "session has no durable cache directory")
  | Some handle ->
    let path = Agent_store.Session_store.Handle.cache_directory handle in
    (try
       let cache = Eio.Path.(Eio.Stdenv.fs t.env / path) in
       Eio.Path.rmtree ~missing_ok:true cache;
       Eio.Path.mkdir ~perm:0o700 cache;
       Ok ()
     with
     | exn ->
       Agent_store.Store_error.of_exn ~operation:"reset session cache" ~path exn
       |> persistence_error
       |> Result.fail)
;;

let replacement_workspace t entry (state : Agent_session.Session_state.t) keep_workspace =
  if keep_workspace
  then Ok None
  else (
    match
      ( state.Agent_session.Session_state.spec.delegation
      , state.spec.workspace_instance.source_kind )
    with
    | Some _, Temporary _ ->
      Error
        (error Invalid_state "a generated child cannot replace its inherited workspace")
    | None, Temporary _ -> Result.map (replacement_temporary t entry state) ~f:Option.some
    | _, (Physical | Current) -> Ok None)
;;

let handle_session_reset t ?prepared_writer context command_audit request =
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Session.Reset_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let open Result.Let_syntax in
       let%bind expected = Agent_session.Session_actor.state entry.actor in
       let%bind () = validate_stopped_revision expected request.expected_revision in
       let%bind retained = t.workspace_retained expected in
       let%bind () =
         if retained
         then
           Error (error Conflict "session resources are retained by an independent child")
         else Ok ()
       in
       let%bind workspace_instance =
         replacement_workspace t entry expected request.keep_workspace
       in
       let options =
         Agent_session.Administration.
           { keep_history = request.keep_history
           ; keep_tasks = request.keep_tasks
           ; keep_grants = request.keep_grants
           ; keep_labels = request.keep_labels
           ; workspace_instance
           }
       in
       let%bind candidate = Agent_session.Administration.plan_reset expected options in
       let%bind () =
         Agent_session.Session_state.validate_administration_candidate
           candidate
           ~previous:expected
       in
       Eio.Cancel.protect (fun () ->
         Runtime_owner.retire_administration
           entry.runtime
           ~validate:(fun () ->
             let%bind () =
               Agent_session.Session_actor.validate_administration_basis
                 entry.actor
                 ~attachment_id:request.attachment_id
                 ~expected
             in
             if request.keep_cache then Ok () else reset_cache t entry)
           ~commit:(fun () ->
             let%bind _ =
               Agent_session.Session_actor.commit_reconciled_administration
                 entry.actor
                 ~command_audit
                 ~attachment_id:request.attachment_id
                 ~expected
                 ~kind:Reset
                 candidate
             in
             let%bind () =
               Option.value_map
                 workspace_instance
                 ~default:(Ok ())
                 ~f:(update_workspace_capacity entry)
             in
             let%map state = Agent_session.Session_actor.state entry.actor in
             Agent_protocol.Method_result.Session_reset
               (session_mutation (Agent_session.Session_state.summary state)))))
;;

let current_prompt_revision t (state : Agent_session.Session_state.t) =
  let open Result.Let_syntax in
  let%bind definition_id =
    state.Agent_session.Session_state.spec.prompt_definition_id
    |> Result.of_option
         ~error:(error Prompt_unavailable "session has no prompt definition")
  in
  let%bind entry =
    Agent_session.Prompt_catalog.find t.prompts definition_id
    |> Result.of_option ~error:(error Prompt_not_found "prompt is not in the catalog")
  in
  match entry.availability with
  | Agent_session.Prompt_catalog.Ready revision -> Ok revision
  | Disabled | Unavailable _ -> Error (error Prompt_unavailable "prompt is unavailable")
;;

let restore_target_revision t (state : Agent_session.Session_state.t) target_revision =
  let open Result.Let_syntax in
  let%bind definition_id =
    state.Agent_session.Session_state.spec.prompt_definition_id
    |> Result.of_option
         ~error:(error Prompt_unavailable "session has no prompt definition")
  in
  Agent_session.Prompt_catalog.restore_revision
    t.prompts
    ~definition_id
    ~revision_id:target_revision
  |> Result.map_error ~f:(fun diagnostics ->
    error
      Prompt_unavailable
      (List.map diagnostics ~f:(fun diagnostic -> diagnostic.message)
       |> String.concat ~sep:"\n"))
;;

let commit_prepared
      t
      ?check_before_commit
      entry
      command_audit
      ~attachment_id
      ~expected
      ~expected_revision
      ~kind
      ~fresh_history
      candidate
  =
  let open Result.Let_syntax in
  let%bind candidate =
    t.prepare_administration entry ~previous:expected candidate ~fresh_history
  in
  Runtime_owner.reinitialize_administration
    entry.Session_registry.runtime
    ~validate:(fun () ->
      let%bind () = validate_stopped_revision expected expected_revision in
      Agent_session.Session_actor.validate_administration_basis
        entry.actor
        ~attachment_id
        ~expected)
    ~commit:(fun () ->
      Agent_session.Session_actor.commit_reconciled_administration
        ?check_before_commit
        entry.actor
        ~command_audit
        ~attachment_id
        ~expected
        ~kind
        candidate
      |> Result.map ~f:ignore)
    ~before_initialize:(fun () ->
      Agent_session.History_id_source.discard_reserved entry.history_ids)
;;

let handle_session_rebuild t ?prepared_writer context command_audit request =
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Session.Rebuild_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let open Result.Let_syntax in
       let%bind state = Agent_session.Session_actor.state entry.actor in
       let%bind () = validate_stopped_revision state request.expected_revision in
       let%bind target =
         match request.prompt_choice with
         | Agent_protocol.Session.Rebuild_request.Pinned ->
           Ok state.spec.prompt_revision_id
         | Current_catalog ->
           Result.map
             (current_prompt_revision t state)
             ~f:Agent_session.Prompt_revision.id
       in
       let%bind candidate = Agent_session.Administration.plan_rebuild state target in
       let%map session =
         commit_prepared
           t
           entry
           command_audit
           ~attachment_id:request.attachment_id
           ~expected:state
           ~expected_revision:request.expected_revision
           ~kind:Rebuild
           ~fresh_history:true
           candidate
       in
       Agent_protocol.Method_result.Session_rebuild (session_mutation session))
;;

let current_catalog_upgrade context =
  let module Upgrade = Agent_protocol.Session.Upgrade_prompt_request in
  if
    not
      (Agent_protocol.Principal.has_scope
         (Connection_context.principal context)
         List_prompts)
  then
    Error
      (error Permission_denied "current catalog upgrade requires prompt catalog access")
  else (
    match Connection_context.authoring_negotiation context with
    | Some lease
      when Connection_context.Authoring_negotiation.selected
             lease
             Upgrade.current_catalog_feature -> Ok lease
    | Some _ | None ->
      Error
        (error Incompatible_protocol "current catalog prompt upgrade was not negotiated"))
;;

let handle_session_upgrade_prompt t ?prepared_writer ~actor context command_audit request =
  let module Upgrade = Agent_protocol.Session.Upgrade_prompt_request in
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Session.Upgrade_prompt_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let open Result.Let_syntax in
       let%bind state = Agent_session.Session_actor.state entry.actor in
       let%bind () = validate_stopped_revision state request.expected_revision in
       let%bind check_before_commit =
         if request.require_current_catalog
         then (
           let%bind lease = current_catalog_upgrade context in
           let%bind () =
             match state.lifecycle.desired with
             | Stopped -> Ok ()
             | Running ->
               Error (error Invalid_state "prompt upgrade requires stopped intent")
           in
           let%bind () =
             if
               Agent_protocol.Id.Prompt_revision.equal
                 state.spec.prompt_revision_id
                 request.target_revision
             then Error (error Conflict "the session already pins this prompt revision")
             else Ok ()
           in
           let check () =
             let%bind () =
               if
                 Operator_authorization.is_current actor
                 && Connection_context.current_authoring_negotiation context lease
               then
                 require_connection_attachment
                   context
                   ~session_id:request.session_id
                   ~attachment_id:request.attachment_id
               else
                 Error
                   (error
                      Permission_denied
                      "prompt upgrade authority is no longer current")
             in
             let%bind current = current_prompt_revision t state in
             if
               Agent_protocol.Id.Prompt_revision.equal
                 (Agent_session.Prompt_revision.id current)
                 request.target_revision
             then Ok ()
             else Error (error Conflict "the current catalog prompt revision changed")
           in
           let%map () = check () in
           Some check)
         else (
           let%map (_ : Agent_session.Prompt_revision.t) =
             restore_target_revision t state request.target_revision
           in
           None)
       in
       let%bind () =
         if Option.is_some state.moderator && not request.allow_migration
         then
           Error
             (if request.require_current_catalog
              then Upgrade.Moderator_consent.required
              else error Conflict "prompt upgrade requires moderator migration approval")
         else Ok ()
       in
       let candidate =
         Agent_session.Administration.upgrade state request.target_revision
       in
       let%map session =
         commit_prepared
           t
           ?check_before_commit
           entry
           command_audit
           ~attachment_id:request.attachment_id
           ~expected:state
           ~expected_revision:request.expected_revision
           ~kind:Upgrade
           ~fresh_history:false
           candidate
       in
       Agent_protocol.Method_result.Session_upgrade_prompt (session_mutation session))
;;

let handle_permission_list t context request =
  let open Result.Let_syntax in
  let%bind entry, _ =
    find_visible_entry t context request.Agent_protocol.Permission.List_request.session_id
  in
  let%map state = Agent_session.Session_actor.state entry.actor in
  let permissions =
    List.filter state.permissions ~f:(fun permission ->
      Option.value_map request.state ~default:true ~f:(fun requested ->
        Agent_protocol.Permission.equal_state requested permission.state))
  in
  Agent_protocol.Method_result.Permission_list (page request.page.limit permissions)
;;

let handle_permission_respond t ?prepared_writer context command_audit request =
  let open Result.Let_syntax in
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Permission.Respond_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let%bind permission =
         actor_command
           command_audit
           ~plain:(fun () ->
             Agent_session.Session_actor.respond_permission
               entry.actor
               ~attachment_id:request.attachment_id
               ~principal_id:(Some (Connection_context.principal context).id)
               ~permission_id:request.permission_id
               ~permission_generation:request.permission_generation
               ~choice:request.choice
               ~reason:request.reason)
           ~audited:(fun command_audit ->
             Agent_session.Session_actor.respond_permission_with_command_audit
               entry.actor
               ~command_audit
               ~attachment_id:request.attachment_id
               ~principal_id:(Some (Connection_context.principal context).id)
               ~permission_id:request.permission_id
               ~permission_generation:request.permission_generation
               ~choice:request.choice
               ~reason:request.reason)
       in
       let%map state = Agent_session.Session_actor.state entry.actor in
       let session = Agent_session.Session_state.summary state in
       Agent_protocol.Method_result.Permission_respond
         { permission; mutation = mutation session })
;;

let visible_loaded_states t context =
  let principal = Connection_context.principal context in
  Session_registry.load_all t.registry
  |> Result.bind ~f:(fun entries ->
    List.map entries ~f:(fun entry -> Agent_session.Session_actor.state entry.actor)
    |> Result.all)
  |> Result.map ~f:(List.filter ~f:(state_visible_to principal))
;;

let handle_grant_list t context request =
  let open Result.Let_syntax in
  let%map grants =
    let%map states = visible_loaded_states t context in
    states
    |> List.concat_map ~f:(fun state ->
      Agent_session.Security_grant.list
        ~now:(now t)
        ~session_id:state.identity.session_id
        ~creating_principal:state.identity.creating_principal
        ~generic:state.grants
        ~shell:state.shell)
    |> List.filter ~f:(fun grant ->
      Option.value_map
        request.Agent_protocol.Grant.List_request.session_id
        ~default:true
        ~f:(fun id -> Agent_protocol.Id.Session.compare id grant.session_id = 0)
      && Option.value_map request.principal_id ~default:true ~f:(fun id ->
        Agent_protocol.Id.Principal.compare id grant.principal_id = 0)
      && Option.value_map request.state ~default:true ~f:(fun state ->
        Agent_protocol.Grant.equal_state state grant.state))
  in
  Agent_protocol.Method_result.Grant_list (page request.page.limit grants)
;;

let handle_grant_revoke t ?prepared_writer context command_audit request =
  let open Result.Let_syntax in
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Grant.Revoke_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let%bind grant, session =
         actor_command
           command_audit
           ~plain:(fun () ->
             Agent_session.Session_actor.revoke_grant
               entry.actor
               ~attachment_id:request.attachment_id
               ~grant_id:request.grant_id
               ~reason:request.reason)
           ~audited:(fun command_audit ->
             Agent_session.Session_actor.revoke_grant_with_command_audit
               entry.actor
               ~command_audit
               ~attachment_id:request.attachment_id
               ~grant_id:request.grant_id
               ~reason:request.reason)
       in
       Ok
         (Agent_protocol.Method_result.Grant_revoke { grant; mutation = mutation session }))
;;

let handle_audit_read t request =
  Agent_store.Audit_store.read t.audit_store request
  |> Result.map_error ~f:audit_read_error
  |> Result.map ~f:(fun page -> Agent_protocol.Method_result.Audit_read page)
;;

let job_status_name = function
  | Agent_protocol.Job.Queued -> "queued"
  | Running -> "running"
  | Waiting_permission _ -> "waiting_permission"
  | Waiting_completion _ -> "waiting_completion"
  | Succeeded -> "succeeded"
  | Failed _ -> "failed"
  | Cancelled -> "cancelled"
  | Interrupted _ -> "interrupted"
;;

let find_job state job_id =
  List.find state.Agent_session.Session_state.jobs ~f:(fun job ->
    Agent_protocol.Id.Job.compare job.id job_id = 0)
  |> Result.of_option ~error:(error Invalid_request "job does not exist")
;;

let handle_job_list t context request =
  let open Result.Let_syntax in
  let%bind entry, _ =
    find_visible_entry t context request.Agent_protocol.Job.List_request.session_id
  in
  let%map state = Agent_session.Session_actor.state entry.actor in
  let jobs =
    List.filter state.jobs ~f:(fun job ->
      Option.value_map request.status ~default:true ~f:(fun status ->
        String.equal status (job_status_name job.status))
      && Option.value_map request.kind ~default:true ~f:(fun kind ->
        Agent_protocol.Job.equal_kind kind job.kind))
  in
  Agent_protocol.Method_result.Job_list (page request.page.limit jobs)
;;

let handle_job_get t context request =
  let open Result.Let_syntax in
  let%bind entry, _ =
    find_visible_entry t context request.Agent_protocol.Job.Get_request.session_id
  in
  let%map job = Agent_session.Session_actor.read_job entry.actor ~job_id:request.job_id in
  Agent_protocol.Method_result.Job_get job
;;

let handle_job_cancel t ?prepared_writer context command_audit request =
  let open Result.Let_syntax in
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Job.Cancel_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let%bind job =
         actor_command
           command_audit
           ~plain:(fun () ->
             Agent_session.Session_actor.cancel_job
               entry.actor
               ~attachment_id:request.attachment_id
               ?expected_generation:request.expected_generation
               ?expected_attempt:request.expected_attempt
               ~job_id:request.job_id
               ())
           ~audited:(fun command_audit ->
             Agent_session.Session_actor.cancel_job
               entry.actor
               ~command_audit
               ~attachment_id:request.attachment_id
               ?expected_generation:request.expected_generation
               ?expected_attempt:request.expected_attempt
               ~job_id:request.job_id
               ())
       in
       t.cancel_job ~actor:entry.actor ~job;
       let%map state = Agent_session.Session_actor.state entry.actor in
       let session = Agent_session.Session_state.summary state in
       Agent_protocol.Method_result.Job_cancel { job; mutation = mutation session })
;;

let schedule_status_name = function
  | Agent_protocol.Schedule.Scheduled -> "scheduled"
  | Delivering -> "delivering"
  | Delivered -> "delivered"
  | Cancelled -> "cancelled"
  | Failed _ -> "failed"
;;

let find_schedule state schedule_id =
  List.find state.Agent_session.Session_state.schedules ~f:(fun schedule ->
    Agent_protocol.Id.Schedule.compare schedule.id schedule_id = 0)
  |> Result.of_option ~error:(error Invalid_request "schedule does not exist")
;;

let handle_schedule_list t context request =
  let open Result.Let_syntax in
  let%bind entry, _ =
    find_visible_entry t context request.Agent_protocol.Schedule.List_request.session_id
  in
  let%map state = Agent_session.Session_actor.state entry.actor in
  let schedules =
    List.filter state.schedules ~f:(fun schedule ->
      Option.value_map request.status ~default:true ~f:(fun status ->
        String.equal status (schedule_status_name schedule.status)))
  in
  Agent_protocol.Method_result.Schedule_list (page request.page.limit schedules)
;;

let handle_schedule_get t context request =
  let open Result.Let_syntax in
  let%bind entry, _ =
    find_visible_entry t context request.Agent_protocol.Schedule.Get_request.session_id
  in
  let%bind state = Agent_session.Session_actor.state entry.actor in
  let%map schedule = find_schedule state request.schedule_id in
  Agent_protocol.Method_result.Schedule_get schedule
;;

let schedule_due now = function
  | Agent_protocol.Schedule.At timestamp -> Ok timestamp
  | After_ms delay -> Agent_protocol.Timestamp.add_ms now delay
;;

let handle_schedule_create t ?prepared_writer context command_audit request =
  let open Result.Let_syntax in
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Schedule.Create_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let%bind state = Agent_session.Session_actor.state entry.actor in
       let now = now t in
       let%bind next_due_at = schedule_due now request.due in
       let schedule =
         Agent_protocol.Schedule.
           { id = Agent_protocol.Id.Schedule.create ()
           ; session_id = request.session_id
           ; generation = state.identity.generation
           ; payload = request.payload
           ; created_at = now
           ; next_due_at
           ; misfire = request.misfire
           ; status = Scheduled
           ; delivery_count = 0
           ; last_delivery_at = None
           ; inference_provenance = None
           ; delivery_cancellation = None
           ; ownership = None
           }
       in
       let%map session =
         actor_command
           command_audit
           ~plain:(fun () ->
             Agent_session.Session_actor.change_schedule
               entry.actor
               ~attachment_id:request.attachment_id
               ~event:`Created
               schedule)
           ~audited:(fun command_audit ->
             Agent_session.Session_actor.change_schedule_with_command_audit
               entry.actor
               ~command_audit
               ~attachment_id:request.attachment_id
               ~event:`Created
               schedule)
       in
       Agent_protocol.Method_result.Schedule_create
         { schedule; mutation = mutation session })
;;

let handle_schedule_cancel t ?prepared_writer context command_audit request =
  let open Result.Let_syntax in
  with_writer
    t
    ?prepared_writer
    context
    ~session_id:request.Agent_protocol.Schedule.Cancel_request.session_id
    ~attachment_id:request.attachment_id
    (fun entry ->
       let cancel ?command_audit () =
         Agent_session.Session_actor.cancel_schedule
           entry.actor
           ?command_audit
           ?expected_generation:request.expected_generation
           ~attachment_id:request.attachment_id
           ~schedule_id:request.schedule_id
           ()
       in
       let%bind schedule =
         actor_command
           command_audit
           ~plain:(fun () -> cancel ())
           ~audited:(fun command_audit -> cancel ~command_audit ())
       in
       let%map state = Agent_session.Session_actor.state entry.actor in
       let session = Agent_session.Session_state.summary state in
       Agent_protocol.Method_result.Schedule_cancel
         { schedule; mutation = mutation session })
;;

let handle_ingress_submit t context (request : Agent_protocol.Ingress.Submit_request.t) =
  let open Result.Let_syntax in
  let%bind () =
    match Connection_context.protocol_version context with
    | Some version
      when Agent_protocol.Version.compare version Agent_protocol.Version.ingress_minimum
           >= 0 -> Ok ()
    | _ -> Error (error Incompatible_protocol "ingress.submit requires protocol 1.1")
  in
  let%bind entry, _ = find_visible_entry t context request.session_id in
  let producer = (Connection_context.principal context).Agent_protocol.Principal.id in
  let%map receipt =
    Runtime_owner.submit_ingress
      entry.runtime
      ~producer
      ~registration_id:request.registration_id
      ~namespace:request.namespace
      ~key:request.idempotency_key
      ~payload:request.payload
  in
  Agent_protocol.Method_result.Ingress_submit
    { session_id = request.session_id
    ; registration_id = request.registration_id
    ; event_id = receipt.id
    ; idempotency_key = receipt.key
    ; payload_sha256 = receipt.payload_sha256
    ; accepted_at = receipt.accepted_at
    }
;;

let mutation_attachment = function
  | Agent_protocol.Command.Session_start r -> Some (r.session_id, r.attachment_id)
  | Session_update_organization r -> Some (r.session_id, r.attachment_id)
  | Session_update_metadata r -> Some (r.session_id, r.attachment_id)
  | Session_stop r -> Some (r.session_id, r.attachment_id)
  | Session_cancel_operation r -> Some (r.session_id, r.attachment_id)
  | Session_configuration_update r -> Some (r.session_id, r.attachment_id)
  | Session_run_start r -> Some (r.session_id, r.attachment_id)
  | Session_send_message r -> Some (r.session_id, r.attachment_id)
  | Session_cancel_pending_input r -> Some (r.session_id, r.attachment_id)
  | Session_replace_pending_input r -> Some (r.target.session_id, r.target.attachment_id)
  | Session_compact r -> Some (r.session_id, r.attachment_id)
  | Session_edit_history r -> Some (r.session_id, r.attachment_id)
  | Session_continue_history r -> Some (r.session_id, r.attachment_id)
  | Session_delete_history r -> Some (r.session_id, r.attachment_id)
  | Session_reset r -> Some (r.session_id, r.attachment_id)
  | Session_rebuild r -> Some (r.session_id, r.attachment_id)
  | Session_upgrade_prompt r -> Some (r.session_id, r.attachment_id)
  | Session_delete r -> Some (r.session_id, r.attachment_id)
  | Permission_respond r -> Some (r.session_id, r.attachment_id)
  | Grant_revoke r -> Some (r.session_id, r.attachment_id)
  | Job_cancel r -> Some (r.session_id, r.attachment_id)
  | Schedule_create r -> Some (r.session_id, r.attachment_id)
  | Schedule_cancel r -> Some (r.session_id, r.attachment_id)
  | _ -> None
;;

let prepared_writer_attachment command =
  match command with
  | Agent_protocol.Command.Session_start _
  | Session_update_organization _
  | Session_update_metadata _
  | Session_stop _
  | Session_cancel_operation _
  | Session_configuration_update _
  | Session_send_message _
  | Session_compact _
  | Session_delete_history _
  | Session_reset _
  | Session_rebuild _
  | Session_upgrade_prompt _
  | Permission_respond _
  | Grant_revoke _
  | Job_cancel _
  | Schedule_create _
  | Schedule_cancel _ -> mutation_attachment command
  | Protocol_initialize _
  | Command_receipt _
  | Provider_setup _
  | Provider_status _
  | Provider_login_begin _
  | Provider_login_challenge _
  | Provider_login_cancel _
  | Provider_logout _
  | Provider_select _
  | Provider_configure_environment _
  | Provider_observed _
  | Protocol_ping _
  | Server_info
  | Server_health _
  | Prompt_list _
  | Prompt_get _
  | Prompt_dependencies_status
  | Prompt_dependencies_update _
  | Workspace_list _
  | Workspace_get _
  | Blob_read _
  | Session_create _
  | Session_seed _
  | Session_list _
  | Session_search _
  | Session_search_navigate _
  | Activity_list _
  | Session_work _
  | Session_configuration_get _
  | Session_configuration_options _
  | Session_get _
  | Session_inference_summary _
  | Session_inference_observations _
  | Session_attach _
  | Session_attach_observed _
  | Session_detach _
  | Session_renew_owner _
  | Project_create _
  | Project_get _
  | Project_list _
  | Project_update _
  | Project_delete _
  | Collection_create _
  | Collection_get _
  | Collection_list _
  | Collection_update _
  | Collection_delete _
  | Session_runs _
  | Session_run _
  | Session_run_start _
  | Session_run_fresh_query _
  | Session_run_fresh_start _
  | Recovery_enable _
  | Recovery_windows _
  | Recovery_history _
  | Recovery_range _
  | Recovery_asset_read _
  | Recovery_context_facts _
  | Recovery_status _
  | Recovery_rollover _
  | Recovery_checkpoint_rollover _
  | Recovery_followup _
  | Recovery_owned_notes _
  | Recovery_note_shared_read _
  | Recovery_note_delivery _
  | Recovery_note_shares _
  | Goal_query _
  | Goal_control _
  | Recurrence_query _
  | Recurrence_control _
  | Session_pending_inputs _
  | Session_pending_input _
  | Session_cancel_pending_input _
  | Session_replace_pending_input _
  | Session_edit_history _
  | Session_continue_history _
  | Session_export _
  | Session_delete _
  | Session_retained_delete _
  | Session_restore _
  | Session_resume _
  | Permission_list _
  | Grant_list _
  | Audit_read _
  | Job_list _
  | Job_get _
  | Schedule_list _
  | Schedule_get _
  | Ingress_submit _
  | Instructions _
  | Authoring _ -> None
;;

let authorize_mutation t ?prepared_writer context command =
  match command with
  | Agent_protocol.Command.Session_edit_history request ->
    with_attached_writer
      t
      context
      ~session_id:request.session_id
      ~attachment_id:request.attachment_id
      (fun _ -> Ok ())
  | Session_cancel_pending_input request ->
    let open Result.Let_syntax in
    let%bind () = require_pending_transcript context in
    let%bind _ = read_visible_state t context request.session_id in
    with_attached_writer
      t
      context
      ~session_id:request.session_id
      ~attachment_id:request.attachment_id
      (fun _ -> Ok ())
  | Session_replace_pending_input request ->
    let open Result.Let_syntax in
    let%bind () = require_pending_transcript context in
    let%bind _ = read_visible_state t context request.target.session_id in
    with_attached_writer
      t
      context
      ~session_id:request.target.session_id
      ~attachment_id:request.target.attachment_id
      (fun _ -> Ok ())
  | Session_continue_history request ->
    with_attached_writer
      t
      context
      ~session_id:request.session_id
      ~attachment_id:request.attachment_id
      (fun _ -> Ok ())
  | _ ->
    (match mutation_attachment command with
     | None -> Ok ()
     | Some (session_id, attachment_id) ->
       with_writer t ?prepared_writer context ~session_id ~attachment_id (fun _ -> Ok ()))
;;

let observed_provider_admission context =
  match Connection_context.authoring_negotiation context with
  | Some lease
    when Connection_context.Authoring_negotiation.selected
           lease
           Agent_protocol.Provider_operator.observed_feature ->
    Ok (fun () -> Connection_context.current_authoring_negotiation context lease)
  | Some _ | None ->
    Error (error Incompatible_protocol "observed provider operations were not negotiated")
;;

let dispatch_authorized
      t
      ?prepared_writer
      ~on_release
      ~actor
      ~agent_actor
      ~context
      ~command_audit
      ~inference_budget
  = function
  | Agent_protocol.Command.Provider_observed request ->
    let open Result.Let_syntax in
    let%bind admit = observed_provider_admission context in
    Provider_operator_port.dispatch_observed t.provider_operator ~actor ~admit request
  | ( Agent_protocol.Command.Provider_setup _
    | Provider_status _
    | Provider_login_begin _
    | Provider_login_challenge _
    | Provider_login_cancel _
    | Provider_logout _
    | Provider_select _
    | Provider_configure_environment _ ) as command ->
    Provider_operator_port.dispatch t.provider_operator ~actor command
  | Agent_protocol.Command.Protocol_initialize request ->
    Connection_context.with_initialization context (fun () ->
      let open Result.Let_syntax in
      let%bind response =
        t.initialize ~principal:(Connection_context.principal context) request
      in
      let%map () =
        match t.authoring with
        | None ->
          Connection_context.mark_initialized
            ~version:response.selected_version
            ~enabled_features:response.enabled_features
            ~max_event_bytes:response.limits.max_event_bytes
            context;
          Ok ()
        | Some authoring ->
          Authoring_installation.publish_initialize_and_wait
            authoring
            ~connection:context
            ~response
      in
      Agent_protocol.Method_result.Protocol_initialize response)
  | Protocol_ping request ->
    Ok (Agent_protocol.Method_result.Protocol_ping (t.ping request))
  | Server_info -> Ok (Agent_protocol.Method_result.Server_info (t.server_info ()))
  | Server_health request ->
    let include_details =
      request.Agent_protocol.Health.Request.include_details
      && Agent_protocol.Principal.has_scope
           (Connection_context.principal context)
           Diagnostics
    in
    let request = Agent_protocol.Health.Request.{ include_details } in
    Ok (Agent_protocol.Method_result.Server_health (t.server_health request))
  | Prompt_list request -> handle_prompt_list t request
  | Prompt_get request -> handle_prompt_get t request
  | Prompt_dependencies_status | Prompt_dependencies_update _ ->
    Error (error Invalid_state "dependency administration requires dedicated dispatch")
  | Workspace_list request -> handle_workspace_list t request
  | Workspace_get request -> handle_workspace_get t request
  | ( Project_create _
    | Project_get _
    | Project_list _
    | Project_update _
    | Project_delete _
    | Collection_create _
    | Collection_get _
    | Collection_list _
    | Collection_update _
    | Collection_delete _ ) as command ->
    Organization_service.handle
      (Agent_store.Session_store.organizations t.session_store)
      ~server_id:(Agent_store.Session_store.server_id t.session_store)
      ~principal:(Connection_context.principal context)
      ~now:(now t)
      command
  | Blob_read request -> handle_blob_read t context request
  | Session_create request ->
    handle_session_create t ~agent_actor context command_audit request
  | Session_list request -> handle_session_list t context request
  | Session_search request -> handle_session_search t context request
  | Session_search_navigate request ->
    Result.map
      (Search_service.navigate (search_service t context) request)
      ~f:(fun response -> Agent_protocol.Method_result.Session_search_navigate response)
  | Activity_list request -> handle_activity_list t context request
  | Session_work request -> handle_session_work t context request
  | Session_get request -> handle_session_get t ~on_release context request
  | Session_inference_summary request -> handle_inference_summary t context request
  | Session_inference_observations request ->
    handle_inference_observations t context inference_budget request
  | Session_attach request -> handle_session_attach t context command_audit request
  | Session_attach_observed request ->
    handle_session_attach_observed t context command_audit request
  | Session_detach _ ->
    Error (error Invalid_state "detach requires original receipt admission")
  | Session_renew_owner request ->
    handle_session_renew_owner t context command_audit request
  | Session_start request ->
    handle_session_start t ~agent_actor ?prepared_writer context command_audit request
  | Session_update_organization request ->
    handle_session_update_organization t ?prepared_writer context command_audit request
  | Session_update_metadata request ->
    handle_session_update_metadata t ?prepared_writer context command_audit request
  | Session_stop request ->
    handle_session_stop t ?prepared_writer context command_audit request
  | Session_cancel_operation request ->
    handle_session_cancel_operation t ?prepared_writer context command_audit request
  | Recovery_enable request ->
    let open Result.Let_syntax in
    let%bind service = recovery_window_operator t context actor in
    with_attached_writer
      t
      context
      ~session_id:(Agent_protocol.Session_ref.session_id request.session)
      ~attachment_id:request.attachment_id
      (fun entry ->
         let%map scope =
           Recovery_window_operator.enable service entry ~on_release request
         in
         Agent_protocol.Method_result.Recovery_enable scope)
  | Recovery_context_facts request ->
    let open Result.Let_syntax in
    let%bind service = recovery_window_operator t context actor in
    let%map facts = Recovery_window_operator.context_facts service ~on_release request in
    Agent_protocol.Method_result.Recovery_context_facts facts
  | Recovery_status request ->
    let open Result.Let_syntax in
    let%bind service = recovery_window_operator t context actor in
    let%map status =
      Recovery_window_operator.inspect_rollover service ~on_release request
    in
    Agent_protocol.Method_result.Recovery_status status
  | Recovery_rollover request ->
    let module P = Agent_protocol in
    let open Result.Let_syntax in
    let%bind service = recovery_window_operator t context actor in
    let session = P.Recovery_rollover_control.Request.session request in
    with_attached_writer
      t
      context
      ~session_id:(P.Session_ref.session_id session)
      ~attachment_id:request.attachment_id
      (fun entry ->
         let%map receipt =
           Recovery_window_operator.rollover service entry ~on_release request
         in
         Agent_protocol.Method_result.Recovery_rollover receipt)
  | Recovery_checkpoint_rollover request ->
    let module P = Agent_protocol in
    let open Result.Let_syntax in
    let%bind service = recovery_window_operator t context actor in
    let session = P.Recovery_rollover_control.Checkpoint_request.session request in
    with_attached_writer
      t
      context
      ~session_id:(P.Session_ref.session_id session)
      ~attachment_id:request.attachment_id
      (fun entry ->
         let%map receipt =
           Recovery_window_operator.checkpoint_and_rollover
             service
             entry
             ~on_release
             request
         in
         P.Method_result.Recovery_checkpoint_rollover receipt)
  | Recovery_followup request ->
    let module P = Agent_protocol in
    let open Result.Let_syntax in
    let%bind service = recovery_window_operator t context actor in
    let session = P.Recovery_followup.session request in
    with_attached_writer
      t
      context
      ~session_id:(P.Session_ref.session_id session)
      ~attachment_id:request.attachment_id
      (fun entry ->
         let%map status =
           Recovery_window_operator.followup service entry ~on_release request
         in
         P.Method_result.Recovery_followup status)
  | Recovery_owned_notes request ->
    let%map.Result result =
      Recovery_note_read_operator.dispatch
        t.seed_factory
        ~context
        ~actor
        ~registry:t.registry
        ~server_id:(Agent_store.Session_store.server_id t.session_store)
        ~on_release
        request
    in
    Agent_protocol.Method_result.Recovery_owned_notes result
  | Recovery_note_shared_read request ->
    let%map.Result result =
      Recovery_note_shared_operator.dispatch
        t.seed_factory
        ~context
        ~actor
        ~registry:t.registry
        ~server_id:(Agent_store.Session_store.server_id t.session_store)
        ~on_release
        request
    in
    Agent_protocol.Method_result.Recovery_note_shared_read result
  | Recovery_note_shares request ->
    let%map.Result result =
      Recovery_note_share_operator.dispatch
        t.seed_factory
        ~context
        ~actor
        ~registry:t.registry
        ~server_id:(Agent_store.Session_store.server_id t.session_store)
        ~on_release
        request
    in
    Agent_protocol.Method_result.Recovery_note_shares result
  | Recovery_note_delivery request ->
    let%map.Result result =
      Recovery_note_delivery_operator.dispatch
        t.seed_factory
        ~context
        ~actor
        ~registry:t.registry
        ~server_id:(Agent_store.Session_store.server_id t.session_store)
        ~on_release
        request
    in
    Agent_protocol.Method_result.Recovery_note_delivery result
  | Recovery_windows request ->
    let open Result.Let_syntax in
    let%bind service = recovery_window_operator t context actor in
    let%map page = Recovery_window_operator.list service ~on_release request in
    Agent_protocol.Method_result.Recovery_windows page
  | Recovery_history request ->
    let open Result.Let_syntax in
    let%bind service = recovery_window_operator t context actor in
    let%map page = Recovery_window_operator.query service ~on_release request in
    Agent_protocol.Method_result.Recovery_history page
  | Recovery_range request ->
    let open Result.Let_syntax in
    let%bind service = recovery_window_operator t context actor in
    let%map slice = Recovery_window_operator.read_text service ~on_release request in
    Agent_protocol.Method_result.Recovery_range slice
  | Recovery_asset_read request ->
    let open Result.Let_syntax in
    let%bind service = recovery_window_operator t context actor in
    let%map chunk = Recovery_window_operator.read_asset service ~on_release request in
    Agent_protocol.Method_result.Recovery_asset_read chunk
  | Goal_query request ->
    let open Result.Let_syntax in
    let%bind read =
      Result.of_option
        t.goal_read
        ~error:(error Method_not_found "Goal inspection is not installed")
    in
    let%map result = read ~actor ~context request in
    Agent_protocol.Method_result.Goal_query result
  | Goal_control request ->
    let open Result.Let_syntax in
    let%bind execute =
      Result.of_option
        t.goal_operator
        ~error:(error Method_not_found "Goal control is not installed")
    in
    let%map result = execute ~actor ~context request in
    Agent_protocol.Method_result.Goal_control result
  | Recurrence_query request ->
    let open Result.Let_syntax in
    let%bind read =
      Result.of_option
        t.recurrence_read
        ~error:(error Method_not_found "Recurrence inspection is not installed")
    in
    let%map result = read ~actor ~context request in
    Agent_protocol.Method_result.Recurrence_query result
  | Recurrence_control request ->
    let open Result.Let_syntax in
    let%bind operator =
      Result.of_option
        t.recurrence_operator
        ~error:(error Method_not_found "Recurrence control is not installed")
    in
    let%map result = operator.execute ~actor ~context request in
    Agent_protocol.Method_result.Recurrence_control result
  | Instructions request ->
    let service =
      Instruction_operator_service.create ~registry:t.registry ~authoring:t.authoring
    in
    Instruction_operator_service.execute service ~actor ~context request
    |> Result.map ~f:(fun result -> Agent_protocol.Method_result.Instructions result)
  | Session_configuration_get request -> handle_configuration_get t context request
  | Session_configuration_options request ->
    handle_configuration_options t ~on_release ~actor ~agent_actor context request
  | Session_configuration_update request ->
    handle_configuration_update t ?prepared_writer context command_audit request
  | Session_run_start request ->
    handle_run_start t ~actor context command_audit request |> run_start_result
  | Session_run_fresh_query request ->
    let open Result.Let_syntax in
    let%bind factory =
      Result.of_option
        t.seed_factory
        ~error:(error Incompatible_protocol "fresh authored Runs are unavailable")
    in
    let service =
      Fresh_run_service.create ~factory ~registry:t.registry ~store:t.session_store
    in
    let%map result = Fresh_run_service.query service ~actor ~on_release context request in
    Agent_protocol.Method_result.Session_run_fresh_query result
  | Session_run_fresh_start request ->
    let open Result.Let_syntax in
    let%bind factory =
      Result.of_option
        t.seed_factory
        ~error:(error Incompatible_protocol "fresh authored Runs are unavailable")
    in
    let service =
      Fresh_run_service.create ~factory ~registry:t.registry ~store:t.session_store
    in
    let%map result = Fresh_run_service.start service ~actor ~on_release context request in
    Agent_protocol.Method_result.Session_run_fresh_start result
  | Session_send_message request ->
    handle_send_message
      t
      ~actor
      ~agent_actor
      ?prepared_writer
      context
      command_audit
      request
  | Session_runs request -> handle_runs t ~actor context request
  | Session_run request -> handle_run t ~actor context request
  | Session_pending_inputs request -> handle_pending_inputs t context request
  | Session_pending_input request -> handle_pending_input t context request
  | Session_cancel_pending_input request ->
    handle_cancel_pending t context command_audit request
  | Session_replace_pending_input request ->
    handle_replace_pending t context command_audit request
  | Session_compact request ->
    handle_session_compact t ~agent_actor ?prepared_writer context command_audit request
  | Session_edit_history request -> handle_edit_history t context command_audit request
  | Session_continue_history request ->
    handle_continue_history t context command_audit request
  | Session_delete_history request ->
    handle_delete_history t ?prepared_writer context command_audit request
  | Session_export request -> handle_session_export t context request
  | Session_reset request ->
    handle_session_reset t ?prepared_writer context command_audit request
  | Session_rebuild request ->
    handle_session_rebuild t ?prepared_writer context command_audit request
  | Session_upgrade_prompt request ->
    handle_session_upgrade_prompt t ?prepared_writer ~actor context command_audit request
  | Session_delete _ | Session_retained_delete _ | Session_restore _ | Session_resume _ ->
    Error (error Invalid_state "lifecycle commands require their original receipt owner")
  | Permission_list request -> handle_permission_list t context request
  | Permission_respond request ->
    handle_permission_respond t ?prepared_writer context command_audit request
  | Grant_list request -> handle_grant_list t context request
  | Grant_revoke request ->
    handle_grant_revoke t ?prepared_writer context command_audit request
  | Audit_read request -> handle_audit_read t request
  | Job_list request -> handle_job_list t context request
  | Job_get request -> handle_job_get t context request
  | Job_cancel request ->
    handle_job_cancel t ?prepared_writer context command_audit request
  | Schedule_list request -> handle_schedule_list t context request
  | Schedule_get request -> handle_schedule_get t context request
  | Schedule_create request ->
    handle_schedule_create t ?prepared_writer context command_audit request
  | Schedule_cancel request ->
    handle_schedule_cancel t ?prepared_writer context command_audit request
  | Session_seed _ ->
    Error (error Invalid_state "seed requires original receipt dispatch")
  | Command_receipt _ -> Error (error Invalid_state "receipt requires read-only dispatch")
  | Ingress_submit request -> handle_ingress_submit t context request
  | Authoring request ->
    (match t.authoring with
     | None -> Error (error Method_not_found "authoring handler is not installed")
     | Some authoring ->
       Authoring_installation.handle authoring ~actor ~connection:context request
       |> Result.map ~f:(fun response -> Agent_protocol.Method_result.Authoring response))
;;

let handle_authorized
      t
      ?prepared_writer
      ~on_release
      ~actor
      ~agent_actor
      ~context
      ~command_audit
      ~inference_budget
      command
  =
  let open Result.Let_syntax in
  let%bind () = authorize_mutation t ?prepared_writer context command in
  let%bind result =
    dispatch_authorized
      t
      ?prepared_writer
      ~on_release
      ~actor
      ~agent_actor
      ~context
      ~command_audit
      ~inference_budget
      command
  in
  Pagination.lists t.pagination (Connection_context.principal context) command result
;;

let command_session_id = function
  | Agent_protocol.Command.Provider_setup _
  | Provider_status _
  | Provider_login_begin _
  | Provider_login_challenge _
  | Provider_login_cancel _
  | Provider_logout _
  | Provider_select _
  | Provider_configure_environment _
  | Provider_observed _
  | Session_create _
  | Session_seed _
  | Protocol_initialize _
  | Command_receipt _
  | Protocol_ping _
  | Server_info
  | Server_health _
  | Prompt_list _
  | Prompt_get _
  | Prompt_dependencies_status
  | Prompt_dependencies_update _
  | Workspace_list _
  | Workspace_get _
  | Project_create _
  | Project_get _
  | Project_list _
  | Project_update _
  | Project_delete _
  | Collection_create _
  | Collection_get _
  | Collection_list _
  | Collection_update _
  | Collection_delete _
  | Activity_list _
  | Session_search _
  | Session_search_navigate _
  | Session_list _ -> None
  | Session_work request -> Some (Agent_protocol.Session_ref.session_id request.session)
  | Blob_read request -> Some request.session_id
  | Audit_read request -> request.session_id
  | Session_get request -> Some request.Agent_protocol.Session.Get_request.session_id
  | Instructions request ->
    Some (Agent_protocol.Instruction_control.Request.session_id request)
  | Session_configuration_get request -> Some request.session_id
  | Session_configuration_options request -> Some request.session_id
  | Session_configuration_update request -> Some request.session_id
  | Session_inference_summary request -> Some request.session_id
  | Session_inference_observations request -> Some request.session_id
  | Session_attach request -> Some request.session_id
  | Session_attach_observed request ->
    Some
      (Agent_protocol.Session_ref.session_id
         (Agent_protocol.Session_lifecycle.Observed_attach.reference request))
  | Session_detach request -> Some request.session_id
  | Session_renew_owner request -> Some request.session_id
  | Session_start request -> Some request.session_id
  | Session_update_organization request -> Some request.session_id
  | Session_update_metadata request -> Some request.session_id
  | Session_stop request -> Some request.session_id
  | Session_cancel_operation request -> Some request.session_id
  | Session_run_start request -> Some request.session_id
  | Session_run_fresh_query request ->
    let parent = Agent_protocol.Fresh_run.Query.parent request in
    Some (Agent_protocol.Session_ref.session_id parent.session)
  | Session_run_fresh_start request ->
    Some (Agent_protocol.Session_ref.session_id request.intent.offer.parent.session)
  | Session_send_message request -> Some request.session_id
  | Session_runs request -> Some (Agent_protocol.Session_ref.session_id request.session)
  | Session_run request -> Some (Agent_protocol.Session_ref.session_id request.session)
  | Recurrence_query request ->
    Some (Agent_protocol.Session_ref.session_id request.session)
  | Recurrence_control request ->
    Some (Agent_protocol.Session_ref.session_id request.session)
  | Recovery_enable request ->
    Some (Agent_protocol.Session_ref.session_id request.session)
  | Recovery_owned_notes request ->
    let source = Agent_protocol.Recovery_note_read.Request.source request in
    Some (Agent_protocol.Session_ref.session_id source.session)
  | Recovery_note_shared_read _ -> None
  | Recovery_note_shares request ->
    let source = Agent_protocol.Recovery_note_share_control.Request.source request in
    Some (Agent_protocol.Session_ref.session_id source.session)
  | Recovery_note_delivery request ->
    let source = Agent_protocol.Recovery_note_delivery_control.Request.selected request in
    Some (Agent_protocol.Session_ref.session_id source.session)
  | Recovery_windows request ->
    Some (Agent_protocol.Session_ref.session_id request.session)
  | Recovery_context_facts request ->
    Some (Agent_protocol.Session_ref.session_id request.session)
  | Recovery_status request ->
    Some (Agent_protocol.Session_ref.session_id request.session)
  | Recovery_followup request ->
    Some
      (Agent_protocol.Session_ref.session_id
         (Agent_protocol.Recovery_followup.session request))
  | Recovery_rollover request ->
    Some
      (Agent_protocol.Recovery_rollover_control.Request.session request
       |> Agent_protocol.Session_ref.session_id)
  | Recovery_checkpoint_rollover request ->
    Some
      (Agent_protocol.Recovery_rollover_control.Checkpoint_request.session request
       |> Agent_protocol.Session_ref.session_id)
  | Recovery_range request ->
    Some
      (Agent_protocol.Recovery_text_range.session request
       |> Agent_protocol.Session_ref.session_id)
  | Recovery_asset_read request ->
    Some
      (Agent_protocol.Recovery_asset_read.session request
       |> Agent_protocol.Session_ref.session_id)
  | Recovery_history request ->
    Some (Agent_protocol.Session_ref.session_id request.session)
  | Goal_query request -> Some (Agent_protocol.Session_ref.session_id request.session)
  | Goal_control request ->
    Some
      (Agent_protocol.Goal_control.Request.session request
       |> Agent_protocol.Session_ref.session_id)
  | Session_pending_inputs request -> Some request.session_id
  | Session_pending_input request -> Some request.session_id
  | Session_cancel_pending_input request -> Some request.session_id
  | Session_replace_pending_input request -> Some request.target.session_id
  | Session_compact request -> Some request.session_id
  | Session_edit_history request -> Some request.session_id
  | Session_continue_history request -> Some request.session_id
  | Session_delete_history request -> Some request.session_id
  | Session_export request -> Some request.session_id
  | Session_reset request -> Some request.session_id
  | Session_rebuild request -> Some request.session_id
  | Session_upgrade_prompt request -> Some request.session_id
  | Session_delete request -> Some request.session_id
  | Session_retained_delete request ->
    Some
      (Agent_protocol.Session_lifecycle.Retained_delete.reference request
       |> Agent_protocol.Session_ref.session_id)
  | Session_restore request | Session_resume request ->
    Some
      (Agent_protocol.Session_lifecycle.Request.expected request
       |> Agent_protocol.Session_lifecycle.Expected.reference
       |> Agent_protocol.Session_ref.session_id)
  | Permission_list request -> Some request.session_id
  | Permission_respond request -> Some request.session_id
  | Grant_list request -> request.session_id
  | Grant_revoke request -> Some request.session_id
  | Job_list request -> Some request.session_id
  | Job_get request -> Some request.session_id
  | Job_cancel request -> Some request.session_id
  | Schedule_list request -> Some request.session_id
  | Schedule_get request -> Some request.session_id
  | Schedule_create request -> Some request.session_id
  | Schedule_cancel request -> Some request.session_id
  | Ingress_submit request -> Some request.session_id
  | Authoring _ -> None
;;

let audit_outcome
      t
      context
      command
      (outcome : (Agent_protocol.Public.Result.t, Agent_protocol.Error.t) result)
  =
  let method_name = Agent_protocol.Command.method_name command in
  let level, name, outcome_payload =
    match outcome with
    | Ok _ -> Agent_protocol.Audit.Info, "protocol.command.succeeded", `String "success"
    | Error failure ->
      ( Agent_protocol.Audit.Warning
      , "protocol.command.failed"
      , `String (Agent_protocol.Error.code_to_string failure.code) )
  in
  Agent_store.Audit_store.append
    t.audit_store
    ~timestamp:(now t)
    ~level
    ~name
    ~session_id:(command_session_id command)
    ~principal_id:(Some (Connection_context.principal context).id)
    ~payload:(`Object [ "method", `String method_name; "outcome", outcome_payload ])
    ~redacted:true
  |> Result.map_error ~f:persistence_error
;;

let receipt_summary ~session_id result =
  let module R = Agent_protocol.Command_receipt in
  let mutation value =
    match session_id with
    | Some session_id -> Ok (R.Session_mutation { session_id; mutation = value })
    | None -> Error (error Invalid_request "receipt requires a session identity")
  in
  match result with
  | Agent_protocol.Method_result.Prompt_dependencies_update value ->
    Ok (R.Prompt_dependencies_updated value)
  | Agent_protocol.Method_result.Provider_setup value -> Ok (R.Provider_setup value)
  | Provider_login_begin value -> Ok (R.Provider_login value)
  | Provider_login_cancel value -> Ok (R.Provider_cancel value)
  | Provider_logout value -> Ok (R.Provider_logout value)
  | Provider_select value -> Ok (R.Provider_selection value)
  | Provider_configure_environment value -> Ok (R.Provider_configuration value)
  | Provider_status _ | Provider_login_challenge _ ->
    Error (error Invalid_request "method has no generic command receipt")
  | Agent_protocol.Method_result.Session_seed value ->
    Ok (R.Created_session value.session_id)
  | Agent_protocol.Method_result.Session_create value ->
    Ok (R.Created_session value.session.id)
  | Session_attach value | Session_attach_observed value ->
    Ok (R.Attached_session value.attachment.session_id)
  | Session_detach value | Session_renew_owner (_, value) -> mutation value
  | Session_start value
  | Session_update_organization value
  | Session_update_metadata value
  | Session_stop value
  | Session_cancel_operation value
  | Session_compact value
  | Session_delete_history value
  | Session_reset value
  | Session_rebuild value
  | Session_upgrade_prompt value ->
    Ok (R.Session_mutation { session_id = value.session.id; mutation = value.mutation })
  | Session_edit_history value ->
    Ok
      (R.Edited_history
         { session_id = value.session.id
         ; history_id = value.history_id
         ; content_revision = value.content_revision
         ; archived_revision = value.archived_revision
         ; continuation = value.continuation
         ; mutation = value.mutation
         })
  | Session_continue_history value ->
    Ok
      (R.Continued_history
         { session_id = value.session.id
         ; continuation = value.continuation
         ; mutation = value.mutation
         })
  | Session_configuration_update value ->
    (match session_id with
     | Some session_id ->
       Ok (R.Configuration_updated { session_id; revision = value.revision })
     | None ->
       Error (error Invalid_request "configuration receipt requires session identity"))
  | Session_cancel_pending_input value | Session_replace_pending_input value ->
    mutation value.mutation
  | Session_run_start receipt ->
    (match session_id with
     | Some session_id -> Ok (R.Accepted_run { session_id; receipt })
     | None -> Error (error Invalid_request "run receipt requires session identity"))
  | Session_send_message value ->
    (match session_id with
     | None -> Error (error Invalid_request "message receipt requires session identity")
     | Some session_id ->
       Ok
         (R.Sent_message
            { session_id
            ; history_id = value.history_id
            ; operation_id = value.operation_id
            ; mutation = value.mutation
            }))
  | Session_delete value -> Ok (R.Deleted_session value.session_id)
  | Session_retained_delete value
    when Agent_protocol.Session_lifecycle.Result.Action.equal
           (Agent_protocol.Session_lifecycle.Result.action value)
           Remove ->
    let expected = Agent_protocol.Session_lifecycle.Result.expected value in
    Ok
      (R.Deleted_session
         (Agent_protocol.Session_ref.session_id
            (Agent_protocol.Session_lifecycle.Expected.reference expected)))
  | Session_retained_delete value | Session_restore value | Session_resume value ->
    let expected = Agent_protocol.Session_lifecycle.Result.expected value in
    mutation
      Agent_protocol.Mutation_result.
        { revision = Agent_protocol.Session_lifecycle.Expected.session_revision expected
        ; latest_event_sequence =
            (* canonical head is unchanged by lifecycle *)
            Agent_protocol.Session_lifecycle.Result.latest_event_sequence value
        }
  | Permission_respond value ->
    Ok (R.Permission_response (value.permission.id, value.mutation))
  | Grant_revoke value -> Ok (R.Revoked_grant (value.grant.id, value.mutation))
  | Job_cancel value -> Ok (R.Cancelled_job (value.job.id, value.mutation))
  | Schedule_create value | Schedule_cancel value ->
    Ok (R.Schedule_mutation (value.schedule.id, value.mutation))
  | Prompt_dependencies_status _
  | Protocol_initialize _
  | Command_receipt _
  | Protocol_ping _
  | Server_info _
  | Server_health _
  | Prompt_list _
  | Prompt_get _
  | Workspace_list _
  | Workspace_get _
  | Blob_read _
  | Project_create _
  | Project_get _
  | Project_list _
  | Project_update _
  | Project_delete _
  | Collection_create _
  | Collection_get _
  | Collection_list _
  | Collection_update _
  | Collection_delete _
  | Activity_list _
  | Session_work _
  | Session_search _
  | Session_search_navigate _
  | Session_runs _
  | Session_run _
  | Session_pending_inputs _
  | Session_pending_input _
  | Session_list _
  | Session_get _
  | Session_configuration_get _
  | Session_configuration_options _
  | Session_inference_summary _
  | Session_inference_observations _
  | Session_export _
  | Permission_list _
  | Grant_list _
  | Audit_read _
  | Job_list _
  | Job_get _
  | Schedule_list _
  | Schedule_get _
  | Ingress_submit _
  | Recovery_enable _
  | Recovery_windows _
  | Recovery_history _
  | Recovery_range _
  | Recovery_asset_read _
  | Recovery_context_facts _
  | Recovery_status _
  | Recovery_rollover _
  | Recovery_checkpoint_rollover _
  | Recovery_followup _
  | Recovery_owned_notes _
  | Recovery_note_shared_read _
  | Recovery_note_delivery _
  | Recovery_note_shares _
  | Goal_query _
  | Goal_control _
  | Recurrence_query _
  | Recurrence_control _
  | Instructions _
  | Session_run_fresh_query _
  | Session_run_fresh_start _
  | Authoring _ -> Error (error Invalid_request "method has no generic command receipt")
;;

let retained_run_receipt t ~actor (request : Agent_protocol.Run_start.t) ~request_sha256 =
  let open Result.Let_syntax in
  let principal = Operator_authorization.principal actor in
  let current () =
    if Operator_authorization.is_current actor
    then Ok ()
    else
      Error (error Permission_denied "original receipt authority expired or was revoked")
  in
  let%bind () = current () in
  let%bind state =
    Session_registry.read_state t.registry request.session_id ~authorize:(fun session ->
      let%bind () = current () in
      if session_visible_to principal session
      then Ok ()
      else Error (error Permission_denied "run receipt session is not visible"))
  in
  let%bind () = current () in
  let%bind retained =
    Agent_session.Run_state.receipt
      (Option.value state.run_state ~default:Agent_session.Run_state.empty)
      ~principal_id:principal.id
      ~key:request.key
      ~request_sha256
  in
  match retained with
  | None -> Ok None
  | Some ({ kind = Admission; _ } as receipt) ->
    Ok
      (Some
         (Agent_protocol.Command_receipt.Committed
            (Accepted_run { session_id = request.session_id; receipt })))
  | Some { kind = Action | Terminal; _ } ->
    Error (error Conflict "run request key identifies a non-admission receipt")
;;

let seed_operator_authority ~actor request =
  if not (Operator_authorization.is_current actor)
  then Error (error Permission_denied "seed authority expired or was revoked")
  else
    Authorization.authorize
      (Operator_authorization.principal actor)
      (Agent_protocol.Command.Session_seed request)
;;

let seed_authority t ~actor context request =
  let open Result.Let_syntax in
  let%bind () = seed_operator_authority ~actor request in
  match Agent_protocol.Session_seed.Request.code request with
  | Catalog _ -> Ok ()
  | Retained expected ->
    let session_id =
      Agent_protocol.Session_ref.session_id
        (Agent_protocol.Session_lifecycle.Expected.reference expected)
    in
    read_visible_state t context session_id |> Result.map ~f:ignore
;;

let reconcile_pending_seed t context command =
  let open Result.Let_syntax in
  let%bind identity =
    Result.of_option
      (idempotency command)
      ~error:(error Invalid_request "seed receipt identity is absent")
  in
  let%bind digest = request_digest command in
  let key = idempotency_key (Connection_context.principal context) command identity in
  match
    Agent_store.Idempotency_store.lookup t.idempotency_store ~key ~request_digest:digest
  with
  | Replay { outcome = Pending; _ } ->
    (match t.seed_factory with
     | None -> Error (error Method_not_found "session.seed is not supported by this host")
     | Some factory ->
       Session_factory.reconcile_seed_creations
         factory
         ~limits:t.seed_recovery_limits
         ~checkpoint:Eio.Fiber.check
       |> Result.map_error ~f:(fun _ ->
         error Interrupted "seed acknowledgment is incomplete; creation is not retried"))
  | Missing | Conflict _ | Replay { outcome = Failure _ | Success _; _ } -> Ok ()
;;

let handle_command_receipt
      t
      ~actor
      context
      (request : Agent_protocol.Command_receipt.Request.t)
  =
  let open Result.Let_syntax in
  let principal = Connection_context.principal context in
  let%bind request =
    Agent_protocol.Command_receipt.Request.of_json
      (Agent_protocol.Command_receipt.Request.to_json request)
  in
  let%bind command =
    Agent_protocol.Command.of_method_and_params
      ~method_:request.method_name
      ~params:request.original_params
  in
  let%bind () =
    match command with
    | (Session_run_start _ | Prompt_dependencies_update _)
      when not (Operator_authorization.is_current actor) ->
      Error (error Permission_denied "run receipt authority expired or was revoked")
    | _ -> Ok ()
  in
  let%bind () = Authorization.authorize principal command in
  let%bind () = authorize_organization_mutation t principal command in
  let%bind () =
    match command with
    | Session_seed original ->
      let%bind () = seed_authority t ~actor context original in
      let%bind () = reconcile_pending_seed t context command in
      seed_authority t ~actor context original
    | Session_attach_observed original -> authorize_observed_attach t context original
    | Session_upgrade_prompt original when original.require_current_catalog ->
      let%bind lease = current_catalog_upgrade context in
      if
        Operator_authorization.is_current actor
        && Connection_context.current_authoring_negotiation context lease
      then Ok ()
      else Error (error Permission_denied "prompt upgrade receipt authority changed")
    | _ -> Ok ()
  in
  let%bind reauthorize =
    match command with
    | Session_retained_delete request -> retained_authorization t ~actor context request
    | _ -> Ok (fun () -> Ok ())
  in
  if Organization_service.handles command
  then
    Organization_service.receipt
      (Agent_store.Session_store.organizations t.session_store)
      ~server_id:(Agent_store.Session_store.server_id t.session_store)
      ~principal
      ~now:(now t)
      command
    |> Result.map ~f:(fun value -> Agent_protocol.Method_result.Command_receipt value)
  else if Provider_operator_port.is_provider_command command
  then (
    let%bind actor =
      match command with
      | Provider_observed _ ->
        let%map is_current = observed_provider_admission context in
        Operator_authorization.restrict actor ~is_current
      | _ -> Ok actor
    in
    let%bind receipt =
      Provider_operator_port.receipt t.provider_operator ~actor command
    in
    let%map () =
      if Operator_authorization.is_current actor
      then Ok ()
      else Error (error Permission_denied "provider receipt authorization changed")
    in
    Agent_protocol.Method_result.Command_receipt receipt)
  else (
    let%bind identity =
      Result.of_option
        (idempotency command)
        ~error:(error Invalid_request "method has no generic command receipt")
    in
    let%bind digest = request_digest command in
    let key = idempotency_key principal command identity in
    let visible session_id =
      match command with
      | Session_attach_observed original ->
        let%bind guard = observed_attach_guard t context original in
        if
          Agent_protocol.Id.Session.equal
            session_id
            (Observed_session_attach.session_id guard)
        then Observed_session_attach.authorize_visible guard
        else
          Error
            (error Permission_denied "receipt session does not match observed session")
      | _ ->
        Session_registry.read_state t.registry session_id ~authorize:(fun session ->
          if session_visible_to principal session
          then Ok ()
          else Error (error Permission_denied "receipt session is not visible"))
        |> Result.map ~f:(fun _ -> ())
    in
    match
      Agent_store.Idempotency_store.lookup t.idempotency_store ~key ~request_digest:digest
    with
    | Missing ->
      (match command with
       | Session_run_start original ->
         let%map receipt =
           retained_run_receipt t ~actor original ~request_sha256:digest
         in
         Agent_protocol.Method_result.Command_receipt
           (Option.value receipt ~default:Missing)
       | _ -> Ok (Agent_protocol.Method_result.Command_receipt Missing))
    | Conflict _ ->
      Error (error Idempotency_conflict "receipt request does not match original payload")
    | Replay record ->
      let retained_removal =
        Agent_protocol.Id.Principal.equal key.principal_id principal.id
        && Agent_store.Idempotency_store.equal_retention record.retention Protected
        &&
        match command, record.outcome with
        | ( ( Agent_protocol.Command.Session_delete { policy = Remove; _ }
            | Session_retained_delete { policy = Remove; _ } )
          , Success _ ) -> true
        | _, (Pending | Failure _ | Success _) -> false
      in
      let visible_original session_id =
        match visible session_id with
        | Error failure
          when retained_removal
               && Agent_protocol.Error.equal_code failure.code Session_not_found
               && Option.equal
                    Agent_protocol.Id.Session.equal
                    identity.session_id
                    (Some session_id) -> Ok ()
        | result -> result
      in
      let guarded () =
        let%bind () =
          match identity.session_id with
          | None -> Ok ()
          | Some session_id -> visible_original session_id
        in
        let%map receipt =
          match record.outcome with
          | Pending ->
            let pending =
              Agent_protocol.Command_receipt.Pending
                { accepted_sequence = record.accepted_transaction_sequence
                ; expires_at = record.expires_at
                }
            in
            (match command with
             | Session_run_start original ->
               let%map receipt =
                 retained_run_receipt t ~actor original ~request_sha256:digest
               in
               Option.value receipt ~default:pending
             | _ -> Ok pending)
          | Failure failure -> Ok (Agent_protocol.Command_receipt.Failed failure)
          | Success json ->
            let%bind result =
              Agent_protocol.Method_result.of_json ~method_:request.method_name json
            in
            let%bind summary = receipt_summary ~session_id:identity.session_id result in
            let%bind () =
              match summary with
              | Created_session session_id
              | Attached_session session_id
              | Deleted_session session_id
              | Edited_history { session_id; _ }
              | Continued_history { session_id; _ }
              | Configuration_updated { session_id; _ }
              | Session_mutation { session_id; _ }
              | Accepted_run { session_id; _ }
              | Sent_message { session_id; _ } -> visible_original session_id
              | Prompt_dependencies_updated _
              | Project_mutation _
              | Deleted_project _
              | Collection_mutation _
              | Deleted_collection _
              | Provider_setup _
              | Provider_login _
              | Provider_cancel _
              | Provider_logout _
              | Provider_selection _
              | Provider_configuration _
              | Permission_response _
              | Revoked_grant _
              | Cancelled_job _
              | Schedule_mutation _ -> Ok ()
            in
            Ok (Agent_protocol.Command_receipt.Committed summary)
        in
        Agent_protocol.Method_result.Command_receipt receipt
      in
      let%bind result =
        match guarded () with
        | Error failure
          when Agent_protocol.Error.equal_code failure.code Session_not_found ->
          Ok (Agent_protocol.Method_result.Command_receipt Unavailable)
        | result -> result
      in
      let%map () = reauthorize () in
      result)
;;

let handle_lifecycle t context ?(reauthorize = fun () -> Ok ()) command request =
  let open Result.Let_syntax in
  let principal = Connection_context.principal context in
  let%bind identity =
    Result.of_option
      (idempotency command)
      ~error:(error Invalid_request "lifecycle command has no original idempotency key")
  in
  let key = idempotency_key principal command identity in
  let%bind digest = request_digest command in
  let%bind cached =
    Eio.Mutex.use_rw ~protect:true t.idempotency_mutex (fun () ->
      let%bind () = reauthorize () in
      match
        Agent_store.Idempotency_store.lookup
          t.idempotency_store
          ~key
          ~request_digest:digest
      with
      | Conflict _ ->
        Error (error Idempotency_conflict "idempotency key was used for another request")
      | Replay { outcome = Success json; retention = Protected; _ } ->
        Agent_protocol.Method_result.of_json
          ~method_:(Agent_protocol.Command.method_name command)
          json
        |> Result.map ~f:(fun value -> Some (Ok value))
      | Replay { outcome = Failure failure; retention = Protected; _ } ->
        Ok (Some (Error failure))
      | Replay { outcome = Failure _; retention = Standard; _ } ->
        Error (error Persistence_error "lifecycle rejection lacks protected retention")
      | Replay { outcome = Pending; _ } -> Ok None
      | Replay { outcome = Success _; retention = Standard; _ } ->
        Error (error Persistence_error "lifecycle receipt lacks protected retention")
      | Missing ->
        let remove = Session_lifecycle_service.Request.is_remove request in
        pending_record ~remove t key digest Protected |> Result.map ~f:(fun _ -> None))
  in
  match cached with
  | Some cached_outcome ->
    let session_id = Session_lifecycle_service.Request.session_id request in
    let allow_removed =
      Result.is_ok cached_outcome && Session_lifecycle_service.Request.is_remove request
    in
    let checked =
      Session_registry.read_state t.registry session_id ~authorize:(fun session ->
        if session_visible_to principal session
        then Ok ()
        else Error (error Permission_denied "lifecycle receipt session is not visible"))
      |> Result.map ~f:(fun _ -> ())
    in
    let%bind () =
      match checked with
      | Error failure
        when allow_removed
             && Agent_protocol.Error.equal_code failure.code Session_not_found -> Ok ()
      | result -> result
    in
    let%bind () = reauthorize () in
    cached_outcome
  | None ->
    (match
       Session_lifecycle_service.execute
         t.lifecycle_service
         ~key
         ~request_digest:digest
         ~authorize:(fun summary ->
           let%bind () = reauthorize () in
           if session_visible_to principal summary
           then Ok ()
           else Error (error Permission_denied "session is not visible"))
         ~validate_attachment:(fun session_id attachment_id ->
           require_connection_attachment context ~session_id ~attachment_id)
         request
     with
     | Ok value ->
       (match request with
        | Session_lifecycle_service.Request.Delete request ->
          Connection_context.remove_session_attachments context request.session_id
        | Retained_delete _ | Restore _ | Resume _ -> ());
       Ok value
     | Error failure -> Error (Session_lifecycle_service.Failure.error failure))
;;

let dependency_authority actor =
  if not (Operator_authorization.is_current actor)
  then Error (error Permission_denied "dependency authority expired or was revoked")
  else if
    not
      (Agent_protocol.Principal.has_scope
         (Operator_authorization.principal actor)
         Administer_configuration)
  then
    Error
      (error Permission_denied "dependency administration requires configuration.admin")
  else Ok ()
;;

let dependency_status t =
  match t.dependency_administration with
  | None -> Error (error Invalid_state "dependency administration is not installed")
  | Some port ->
    Dependency_administration.status port
    |> Result.map ~f:(fun value ->
      Agent_protocol.Method_result.Prompt_dependencies_status value)
;;

let dependency_update t ~actor context request =
  let module Denial = struct
    exception Revoked
  end
  in
  let checkpoint () =
    Eio.Fiber.check ();
    match dependency_authority actor with
    | Ok () -> ()
    | Error _ -> raise Denial.Revoked
  in
  let execute ~checkpoint =
    match t.dependency_administration with
    | None ->
      Error
        (Dependency_administration.Failure.Rejected
           (error Invalid_state "dependency administration is not installed"))
    | Some port -> Dependency_administration.update port request ~checkpoint
  in
  try
    Dependency_update_receipt.dispatch
      t.dependency_receipts
      ~principal_id:(Connection_context.principal context).id
      ~request
      ~authorize:(fun () -> dependency_authority actor)
      ~checkpoint
      ~execute
    |> Result.map ~f:(fun value ->
      Agent_protocol.Method_result.Prompt_dependencies_update value)
  with
  | Denial.Revoked ->
    Error
      (error
         Interrupted
         "dependency authority changed after receipt admission; outcome is unknown")
;;

let handle_seed t ~actor context request =
  let module Denial = struct
    exception Revoked
  end
  in
  let checkpoint () =
    Eio.Fiber.check ();
    (* Do not reenter the retained source reservation from a Factory checkpoint. *)
    match seed_operator_authority ~actor request with
    | Ok () -> ()
    | Error _ -> raise Denial.Revoked
  in
  let run () =
    let open Result.Let_syntax in
    match t.seed_receipts with
    | None -> Error (error Method_not_found "session.seed is not supported by this host")
    | Some receipts ->
      let%bind () = seed_authority t ~actor context request in
      let%bind () =
        reconcile_pending_seed t context (Agent_protocol.Command.Session_seed request)
      in
      Session_seed_command.dispatch
        receipts
        ~principal:(Connection_context.principal context)
        ~request
        ~authorize:(fun () -> seed_authority t ~actor context request)
        ~checkpoint
      |> Result.map ~f:(fun result -> Agent_protocol.Method_result.Session_seed result)
  in
  try run () with
  | Denial.Revoked ->
    Error
      (error
         Interrupted
         "seed authority changed after receipt admission; outcome is unknown")
;;

let execute t ~on_release ~actor ~agent_actor context ~inference_budget command =
  match command with
  | Agent_protocol.Command.Session_seed request -> handle_seed t ~actor context request
  | Agent_protocol.Command.Prompt_dependencies_status -> dependency_status t
  | Prompt_dependencies_update request -> dependency_update t ~actor context request
  | Agent_protocol.Command.Command_receipt request ->
    handle_command_receipt t ~actor context request
  | Session_delete request ->
    handle_lifecycle t context command (Session_lifecycle_service.Request.Delete request)
  | Session_retained_delete request ->
    let open Result.Let_syntax in
    let%bind reauthorize = retained_authorization t ~actor context request in
    handle_lifecycle
      t
      context
      ~reauthorize
      command
      (Session_lifecycle_service.Request.Retained_delete request)
  | Session_restore request ->
    handle_lifecycle t context command (Session_lifecycle_service.Request.Restore request)
  | Session_resume request ->
    handle_lifecycle t context command (Session_lifecycle_service.Request.Resume request)
  | Session_run_start request ->
    (match idempotency command with
     | None ->
       Error (error Invalid_request "run admission requires a protected request key")
     | Some identity ->
       with_idempotency_owner
         t
         context
         command
         identity
         ~admit:(fun claim ->
           claim (fun command_audit ->
             handle_run_start t ~actor context command_audit request))
         ~complete:(fun ~key ~digest outcome ->
           match outcome with
           | Agent_session.Run_admission_outcome.Admitted _ | Rejected _ ->
             store_outcome t key digest (run_start_result outcome)
           | Uncertain failure -> Error failure))
  | _ ->
    (match idempotency command with
     | None ->
       handle_authorized
         t
         ~on_release
         ~actor
         ~agent_actor
         ~context
         ~command_audit:None
         ~inference_budget
         command
     | Some identity ->
       handle_idempotent t context command identity ~admit:(fun claim ->
         match command with
         | Session_detach request -> admit_session_detach t context request claim
         | _ ->
           let open Result.Let_syntax in
           let%bind prepared_writer =
             match prepared_writer_attachment command with
             | None -> Ok None
             | Some (session_id, attachment_id) ->
               with_writer t context ~session_id ~attachment_id (fun entry ->
                 Ok (Some (Prepared_writer.create entry ~session_id ~attachment_id)))
           in
           claim (fun command_audit ->
             handle_authorized
               t
               ~on_release
               ?prepared_writer
               ~actor
               ~agent_actor
               ~context
               ~command_audit
               ~inference_budget
               command)))
;;

let project_result t context command result =
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let principal = Connection_context.principal context in
  match command, result with
  | P.Command.Session_get request, P.Method_result.Session_get snapshot ->
    (match subscribed_history_request request with
     | None -> Principal_projection.result principal result
     | Some page ->
       let%bind () = authorize_subscribed_history context request.session_id page in
       let%map projected =
         Subscribed_history_response.page t.pagination principal page snapshot
       in
       P.Public.Result.Session_get projected)
  | Session_attach { history_budget = Some _; _ }, Session_attach attached
  | Session_attach_observed _, Session_attach_observed attached ->
    let%bind () =
      require_connection_attachment
        context
        ~session_id:attached.attachment.session_id
        ~attachment_id:attached.attachment.id
    in
    let%bind _ = bounded_history_cap context in
    Principal_projection.result principal result
  | _ -> Principal_projection.result principal result
;;

let handle t ?actor ?(on_release = ignore) ~context ~inference_budget command =
  let open Result.Let_syntax in
  let agent_actor = Option.first_some actor (Connection_context.original_actor context) in
  let%bind actor = Connection_context.request_actor context actor in
  let%bind () =
    Authorization.authorize
      ~installed_authoring:(Option.is_some t.authoring)
      (Connection_context.principal context)
      command
  in
  if
    (not (Connection_context.initialized context))
    && not
         (String.equal (Agent_protocol.Command.method_name command) "protocol.initialize")
  then Error (error Incompatible_protocol "connection must initialize first")
  else (
    let%bind () =
      authorize_organization_mutation t (Connection_context.principal context) command
    in
    let%bind () =
      match command with
      | Agent_protocol.Command.Session_update_organization _
      | Session_edit_history _
      | Session_continue_history _
      | Session_cancel_pending_input _
      | Session_replace_pending_input _ -> authorize_mutation t context command
      | Session_upgrade_prompt request when request.require_current_catalog ->
        let%bind () = authorize_mutation t context command in
        current_catalog_upgrade context |> Result.map ~f:ignore
      | Prompt_dependencies_status | Prompt_dependencies_update _ ->
        dependency_authority actor
      | Session_run_start request ->
        if not (Operator_authorization.is_current actor)
        then Error (error Permission_denied "run authority expired or was revoked")
        else
          with_attached_writer
            t
            context
            ~session_id:request.session_id
            ~attachment_id:request.attachment_id
            (fun entry ->
               let%bind state = Agent_session.Session_actor.state entry.actor in
               if state_visible_to (Operator_authorization.principal actor) state
               then Ok ()
               else Error (error Permission_denied "run session is no longer visible"))
      | Job_cancel request ->
        read_visible_state t context request.session_id |> Result.map ~f:(fun _ -> ())
      | Session_attach_observed request -> authorize_observed_attach t context request
      | Schedule_cancel request ->
        read_visible_state t context request.session_id |> Result.map ~f:(fun _ -> ())
      | Permission_respond request ->
        read_visible_state t context request.session_id |> Result.map ~f:(fun _ -> ())
      | _ -> Ok ()
    in
    let release = ref None in
    let register check = release := Some check in
    let outcome =
      Result.bind
        (execute
           t
           ~on_release:register
           ~actor
           ~agent_actor
           context
           ~inference_budget
           command)
        ~f:(project_result t context command)
    in
    let outcome =
      match command with
      | Agent_protocol.Command.Session_inference_summary _
      | Session_inference_observations _ ->
        Result.bind outcome ~f:(fun result ->
          Inference_query_budget.validate_result inference_budget result
          |> Result.map ~f:(fun () -> result))
      | _ -> outcome
    in
    let operator =
      match command with
      | Recovery_enable _
      | Recovery_windows _
      | Recovery_history _
      | Recovery_range _
      | Recovery_asset_read _
      | Recovery_context_facts _
      | Recovery_status _
      | Recovery_rollover _
      | Recovery_checkpoint_rollover _
      | Recovery_followup _
      | Recovery_owned_notes _
      | Recovery_note_delivery _
      | Recovery_note_shares _ -> Some "context recovery"
      | Goal_query _ | Goal_control _ -> Some "Goal"
      | Recurrence_query _ | Recurrence_control _ -> Some "Recurrence"
      | Session_run_fresh_query _ | Session_run_fresh_start _ -> Some "fresh Run"
      | _ -> None
    in
    let audited =
      match command with
      | Recovery_note_shared_read _ -> Ok ()
      | _ -> audit_outcome t context command outcome |> Result.map ~f:ignore
    in
    let module Recurrence = Agent_protocol.Recurrence_control in
    let recurrence_acknowledgement =
      match command with
      | Recurrence_control _ ->
        Some
          (Connection_context.feature_selected
             context
             Recurrence.Features.acknowledgement)
      | _ -> None
    in
    let unavailable_outcome failure =
      match recurrence_acknowledgement with
      | Some true -> Recurrence.Acknowledgement.unavailable failure
      | None | Some false -> failure
    in
    let visible_error (failure : Agent_protocol.Error.t) =
      match recurrence_acknowledgement with
      | Some false when Recurrence.Acknowledgement.is_unavailable failure ->
        { failure with data = `Null }
      | None | Some _ -> failure
    in
    match audited, outcome, operator with
    | Ok _, Ok _, Some name when not (Operator_authorization.is_current actor) ->
      (* Audit publication can yield after the original snapshot/receipt check. *)
      Error
        (unavailable_outcome
           (error Permission_denied (name ^ " authority expired or was revoked")))
    | Ok _, Ok _, Some _ ->
      (match command, t.recurrence_operator with
       | ( ( Recovery_enable _
           | Recovery_windows _
           | Recovery_history _
           | Recovery_range _
           | Recovery_asset_read _
           | Recovery_context_facts _
           | Recovery_status _
           | Recovery_rollover _
           | Recovery_checkpoint_rollover _
           | Recovery_followup _
           | Recovery_owned_notes _
           | Recovery_note_delivery _
           | Recovery_note_shares _
           | Session_run_fresh_query _
           | Session_run_fresh_start _ )
         , _ ) ->
         let%bind check =
           Result.of_option
             !release
             ~error:(error Permission_denied "missing operator response authority")
         in
         let%bind () = check () in
         on_release check;
         outcome
       | Recurrence_control request, Some operator ->
         let check () =
           operator.check_disclosure ~actor ~context request
           |> Result.map_error ~f:visible_error
         in
         let%bind () = check () in
         on_release check;
         outcome
       | _ -> outcome)
    | Ok _, Ok _, None ->
      (match command, !release with
       | Recovery_note_shared_read _, release ->
         let%bind check =
           Result.of_option
             release
             ~error:(Agent_protocol.Recovery_note_shared_read.unavailable ())
         in
         let%bind () = check () in
         on_release check;
         outcome
       | Session_configuration_options _, Some check ->
         let%bind () = check () in
         on_release check;
         outcome
       | Session_get request, Some check
         when Option.is_some (subscribed_history_request request) ->
         let%bind () = check () in
         on_release check;
         outcome
       | _ -> outcome)
    | Ok _, Error failure, _ | Error _, Error failure, _ -> Error (visible_error failure)
    | Error failure, Ok _, Some name ->
      Error
        (unavailable_outcome
           (Agent_protocol.Error.create
              failure.code
              ~message:(name ^ " response audit could not be published")
              ~retryable:failure.retryable
              ()))
    | Error failure, Ok _, None -> Error failure)
;;

let close_connection t context =
  let authoring_outcome =
    try
      Ok
        (match t.authoring with
         | None -> Ok ()
         | Some authoring ->
           Authoring_installation.close_connection_and_wait authoring context)
    with
    | exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ())
  in
  let attachment_failure = ref None in
  let attachments =
    try Connection_context.attachments context with
    | exn ->
      attachment_failure := Some (exn, Stdlib.Printexc.get_raw_backtrace ());
      []
  in
  List.iter attachments ~f:(fun attachment ->
    try
      Option.iter
        (Session_registry.find t.registry attachment.session_id)
        ~f:(fun entry ->
          ignore
            (Agent_session.Session_actor.detach entry.actor attachment.id
             : (unit, Agent_protocol.Error.t) result));
      Connection_context.remove_attachment context attachment.id
    with
    | exn ->
      if Option.is_none !attachment_failure
      then attachment_failure := Some (exn, Stdlib.Printexc.get_raw_backtrace ()));
  match authoring_outcome, !attachment_failure with
  | Error (exn, backtrace), _ -> Stdlib.Printexc.raise_with_backtrace exn backtrace
  | Ok (Error error), _ -> Error error
  | Ok (Ok ()), Some (exn, backtrace) ->
    Stdlib.Printexc.raise_with_backtrace exn backtrace
  | Ok (Ok ()), None -> Ok ()
;;
