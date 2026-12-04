open! Core

type status =
  | Starting
  | Ready
  | Draining
  | Stopped
  | Failed of Agent_protocol.Error.t
[@@deriving sexp]

type startup_mode =
  | Execute
  | On_demand
  | Operator_only
[@@deriving equal, sexp]

module Developer_configuration = Developer_daemon_configuration

type options =
  { startup_mode : startup_mode
  ; root_invocation :
      Chat_response.Script_contract_plan.Program.Role.Moderator_invocation.t
  ; implementation_name : string
  ; implementation_version : string
  ; features : string list
  ; authoring : Authoring_installation.Host_policy.t option
  ; developer : Developer_configuration.t option
  ; extension_host : Agent_protocol.Extension_capabilities.host
  ; protocol_limits : Agent_protocol.Initialize.Limits.t
  ; timing : Agent_protocol.Initialize.Timing.t
  ; factory_limits : Session_factory.limits
  ; seed_recovery_limits : Session_factory.Seed_recovery_limits.t
  ; retained_artifact_limits : Retained_job_artifacts.Limits.t
  ; quota_limits : Agent_session.Quota_manager.limits
  ; reviewer_resolver : Catalog_builder.reviewer_resolver option
  ; policy_evaluator_resolver : Catalog_builder.policy_evaluator_resolver option
  ; interactive_permission_responder :
      Agent_session.Permission_policy.interactive_responder
  ; inference_policy : Session_factory.inference_policy
  ; context_capacity_host : Agent_session.Session_context_capacity.Host.t
  ; qualify_chatml_extensions : bool
  ; session_helpers : Agent_session.Session_management_channel.grant list
  ; independent_lifetime_policy : string option
  ; chatml_runtime_policy : Chat_response.Runtime_semantics.policy
  ; authoring_validation_host : Chat_response.Authoring_validation.host option
  ; content_limits : Chatmd_prompt_content.Limits.t option
  ; script_preparation : Agent_session.Runtime_script_preparation.t option
  ; provider_operator_factory : Provider_operator_port.factory option
  ; oauth_resolver : (string -> Authenticator.bearer_validator option) option
  ; oauth_actor_resolver : (string -> Authenticator.actor_validator option) option
  ; proxy_actor_policy :
      (now:(unit -> Agent_protocol.Timestamp.t)
       -> Authenticator.Request_identity.t
       -> principal:Agent_protocol.Principal.t
       -> (Operator_authorization.t, Agent_protocol.Error.t) result)
        option
  }

(* Concrete progress of this Daemon's existing shutdown sequence. A phase
   advances only after that actual stage succeeds, independently of diagnostics. *)
module Shutdown = struct
  type stage =
    | Signal_recurrence_execution
    | Close_dispatcher
    | Signal_recurrence_automation
    | Signal_start_scheduler
    | Signal_permission_scheduler
    | Signal_schedule_scheduler
    | Close_maintenance
    | Close_config_watcher
    | Join_start_scheduler
    | Close_developer
    | Close_jobs
    | Await_callbacks
    | Close_registry
    | Join_recurrence_automation
    | Close_authoring
    | Close_provider
    | Close_sources
    | Close_store
    | Complete

  type t =
    { mutex : Eio.Mutex.t
    ; mutable stage : stage
    ; mutable registry_report : Disposal_report_data.t option
    ; mutable report : Disposal_report_data.t option
    }

  let create () =
    { mutex = Eio.Mutex.create ()
    ; stage = Signal_recurrence_execution
    ; registry_report = None
    ; report = None
    }
  ;;
end

type t =
  { env : Eio_unix.Stdenv.base
  ; store : Agent_store.Session_store.t
  ; blob_store : Agent_store.Blob_store.t
  ; prompts : Agent_session.Prompt_catalog.t
  ; project_sources : Project_source_host.t
  ; script_preparation : Agent_session.Runtime_script_preparation.t option
  ; workspaces : Agent_session.Workspace_catalog.t
  ; registry : Session_registry.t
  ; handler : Command_handler.t
  ; authoring : Authoring_installation.t option
  ; developer : Developer_host.t option
  ; provider_operator : Provider_operator_port.t option
  ; dispatcher : Dispatcher.t
  ; start_scheduler : Start_scheduler.t
  ; job_scheduler : Job_scheduler.t
  ; permission_scheduler : Permission_scheduler.t
  ; schedule_scheduler : Schedule_scheduler.t
  ; recurrence_execution : Recurrence_execution_host.t option
  ; recurrence_automation : Recurrence_automation_host.t option
  ; maintenance : Maintenance.t
  ; config_watcher : Config_watcher.t
  ; factory : Session_factory.t
  ; selection : Local_selection.t option
  ; start_queue : Agent_session.Start_queue.t
  ; http_authenticator : Authenticator.t option
  ; oauth_bearer_validator : Authenticator.bearer_validator option
  ; oauth_actor_validator : Authenticator.actor_validator option
  ; proxy_actor_policy :
      (now:(unit -> Agent_protocol.Timestamp.t)
       -> Authenticator.Request_identity.t
       -> principal:Agent_protocol.Principal.t
       -> (Operator_authorization.t, Agent_protocol.Error.t) result)
        option
  ; reverse_proxy : Config.Server.reverse_proxy option
  ; anonymous_http_principal : Agent_protocol.Principal.t option
  ; shutdown_grace_seconds : float
  ; status_ref : status ref
  ; shutdown : Shutdown.t
  }

type health_services =
  { health_env : Eio_unix.Stdenv.base
  ; health_store : Agent_store.Session_store.t
  ; health_registry : Session_registry.t
  ; health_start_scheduler : Start_scheduler.t
  ; health_job_scheduler : Job_scheduler.t
  ; health_permission_scheduler : Permission_scheduler.t
  ; health_schedule_scheduler : Schedule_scheduler.t
  ; health_maintenance : Maintenance.t
  ; health_config_watcher : Config_watcher.t
  ; health_status_ref : status ref
  }

let default_protocol_limits : Agent_protocol.Initialize.Limits.t =
  { max_request_bytes = 16 * 1024 * 1024
  ; max_event_bytes = 16 * 1024 * 1024
  ; max_page_size = 1_000
  ; max_attachments_per_connection = 64
  }
;;

let default_options =
  { startup_mode = Execute
  ; root_invocation = Ui
  ; interactive_permission_responder = Use_writable_attachment
  ; implementation_name = "ochat-agent-server"
  ; implementation_version = "dev"
  ; extension_host = Daemon
  ; authoring =
      Some
        (Authoring_installation.Host_policy.basic_supplied
           ~initialize_limits:default_protocol_limits
         |> Result.map_error ~f:(fun failure -> failure.Agent_protocol.Error.message)
         |> Result.ok_or_failwith)
  ; developer = None
  ; features =
      [ "sessions.seed"
      ; "attachments.multi_client"
      ; "events.durable"
      ; "events.recoverable"
      ; "permissions.configurable"
      ; "sessions.durable"
      ; "workspaces.configured"
      ]
      @ Agent_protocol.Extension_capabilities.known_features
      @ Agent_protocol.Inference_query.Features.all
  ; protocol_limits = default_protocol_limits
  ; timing =
      { heartbeat_interval_ms = 15_000
      ; owner_lease_duration_ms = 60_000
      ; owner_renew_after_ms = 30_000
      ; disconnect_grace_default_ms = 10_000
      }
  ; factory_limits =
      { max_journal_payload = 16 * 1024 * 1024
      ; max_segment_bytes = Int64.of_int (64 * 1024 * 1024)
      ; max_segment_frames = 10_000
      ; commit_queue_capacity = 1_024
      ; mailbox_capacity = 1_024
      ; snapshot_payload_limit = 64 * 1024 * 1024
      ; snapshot_every_events = 100
      ; snapshot_every_ms = 5_000
      ; moderator_reservation_size = 4_096
      ; history_block_size = 256
      ; owner_lease_duration_ms = 60_000
      ; event_replay_capacity = 100_000
      ; max_attachments_per_session = 1_024
      ; subscriber_queue_capacity = 512
      ; job_result_inline_bytes = 64 * 1024
      ; job_result_max_bytes = 9 * 1024 * 1024
      ; job_result_recovery_max_count = 4096
      ; delegation_recovery_max_count = 4096
      ; delegation_max_depth = 32
      ; managed_submission_max_count = Some 4096
      ; managed_stop_max_count = Some 4096
      ; managed_message_max_bytes = Some (256 * 1024)
      ; managed_output_page_max_bytes = 256 * 1024
      ; delegation_recovery_max_bytes = 67108864
      ; delegation_artifact_max_entries = 65536
      ; delegation_artifact_max_bytes = 67108864
      ; job_result_recovery_max_bytes = 64 * 1024 * 1024
      ; subscriptions = Agent_session.Staged_subscriptions.default_limits
      ; schedules = Agent_session.Staged_schedules.default_limits
      ; notifications = Agent_session.Staged_notifications.default_limits
      ; ingress = Agent_session.Staged_ingress.default_limits
      ; job_result_collection =
          { max_intents = 4096
          ; max_entries = 65_536
          ; max_bytes = 256 * 1024 * 1024
          ; max_file_bytes = 64 * 1024 * 1024
          ; max_work = 2_000_000
          }
      }
  ; seed_recovery_limits = Session_factory.Seed_recovery_limits.default
  ; retained_artifact_limits =
      Retained_job_artifacts.Limits.create
        ~max_sessions:4096
        ~max_archives:4096
        ~max_jobs:65536
        ~max_work_steps:10_000_000
      |> Result.map_error ~f:(fun error -> error.Agent_protocol.Error.message)
      |> Result.ok_or_failwith
  ; quota_limits =
      { global_running_sessions = 256
      ; per_principal_running_sessions = 64
      ; runtime_construction = 8
      }
  ; reviewer_resolver = None
  ; policy_evaluator_resolver = None
  ; context_capacity_host = Agent_session.Session_context_capacity.Host.off
  ; inference_policy =
      { capture_inference_target =
          (fun ~prompt_revision_id:_ ~config:_ ->
            Error Inference_runtime.Preparation_error.Target_unavailable)
      ; capture_developer_default_target =
          (fun () -> Error Inference_runtime.Preparation_error.Target_unavailable)
      ; select_inference_profile =
          (fun ~current:_ ~profile:_ ->
            Error Inference_runtime.Preparation_error.Target_unavailable)
      ; recapture_inference_target =
          (fun ~current:_ ~prompt_revision_id:_ ~config:_ ->
            Error Inference_runtime.Preparation_error.Target_unavailable)
      ; migrate_inference_target = None
      ; migrate_model_job_target = None
      ; approve_inference_target_change =
          (fun ~current:_ ~proposed:_ ->
            Error Inference_runtime.Preparation_error.Target_unavailable)
      ; resolve_inference_context =
          (fun _ -> Error Inference_runtime.Preparation_error.Target_unavailable)
      ; runtime_inference_ports =
          (fun _ -> Error Inference_runtime.Preparation_error.Target_unavailable)
      }
  ; qualify_chatml_extensions = true
  ; session_helpers = []
  ; independent_lifetime_policy = None
  ; chatml_runtime_policy = Chat_response.Runtime_semantics.default_policy
  ; authoring_validation_host = None
  ; content_limits =
      Some
        (Chatmd_prompt_content.Limits.create
           ~max_occurrences:1024
           ~max_parser_inputs:512
           ~max_input_bytes:(8 * 1024 * 1024)
           ~max_output_bytes:(8 * 1024 * 1024)
           ~max_work_steps:10_000_000
           ~max_nodes:1_000_000
           ~max_depth:128
           ~max_payloads:256
           ~max_payload_bytes:(8 * 1024 * 1024)
           ~document:Document_schema.Limits.default
         |> Or_error.ok_exn)
  ; script_preparation =
      Some
        (Agent_session.Runtime_script_preparation.create
           ~compilation:Chatml_compilation.default_limits
           ~planning:
             (Chat_response.Script_contract_plan.Limits.create
                ~max_programs:(262144 / 100)
                ~max_metadata_bytes:(8 * 1024 * 1024)
                ~max_work_steps:10_000_000
              |> Or_error.ok_exn)
           ~restoration:
             (Chatml_prompt_programs.Limits.create
                ~max_programs:(262144 / 100)
                ~max_parser_inputs:512
                ~max_logical_sources:(262144 / 100)
                ~max_total_input_bytes:(8 * 1024 * 1024)
                ~project_work_steps:10_000_000
                ~document:Document_schema.Limits.default
              |> Or_error.ok_exn)
           ~max_custody_work_steps:10_000_000
         |> Or_error.ok_exn)
  ; provider_operator_factory = None
  ; oauth_resolver = None
  ; oauth_actor_resolver = None
  ; proxy_actor_policy = None
  }
;;

let status t = !(t.status_ref)
let dispatcher t = t.dispatcher
let registry t = t.registry
let store t = t.store

module For_testing = struct
  let job_scheduler_wait_deadline t =
    Job_scheduler.For_testing.loop_wait_deadline t.job_scheduler
  ;;

  let schedule_scheduler_wait_deadline t =
    Schedule_scheduler.For_testing.loop_wait_deadline t.schedule_scheduler
  ;;

  let await_schedule_scheduler_idle t = Schedule_scheduler.await_idle t.schedule_scheduler
end

let factory t = t.factory
let recurrence_execution_host t = t.recurrence_execution
let blob_store t = t.blob_store
let prompts t = t.prompts
let workspaces t = t.workspaces

let timestamp env =
  Eio.Time.now (Eio.Stdenv.clock env)
  |> Time_ns.Span.of_sec
  |> Time_ns.of_span_since_epoch
  |> Agent_protocol.Timestamp.of_time_ns
;;

let unauthenticated message =
  Agent_protocol.Error.create Unauthenticated ~message ~retryable:false ()
;;

let validate_oauth validate ~now ~token =
  try validate ~now ~token with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | _ -> Error (unauthenticated "bearer token is invalid")
;;

let authenticate_with_validators t token =
  let now = timestamp t.env in
  let static () =
    Option.map t.http_authenticator ~f:(fun authenticator ->
      Authenticator.authenticate_bearer authenticator ~now ~token)
  in
  let oauth () =
    Option.map t.oauth_bearer_validator ~f:(fun validate ->
      validate_oauth validate ~now ~token)
  in
  match static (), oauth () with
  | Some (Ok principal), _ | _, Some (Ok principal) -> Ok principal
  | Some (Error _), Some (Error _) | Some (Error _), None | None, Some (Error _) ->
    Error (unauthenticated "bearer token is invalid")
  | None, None -> Error (unauthenticated "bearer authentication is unavailable")
;;

let authenticate_proxy t identity =
  match t.reverse_proxy with
  | None -> Ok None
  | Some proxy ->
    Authenticator.authenticate_reverse_proxy
      ~trusted_addresses:proxy.trusted_addresses
      ~principal_header:proxy.principal_header
      ~scopes_header:proxy.scopes_header
      identity
;;

let authenticate_http t identity token =
  let open Result.Let_syntax in
  let%bind proxy_principal = authenticate_proxy t identity in
  match proxy_principal, token, t.anonymous_http_principal with
  | Some principal, _, _ -> Ok principal
  | None, Some token, _ -> authenticate_with_validators t token
  | None, None, Some principal -> Ok principal
  | None, None, None -> Error (unauthenticated "HTTP authentication is required")
;;

let authenticate_http_actor t identity token =
  let open Result.Let_syntax in
  let now () = timestamp t.env in
  let principal_only principal =
    Operator_authorization.guarded ~principal ~is_current:(fun () -> false)
  in
  let%bind proxy = authenticate_proxy t identity in
  match proxy, token, t.anonymous_http_principal with
  | Some principal, _, _ ->
    (match t.proxy_actor_policy with
     | None -> Ok (principal_only principal)
     | Some policy ->
       let%bind actor = policy ~now identity ~principal in
       let actual = Operator_authorization.principal actor in
       if
         Agent_protocol.Id.Principal.equal actual.id principal.id
         && String.equal actual.authentication_kind principal.authentication_kind
         && Agent_protocol.Scope.Set.equal actual.scopes principal.scopes
         && List.equal
              (fun (left_name, left_value) (right_name, right_value) ->
                 String.equal left_name right_name && String.equal left_value right_value)
              actual.attributes
              principal.attributes
       then Ok actor
       else
         Error
           (unauthenticated "proxy authorization policy changed authenticated authority"))
  | None, Some token, _ ->
    let static =
      Option.map t.http_authenticator ~f:(fun authenticator ->
        Authenticator.authenticate_bearer_actor authenticator ~now ~token)
    in
    (match static with
     | Some (Ok actor) -> Ok actor
     | Some (Error _) | None ->
       (match t.oauth_actor_validator with
        | Some validate -> validate ~now ~token
        | None -> authenticate_with_validators t token |> Result.map ~f:principal_only))
  | None, None, Some principal -> Ok (principal_only principal)
  | None, None, None -> Error (unauthenticated "HTTP authentication is required")
;;

let authenticate_http_bearer t token =
  let identity =
    Authenticator.Request_identity.
      { client_address = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0); headers = [] }
  in
  authenticate_http t identity token
;;

let protocol_of_store = Agent_store.Store_error.to_protocol_error

let all_scopes =
  Agent_protocol.Scope.Set.of_list
    [ List_prompts
    ; List_workspaces
    ; Create_sessions
    ; View_session_transcript
    ; View_organization
    ; Manage_organization
    ; Send_messages
    ; Own_sessions
    ; Answer_approvals
    ; View_security_state
    ; Manage_grants
    ; Read_audit
    ; Stop_sessions
    ; Delete_sessions
    ; Administer_configuration
    ; Diagnostics
    ; Submit_ingress
    ]
;;

let anonymous_http_principal (server : Config.Server.t) =
  if server.http.enabled && not server.http.require_auth
  then
    Agent_protocol.Principal.create
      ~id:(Agent_protocol.Id.Principal.create ())
      ~authentication_kind:"http.development_anonymous"
      ~scopes:all_scopes
      ~attributes:[]
    |> Result.map ~f:Option.some
  else Ok None
;;

let http_authenticator ~env (server : Config.Server.t) =
  match server.http.enabled, server.http.require_auth, server.http.static_tokens_file with
  | true, true, Some path ->
    Authenticator.load_static_file ~env ~path |> Result.map ~f:Option.some
  | false, _, _ | true, false, _ | true, true, None -> Ok None
;;

let oauth_bearer_validator options (server : Config.Server.t) =
  match server.http.enabled, server.http.require_auth, server.http.oauth_validator with
  | true, true, Some id ->
    (match Option.bind options.oauth_resolver ~f:(fun resolve -> resolve id) with
     | Some validate -> Some validate
     | None ->
       Option.map
         (Option.bind options.oauth_actor_resolver ~f:(fun resolve -> resolve id))
         ~f:(fun validate ~now ~token ->
           validate ~now:(fun () -> now) ~token
           |> Result.map ~f:Operator_authorization.principal))
    |> Result.of_option
         ~error:(unauthenticated ("HTTP OAuth validator is unavailable: " ^ id))
    |> Result.map ~f:Option.some
  | false, _, _ | true, false, _ | true, true, None -> Ok None
;;

let durability config =
  match config.Config.Server.durability.journal_flush with
  | Each | Interval -> Agent_store.Journal_segment.Flush
  | Unsafe_buffered -> Buffered
;;

let open_store ~sw ~env config ~process_start_identity ~existing_only =
  let root = config.Config.Server.data_dir in
  let schema = Eio.Path.(Eio.Stdenv.fs env / root / "schema.sexp") in
  let lock_nonce =
    Agent_protocol.Id.Transaction.create () |> Agent_protocol.Id.Transaction.to_string
  in
  match Eio.Path.kind ~follow:false schema with
  | `Regular_file ->
    Agent_store.Session_store.open_existing
      ~env
      ~sw
      ~root
      ~process_start_identity
      ~lock_nonce
    |> Result.map ~f:(fun store -> store, Prompt_catalog_host.Store_origin.Existing)
  | `Not_found when existing_only ->
    Error
      (Agent_store.Store_error.Corrupt "The retained reader requires an existing store")
  | `Not_found ->
    let root_path = Eio.Path.(Eio.Stdenv.fs env / root) in
    let admissible =
      match Eio.Path.kind ~follow:false root_path with
      | `Not_found -> true
      | `Directory -> List.is_empty (Eio.Path.read_dir root_path)
      | _ -> false
    in
    if not admissible
    then
      Error
        (Agent_store.Store_error.Corrupt
           "unrecognized existing host root; preserve bytes and use explicit supported \
            conversion")
    else
      Agent_store.Session_store.create
        ~env
        ~sw
        ~root
        ~server_id:(Agent_protocol.Id.Server.create ())
        ~process_start_identity
        ~lock_nonce
      |> Result.map ~f:(fun store -> store, Prompt_catalog_host.Store_origin.Created)
  | _ -> Error (Agent_store.Store_error.Corrupt "host root schema is not a regular file")
;;

let project_error error =
  Agent_store.Store_error.Corrupt (Prompt_catalog_host.Error.message error)
;;

let install_initial_catalog host prepared ~required_catalog_prompts =
  let installed = ref false in
  let cleanup () =
    Eio.Cancel.protect (fun () ->
      if !installed
      then Prompt_catalog_host.retire prepared
      else
        ignore
          (Prompt_catalog_host.discard prepared : Prompt_catalog_publication.certainty))
  in
  match
    let open Result.Let_syntax in
    let%bind () =
      Prompt_catalog_host.Prepared.require_ready prepared required_catalog_prompts
    in
    let%bind () =
      Prompt_catalog_host.publish prepared
      |> Result.map_error ~f:(fun error -> protocol_of_store (project_error error))
    in
    let%bind () =
      Eio.Cancel.protect (fun () ->
        match Prompt_catalog_host.commit prepared with
        | Ok () ->
          installed := true;
          Ok ()
        | Error error ->
          Error
            (protocol_of_store
               (project_error (Prompt_catalog_host.Error.Publication error))))
    in
    Ok host
  with
  | result ->
    cleanup ();
    result
  | exception exn ->
    let trace = Stdlib.Printexc.get_raw_backtrace () in
    (try cleanup () with
     | _ -> ());
    Exn.raise_with_original_backtrace exn trace
;;

let build_catalog
      ~sw
      ~env
      ~content_limits
      ~root_invocation
      ~origin
      ~required_catalog_prompts
      ~publish_catalog
      store
      config
      reviewer_resolver
      policy_evaluator_resolver
  =
  let open Result.Let_syntax in
  let%bind built =
    Catalog_builder.build
      ~root_invocation
      ?reviewer_resolver
      ?policy_evaluator_resolver
      config
    |> Result.map_error ~f:protocol_of_store
  in
  let%bind sources =
    Project_source_host.open_owned
      (Option.value
         config.Config.server.project_sources
         ~default:Project_source_configuration.local_only)
      ~sw
      ~fs:(Eio.Stdenv.fs env)
      ~data_root:(Agent_store.Session_store.data_root store)
      ~clock:(Eio.Stdenv.mono_clock env)
      ~checkpoint:Eio.Fiber.check
      ()
    |> Result.map_error ~f:(fun error ->
      protocol_of_store (project_error (Prompt_catalog_host.Error.Sources error)))
  in
  let%bind host =
    Prompt_catalog_host.create
      ~sw
      ~env
      ~store
      ~origin
      ~existing_only:(not publish_catalog)
      ~sources
      ~content_limits
      ~checkpoint:Eio.Fiber.check
    |> Result.map_error ~f:(fun error -> protocol_of_store (project_error error))
  in
  if not publish_catalog
  then Ok (built, host, sources)
  else (
    let%bind prepared =
      Prompt_catalog_host.prepare
        host
        ~retain_document_originals:built.retain_document_originals
        ~mode:Build
        ~created_at:(timestamp env)
        ~checkpoint:Eio.Fiber.check
        built.prompts
      |> Result.map_error ~f:(fun error -> protocol_of_store (project_error error))
    in
    let%map host = install_initial_catalog host prepared ~required_catalog_prompts in
    built, host, sources)
;;

let implementation options =
  Agent_protocol.Initialize.Implementation.create
    ~name:options.implementation_name
    ~version:options.implementation_version
;;

(* Discovery describes installed host services, never a session's tool grants.
   Transient embedded sessions retain the in-process workflow services but cannot
   create persisted children. Feature strings alone cannot enable a service. *)
let extension_capabilities options config =
  let available_features =
    match options.qualify_chatml_extensions, options.extension_host with
    | false, _ | true, Direct -> []
    | true, (Daemon | Embedded_durable) ->
      Agent_protocol.Extension_capabilities.known_features
    | true, Embedded_transient ->
      List.filter Agent_protocol.Extension_capabilities.known_features ~f:(fun name ->
        not (String.equal name "agent.delegation.v1"))
  in
  Agent_protocol.Extension_capabilities.create
    ~host:options.extension_host
    ~journal_flush:
      (match durability config.Config.server with
       | Flush -> Synced
       | Buffered -> Buffered)
    ~available_features
  |> function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : Agent_protocol.Error.t)]
;;

let enabled_features options capabilities requested =
  let selected =
    List.filter options.features ~f:(fun feature ->
      List.mem requested feature ~equal:String.equal)
    |> Agent_protocol.Extension_capabilities.filter_available capabilities
  in
  if List.mem selected Agent_protocol.Developer_common.Features.run ~equal:String.equal
  then selected
  else
    List.filter selected ~f:(fun feature ->
      not (String.equal feature Agent_protocol.Developer_common.Features.events))
;;

let with_installed_developer_features options endpoint =
  let module Features = Agent_protocol.Developer_common.Features in
  let configured =
    List.filter options.features ~f:(fun feature ->
      not
        (List.mem
           [ Features.run
           ; Features.approvals
           ; Features.events
           ; Agent_protocol.Developer_trace_wire.Features.trace
           ]
           feature
           ~equal:String.equal))
  in
  { options with
    features =
      configured
      @ Option.value_map endpoint ~default:[] ~f:Developer_endpoint.available_features
  }
;;

let initialize
      env
      options
      ~event_replay_capacity
      ~capabilities
      implementation
      store
      status_ref
      ~principal
      request
  =
  let open Result.Let_syntax in
  let%bind selected_version =
    Agent_protocol.Version.negotiate
      ~client_min:request.Agent_protocol.Initialize.Request.protocol_min
      ~client_max:request.protocol_max
      ~supported:[ Agent_protocol.Version.current ]
  in
  if Poly.equal !status_ref Draining || Poly.equal !status_ref Stopped
  then
    Error
      (Agent_protocol.Error.create
         Server_shutting_down
         ~message:"server is not accepting new connections"
         ~retryable:true
         ())
  else (
    let principal =
      match
        Agent_protocol.Version.compare
          selected_version
          Agent_protocol.Version.ingress_minimum
        < 0
      with
      | false -> principal
      | true ->
        { principal with
          Agent_protocol.Principal.scopes =
            Set.remove principal.Agent_protocol.Principal.scopes Submit_ingress
        }
    in
    Agent_protocol.Initialize.Response.create
      ~protocol_name:"ochat.agent"
      ~selected_version
      ~implementation
      ~server_id:(Agent_store.Session_store.server_id store)
      ~enabled_features:(enabled_features options capabilities request.features)
      ~extensions:(Some capabilities)
      ~principal
      ~limits:options.protocol_limits
      ~event_retention:
        { minimum_age_ms = 0
        ; maximum_events = event_replay_capacity
        ; oldest_replayable_sequence = None
        }
      ~timing:options.timing
      ~server_time:(timestamp env))
;;

let ready = function
  | Ready -> true
  | Starting | Draining | Stopped | Failed _ -> false
;;

let draining = function
  | Draining | Stopped -> true
  | Starting | Ready | Failed _ -> false
;;

let ping env status_ref request =
  Agent_protocol.Ping.Response.
    { payload = request.Agent_protocol.Ping.Request.payload
    ; server_time = timestamp env
    ; ready = ready !status_ref
    ; draining = draining !status_ref
    }
;;

let transports (config : Config.t) =
  let values = [ "unix_socket" ] in
  if config.server.http.enabled then values @ [ "http" ] else values
;;

let server_info (options : options) implementation (config : Config.t) store =
  Agent_protocol.Method_result.Server_info.
    { server_id = Agent_store.Session_store.server_id store
    ; implementation
    ; protocol_version = Agent_protocol.Version.current
    ; features =
        Agent_protocol.Extension_capabilities.filter_available
          (extension_capabilities options config)
          options.features
    ; transports = transports config
    ; limits = options.protocol_limits
    ; unsafe_development_auth =
        config.server.http.enabled && not config.server.http.require_auth
    }
;;

let health_status = function
  | Ready -> Agent_protocol.Health.Healthy
  | Starting | Draining -> Degraded
  | Stopped | Failed _ -> Unhealthy
;;

let component ?message name status =
  Agent_protocol.Health.Component.{ name; status; message }
;;

let daemon_component status_ref =
  let message =
    match !status_ref with
    | Failed error -> Some error.Agent_protocol.Error.message
    | Starting -> Some "startup is still in progress"
    | Draining -> Some "shutdown is in progress"
    | Ready | Stopped -> None
  in
  component ?message "daemon" (health_status !status_ref)
;;

let store_component store =
  match Agent_store.Session_store.check_writable store with
  | Ok () -> component ~message:"data root is writable" "storage" Healthy
  | Error _ -> component ~message:"data root write probe failed" "storage" Unhealthy
;;

let registry_component registry =
  let stats = Session_registry.stats registry in
  component
    ~message:(sprintf "%d loaded, %d indexed sessions" stats.loaded stats.indexed)
    "session_registry"
    Healthy
;;

let scheduler_component name running message =
  if running
  then component ~message name Healthy
  else component ~message:"scheduler is stopped" name Unhealthy
;;

let maintenance_component maintenance =
  let status = Maintenance.status maintenance in
  match status.running, status.last_error, status.last_stats with
  | false, _, _ ->
    component ~message:"maintenance service is stopped" "maintenance" Unhealthy
  | true, Some _, _ ->
    component ~message:"last maintenance cycle failed" "maintenance" Degraded
  | true, None, Some stats ->
    component
      ~message:
        (sprintf
           "last cycle pruned %d idempotency records and %d temporary blobs"
           stats.expired_idempotency_records
           stats.expired_temporary_blobs)
      "maintenance"
      Healthy
  | true, None, None ->
    component ~message:"awaiting first maintenance cycle" "maintenance" Healthy
;;

let config_component config_watcher =
  match Config_watcher.status config_watcher with
  | (Closed | Uncertain), _ ->
    component
      ~message:"configuration watcher is closed or publication is uncertain"
      "configuration"
      Unhealthy
  | (Available | Busy), Some diagnostics ->
    component
      ~message:
        (sprintf "last reload failed with %d diagnostics" (List.length diagnostics))
      "configuration"
      Degraded
  | (Available | Busy), None ->
    component ~message:"configuration watcher is running" "configuration" Healthy
;;

let health_components t =
  [ daemon_component t.health_status_ref
  ; store_component t.health_store
  ; registry_component t.health_registry
  ; scheduler_component
      "start_scheduler"
      (Start_scheduler.is_running t.health_start_scheduler)
      "start scheduler is running"
  ; scheduler_component
      "job_scheduler"
      (Job_scheduler.is_running t.health_job_scheduler)
      (sprintf "%d jobs running" (Job_scheduler.running_count t.health_job_scheduler))
  ; scheduler_component
      "schedule_scheduler"
      (Schedule_scheduler.is_running t.health_schedule_scheduler)
      "schedule scheduler is running"
  ; scheduler_component
      "permission_scheduler"
      (Permission_scheduler.is_running t.health_permission_scheduler)
      "permission scheduler is running"
  ; maintenance_component t.health_maintenance
  ; config_component t.health_config_watcher
  ]
;;

let aggregate_health current components =
  if
    List.exists components ~f:(fun value ->
      Agent_protocol.Health.equal_status
        value.Agent_protocol.Health.Component.status
        Unhealthy)
  then Agent_protocol.Health.Unhealthy
  else if
    Agent_protocol.Health.equal_status (health_status current) Degraded
    || List.exists components ~f:(fun value ->
      Agent_protocol.Health.equal_status
        value.Agent_protocol.Health.Component.status
        Degraded)
  then Degraded
  else Healthy
;;

let server_health t request =
  let current = !(t.health_status_ref) in
  let components = health_components t in
  Agent_protocol.Health.Response.
    { status = aggregate_health current components
    ; ready = ready current
    ; draining = draining current
    ; checked_at = timestamp t.health_env
    ; components =
        (if request.Agent_protocol.Health.Request.include_details then components else [])
    }
;;

let recurrence_zone_status t =
  match t.recurrence_automation with
  | None -> Recurrence_automation_host.Zone_status.Not_configured
  | Some host -> Recurrence_automation_host.zone_status host
;;

let health t ~include_details =
  let services =
    { health_env = t.env
    ; health_store = t.store
    ; health_registry = t.registry
    ; health_start_scheduler = t.start_scheduler
    ; health_job_scheduler = t.job_scheduler
    ; health_permission_scheduler = t.permission_scheduler
    ; health_schedule_scheduler = t.schedule_scheduler
    ; health_maintenance = t.maintenance
    ; health_config_watcher = t.config_watcher
    ; health_status_ref = t.status_ref
    }
  in
  server_health services Agent_protocol.Health.Request.{ include_details }
;;

let reload_diagnostic config code message remediation =
  Config.Diagnostic.
    { code
    ; config_path = "$"
    ; source_file = config.Config.source_file
    ; message
    ; remediation
    }
;;

let config_build_diagnostic config error =
  reload_diagnostic
    config
    "config.catalog_build"
    (Sexp.to_string_hum ([%sexp_of: Agent_store.Store_error.t] error))
    "Correct the catalog definitions and reload the configuration."
;;

let config_watcher
      ~enabled
      ~sw
      ~env
      ~config
      ~project_catalog
      ~factory
      ~audit_store
      ~reviewer_resolver
      ~policy_evaluator_resolver
      ~root_invocation
  =
  let prompt_candidate = ref None in
  let factory_candidate = ref None in
  let failure candidate error =
    Config_watcher.Failure.Rejected [ config_build_diagnostic candidate error ]
  in
  let prepare operation diff candidate ~checkpoint =
    if diff.Config_diff.server_changed
    then
      Error
        (Config_watcher.Failure.Rejected
           [ reload_diagnostic
               candidate
               "config.restart_required"
               "server listener, storage, durability, retention, or source configuration \
                changes require restart"
               "Restart the daemon with the new server configuration."
           ])
    else
      let open Result.Let_syntax in
      let%bind built =
        Catalog_builder.build
          ~root_invocation
          ?reviewer_resolver
          ?policy_evaluator_resolver
          candidate
        |> Result.map_error ~f:(failure candidate)
      in
      let mode =
        match operation with
        | Config_watcher.Operation.Reload -> Prompt_catalog_publication.Mode.Build
        | Update request ->
          let module Request = Agent_protocol.Prompt_dependency_selection.Update_request
          in
          Update
            { definitions = Request.definitions request
            ; expected_generation =
                Agent_protocol.Prompt_dependency_selection.Generation.to_int
                  (Request.expected_generation request)
            }
      in
      let%bind revisions =
        Prompt_catalog_host.prepare
          project_catalog
          ~retain_document_originals:built.retain_document_originals
          ~mode
          ~created_at:(timestamp env)
          ~checkpoint
          built.prompts
        |> Result.map_error ~f:(fun error -> failure candidate (project_error error))
      in
      prompt_candidate := Some revisions;
      let%bind result =
        match operation with
        | Config_watcher.Operation.Reload ->
          Ok (Config_watcher.Prepared_result.Reloaded diff)
        | Update request ->
          Prompt_dependency_projection.prepared_update revisions ~request ~checkpoint
          |> Result.map ~f:(fun result ->
            Config_watcher.Prepared_result.Dependencies_updated result)
          |> Result.map_error ~f:(fun error ->
            failure candidate (Agent_store.Store_error.Corrupt error.message))
      in
      let%map catalogs =
        Session_factory.seal_catalogs
          factory
          ~workspaces:built.workspaces
          ~permission_profiles:built.permission_profiles
          ~manifest_grants:built.manifest_grants
          ~checkpoint
        |> Result.map_error ~f:(fun error ->
          failure
            candidate
            (Agent_store.Store_error.Corrupt
               (Sexp.to_string_hum (Session_factory.Catalog_seal.Error.sexp_of_t error))))
      in
      factory_candidate := Some catalogs;
      result
  in
  let publish _ _ candidate =
    Prompt_catalog_host.publish (Option.value_exn !prompt_candidate)
    |> Result.map_error ~f:(fun error -> failure candidate (project_error error))
  in
  let commit _ _ _ =
    (* All objects and result carriers already exist. Watcher protects this entire
       phase and swaps Config immediately after both same-domain pointer commits. *)
    (match Session_factory.Catalog_seal.commit (Option.value_exn !factory_candidate) with
     | Ok () -> ()
     | Error _ -> failwith "reserved factory publication invariant failed");
    match Prompt_catalog_host.commit (Option.value_exn !prompt_candidate) with
    | Ok () -> ()
    | Error _ -> failwith "acknowledged prompt publication invariant failed"
  in
  let discard_prepared () =
    let certainty =
      match !prompt_candidate with
      | None -> Prompt_catalog_publication.Rejected
      | Some candidate -> Prompt_catalog_host.discard candidate
    in
    Option.iter !factory_candidate ~f:(fun candidate ->
      let result =
        match certainty with
        | Rejected -> Session_factory.Catalog_seal.abort candidate
        | Uncertain -> Session_factory.Catalog_seal.mark_uncertain candidate
      in
      match result with
      | Ok () -> ()
      | Error _ -> failwith "factory discard invariant failed");
    prompt_candidate := None;
    factory_candidate := None;
    match certainty with
    | Rejected -> Config_watcher.Certainty.Rejected
    | Uncertain -> Uncertain
  in
  let retire () =
    Option.iter !prompt_candidate ~f:Prompt_catalog_host.retire;
    prompt_candidate := None;
    factory_candidate := None
  in
  let audit operation diff =
    let name =
      match operation with
      | Config_watcher.Operation.Reload -> "server.configuration.reloaded"
      | Update _ -> "prompt.dependencies.updated"
    in
    ignore
      (Agent_store.Audit_store.append
         audit_store
         ~timestamp:(timestamp env)
         ~level:Agent_protocol.Audit.Info
         ~name
         ~session_id:None
         ~principal_id:None
         ~payload:
           (`Object
               [ "diff", `String (Sexp.to_string_mach ([%sexp_of: Config_diff.t] diff)) ])
         ~redacted:true
       : (Agent_protocol.Audit.t, Agent_store.Store_error.t) result)
  in
  let watcher =
    Config_watcher.create
      ~sw
      ~env
      ~path:config.Config.source_file
      ~initial:config
      ~hooks:{ prepare; publish; commit; discard_prepared; audit; retire }
  in
  if enabled then Config_watcher.run ~sw ~clock:(Eio.Stdenv.clock env) ~every:1. watcher;
  watcher
;;

let compose
      ~startup_cleanup
      ~sw
      ~env
      ~(config : Config.t)
      ~tool_dir
      ~home
      ~options
      ~provider_operator
      ~project_catalog
      ~project_sources
      ~local_recovery_host
      ~embedded_history_session
      store
      built
      prompts
  =
  let open Result.Let_syntax in
  let%bind configured_helpers =
    Session_helper_policy.grants
      ~env
      ~protected_paths:
        ([ config.source_file; config.server.data_dir; config.server.unix_socket ]
         @ Option.to_list config.server.http.static_tokens_file)
      config.server.session_helpers
    |> Result.map_error ~f:Agent_protocol.Error.invalid_request
  in
  let%bind () =
    match configured_helpers, options.session_helpers with
    | _ :: _, _ :: _ ->
      Error
        (Agent_protocol.Error.invalid_request
           "configure session helpers through either server configuration or host \
            callbacks")
    | _ -> Ok ()
  in
  let options =
    { options with session_helpers = configured_helpers @ options.session_helpers }
  in
  let%bind options =
    match options.qualify_chatml_extensions with
    | false -> Ok options
    | true ->
      Agent_session.Authoring_runtime.configure_host
        ?host:options.authoring_validation_host
        ~policy:Chat_response.One_off_request.default_policy
        ()
      |> Result.map_error ~f:Agent_protocol.Error.invalid_request
      |> Result.bind ~f:(fun host ->
        match config.server.authoring_budget with
        | None -> Ok host
        | Some budget ->
          (match Chat_response.Authoring_validation.configured_context_budget host with
           | Some previous
             when not
                    (Chat_response.Authoring_validation.equal_context_budget
                       previous
                       budget) ->
             Error
               (Agent_protocol.Error.invalid_request
                  "Server authoring budgets conflict with the supplied host budgets.")
           | None | Some _ ->
             Chat_response.Authoring_validation.configure_context_budget host budget
             |> Result.map_error ~f:Agent_protocol.Error.invalid_request))
      |> Result.bind ~f:(fun host ->
        match config.server.authoring_packages with
        | [] -> Ok host
        | files ->
          let existing =
            Chat_response.Authoring_validation.corpus host
            |> Option.map ~f:Authoring_corpus.authored_packages
            |> Option.value ~default:[]
          in
          (match existing with
           | _ :: _ ->
             Error
               (Agent_protocol.Error.invalid_request
                  "Configure authoring packages in either server configuration or the \
                   supplied host, not both.")
           | [] ->
             let%bind packages =
               Chat_response.Authoring_package_file.packages files
               |> Result.map_error ~f:Agent_protocol.Error.invalid_request
             in
             Chat_response.Authoring_validation.configure_authored host ~packages
             |> Result.map_error ~f:Agent_protocol.Error.invalid_request))
      |> Result.map ~f:(fun host ->
        let host =
          match options.extension_host with
          | Embedded_transient ->
            Chat_response.Authoring_validation.without_persisted_children host
          | _ -> host
        in
        { options with authoring_validation_host = Some host })
  in
  let%bind implementation = implementation options in
  let%bind http_authenticator = http_authenticator ~env config.server in
  let%bind oauth_bearer_validator = oauth_bearer_validator options config.server in
  let%bind anonymous_http_principal = anonymous_http_principal config.server in
  let data_root = Agent_store.Session_store.data_root store in
  let%bind blob_store =
    Agent_store.Blob_store.create
      ~env
      ~temporary_directory:(Agent_store.Data_root.temporary_blobs_path data_root)
      ~durable_directory:(Agent_store.Data_root.durable_blobs_path data_root)
      ~max_upload_bytes:(Int64.of_int options.protocol_limits.max_request_bytes)
    |> Result.map_error ~f:protocol_of_store
  in
  let module Command_receipts = Agent_store.Session_store.Command_receipts in
  let%bind command_receipts =
    Command_receipts.open_or_create store |> Result.map_error ~f:protocol_of_store
  in
  let idempotency_store = Command_receipts.cache command_receipts in
  let%bind audit_store =
    Agent_store.Audit_store.open_or_create
      ~env
      ~directory:(Agent_store.Data_root.audit_path data_root)
      ~max_payload_length:options.protocol_limits.max_event_bytes
    |> Result.map_error ~f:protocol_of_store
  in
  let registry = Session_registry.create () in
  Startup_cleanup.adopt_registry_exn startup_cleanup registry;
  let start_queue = Agent_session.Start_queue.create () in
  let workspace_leases = Agent_session.Workspace_lease.create () in
  let%bind quota_manager =
    Agent_session.Quota_manager.create ~limits:options.quota_limits ~workspace_leases
  in
  let job_capacity = Job_capacity.create ~limits:config.server.job_limits in
  let factory_limits =
    { options.factory_limits with
      snapshot_every_events = config.server.durability.snapshot_every_events
    ; snapshot_every_ms = config.server.durability.snapshot_every_ms
    ; event_replay_capacity = config.server.event_retention.max_events_per_session
    ; max_attachments_per_session = config.server.max_attachments_per_session
    ; subscriber_queue_capacity = config.server.subscriber_queue_capacity
    }
  in
  let%bind child_sources =
    match options.script_preparation with
    | None -> Ok None
    | Some _ ->
      let module Runner = Agent_session.Captured_agent_runner in
      let module Sources = Agent_session.Prompt_script_preparation in
      let identity tag =
        (* These version tags are the actual Daemon host policy implementation.
           Configuration has already passed bounded administrative admission. *)
        [%sexp
          (tag : string)
        , (options.implementation_name : string)
        , (options.implementation_version : string)
        , (config.server.project_sources : Project_source_configuration.t option)]
        |> Sexp.to_string_mach
        |> fun contents ->
        Chatml_source.Digest.of_contents contents ~checkpoint:Eio.Fiber.check
      in
      let%bind source =
        Project_source_host.with_host project_sources ~f:(fun policy _ ->
          Runner.Source.create
            ~policy_revision:(identity "ochat.daemon.child-source.v1")
            ~compilation:(Sources.Policy.compilation policy)
            ~parser_limits:(Agent_session.Prompt_revision_builder.capture_limits ())
            ~max_work_steps:(Sources.Policy.max_work_steps policy)
            ~preprocess:Meta_prompting.Preprocessor.preprocess
            ~prepare_programs:(fun startup ~tool_contract ~invocation scope capture ->
              Prompt_catalog_host.prepare_child_programs
                project_catalog
                ~startup
                ~tool_contract
                ~invocation
                ~scope
                ~capture
                ~checkpoint:(fun () ->
                  Chat_response.Startup_compilation.checkpoint startup)))
        |> Result.map_error ~f:(fun error ->
          Agent_protocol.Error.invalid_request
            (Sexp.to_string_hum (Project_source_host.Error.sexp_of_t error)))
      in
      let%map source =
        Result.map_error source ~f:(fun error ->
          Agent_protocol.Error.invalid_request (Core.Error.to_string_hum error))
      in
      Some
        (Session_factory.Child_source_policy.create
           ~source
           ~runtime_policy_revision:(identity "ochat.daemon.child-runtime.v1"))
  in
  let%bind recurrence_automation =
    match options.startup_mode, config.server.recurrence_automation with
    | Operator_only, _ | (Execute | On_demand), None -> Ok None
    | (Execute | On_demand), Some configuration ->
      Recurrence_automation_host.open_owned
        configuration
        ~server_id:(Agent_store.Session_store.server_id store)
        ~sw
        ~fs:(Eio.Stdenv.fs env)
        ~now:(fun () -> timestamp env)
        ~checkpoint:Eio.Fiber.check
      |> Result.map ~f:Option.some
  in
  Option.iter
    recurrence_automation
    ~f:(Startup_cleanup.adopt_recurrence_host_exn startup_cleanup);
  let%bind context_capacity_host =
    match options.startup_mode, config.server.recovery_capacity with
    | Operator_only, _ -> Ok Agent_session.Session_context_capacity.Host.off
    | (Execute | On_demand), None -> Ok options.context_capacity_host
    | (Execute | On_demand), Some configuration ->
      Recovery_capacity_host.create
        configuration
        ~prompts
        ~inference:options.inference_policy
  in
  let factory =
    Session_factory.create
      ~sw
      ~env
      ~store
      ~registry
      ~idempotency_store
      ~blob_store
      ~prompts
      ~workspaces:built.Catalog_builder.workspaces
      ~permission_profiles:built.permission_profiles
      ~manifest_grants:built.manifest_grants
      ~quota_manager
      ~job_capacity
      ~tool_dir
      ~home
      ~inference_policy:options.inference_policy
      ~interactive_permission_responder:options.interactive_permission_responder
      ~context_capacity_host
      ~local_recovery_host
      ~qualify_chatml_extensions:options.qualify_chatml_extensions
      ~session_helpers:options.session_helpers
      ~independent_lifetime_policy:options.independent_lifetime_policy
      ~chatml_runtime_policy:options.chatml_runtime_policy
      ~authoring_validation_host:options.authoring_validation_host
      ~script_preparation:options.script_preparation
      ~content_limits:options.content_limits
      ~child_sources
      ~recurrence_planning_host:
        (Option.map recurrence_automation ~f:Recurrence_automation_host.planning_host)
      ~durability:(durability config.server)
      ~limits:factory_limits
  in
  let%bind recurrence_execution =
    match options.startup_mode, config.server.recurrence_execution with
    | Operator_only, _ | (Execute | On_demand), None -> Ok None
    | (Execute | On_demand), Some configuration ->
      Recurrence_execution_host.create
        ~command_receipts
        configuration
        ~factory
        ~server_id:(Agent_store.Session_store.server_id store)
        ~sw
        ~now:(fun () -> timestamp env)
      |> Result.map ~f:Option.some
  in
  Option.iter
    recurrence_execution
    ~f:(Startup_cleanup.adopt_recurrence_execution_host_exn startup_cleanup);
  let lifecycle_service =
    Session_lifecycle_service.create
      ~store
      ~registry
      ~idempotency:idempotency_store
      ~now:(fun () ->
        Eio.Time.now (Eio.Stdenv.clock env)
        |> Time_ns.Span.of_sec
        |> Time_ns.of_span_since_epoch
        |> Agent_protocol.Timestamp.of_time_ns)
      ~read_owned_session:(Session_factory.read_owned_session factory)
      ~validate_removal:(Session_factory.validate_session_removal factory)
  in
  let%bind () =
    if not (equal_startup_mode options.startup_mode Operator_only)
    then Session_lifecycle_service.recover_removals lifecycle_service
    else Ok ()
  in
  let%bind () =
    if equal_startup_mode options.startup_mode Operator_only
    then Ok ()
    else
      Session_factory.reconcile_seed_creations
        factory
        ~limits:options.seed_recovery_limits
        ~checkpoint:Eio.Fiber.check
  in
  let%bind () =
    if equal_startup_mode options.startup_mode On_demand
    then Session_factory.rebuild_index_projections factory
    else Ok ()
  in
  let%bind indexed_sessions =
    Agent_store.Session_store.list_sessions_checked store
    |> Result.map_error ~f:protocol_of_store
  in
  Session_registry.index_all registry indexed_sessions;
  let execute = equal_startup_mode options.startup_mode Execute in
  let execution_enabled = not (equal_startup_mode options.startup_mode Operator_only) in
  let selection =
    if execution_enabled
    then
      Some
        (Local_selection.create
           ~sw
           ~now:(fun () -> timestamp env)
           ~job_result_max_count:factory_limits.job_result_recovery_max_count
           ~job_result_max_bytes:factory_limits.job_result_recovery_max_bytes
           ~store
           ~registry
           ~factory)
    else None
  in
  Session_registry.install_reader registry (Session_factory.read_session factory);
  (* No loader, actor, runtime or scheduler exists yet. The exclusive startup
     Store owner and Indexed-only read leases cover the complete collection.
     Any incomplete proof skips all deletion; recovery still uses its original
     diagnostics rather than treating retention failure as ordinary success. *)
  if execute
  then (
    match
      Retained_job_artifacts.collect
        ~factory
        ~entries:indexed_sessions
        ~authorize:(fun _ -> Ok ())
        ~request_policy:Chat_response.One_off_request.default_policy
        ~limits:options.retained_artifact_limits
        ~checkpoint:Eio.Fiber.check
    with
    | Error _ -> ()
    | Ok protected ->
      ignore
        (Agent_store.Delegation_store.with_artifact_retention
           (Agent_store.Session_store.delegations store)
           ~max_records:factory_limits.delegation_recovery_max_count
           ~max_bytes:factory_limits.delegation_recovery_max_bytes
           ~max_artifact_entries:factory_limits.delegation_artifact_max_entries
           ~max_artifact_bytes:factory_limits.delegation_artifact_max_bytes
           ~f:(fun generated_revisions ->
             Prompt_catalog_host.prune
               project_catalog
               ~additional:
                 (generated_revisions @ Retained_job_artifacts.revisions protected)
               ~checkpoint:Eio.Fiber.check
             |> Result.map_error ~f:project_error)
         : (int, Agent_store.Store_error.t) result));
  if execute
  then
    Session_registry.install_guarded_recovery_loader
      registry
      (Session_factory.recover_registered_session factory);
  let%bind () =
    if not execute
    then Ok ()
    else (
      let%bind _ = Session_factory.recover_sessions factory in
      let%bind () = Session_factory.reconcile_generated_creations factory in
      let%bind () = Start_scheduler.seed_recovered ~registry ~queue:start_queue in
      let startup_time = timestamp env in
      let%bind () =
        Job_scheduler.reconcile_recovered
          ~registry
          ~max_count:factory_limits.job_result_recovery_max_count
          ~max_total_bytes:factory_limits.job_result_recovery_max_bytes
      in
      let%bind () = Schedule_scheduler.reconcile_recovered ~registry ~startup_time in
      Session_factory.complete_index_recovery factory (Session_registry.entries registry))
  in
  let%bind configured_contracts =
    match
      ( config.server.authoring_project_access
      , config.server.authoring_upload_access
      , config.server.developer )
    with
    | None, None, None -> Ok None
    | native, upload, developer ->
      let%bind native_limits = Authoring_native_policy.Limits.standard in
      let native_targets =
        Option.value_map native ~default:[] ~f:(fun access ->
          List.map access.selections ~f:(fun selected -> selected.target))
      in
      let upload_targets =
        Option.value_map
          upload
          ~default:[]
          ~f:Authoring_upload_access_configuration.targets
      in
      let%bind developer_targets =
        Option.value_map
          developer
          ~default:(Ok [])
          ~f:Developer_startup_configuration.standard_targets
      in
      Authoring_standard_contracts.create
        ~targets:(native_targets @ upload_targets @ developer_targets)
        ~max_identity_bytes:
          (Authoring_native_policy.Limits.max_contract_identity_bytes native_limits)
        ~max_work_steps:
          (Authoring_native_policy.Limits.max_contract_work_steps native_limits)
        ~checkpoint:Eio.Fiber.check
      |> Result.map_error ~f:(function
        | Authoring_standard_contracts.Error.Invalid_limits ->
          Agent_protocol.Error.invalid_request "invalid Standard authoring limits"
        | Contract_limit ->
          Agent_protocol.Error.invalid_request "Standard authoring target limit")
      |> Result.map ~f:(fun contracts -> Some (native_limits, contracts))
  in
  let%bind native_authoring_policy, configured_project =
    match config.server.authoring_project_access with
    | None -> Ok (options.authoring, None)
    | Some configured ->
      let native_limits, shared_contracts = Option.value_exn configured_contracts in
      Authoring_native_policy.create
        ~base:options.authoring
        ~configured:(Some configured)
        ~contracts:(Some shared_contracts)
        ~source_configuration:
          (Option.value
             config.server.project_sources
             ~default:Project_source_configuration.local_only)
        ~source_host:project_sources
        ~initialize_limits:options.protocol_limits
        ~document_dir:(Eio.Stdenv.cwd env)
        ~limits:native_limits
        ~checkpoint:Eio.Fiber.check
      |> Result.map ~f:(fun bound ->
        ( Authoring_native_policy.host_policy bound
        , Authoring_native_policy.configured_project bound ))
  in
  let%bind authoring_policy =
    match config.server.authoring_upload_access with
    | None -> Ok native_authoring_policy
    | Some configured ->
      let _, shared_contracts = Option.value_exn configured_contracts in
      let%bind limits = Authoring_upload_policy.Limits.standard in
      Authoring_upload_policy.create
        ~base:native_authoring_policy
        ~configured:(Some configured)
        ~native_config:config.server.authoring_project_access
        ~contracts:shared_contracts
        ~initialize_limits:options.protocol_limits
        ~document_dir:(Eio.Stdenv.cwd env)
        ~limits
      |> Result.map ~f:Authoring_upload_policy.host_policy
  in
  let%bind authoring =
    match authoring_policy with
    | None -> Ok None
    | Some policy ->
      Authoring_installation.create
        ~env
        ~sw
        ~clock:(Eio.Stdenv.mono_clock env)
        ~project_sources
        ~store
        ~policy
        ~initialize_limits:options.protocol_limits
        ~checkpoint:Eio.Fiber.check
      |> Result.map ~f:Option.some
  in
  Option.iter authoring ~f:(Startup_cleanup.adopt_authoring_exn startup_cleanup);
  let%bind () =
    match Option.bind authoring ~f:Authoring_installation.instruction_source_port with
    | None -> Ok ()
    | Some source -> Session_factory.install_instruction_sources factory source
  in
  let%bind options =
    match config.server.developer with
    | None -> Ok options
    | Some developer ->
      let%bind authoring =
        Option.value_map
          authoring
          ~default:
            (Error
               (Agent_protocol.Error.invalid_request
                  "configured Developer requires an installed Authoring owner"))
          ~f:Result.return
      in
      let _, contracts = Option.value_exn configured_contracts in
      let%map configuration =
        Developer_startup_policy.bind
          developer
          ~source_host:project_sources
          ~authoring
          ~source_configuration:
            (Option.value
               config.server.project_sources
               ~default:Project_source_configuration.local_only)
          ~read_access:config.server.authoring_project_access
          ~upload_access:config.server.authoring_upload_access
          ~configured_project
          ~contracts
          ~inference_policy:options.inference_policy
          ~initialize_limits:options.protocol_limits
      in
      { options with developer = Some configuration }
  in
  let%bind developer_changes =
    match options.developer with
    | None -> Ok None
    | Some configuration ->
      (match configuration.portable_wire with
       | None -> Ok None
       | Some policy ->
         let%bind () =
           Developer_portable_admission.check
             ~policy
             ~initialize:options.protocol_limits
             ~budgets:configuration.limits.budgets
             ~approval:
               (Option.map configuration.shell_approvals ~f:(fun shell -> shell.limits))
             ~repl:configuration.repl
             ~trace:(Option.map configuration.traces ~f:(fun traces -> traces.limits))
         in
         Developer_change_hub.create
           ~sw
           ~limits:(Developer_endpoint.Policy.change_limits policy)
           ~wire_limits:(Developer_endpoint.Policy.wire_limits policy)
           ~repl_wire_limits:(Developer_endpoint.Policy.repl_wire_limits policy)
         |> Result.map ~f:Option.some)
  in
  Option.iter developer_changes ~f:(fun changes ->
    Startup_cleanup.adopt_developer_events_exn startup_cleanup ~close_and_wait:(fun () ->
      Developer_change_hub.close_and_wait changes));
  let on_developer_change =
    Option.map developer_changes ~f:(fun changes ~run_id ~key ~kind ->
      let kind =
        match kind with
        | Developer_host.Change.Command_changed ->
          Agent_protocol.Developer_wire.Change.Command_changed
        | Approval_changed -> Agent_protocol.Developer_wire.Change.Approval_changed
      in
      Developer_change_hub.enqueue changes ~run_id ~key ~kind)
  in
  let on_repl_change =
    Option.map developer_changes ~f:(fun changes change ->
      match change with
      | Developer_repl_epoch.Change.Submission (instance, key) ->
        Developer_change_hub.enqueue_repl_submission changes ~instance ~key
      | Instance_invalidated instance ->
        Developer_change_hub.invalidate_repl_instance changes ~instance)
  in
  let on_task_change =
    Option.map developer_changes ~f:(fun changes ~run_id ~key ->
      Developer_change_hub.enqueue_task changes ~run_id ~key)
  in
  let%bind developer =
    match options.developer, authoring, home with
    | None, _, _ -> Ok None
    | Some _, None, _ ->
      Error
        (Agent_protocol.Error.invalid_request
           "developer commands require the installed authoring owner")
    | Some _, Some _, None ->
      Error
        (Agent_protocol.Error.invalid_request
           "developer live resources require an explicit host home")
    | Some configuration, Some authoring, Some home ->
      let limits = configuration.limits in
      let catalogs = Session_factory.developer_catalog factory in
      let physical_roots =
        Session_factory.Developer_catalog.workspace_definitions catalogs
        |> List.filter_map ~f:(fun definition ->
          Eio.Fiber.check ();
          match definition.Agent_session.Workspace_definition.source with
          | Physical { configured_root } -> Some configured_root
          | Temporary _ -> None)
      in
      let cache =
        Chat_response.Cache.create ~max_size:limits.max_agent_cache_entries ()
      in
      let disclosure =
        Developer_host.Command.Disclosure_policy.create
          ~authorize:configuration.receipt_read
      in
      let control =
        Developer_host.Command.Control_policy.create
          ~authorize:configuration.command_control
      in
      let approval =
        Option.map configuration.shell_approvals ~f:(fun shell ->
          let command_allowed policy actor row =
            Result.is_ok
              (Developer_method_authorization.authorize_principal
                 (Agent_store.Developer_command_row.kind row)
                 ~principal:(Operator_authorization.principal actor))
            && policy actor row
          in
          Developer_approval_owner.Configuration.create
            ~limits:shell.limits
            ~command_read:(command_allowed configuration.receipt_read)
            ~command_respond:
              (command_allowed
                 (Option.value
                    shell.command_respond
                    ~default:configuration.command_control))
            ~job_read:shell.job_read
            ~job_respond:shell.job_respond)
      in
      let trace =
        Option.map configuration.traces ~f:(fun traces ->
          Developer_trace_retention.Configuration.create
            ~mode:traces.mode
            ~limits:traces.limits
            ~read_policy:(Developer_trace_retention.Read_policy.of_authoring authoring))
      in
      Developer_host.create
        ~sw
        ~env
        ~session_store:store
        ~blobs:blob_store
        ~capacity:job_capacity
        ~authoring
        ~provider:provider_operator
        ~model_target:configuration.model_target
        ~prompts
        ~catalogs
        ~workspace_leases
        ~physical_roots
        ~workspace_cleanup:limits.workspace_cleanup
        ~script_preparation:options.script_preparation
        ~tool_dir:Eio.Path.(Eio.Stdenv.fs env / tool_dir)
        ~home:Eio.Path.(Eio.Stdenv.fs env / home)
        ~cache
        ~approval
        ~max_native_bindings:limits.max_native_bindings
        ~child_sources
        ~content_limits:options.content_limits
        ~agent_source_limits:limits.agent_sources
        ~active_agent_calls:limits.active_agent_calls
        ~job_policy:Chat_response.One_off_request.default_policy
        ~runtime_policy:options.chatml_runtime_policy
        ~native_permission:configuration.native_permission
        ~remote_content:configuration.remote_content
        ~prepare_output:configuration.prepare_output
        ~capture_policy:configuration.capture_policy
        ~capture_limits:configuration.capture_limits
        ~command_disclosure:disclosure
        ~command_control:control
        ~result_disclosure:configuration.result_disclosure
        ~publisher_limits:configuration.publisher_limits
        ~publisher_storage:configuration.publisher_storage
        ~store_limits:limits.store
        ~limits:limits.host
        ~budget_configuration:limits.budgets
        ~repl:configuration.repl
        ~trace
        ?on_change:on_developer_change
        ?on_repl_change
        ?on_task_change
        ~now:(fun () -> timestamp env)
        ~checkpoint:Eio.Fiber.check
        ()
      |> Result.map ~f:Option.some
  in
  Option.iter developer ~f:(fun developer ->
    Startup_cleanup.adopt_developer_exn startup_cleanup ~close_and_wait:(fun () ->
      Developer_host.close_and_wait developer));
  let%bind developer_endpoint =
    match developer_changes with
    | None -> Ok None
    | Some changes ->
      (match developer, authoring, options.developer with
       | Some host, Some authoring, Some configuration ->
         (match configuration.portable_wire with
          | Some policy ->
            Developer_endpoint.create ~host ~authoring ~changes ~policy
            |> Result.map ~f:Option.some
          | None ->
            Error
              (Agent_protocol.Error.invalid_request
                 "Developer endpoint has no installed portable policy"))
       | _ ->
         Error
           (Agent_protocol.Error.invalid_request
              "Developer endpoint has no paired Host and Authoring owner"))
  in
  let start_scheduler =
    Start_scheduler.start_controlled
      ~enabled:execution_enabled
      ~sw
      ~clock:(Eio.Stdenv.clock env)
      ~registry
      ~queue:start_queue
      ~resume_initial_starts:(fun () ->
        if execute
        then Session_factory.resume_generated_initial_starts factory
        else Session_factory.resume_selected_initial_starts factory)
  in
  Startup_cleanup.adopt_start_scheduler_exn startup_cleanup start_scheduler;
  let job_scheduler =
    Job_scheduler.start_controlled
      ~enabled:execution_enabled
      ~sw
      ~clock:(Eio.Stdenv.clock env)
      ~registry
      ~developer_registry:(Option.map developer ~f:Developer_host.registry)
      ~capacity:job_capacity
      ~conversation_host:(Factory factory)
  in
  Startup_cleanup.adopt_job_scheduler_exn startup_cleanup job_scheduler;
  let%bind () =
    match developer with
    | None -> Ok ()
    | Some developer -> Developer_host.install_scheduler developer job_scheduler
  in
  let permission_scheduler =
    Permission_scheduler.start_controlled
      ~enabled:execution_enabled
      ~sw
      ~clock:(Eio.Stdenv.clock env)
      ~registry
  in
  let recurrence_dispatcher =
    Option.map recurrence_execution ~f:(fun host ->
      Recurrence_dispatcher.create ~factory ~registry ~host)
  in
  let schedule_scheduler =
    Schedule_scheduler.start_controlled
      ?recurrence_dispatcher
      ~factory
      ~enabled:execution_enabled
      ~sw
      ~clock:(Eio.Stdenv.mono_clock env)
      ~registry
      ()
  in
  Startup_cleanup.adopt_schedule_scheduler_exn startup_cleanup schedule_scheduler;
  let maintenance =
    Maintenance.start_controlled
      ~collection_policy:(if execute then Load_retained else Selected_only)
      ~enabled:execution_enabled
      ~env
      ~sw
      ~clock:(Eio.Stdenv.clock env)
      ~every:60.
      ~idempotency_store
      ~blob_store
      ~response_retention:
        (Time_ns.Span.of_ms
           (Float.of_int config.server.event_retention.response_artifact_ms))
      ~registry
      ~session_store:store
      ~on_error:(fun _ -> ())
  in
  let status_ref = ref Ready in
  let config_watcher =
    config_watcher
      ~enabled:execute
      ~sw
      ~env
      ~config
      ~project_catalog
      ~factory
      ~audit_store
      ~reviewer_resolver:options.reviewer_resolver
      ~policy_evaluator_resolver:options.policy_evaluator_resolver
      ~root_invocation:options.root_invocation
  in
  let health_services =
    { health_env = env
    ; health_store = store
    ; health_registry = registry
    ; health_start_scheduler = start_scheduler
    ; health_job_scheduler = job_scheduler
    ; health_permission_scheduler = permission_scheduler
    ; health_schedule_scheduler = schedule_scheduler
    ; health_maintenance = maintenance
    ; health_config_watcher = config_watcher
    ; health_status_ref = status_ref
    }
  in
  let dependency_administration =
    Dependency_administration.create
      ~status:(fun () ->
        let publication, _ = Config_watcher.status config_watcher in
        Prompt_dependency_projection.status project_catalog ~publication)
      ~update:(fun request ~checkpoint ->
        Config_watcher.update_dependencies config_watcher request ~checkpoint
        |> Result.map_error ~f:(function
          | Config_watcher.Failure.Rejected _ ->
            Dependency_administration.Failure.Rejected
              (Agent_protocol.Error.create
                 Invalid_state
                 ~message:"dependency update rejected before publication"
                 ~retryable:false
                 ())
          | Uncertain _ ->
            Dependency_administration.Failure.Uncertain
              (Agent_protocol.Error.create
                 Interrupted
                 ~message:"dependency publication is uncertain; do not repeat the update"
                 ~retryable:false
                 ())))
  in
  let options = with_installed_developer_features options developer_endpoint in
  let server_id = Agent_store.Session_store.server_id store in
  let authorize_operator_write actor state =
    let open Agent_protocol in
    let principal = Operator_authorization.principal actor in
    if
      Operator_authorization.is_current actor
      && Principal.has_scope principal View_session_transcript
      && Principal.has_scope principal Send_messages
      && Authorization.session_visible_to
           principal
           (Agent_session.Session_state.summary state)
    then Ok ()
    else
      Error
        (Error.create
           Permission_denied
           ~message:
             "Operator write requires current session visibility and send authority"
           ~retryable:false
           ())
  in
  let now () = timestamp env in
  let goal_read =
    Goal_read_service.create
      ~registry
      ~server_id
      ~execution_enabled
      ~authorize_write:authorize_operator_write
  in
  let goal_operator =
    if execution_enabled
    then (
      let service =
        Goal_operator_service.create
          ~registry
          ~factory
          ~server_id
          ~now
          ~authorize_write:authorize_operator_write
      in
      Some (Goal_operator_service.execute service))
    else None
  in
  let recurrence_read =
    Recurrence_read_service.create
      ~registry
      ~factory
      ~server_id
      ~execution_enabled
      ~authorize_write:authorize_operator_write
  in
  let recurrence_operator =
    if execution_enabled
    then (
      let service =
        Recurrence_operator_service.create
          ~registry
          ~factory
          ~server_id
          ~now
          ~authorize_write:authorize_operator_write
      in
      Some
        Command_handler.
          { execute = Recurrence_operator_service.execute service
          ; check_disclosure = Recurrence_operator_service.check_disclosure service
          })
    else None
  in
  let handler =
    Command_handler.create
      ~sw
      ~env
      ~registry
      ~prompts
      ~workspaces:built.workspaces
      ~start_queue
      ~idempotency_store
      ~audit_store
      ~blob_store
      ~session_store:store
      ~authoring
      ~goal_read:(Some (Goal_read_service.query goal_read ~now))
      ~goal_operator
      ~recurrence_read:(Some (Recurrence_read_service.query recurrence_read ~now))
      ~recurrence_operator
      ~lifecycle_service
      ~retained:
        (Retained_session.create
           ~store
           ~registry
           ~read_owned:(Session_factory.read_owned_session factory))
      ~archive_payload_limit:factory_limits.snapshot_payload_limit
      ~initialize:
        (initialize
           env
           options
           ~event_replay_capacity:factory_limits.event_replay_capacity
           ~capabilities:(extension_capabilities options config)
           implementation
           store
           status_ref)
      ~ping:(ping env status_ref)
      ~server_info:(fun () -> server_info options implementation config store)
      ~server_health:(server_health health_services)
      ~cancel_job:(Job_scheduler.cancel_conversation job_scheduler)
      ~create_session:(Session_factory.create_session factory)
      ~create_session_authenticated:
        (Some (Session_factory.create_session_authenticated factory))
      ~seed_factory:(Some factory)
      ~seed_recovery_limits:options.seed_recovery_limits
      ~prepare_session_start:(Session_factory.prepare_session_start factory)
      ~workspace_retained:(Session_factory.workspace_retained factory)
      ~prepare_administration:(Session_factory.prepare_administration factory)
      ~provider_operator
      ~configuration_choices:config.server.configuration_choices
      ~dependency_administration:(Some dependency_administration)
  in
  let default_admit command =
    if execution_enabled
    then Ok ()
    else (
      match command with
      | Agent_protocol.Command.Protocol_initialize _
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
      | Session_work _
      | Session_search _
      | Session_search_navigate _
      | Session_runs _
      | Session_run _
      | Recurrence_query _
      | Recovery_windows _
      | Recovery_context_facts _
      | Recovery_status _
      | Recovery_history _
      | Recovery_owned_notes _
      | Recovery_range _
      | Recovery_asset_read _
      | Goal_query _
      | Session_pending_inputs _
      | Session_pending_input _
      | Session_list _
      | Session_inference_summary _
      | Session_inference_observations _
      | Command_receipt _
      | Provider_setup _
      | Provider_status _
      | Provider_observed _
      | Provider_login_begin _
      | Provider_login_challenge _
      | Provider_login_cancel _
      | Provider_logout _
      | Provider_select _
      | Provider_configure_environment _
      | Authoring _ -> Ok ()
      | Session_create _
      | Session_seed _
      | Session_get _
      | Session_configuration_get _
      | Session_configuration_options _
      | Instructions _
      | Session_configuration_update _
      | Session_attach _
      | Session_attach_observed _
      | Session_detach _
      | Session_renew_owner _
      | Session_start _
      | Session_update_organization _
      | Session_update_metadata _
      | Session_stop _
      | Session_cancel_operation _
      | Session_run_start _
      | Session_run_fresh_query _
      | Session_run_fresh_start _
      | Recurrence_control _
      | Recovery_enable _
      | Recovery_note_shared_read _
      | Recovery_note_delivery _
      | Recovery_note_shares _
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
      | Session_export _
      | Session_reset _
      | Session_rebuild _
      | Session_upgrade_prompt _
      | Session_delete _
      | Session_retained_delete _
      | Session_restore _
      | Session_resume _
      | Blob_read _
      | Permission_list _
      | Permission_respond _
      | Grant_list _
      | Grant_revoke _
      | Audit_read _
      | Job_list _
      | Job_get _
      | Job_cancel _
      | Schedule_list _
      | Schedule_get _
      | Schedule_create _
      | Schedule_cancel _
      | Ingress_submit _ ->
        Error
          (Agent_protocol.Error.create
             Invalid_state
             ~message:
               "operator-only host does not admit session execution or activating \
                operations"
             ~retryable:false
             ()))
  in
  let admit command =
    match embedded_history_session with
    | None -> default_admit command
    | Some session_id ->
      (match command with
       | Agent_protocol.Command.Protocol_initialize _ -> Ok ()
       | Session_get
           { session_id = requested
           ; history = Some { position = Tail n; limit; effective = false }
           }
         when Agent_protocol.Id.Session.equal session_id requested
              && n = limit
              && n > 0
              && n <= 24 -> Ok ()
       | _ ->
         Error
           (Agent_protocol.Error.invalid_request
              "The retained reader only reads the selected conversation"))
  in
  let developer_installation =
    Option.map developer_endpoint ~f:(fun endpoint ->
      Dispatcher.Developer_installation.create ~endpoint ~admit:(fun () ->
        if execution_enabled
        then (
          match !status_ref with
          | Ready -> Ok ()
          | Starting | Draining | Stopped | Failed _ ->
            Error
              (Agent_protocol.Error.create
                 Server_shutting_down
                 ~message:"Developer service is not accepting requests"
                 ~retryable:true
                 ()))
        else
          Error
            (Agent_protocol.Error.create
               Invalid_state
               ~message:"Developer execution is unavailable"
               ~retryable:false
               ())))
  in
  let dispatcher = Dispatcher.create ~admit ?developer:developer_installation handler in
  Ok
    { env
    ; store
    ; blob_store
    ; prompts
    ; workspaces = built.workspaces
    ; registry
    ; handler
    ; authoring
    ; developer
    ; provider_operator
    ; dispatcher
    ; start_scheduler
    ; job_scheduler
    ; permission_scheduler
    ; schedule_scheduler
    ; recurrence_automation
    ; recurrence_execution
    ; maintenance
    ; config_watcher
    ; project_sources
    ; script_preparation = options.script_preparation
    ; factory
    ; selection
    ; start_queue
    ; http_authenticator
    ; oauth_bearer_validator
    ; oauth_actor_validator =
        Option.bind config.server.http.oauth_validator ~f:(fun id ->
          Option.bind options.oauth_actor_resolver ~f:(fun resolve -> resolve id))
    ; proxy_actor_policy = options.proxy_actor_policy
    ; reverse_proxy = config.server.http.reverse_proxy
    ; anonymous_http_principal
    ; shutdown_grace_seconds = Float.of_int config.server.shutdown_grace_ms /. 1_000.
    ; status_ref
    ; shutdown = Shutdown.create ()
    }
;;

let start
      ~sw
      ~env
      ~(config : Config.t)
      ~tool_dir
      ?home
      ~process_start_identity
      ?(options = default_options)
      ?(required_catalog_prompts = [])
      ?before_activation
      ?local_setup
      ?local_recovery_host
      ?embedded_history_session
      ()
  =
  Mirage_crypto_rng_unix.use_default ();
  let options =
    match options.startup_mode with
    | Execute | On_demand -> options
    | Operator_only ->
      { options with
        qualify_chatml_extensions = false
      ; features =
          [ "sessions.catalog.readonly"
          ; "commands.receipts.readonly"
          ; "host.operator_only"
          ]
      }
  in
  let open Result.Let_syntax in
  let validate_startup_config (config : Config.t) =
    let%bind () =
      if
        Option.is_some config.server.recovery_capacity
        && not
             (Agent_session.Session_context_capacity.Host.is_off
                options.context_capacity_host)
      then
        Error
          (Agent_protocol.Error.invalid_request
             "configure recovery capacity through either daemon options or server \
              configuration")
      else Ok ()
    in
    let%bind () =
      match options.developer, config.server.developer, options.startup_mode with
      | None, None, _ | _, _, (Execute | On_demand) -> Ok ()
      | _, _, Operator_only ->
        Error
          (Agent_protocol.Error.invalid_request
             "developer commands require an execution-enabled daemon")
    in
    let%bind () =
      match options.developer, config.server.developer with
      | Some _, Some _ ->
        Error
          (Agent_protocol.Error.invalid_request
             "configure Developer through either daemon options or server configuration")
      | None, _ | _, None -> Ok ()
    in
    let%bind () =
      match options.qualify_chatml_extensions with
      | false -> Ok ()
      | true ->
        Agent_session.Automatic_turn_budget.create options.chatml_runtime_policy
        |> Agent_session.Automatic_turn_budget.validate
    in
    let%bind () =
      match config.server.recurrence_execution with
      | None -> Ok ()
      | Some configuration -> Recurrence_execution_configuration.validate configuration
    in
    let%bind () =
      match config.server.authoring_project_access with
      | None -> Ok ()
      | Some access ->
        (match config.server.project_sources with
         | None ->
           Error
             (Agent_protocol.Error.invalid_request
                "configured authoring read grants require project sources")
         | Some project_sources ->
           Authoring_project_access_configuration.validate access ~project_sources
           |> Result.map_error ~f:(fun _ ->
             Agent_protocol.Error.invalid_request
               "invalid configured authoring read grants"))
    in
    let%bind () =
      match config.server.authoring_upload_access with
      | None -> Ok ()
      | Some access ->
        Authoring_upload_access_configuration.validate access
        |> Result.map_error ~f:(fun _ ->
          Agent_protocol.Error.invalid_request "invalid configured upload grants")
    in
    Ok ()
  in
  let%bind () =
    match embedded_history_session, local_recovery_host with
    | None, _ -> Ok ()
    | Some _, Some (Operator_authorization.Local_recovery_host.Durable _)
      when equal_startup_mode options.startup_mode Operator_only
           && not config.server.http.enabled -> Ok ()
    | Some _, _ ->
      Error
        (Agent_protocol.Error.invalid_request
           "The retained reader requires an isolated embedded host")
  in
  let%bind () =
    match before_activation, local_setup with
    | Some _, Some _ ->
      Error
        (Agent_protocol.Error.invalid_request
           "before_activation and local_setup cannot both own local identity")
    | None, _ | _, None -> Ok ()
  in
  let%bind () =
    match local_setup with
    | Some _ -> Ok ()
    | None -> validate_startup_config config
  in
  let%bind store, origin =
    open_store
      ~sw
      ~env
      config.server
      ~process_start_identity
      ~existing_only:(Option.is_some embedded_history_session)
    |> Result.map_error ~f:protocol_of_store
  in
  let startup_cleanup = Startup_cleanup.create ~sw ~store in
  Startup_cleanup.protect startup_cleanup (fun () ->
    let%bind () =
      match options.startup_mode with
      | Operator_only -> Ok ()
      | Execute | On_demand ->
        (* The exclusive store owner exists, but no embedding callback, catalog
           publication or runtime publisher has been allowed to start yet. *)
        let%bind artifacts =
          Agent_store.Prompt_artifact_store.open_existing
            ~env
            ~root:
              (Agent_store.Data_root.prompt_artifacts_path
                 (Agent_store.Session_store.data_root store))
          |> Result.map_error ~f:protocol_of_store
        in
        Agent_store.Prompt_artifact_store.discard_interrupted_installs
          artifacts
          ~max_entries:options.factory_limits.delegation_artifact_max_entries
          ~checkpoint:Eio.Fiber.check
        |> Result.map_error ~f:protocol_of_store
        |> Result.map ~f:ignore
    in
    let%bind config =
      match local_setup with
      | Some setup ->
        let%bind bound = setup store in
        let%bind config = Config_validator.Embedded_local.apply bound ~config in
        let%map () = validate_startup_config config in
        config
      | None ->
        let%map () =
          match before_activation with
          | None -> Ok ()
          | Some before_activation -> before_activation store
        in
        config
    in
    let%bind provider_operator =
      match options.provider_operator_factory with
      | None -> Ok None
      | Some factory ->
        factory ~sw ~server_id:(Agent_store.Session_store.server_id store)
        |> Result.map ~f:Option.some
    in
    Option.iter provider_operator ~f:(Startup_cleanup.adopt_operator_exn startup_cleanup);
    Eio.Switch.on_release sw (fun () ->
      Startup_cleanup.release_operator_on_scope_exit startup_cleanup);
    let features =
      List.filter options.features ~f:(fun feature ->
        not (String.equal feature "provider.operator"))
    in
    let options =
      { options with
        features =
          (match provider_operator with
           | None -> features
           | Some _ -> features @ [ "provider.operator" ])
      }
    in
    let%bind built, project_catalog, project_sources =
      build_catalog
        ~origin
        ~sw
        ~env
        ~required_catalog_prompts
        ~publish_catalog:(Option.is_none embedded_history_session)
        ~content_limits:options.content_limits
        ~root_invocation:options.root_invocation
        store
        config
        options.reviewer_resolver
        options.policy_evaluator_resolver
    in
    compose
      ~startup_cleanup
      ~sw
      ~env
      ~config
      ~tool_dir
      ~home
      ~options
      ~provider_operator
      ~project_catalog
      ~project_sources
      ~local_recovery_host
      ~embedded_history_session
      store
      built
      (Prompt_catalog_host.catalog project_catalog))
;;

let close_connection t context =
  match Dispatcher.close_connection_and_wait t.dispatcher context with
  | Ok () -> ()
  | Error failure -> t.status_ref := Failed failure
;;

let reload_config t =
  Config_watcher.reload t.config_watcher
  |> Result.map_error ~f:Config_watcher.Failure.diagnostics
;;

let import_legacy t ~principal ~source_id ~source_path ~legacy request =
  let open Result.Let_syntax in
  let%bind entry =
    Session_factory.import_legacy
      t.factory
      ~principal
      ~source_id
      ~source_path
      ~legacy
      request
  in
  let%bind state = Agent_session.Session_actor.state entry.Session_registry.actor in
  let%map () =
    Session_registry.add t.registry ~session_id:state.identity.session_id entry
  in
  Agent_session.Session_state.summary state
;;

let await_shutdown_callbacks t =
  (* Admission is already closed. Preserve the existing grace for admitted
     callbacks; expiry still proceeds to actual protected Registry retirement. *)
  Schedule_scheduler.await_recurrences_idle t.schedule_scheduler;
  match
    Eio.Time.with_timeout (Eio.Stdenv.clock t.env) t.shutdown_grace_seconds (fun () ->
      Eio.Fiber.both
        (fun () -> Schedule_scheduler.await_idle t.schedule_scheduler)
        (fun () -> Job_scheduler.await_deliveries_idle t.job_scheduler);
      Ok ())
  with
  | Ok () | Error `Timeout -> ()
;;

let shutdown_reported_unlocked t =
  let module Report = Disposal_report_data in
  let state = t.shutdown in
  (* Only the actual positive Registry report is stored. A current Retained
     result's provenance is returned to the legacy adapter, never cached. *)
  let failed failure =
    let diagnostic = Report.Diagnostic.create [ failure ] in
    let diagnostics =
      Option.value_map state.registry_report ~default:[] ~f:Report.diagnostics
      @ [ diagnostic ]
    in
    ( Report.create ~primary:diagnostic ~disposition:Retained diagnostics
    , state.registry_report )
  in
  let rec run () =
    let advance stage =
      state.stage <- stage;
      run ()
    in
    let advance_result stage = function
      | Ok () -> advance stage
      | Error failure -> failed (Report.Failure.Protocol failure)
    in
    match state.stage with
    | Signal_recurrence_execution ->
      Option.iter t.recurrence_execution ~f:Recurrence_execution_host.close;
      advance Close_dispatcher
    | Close_dispatcher ->
      Dispatcher.close_and_wait t.dispatcher
      |> advance_result Signal_recurrence_automation
    | Signal_recurrence_automation ->
      Option.iter t.recurrence_automation ~f:Recurrence_automation_host.close;
      advance Signal_start_scheduler
    | Signal_start_scheduler ->
      Start_scheduler.close t.start_scheduler;
      advance Signal_permission_scheduler
    | Signal_permission_scheduler ->
      Permission_scheduler.close t.permission_scheduler;
      advance Signal_schedule_scheduler
    | Signal_schedule_scheduler ->
      Schedule_scheduler.close t.schedule_scheduler;
      advance Close_maintenance
    | Close_maintenance ->
      Maintenance.close t.maintenance;
      advance Close_config_watcher
    | Close_config_watcher ->
      Config_watcher.close_and_wait t.config_watcher;
      advance Join_start_scheduler
    | Join_start_scheduler ->
      Start_scheduler.close_and_wait t.start_scheduler;
      advance Close_developer
    | Close_developer ->
      (match t.developer with
       | None -> Ok ()
       | Some developer -> Developer_host.close_and_wait developer)
      |> advance_result Close_jobs
    | Close_jobs ->
      Job_scheduler.close_and_wait t.job_scheduler |> advance_result Await_callbacks
    | Await_callbacks ->
      await_shutdown_callbacks t;
      advance Close_registry
    | Close_registry ->
      let report = Session_registry.shutdown_reported t.registry in
      (match Report.disposition report with
       | Retained -> report, Some report
       | Disposed ->
         state.registry_report <- Some report;
         advance Join_recurrence_automation)
    | Join_recurrence_automation ->
      Option.iter t.recurrence_automation ~f:Recurrence_automation_host.close_and_wait;
      advance Close_authoring
    | Close_authoring ->
      (match t.authoring with
       | None -> Ok ()
       | Some authoring -> Authoring_installation.close_and_wait authoring)
      |> advance_result Close_provider
    | Close_provider ->
      Option.iter t.provider_operator ~f:Provider_operator_port.close;
      advance Close_sources
    | Close_sources ->
      Project_source_host.close_and_wait t.project_sources;
      advance Close_store
    | Close_store ->
      Agent_store.Session_store.close t.store
      |> Result.map_error ~f:protocol_of_store
      |> advance_result Complete
    | Complete ->
      let report =
        match state.report with
        | Some report -> report
        | None ->
          let report =
            Report.combine ~disposition:Disposed (Option.to_list state.registry_report)
          in
          state.report <- Some report;
          t.status_ref := Stopped;
          report
      in
      report, state.registry_report
  in
  match state.report with
  | Some report -> report, state.registry_report
  | None ->
    t.status_ref := Draining;
    (try run () with
     | exn -> failed (Report.Failure.Raised (exn, Stdlib.Printexc.get_raw_backtrace ())))
;;

let shutdown_reported t =
  Eio.Cancel.protect (fun () ->
    Eio.Mutex.use_ro t.shutdown.mutex (fun () -> fst (shutdown_reported_unlocked t)))
;;

let shutdown t =
  let module Report = Disposal_report_data in
  Eio.Cancel.protect (fun () ->
    Eio.Mutex.use_ro t.shutdown.mutex (fun () ->
      let report, registry_report = shutdown_reported_unlocked t in
      match Report.take_legacy_diagnostic_exn report with
      | Some (diagnostic, Report.Failure.Protocol failure) ->
        if
          Option.exists registry_report ~f:(fun registry ->
            List.mem
              (Report.diagnostics registry)
              diagnostic
              ~equal:Report.Diagnostic.equal)
        then
          raise
            (Session_registry.Cleanup_failed
               (Session_registry.Cleanup_failure.rejected failure))
        else Error failure
      | Some (_, Raised (exn, backtrace)) ->
        Exn.raise_with_original_backtrace exn backtrace
      | None ->
        (match Report.disposition report with
         | Disposed -> Ok ()
         | Retained ->
           let failure =
             Agent_protocol.Error.create
               Conflict
               ~message:"daemon shutdown resources remain retained"
               ~retryable:true
               ()
           in
           (match registry_report with
            | Some registry
              when Report.equal_disposition (Report.disposition registry) Retained ->
              raise
                (Session_registry.Cleanup_failed
                   (Session_registry.Cleanup_failure.rejected failure))
            | None | Some _ -> Error failure))))
;;

let select_session t ~principal ~expected =
  match t.selection with
  | None ->
    Error
      (Agent_protocol.Error.create
         Invalid_state
         ~message:"operator-only host does not admit session selection"
         ~retryable:false
         ())
  | Some selection ->
    let open Result.Let_syntax in
    let%bind entry = Local_selection.select selection ~principal ~expected in
    let%map () =
      Start_scheduler.seed_recovered ~registry:t.registry ~queue:t.start_queue
    in
    entry
;;

module Shell_inspection_selection = struct
  type t =
    | Current
    | Retained of
        { revision_id : Agent_protocol.Id.Prompt_revision.t
        ; invocation : Agent_session.Runtime_script_preparation.Invocation.t
        }
end

let inspect_prompt_shell t ~definition_id ~selection ~checkpoint =
  let module Catalog = Agent_session.Prompt_catalog in
  let module Preparation = Agent_session.Runtime_script_preparation in
  let failure message =
    Error (Agent_protocol.Error.create Invalid_state ~message ~retryable:false ())
  in
  checkpoint ();
  match t.script_preparation, Catalog.find t.prompts definition_id with
  | None, _ ->
    failure "complete shell inspection requires the host script preparation policy"
  | Some _, None -> failure "shell inspection prompt definition is not admitted"
  | Some policy, Some entry ->
    let revision =
      match selection with
      | Shell_inspection_selection.Current ->
        (match entry.availability with
         | Ready revision ->
           Ok
             ( revision
             , Preparation.Invocation.of_root
                 (Agent_session.Prompt_definition.root_invocation entry.definition) )
         | Disabled -> failure "shell inspection prompt is disabled"
         | Unavailable _ ->
           failure "shell inspection current captured revision is unavailable")
      | Retained { revision_id; invocation } ->
        Catalog.restore_revision t.prompts ~definition_id ~revision_id
        |> Result.map ~f:(fun revision -> revision, invocation)
        |> Result.map_error ~f:(fun diagnostics ->
          Agent_protocol.Error.create
            Invalid_state
            ~message:
              (List.map diagnostics ~f:(fun diagnostic ->
                 diagnostic.Agent_session.Prompt_revision_builder.Diagnostic.message)
               |> String.concat ~sep:"\n")
            ~retryable:false
            ())
    in
    Result.bind revision ~f:(fun (revision, invocation) ->
      checkpoint ();
      Preparation.inspect_shell policy revision ~env:t.env ~invocation ~checkpoint)
;;

module Developer = struct
  module Configuration = Developer_configuration

  let with_host t f =
    match t.developer with
    | Some host -> f host
    | None ->
      Error
        (Agent_protocol.Error.create
           Invalid_state
           ~message:"developer commands are not installed on this daemon"
           ~retryable:false
           ())
  ;;

  module Approval = struct
    module Pending = Developer_host.Approval.Pending

    type decision = Developer_host.Approval.decision =
      | Approve_once
      | Deny of string

    let pending t ~actor ~run_id =
      with_host t (fun host -> Developer_host.Approval.pending host ~actor ~run_id)
    ;;

    let respond t ~actor ~run_id ~id decision =
      with_host t (fun host ->
        Developer_host.Approval.respond host ~actor ~run_id ~id decision)
    ;;

    let cancel t ~actor ~run_id ~id =
      with_host t (fun host -> Developer_host.Approval.cancel host ~actor ~run_id ~id)
    ;;
  end

  module Request = Developer_command_original

  module View = struct
    type t = Developer_host.Command.view

    let id = Developer_host.Command.id
    let owner = Developer_host.Command.owner
    let kind = Developer_host.Command.kind
    let phase = Developer_host.Command.phase
    let receipt = Developer_host.Command.receipt
    let capture_fingerprint = Developer_host.Command.capture_fingerprint
    let request_fingerprint = Developer_host.Command.request_fingerprint
  end

  let submit t ~actor ~run_id ~key ~request ~fresh_source =
    with_host t (fun host ->
      Developer_host.Command.submit
        host
        ~actor
        ~run_id
        ~key
        ~original:request
        ~fresh_source)
  ;;

  let observe t ~actor ~run_id ~key =
    with_host t (fun host -> Developer_host.Command.observe host ~actor ~run_id ~key)
  ;;

  let await_terminal t ~actor ~run_id ~key =
    with_host t (fun host ->
      Developer_host.Command.await_terminal host ~actor ~run_id ~key)
  ;;

  let cancel_and_wait t ~actor ~run_id ~key =
    with_host t (fun host ->
      Developer_host.Command.cancel_and_wait host ~actor ~run_id ~key)
  ;;

  module Repl = struct
    module Original = Developer_host.Repl.Original
    module Instance = Developer_host.Repl.Instance
    module Epoch = Developer_host.Repl.Epoch
    module Revision = Developer_host.Repl.Revision
    module View = Developer_host.Repl.View
    module Submission = Developer_host.Repl.Submission
    module Task_reference = Developer_host.Repl.Task_reference
    module Type_selector = Developer_host.Repl.Type_selector
    module Type_inspection = Developer_host.Repl.Type_inspection
    module Task_reference_page = Developer_host.Repl.Task_reference_page

    module Task = struct
      module Original = Developer_host.Repl.Task.Original

      type view = Developer_host.Repl.Task.view

      let row = Developer_host.Repl.Task.row
      let receipt = Developer_host.Repl.Task.receipt

      let submit t ~actor ~key ~original ~fresh_epoch =
        with_host t (fun host ->
          Developer_host.Repl.Task.submit host ~actor ~key ~original ~fresh_epoch)
      ;;

      let observe t ~actor ~run_id ~key =
        with_host t (fun host ->
          Developer_host.Repl.Task.observe host ~actor ~run_id ~key)
      ;;

      let await_terminal t ~actor ~run_id ~key =
        with_host t (fun host ->
          Developer_host.Repl.Task.await_terminal host ~actor ~run_id ~key)
      ;;

      let cancel_and_wait t ~actor ~run_id ~key =
        with_host t (fun host ->
          Developer_host.Repl.Task.cancel_and_wait host ~actor ~run_id ~key)
      ;;
    end

    let create t ~actor ~run_id ~key ~original ~fresh_source =
      with_host t (fun host ->
        Developer_host.Repl.create host ~actor ~run_id ~key ~original ~fresh_source)
    ;;

    let submit t ~actor ~instance ~epoch ~expected_revision ~key ~source =
      with_host t (fun host ->
        Developer_host.Repl.submit
          host
          ~actor
          ~instance
          ~epoch
          ~expected_revision
          ~key
          ~source)
    ;;

    let observe t ~actor ~instance ~key =
      with_host t (fun host -> Developer_host.Repl.observe host ~actor ~instance ~key)
    ;;

    let inspect_type t ~actor ~instance ~epoch ~key ~statement_index ~selector ~max_bytes =
      with_host t (fun host ->
        Developer_host.Repl.inspect_type
          host
          ~actor
          ~instance
          ~epoch
          ~key
          ~statement_index
          ~selector
          ~max_bytes)
    ;;

    let task_references_page t ~actor ~instance ~epoch ~key ~after ~limit =
      with_host t (fun host ->
        Developer_host.Repl.task_references_page
          host
          ~actor
          ~instance
          ~epoch
          ~key
          ~after
          ~limit)
    ;;

    let cancel_and_wait t ~actor ~instance ~key =
      with_host t (fun host ->
        Developer_host.Repl.cancel_and_wait host ~actor ~instance ~key)
    ;;

    let reset_and_wait t ~actor ~instance ~expected_epoch ~key =
      with_host t (fun host ->
        Developer_host.Repl.reset_and_wait host ~actor ~instance ~expected_epoch ~key)
    ;;

    let close_and_wait t ~actor ~instance ~key =
      with_host t (fun host ->
        Developer_host.Repl.close_and_wait host ~actor ~instance ~key)
    ;;
  end
end
