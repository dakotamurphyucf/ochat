open! Core
module P = Agent_protocol

module Pending_identity = struct
  type t =
    { method_name : string
    ; idempotency_key : P.Idempotency_key.t option
    }

  let of_original command params =
    let idempotency_key =
      match command with
      | P.Command.Session_run_start request -> Some request.key
      | _ ->
        (match params with
         | `Object fields ->
           (match List.Assoc.find fields "idempotency_key" ~equal:String.equal with
            | Some (`String key) -> P.Idempotency_key.of_string key |> Result.ok
            | Some _ | None -> None)
         | _ -> None)
    in
    { method_name = P.Command.method_name command; idempotency_key }
  ;;
end

type pending_command =
  { command : P.Command.t
  ; byte_count : int
  ; identity : P.Initialize.Response.t option
  ; recovery_identity : Pending_identity.t
  }

let has_command_receipt = function
  | P.Command.Prompt_dependencies_update _ -> true
  | P.Command.Session_seed _
  | Session_create _
  | Session_attach _
  | Session_attach_observed _
  | Session_detach _
  | Session_renew_owner _
  | Session_start _
  | Project_create _
  | Project_update _
  | Project_delete _
  | Collection_create _
  | Collection_update _
  | Collection_delete _
  | Session_update_organization _
  | Session_update_metadata _
  | Session_stop _
  | Session_cancel_operation _
  | Session_configuration_update _
  | Session_run_start _
  | Session_send_message _
  | Session_cancel_pending_input _
  | Session_replace_pending_input _
  | Session_compact _
  | Session_edit_history _
  | Session_continue_history _
  | Session_delete_history _
  | Session_reset _
  | Session_rebuild _
  | Session_upgrade_prompt _
  | Session_delete _
  | Session_retained_delete _
  | Session_restore _
  | Session_resume _
  | Permission_respond _
  | Grant_revoke _
  | Job_cancel _
  | Schedule_create _
  | Provider_setup _
  | Provider_observed (Login _ | Logout _)
  | Provider_login_begin _
  | Provider_login_cancel _
  | Provider_logout _
  | Provider_select _
  | Provider_configure_environment _
  | Schedule_cancel _ -> true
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
  | Project_get _
  | Project_list _
  | Collection_get _
  | Collection_list _
  | Activity_list _
  | Session_work _
  | Session_search _
  | Session_search_navigate _
  | Session_runs _
  | Session_run _
  | Session_run_fresh_query _
  | Session_run_fresh_start _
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
  | Provider_status _
  | Provider_observed (Status _)
  | Provider_login_challenge _
  | Ingress_submit _
  | Instructions _
  | Recovery_windows _
  | Recovery_history _
  | Recovery_range _
  | Recovery_asset_read _
  | Recovery_context_facts _
  | Recovery_status _
  | Recovery_owned_notes _
  | Recovery_note_shared_read _
  | Recovery_note_delivery _
  | Recovery_note_shares _
  | Recovery_rollover _
  | Recovery_checkpoint_rollover _
  | Recovery_followup _
  | Goal_query _
  | Recovery_enable _
  | Goal_control _
  | Recurrence_query _
  | Recurrence_control _
  | Authoring _ -> false
;;

let admission_binding command =
  let params =
    match P.Command.params command with
    | `Object fields ->
      `Object
        (List.filter fields ~f:(fun (name, _) ->
           not
             (List.mem
                [ "idempotency_key"; "attachment_id"; "reclaim_token"; "after_sequence" ]
                name
                ~equal:String.equal)))
    | params -> params
  in
  P.Json_codec.canonical_string params
;;

let same_admission first second =
  String.equal (P.Command.method_name first) (P.Command.method_name second)
  &&
  match admission_binding first, admission_binding second with
  | Ok first, Ok second -> String.equal first second
  | Error _, _ | _, Error _ -> true
;;

type t =
  { transport : Transport.t
  ; mutex : Eio.Mutex.t
  ; control_mutex : Eio.Mutex.t
  ; notification_mutex : Eio.Mutex.t
  ; closed : bool Atomic.t
  ; initialization : P.Initialize.Response.t option Atomic.t
  ; mutable developer_capabilities :
      (P.Initialize.Response.t * P.Developer_common.Capabilities.t) option
  ; mutable repl_capabilities :
      (P.Initialize.Response.t * P.Developer_repl_wire.Capabilities.t) option
  ; mutable trace_capabilities :
      (P.Initialize.Response.t * P.Developer_trace_wire.Capabilities.t) option
  ; mutable notification_owner : int option
  ; mutable next_notification_owner : int
  ; mutable pending : pending_command list
  }

let create transport =
  { transport
  ; mutex = Eio.Mutex.create ()
  ; control_mutex = Eio.Mutex.create ()
  ; notification_mutex = Eio.Mutex.create ()
  ; closed = Atomic.make false
  ; initialization = Atomic.make None
  ; developer_capabilities = None
  ; repl_capabilities = None
  ; trace_capabilities = None
  ; notification_owner = None
  ; next_notification_owner = 0
  ; pending = []
  }
;;

let closed_error () =
  Agent_protocol.Error.create
    Interrupted
    ~message:"client connection is closed"
    ~retryable:true
    ()
;;

let admit_initialization (request : P.Initialize.Request.t) response =
  let open Result.Let_syntax in
  let%bind response =
    P.Initialize.Response.of_json (P.Initialize.Response.to_json response)
  in
  if
    P.Version.compare response.selected_version request.protocol_min < 0
    || P.Version.compare response.selected_version request.protocol_max > 0
    || not
         (List.for_all response.enabled_features ~f:(fun feature ->
            List.mem request.features feature ~equal:String.equal))
  then
    Error (P.Error.invalid_request "initialize response exceeds requested capabilities")
  else Ok response
;;

let maximum_pending_commands = 64
let maximum_pending_bytes = 16 * 1024 * 1024

let unknown_outcome = function
  | P.Error.Interrupted | Persistence_error | Internal_error | Journal_corrupt -> true
  | Invalid_request
  | Method_not_found
  | Unauthenticated
  | Permission_denied
  | Session_not_found
  | Organization_not_found
  | Prompt_not_found
  | Workspace_not_found
  | Invalid_state
  | Already_resolved
  | Resource_limit
  | Workspace_unavailable
  | Prompt_unavailable
  | Manifest_unauthorized
  | Approval_required
  | Idempotency_conflict
  | Snapshot_required
  | Operation_not_found
  | Conflict
  | Pending_input_conflict
  | Incompatible_protocol
  | Cursor_expired
  | Blob_unavailable
  | Lease_stale
  | Configuration_invalid
  | Store_locked
  | Store_schema_too_new
  | Migration_required
  | Server_shutting_down
  | Command_queue_full -> false
;;

let unmatched_run_receipt () =
  P.Error.create
    Interrupted
    ~message:"run admission receipt does not match its original request"
    ~retryable:false
    ()
;;

let pending_capacity pending byte_count =
  List.length pending < maximum_pending_commands
  && List.sum (module Int) pending ~f:(fun item -> item.byte_count)
     <= maximum_pending_bytes - byte_count
;;

let with_request_lock t f =
  (* Cancellation is an expected request outcome. Keep it outside use_rw's
     exception boundary so Eio does not poison the mutex and make retained
     uncertain intents inaccessible to receipt reconciliation. *)
  match
    Eio.Mutex.use_rw ~protect:false t.mutex (fun () ->
      match f () with
      | result -> Ok result
      | exception (Eio.Cancel.Cancelled _ as exn) ->
        Error (exn, Stdlib.Printexc.get_raw_backtrace ()))
  with
  | Ok result -> result
  | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
;;

let retained_lifecycle_admission initialized request =
  let module L = P.Session_lifecycle.Retained_delete in
  match initialized with
  | Some (current : P.Initialize.Response.t)
    when List.mem current.enabled_features L.feature ~equal:String.equal ->
    if P.Id.Server.equal current.server_id (P.Session_ref.server_id (L.reference request))
    then Ok ()
    else
      Error (P.Error.invalid_request "retained lifecycle target belongs to another host")
  | Some _ | None ->
    Error
      (P.Error.create
         Incompatible_protocol
         ~message:"retained lifecycle was not negotiated"
         ~retryable:false
         ())
;;

let request_locked t command =
  let open Result.Let_syntax in
  if Atomic.get t.closed
  then Error (closed_error ())
  else if
    has_command_receipt command
    && List.exists t.pending ~f:(fun pending -> same_admission pending.command command)
  then
    Error
      (P.Error.create
         Interrupted
         ~message:
           "an equivalent earlier command remains unresolved; reconcile its receipt \
            before another admission"
         ~retryable:false
         ())
  else (
    let%bind () =
      match command with
      | P.Command.Session_retained_delete request ->
        retained_lifecycle_admission (Atomic.get t.initialization) request
      | Provider_observed request ->
        Provider_observation.admit (Atomic.get t.initialization) request
      | _ -> Ok ()
    in
    let%bind intent =
      if not (has_command_receipt command)
      then Ok None
      else (
        let params = P.Command.params command in
        let%bind () = P.Command_receipt.Request.validate_original_params params in
        let%bind encoded = P.Json_codec.canonical_string params in
        let byte_count = String.length encoded in
        if not (pending_capacity t.pending byte_count)
        then
          Error
            (P.Error.create
               Resource_limit
               ~message:
                 "unresolved command retention budget exhausted; reconcile before \
                  submitting"
               ~retryable:false
               ())
        else
          Ok
            (Some
               { command
               ; byte_count
               ; identity = Atomic.get t.initialization
               ; recovery_identity = Pending_identity.of_original command params
               }))
    in
    Option.iter intent ~f:(fun item -> t.pending <- item :: t.pending);
    let retire () =
      Option.iter intent ~f:(fun item ->
        t.pending
        <- List.filter t.pending ~f:(fun pending -> not (phys_equal pending item)))
    in
    let result =
      match Transport.request t.transport command with
      | Error _ as result -> result
      | Ok value ->
        let dependency_affinity =
          match command, value with
          | ( P.Command.Prompt_dependencies_update request
            , P.Public.Result.Non_history public ) ->
            (match P.Public.Result.Non_history.value public with
             | P.Method_result.Prompt_dependencies_update result ->
               P.Prompt_dependency_selection.Update_result.matches_request result request
             | _ -> false)
          | _, _ -> true
        in
        let lifecycle_affinity =
          match command, value with
          | P.Command.Session_delete request, P.Public.Result.Non_history public ->
            (match P.Public.Result.Non_history.value public with
             | P.Method_result.Session_delete result ->
               P.Id.Session.equal request.session_id result.session_id
             | _ -> false)
          | P.Command.Session_delete _, _ -> false
          | P.Command.Session_retained_delete request, P.Public.Result.Non_history public
            ->
            (match P.Public.Result.Non_history.value public with
             | P.Method_result.Session_retained_delete result ->
               P.Session_lifecycle.Result.matches_retained_delete result request
             | _ -> false)
          | P.Command.Session_retained_delete _, _ -> false
          | _, _ -> true
        in
        let provider_affinity =
          match command with
          | P.Command.Provider_observed request ->
            Provider_observation.response_matches
              ~initialized:(Atomic.get t.initialization)
              request
              value
          | _ -> true
        in
        let run_affinity =
          match command with
          | P.Command.Session_run_start request ->
            Run_receipt_guard.response_matches
              ~initialized:(Atomic.get t.initialization)
              request
              value
          | _ -> true
        in
        if not dependency_affinity
        then
          Error
            (P.Error.create
               Interrupted
               ~message:"dependency update response does not match its original request"
               ~retryable:false
               ())
        else if not lifecycle_affinity
        then
          Error
            (P.Error.create
               Interrupted
               ~message:
                 (match command with
                  | Session_delete _ ->
                    "delete response does not match its original session"
                  | _ -> "retained lifecycle response does not match its original request")
               ~retryable:false
               ())
        else if not provider_affinity
        then
          Error
            (P.Error.create
               Interrupted
               ~message:"provider response does not match its original observation"
               ~retryable:false
               ())
        else if not run_affinity
        then Error (unmatched_run_receipt ())
        else if
          not
            (String.equal
               (P.Command.method_name command)
               (P.Public.Result.method_name value))
        then
          Error
            (P.Error.create
               Interrupted
               ~message:"successful response method does not match the admitted command"
               ~retryable:false
               ())
        else
          P.Public.Result.validate value
          |> Result.map_error ~f:(fun failure ->
            P.Error.create
              Interrupted
              ~message:
                ("successful response failed validation: " ^ failure.P.Error.message)
              ~retryable:false
              ())
          |> Result.map ~f:(fun () -> value)
    in
    (match result with
     | Ok _ -> retire ()
     | Error failure -> if not (unknown_outcome failure.P.Error.code) then retire ());
    match command, result with
    | P.Command.Protocol_initialize request, Ok (P.Public.Result.Non_history value) ->
      (match P.Public.Result.Non_history.value value with
       | Protocol_initialize response ->
         let%bind () = P.Public.Result.validate (P.Public.Result.Non_history value) in
         let%bind response = admit_initialization request response in
         let%bind () =
           match Atomic.get t.initialization with
           | None -> Ok ()
           | Some previous
             when P.Id.Server.equal previous.server_id response.server_id
                  && P.Id.Principal.equal previous.principal.id response.principal.id ->
             Ok ()
           | Some _ ->
             Error
               (P.Error.create
                  Permission_denied
                  ~message:"transport initialization changed host or principal identity"
                  ~retryable:false
                  ())
         in
         Atomic.set t.initialization (Some response);
         t.developer_capabilities <- None;
         t.repl_capabilities <- None;
         t.trace_capabilities <- None;
         result
       | _ -> result)
    | _, _ -> result)
;;

let request t command =
  with_request_lock t (fun () ->
    match command with
    | P.Command.Protocol_initialize _ ->
      Eio.Mutex.use_rw ~protect:false t.control_mutex (fun () ->
        match request_locked t command with
        | value -> Ok value
        | exception (Eio.Cancel.Cancelled _ as exn) ->
          Error (exn, Stdlib.Printexc.get_raw_backtrace ()))
      |> (function
       | Ok value -> value
       | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace)
    | _ -> request_locked t command)
;;

let initialization t = if Atomic.get t.closed then None else Atomic.get t.initialization

let session_admission t ?initialized_as ?required_features command extract =
  with_request_lock t (fun () ->
    let admitted_as = initialization t in
    let still_current =
      Option.for_all initialized_as ~f:(fun expected ->
        Option.exists admitted_as ~f:(phys_equal expected))
    in
    if not still_current
    then
      Error
        (P.Error.create
           Interrupted
           ~message:"connection initialization changed before session attach"
           ~retryable:true
           ())
    else
      let open Result.Let_syntax in
      let%bind () =
        match required_features with
        | None -> Ok ()
        | Some features ->
          if
            Option.exists admitted_as ~f:(fun initialized ->
              List.for_all features ~f:(fun feature ->
                List.mem initialized.enabled_features feature ~equal:String.equal))
          then Ok ()
          else
            Error
              (P.Error.create
                 Incompatible_protocol
                 ~message:"observed lifecycle attachment was not negotiated"
                 ~retryable:false
                 ())
      in
      let%bind result = request_locked t command in
      let%map response = extract result in
      response, admitted_as)
;;

let attach_session_with_identity t ?initialized_as request =
  session_admission t ?initialized_as (Session_attach request) (function
    | Session_attach response -> Ok response
    | _ -> Error (P.Error.invalid_request "unexpected session.attach result"))
;;

let attach_session t ?initialized_as request =
  attach_session_with_identity t ?initialized_as request |> Result.map ~f:fst
;;

let attach_observed_session
      t
      ~(initialized_as : P.Initialize.Response.t)
      (request : P.Session_lifecycle.Observed_attach.t)
  =
  let module L = P.Session_lifecycle in
  let reference = L.Observed_attach.reference request in
  let session_id = P.Session_ref.session_id reference in
  let required_features = [ L.Observed_attach.feature; P.History_budget.feature ] in
  let unexpected () =
    Error (P.Error.invalid_request "observed attachment result did not match its request")
  in
  if not (P.Id.Server.equal initialized_as.server_id (P.Session_ref.server_id reference))
  then Error (P.Error.invalid_request "observed session belongs to a different host")
  else
    session_admission
      t
      ~initialized_as
      ~required_features
      (Session_attach_observed request)
      (function
      | Session_attach_observed response ->
        let attachment = response.attachment in
        (match response.replay with
         | Bounded_snapshot { snapshot; budget } ->
           let fields = P.Public.Snapshot.fields snapshot in
           let lifecycle_matches =
             Option.exists fields.lifecycle ~f:(fun actual ->
               let current = L.Observation.expected actual in
               P.Session_ref.equal (L.Expected.reference current) reference
               && L.Revision.equal
                    (L.Expected.lifecycle_revision current)
                    (L.Expected.lifecycle_revision request.expected)
               && L.Result.Status.equal (L.Observation.status actual) Active
               && L.Result.Admission.equal (L.Observation.admission actual) Automatic)
           in
           if
             P.Id.Session.equal fields.session.id session_id
             && P.Id.Session.equal attachment.session_id session_id
             && P.Session.equal_attachment_mode
                  attachment.mode
                  (L.Observed_attach.Mode.attachment_mode request.mode)
             && Option.is_none attachment.owner_lease
             && Option.is_none response.reclaim_token
             && Int.equal
                  fields.session.generation
                  (L.Expected.generation request.expected)
             && Int64.(fields.revision > L.Expected.session_revision request.expected)
             && Int64.equal fields.latest_event_sequence response.latest_event_sequence
             && budget.max_entries <= request.history_budget.max_entries
             && budget.max_bytes <= request.history_budget.max_bytes
             && lifecycle_matches
           then Ok response
           else unexpected ()
         | Current | Events _ | Snapshot _ -> unexpected ())
      | _ -> unexpected ())
    |> Result.map ~f:fst
;;

let create_session_with_identity t request =
  session_admission t (Session_create request) (function
    | Session_create response -> Ok response
    | _ -> Error (P.Error.invalid_request "unexpected session.create result"))
;;

let developer_error message =
  P.Error.create Incompatible_protocol ~message ~retryable:false ()
;;

let request_developer_transport t ~bound request =
  match Transport.request_developer t.transport ~bound request with
  | Error failure when not (Transport.Developer_response_bound.error_within_bound failure)
    -> Error (developer_error "Developer error response exceeds its bound")
  | result -> result
;;

let developer_initialization t =
  match Atomic.get t.initialization with
  | Some initialization when not (Atomic.get t.closed) -> Ok initialization
  | Some _ | None -> Error (developer_error "Developer requires initialization")
;;

let require_developer_feature initialization feature =
  if
    List.mem
      initialization.P.Initialize.Response.enabled_features
      feature
      ~equal:String.equal
  then Ok ()
  else Error (developer_error "Developer feature was not selected")
;;

let developer_capabilities t =
  with_request_lock t (fun () ->
    let open Result.Let_syntax in
    let%bind initialization = developer_initialization t in
    let%bind () =
      require_developer_feature initialization P.Developer_common.Features.run
    in
    match t.developer_capabilities with
    | Some (source, capabilities) when phys_equal source initialization -> Ok capabilities
    | None | Some _ ->
      let%bind json =
        request_developer_transport
          t
          ~bound:Transport.Developer_response_bound.Bootstrap
          P.Developer_wire.Request.Capabilities
      in
      let%bind capabilities = P.Developer_common.Capabilities.of_json json in
      if
        Atomic.get t.closed
        || not
             (Option.value_map
                (Atomic.get t.initialization)
                ~default:false
                ~f:(phys_equal initialization))
      then Error (developer_error "Developer initialization changed")
      else (
        t.developer_capabilities <- Some (initialization, capabilities);
        Ok capabilities))
;;

let developer_feature = function
  | P.Developer_wire.Request.Capabilities
  | Submit _
  | Observe _
  | Await_terminal _
  | Cancel_and_wait _ -> P.Developer_common.Features.run
  | Approval_list _ | Approval_respond _ | Approval_cancel _ ->
    P.Developer_common.Features.approvals
  | Watch _ | Unwatch _ -> P.Developer_common.Features.events
;;

let developer_view_matches initialization request response =
  let module D = P.Developer_wire in
  let module C = P.Developer_common in
  let same view ~run_id ~key =
    let owner = C.View.owner view in
    P.Id.Server.equal owner.host_id initialization.P.Initialize.Response.server_id
    && P.Id.Principal.equal
         owner.principal_id
         initialization.P.Initialize.Response.principal.id
    && P.Id.Developer_run.equal owner.run_id run_id
    && P.Idempotency_key.equal (C.View.key view) key
  in
  match request, response with
  | D.Request.Submit submit, D.Response.Submit view ->
    same view ~run_id:(C.Submit.run_id submit) ~key:(C.Submit.key submit)
    && P.Developer_receipt.Kind.equal (C.View.kind view) (C.Submit.kind submit)
  | D.Request.Observe lookup, D.Response.Observe (Some view)
  | D.Request.Await_terminal lookup, D.Response.Await_terminal view
  | D.Request.Cancel_and_wait lookup, D.Response.Cancel_and_wait view ->
    same view ~run_id:lookup.run_id ~key:lookup.key
  | D.Request.Observe _, D.Response.Observe None -> true
  | _ -> true
;;

let request_developer t ~limits request =
  with_request_lock t (fun () ->
    let module D = P.Developer_wire in
    let open Result.Let_syntax in
    let%bind initialization = developer_initialization t in
    let%bind () = require_developer_feature initialization (developer_feature request) in
    let%bind capabilities =
      match t.developer_capabilities with
      | Some (source, capabilities) when phys_equal source initialization ->
        Ok capabilities
      | None | Some _ -> Error (developer_error "Developer capabilities are absent")
    in
    if not (phys_equal limits (P.Developer_common.Capabilities.limits capabilities))
    then Error (developer_error "Developer response limits changed")
    else (
      match request with
      | D.Request.Capabilities -> Ok (D.Response.Capabilities capabilities)
      | _ ->
        let method_ = D.Request.method_name request in
        let%bind selected_method = P.Developer_common.Method.of_string method_ in
        let%bind () =
          if P.Developer_common.Capabilities.supports capabilities selected_method
          then Ok ()
          else Error (developer_error "Developer method is not advertised")
        in
        let%bind request =
          D.Request.of_method_and_params
            ~limits
            ~method_
            ~params:(D.Request.params request)
        in
        let%bind json =
          request_developer_transport
            t
            ~bound:(Transport.Developer_response_bound.Installed limits)
            request
        in
        let%bind response = D.Response.of_method_and_json ~limits ~method_ json in
        if
          Atomic.get t.closed
          || (not
                (Option.value_map
                   (Atomic.get t.initialization)
                   ~default:false
                   ~f:(phys_equal initialization)))
          || not (developer_view_matches initialization request response)
        then Error (developer_error "Developer response changed request identity")
        else Ok response))
;;

let request_repl_transport t ~initialization ~bound request =
  match
    Transport.request_repl
      t.transport
      ~max_request_bytes:initialization.P.Initialize.Response.limits.max_request_bytes
      ~bound
      request
  with
  | Ok json
    when String.length (Jsonaf.to_string json)
         > Transport.Repl_response_bound.max_result_bytes bound ->
    Error (developer_error "REPL success response exceeds its bound")
  | Error failure when not (Transport.Repl_response_bound.error_within_bound failure) ->
    Error (developer_error "REPL error response exceeds its bound")
  | result -> result
;;

let repl_capabilities t =
  with_request_lock t (fun () ->
    let module R = P.Developer_repl_wire in
    let open Result.Let_syntax in
    let%bind initialization = developer_initialization t in
    let%bind () = require_developer_feature initialization R.Features.repl in
    match t.repl_capabilities with
    | Some (source, capabilities) when phys_equal source initialization -> Ok capabilities
    | None | Some _ ->
      let%bind json =
        request_repl_transport
          t
          ~initialization
          ~bound:Transport.Repl_response_bound.Bootstrap
          R.Request.Capabilities
      in
      let%bind capabilities = R.Capabilities.of_json json in
      if
        Atomic.get t.closed
        || not
             (Option.value_map
                (Atomic.get t.initialization)
                ~default:false
                ~f:(phys_equal initialization))
      then Error (developer_error "REPL initialization changed")
      else if not (R.Capabilities.supports capabilities "developer.repl.capabilities")
      then Error (developer_error "REPL Capabilities method is not advertised")
      else (
        t.repl_capabilities <- Some (initialization, capabilities);
        Ok capabilities))
;;

let repl_feature = function
  | P.Developer_repl_wire.Request.Watch _ | Unwatch _ ->
    P.Developer_repl_wire.Features.events
  | Capabilities
  | Create _
  | Submit _
  | Observe _
  | Cancel_submission _
  | Inspect_type _
  | Complete _
  | Task_references_page _
  | Task_submit _
  | Task_observe _
  | Task_await_terminal _
  | Task_cancel_and_wait _
  | Reset_and_wait _
  | Close_and_wait _ -> P.Developer_repl_wire.Features.repl
  | Close_observed_epoch_and_wait _ -> P.Developer_repl_wire.Features.close_observed_epoch
;;

let repl_response_matches initialization request response =
  let module R = P.Developer_repl_wire in
  let owner_matches view ~key ~run_id =
    let owner = R.Task_view.owner view in
    P.Id.Server.equal owner.host_id initialization.P.Initialize.Response.server_id
    && P.Id.Principal.equal
         owner.principal_id
         initialization.P.Initialize.Response.principal.id
    && P.Id.Developer_run.equal owner.run_id run_id
    && P.Idempotency_key.equal (R.Task_view.key view) key
  in
  let task_key_matches view ~key =
    let owner = R.Task_view.owner view in
    P.Id.Server.equal owner.host_id initialization.P.Initialize.Response.server_id
    && P.Id.Principal.equal
         owner.principal_id
         initialization.P.Initialize.Response.principal.id
    && P.Idempotency_key.equal (R.Task_view.key view) key
  in
  match request, response with
  | R.Request.Capabilities, R.Response.Capabilities _ -> true
  | Create create, Create view ->
    P.Id.Developer_run.equal (R.Create.run_id create) (R.View.run_id view)
  | Submit submit, Submit submission ->
    R.Wire_id.Epoch.equal (R.Submit.epoch submit) (R.Submission.epoch submission)
  | Complete request, Complete page ->
    R.Wire_id.Revision.equal
      (R.Completion_request.expected_revision request)
      (R.Completion_page.revision page)
    && List.length (R.Completion_page.names page) <= R.Completion_request.limit request
    && List.for_all (R.Completion_page.names page) ~f:(fun name ->
      String.is_prefix name ~prefix:(R.Completion_request.prefix request))
  | Observe _, Observe _
  | Cancel_submission _, Cancel_submission _
  | Inspect_type _, Inspect_type _
  | Task_references_page _, Task_references_page _ -> true
  | Task_submit submit, Task_submit view ->
    task_key_matches view ~key:(R.Task_submit.key submit)
  | Task_observe lookup, Task_observe (Some view)
  | Task_await_terminal lookup, Task_await_terminal view
  | Task_cancel_and_wait lookup, Task_cancel_and_wait view ->
    owner_matches view ~key:lookup.key ~run_id:lookup.run_id
  | Task_observe _, Task_observe None -> true
  | Reset_and_wait current, Reset_and_wait view ->
    R.Wire_id.Instance.equal (R.Current_epoch.instance current) (R.View.instance view)
  | Close_and_wait _, Close_and_wait
  | Close_observed_epoch_and_wait _, Close_observed_epoch_and_wait
  | Watch _, Watch
  | Unwatch _, Unwatch -> true
  | Capabilities, _
  | Create _, _
  | Submit _, _
  | Observe _, _
  | Cancel_submission _, _
  | Inspect_type _, _
  | Complete _, _
  | Task_references_page _, _
  | Task_submit _, _
  | Task_observe _, _
  | Task_await_terminal _, _
  | Task_cancel_and_wait _, _
  | Reset_and_wait _, _
  | Close_and_wait _, _
  | Close_observed_epoch_and_wait _, _
  | Watch _, _
  | Unwatch _, _ -> false
;;

let request_repl t ~limits request =
  with_request_lock t (fun () ->
    let module R = P.Developer_repl_wire in
    let open Result.Let_syntax in
    let%bind initialization = developer_initialization t in
    let%bind () = require_developer_feature initialization (repl_feature request) in
    let%bind capabilities =
      match t.repl_capabilities with
      | Some (source, capabilities) when phys_equal source initialization ->
        Ok capabilities
      | None | Some _ -> Error (developer_error "REPL capabilities are absent")
    in
    if not (phys_equal limits (R.Capabilities.limits capabilities))
    then Error (developer_error "REPL response limits changed")
    else (
      let method_ = R.Request.method_name request in
      let%bind () =
        if R.Capabilities.supports capabilities method_
        then Ok ()
        else Error (developer_error "REPL method is not advertised")
      in
      match request with
      | R.Request.Capabilities -> Ok (R.Response.Capabilities capabilities)
      | _ ->
        let%bind request =
          R.Request.of_method_and_params
            ~limits
            ~method_
            ~params:(R.Request.params request)
        in
        let%bind json =
          request_repl_transport
            t
            ~initialization
            ~bound:(Transport.Repl_response_bound.Installed limits)
            request
        in
        let%bind response = R.Response.of_method_and_json ~limits ~method_ json in
        if
          Atomic.get t.closed
          || (not
                (Option.value_map
                   (Atomic.get t.initialization)
                   ~default:false
                   ~f:(phys_equal initialization)))
          || not (repl_response_matches initialization request response)
        then Error (developer_error "REPL response changed request identity")
        else Ok response))
;;

let request_trace_transport t ~initialization ~bound request =
  let module T = Transport.Trace_response_bound in
  match
    Transport.request_trace
      t.transport
      ~max_request_bytes:initialization.P.Initialize.Response.limits.max_request_bytes
      ~bound
      request
  with
  | Ok json when String.length (Jsonaf.to_string json) > T.max_result_bytes bound ->
    Error (developer_error "trace success response exceeds its bound")
  | Error failure when not (T.error_within_bound failure) ->
    Error (developer_error "trace error response exceeds its bound")
  | result -> result
;;

let trace_capabilities t =
  with_request_lock t (fun () ->
    let module T = P.Developer_trace_wire in
    let open Result.Let_syntax in
    let%bind initialization = developer_initialization t in
    let%bind () = require_developer_feature initialization T.Features.trace in
    match t.trace_capabilities with
    | Some (source, capabilities) when phys_equal source initialization -> Ok capabilities
    | None | Some _ ->
      let%bind json =
        request_trace_transport
          t
          ~initialization
          ~bound:Transport.Trace_response_bound.Bootstrap
          T.Request.Capabilities
      in
      let%bind capabilities = T.Capabilities.of_json json in
      let installed method_ =
        List.mem (T.Capabilities.methods capabilities) method_ ~equal:String.equal
      in
      if
        Atomic.get t.closed
        || not
             (Option.value_map
                (Atomic.get t.initialization)
                ~default:false
                ~f:(phys_equal initialization))
      then Error (developer_error "trace initialization changed")
      else if
        not
          (installed (T.Request.method_name T.Request.Capabilities)
           && List.for_all T.Request.supported_methods ~f:installed)
      then Error (developer_error "trace Capabilities/Page methods are not installed")
      else (
        t.trace_capabilities <- Some (initialization, capabilities);
        Ok capabilities))
;;

let request_trace t ~limits request =
  with_request_lock t (fun () ->
    let module T = P.Developer_trace_wire in
    let open Result.Let_syntax in
    let%bind initialization = developer_initialization t in
    let%bind () = require_developer_feature initialization T.Features.trace in
    let%bind capabilities =
      match t.trace_capabilities with
      | Some (source, capabilities) when phys_equal source initialization ->
        Ok capabilities
      | None | Some _ -> Error (developer_error "trace capabilities are absent")
    in
    if not (phys_equal limits (T.Capabilities.limits capabilities))
    then Error (developer_error "trace response limits changed")
    else (
      let method_ = T.Request.method_name request in
      if not (List.mem (T.Capabilities.methods capabilities) method_ ~equal:String.equal)
      then Error (developer_error "trace method is not advertised")
      else (
        match request with
        | T.Request.Capabilities -> Ok (T.Response.Capabilities capabilities)
        | T.Request.Page _ ->
          let%bind request =
            T.Request.of_method_and_params
              ~limits
              ~method_
              ~params:(T.Request.params request)
          in
          let%bind json =
            request_trace_transport
              t
              ~initialization
              ~bound:(Transport.Trace_response_bound.Installed limits)
              request
          in
          let%bind response = T.Response.of_method_and_json ~limits ~method_ json in
          if
            Atomic.get t.closed
            || not
                 (Option.value_map
                    (Atomic.get t.initialization)
                    ~default:false
                    ~f:(phys_equal initialization))
          then Error (developer_error "trace initialization changed during page")
          else Ok response)))
;;

module Repl_control = struct
  type t =
    | Cancel_submission of P.Developer_repl_wire.Lookup.t
    | Task_cancel_and_wait of P.Developer_common.Lookup.t
end

let request_repl_control t ~initialized_as ~limits control =
  let module R = P.Developer_repl_wire in
  let request =
    match control with
    | Repl_control.Cancel_submission lookup -> R.Request.Cancel_submission lookup
    | Task_cancel_and_wait lookup -> R.Request.Task_cancel_and_wait lookup
  in
  if not (Eio.Mutex.try_lock t.control_mutex)
  then
    Error
      (P.Error.create
         Resource_limit
         ~message:"REPL cancellation control lane is busy"
         ~retryable:true
         ())
  else
    Exn.protect
      ~finally:(fun () -> Eio.Mutex.unlock t.control_mutex)
      ~f:(fun () ->
        let open Result.Let_syntax in
        let current () =
          if
            Atomic.get t.closed
            || not
                 (Option.value_map
                    (Atomic.get t.initialization)
                    ~default:false
                    ~f:(phys_equal initialized_as))
          then Error (developer_error "REPL initialization changed")
          else Ok ()
        in
        let%bind () = current () in
        let%bind () = require_developer_feature initialized_as R.Features.repl in
        let%bind capabilities =
          match t.repl_capabilities with
          | Some (source, capabilities) when phys_equal source initialized_as ->
            Ok capabilities
          | None | Some _ -> Error (developer_error "REPL capabilities are absent")
        in
        if not (phys_equal limits (R.Capabilities.limits capabilities))
        then Error (developer_error "REPL response limits changed")
        else (
          let method_ = R.Request.method_name request in
          let%bind () =
            if R.Capabilities.supports capabilities method_
            then Ok ()
            else Error (developer_error "REPL method is not advertised")
          in
          let%bind request =
            R.Request.of_method_and_params
              ~limits
              ~method_
              ~params:(R.Request.params request)
          in
          let%bind json =
            request_repl_transport
              t
              ~initialization:initialized_as
              ~bound:(Transport.Repl_response_bound.Installed limits)
              request
          in
          let%bind response = R.Response.of_method_and_json ~limits ~method_ json in
          let%bind () = current () in
          if
            Option.value_map
              t.repl_capabilities
              ~default:false
              ~f:(fun (source, installed) ->
                phys_equal source initialized_as
                && phys_equal installed capabilities
                && phys_equal (R.Capabilities.limits installed) limits
                && R.Capabilities.supports installed method_)
            && repl_response_matches initialized_as request response
          then Ok response
          else Error (developer_error "REPL response changed request identity")))
;;

type notification_lease =
  { connection : t
  ; owner : int
  ; released : unit Eio.Promise.t
  ; release_resolver : unit Eio.Promise.u
  ; mutable reading : bool
  ; mutable release_requested : bool
  }

let claim_notifications t =
  Eio.Mutex.use_rw ~protect:true t.notification_mutex (fun () ->
    if Atomic.get t.closed
    then Error (closed_error ())
    else (
      match t.notification_owner with
      | Some _ ->
        Error
          (P.Error.create
             Invalid_state
             ~message:"connection already has a notification consumer"
             ~retryable:false
             ())
      | None ->
        let owner = t.next_notification_owner in
        t.next_notification_owner <- owner + 1;
        t.notification_owner <- Some owner;
        let released, release_resolver = Eio.Promise.create () in
        Ok
          { connection = t
          ; owner
          ; released
          ; release_resolver
          ; reading = false
          ; release_requested = false
          }))
;;

let release_notifications lease =
  let t = lease.connection in
  Eio.Mutex.use_rw ~protect:true t.notification_mutex (fun () ->
    lease.release_requested <- true;
    ignore (Eio.Promise.try_resolve lease.release_resolver ());
    match t.notification_owner with
    | Some owner when Int.equal owner lease.owner && not lease.reading ->
      t.notification_owner <- None
    | Some _ | None -> ())
;;

let next_owned_notification lease =
  let t = lease.connection in
  let admission =
    Eio.Mutex.use_rw ~protect:true t.notification_mutex (fun () ->
      if lease.reading
      then
        Error
          (P.Error.create
             Invalid_state
             ~message:"notification lease already has an active reader"
             ~retryable:false
             ())
      else if
        Atomic.get t.closed
        || lease.release_requested
        || not (Option.equal Int.equal t.notification_owner (Some lease.owner))
      then Ok false
      else (
        lease.reading <- true;
        Ok true))
  in
  Result.bind admission ~f:(fun admitted ->
    if not admitted
    then Ok None
    else
      Exn.protect
        ~finally:(fun () ->
          Eio.Mutex.use_rw ~protect:true t.notification_mutex (fun () ->
            lease.reading <- false;
            if
              lease.release_requested
              && Option.equal Int.equal t.notification_owner (Some lease.owner)
            then t.notification_owner <- None))
        ~f:(fun () ->
          Eio.Fiber.first
            (fun () ->
               Eio.Promise.await lease.released;
               Ok None)
            (fun () -> Ok (Transport.next_notification t.transport))))
;;

let next_notification t =
  match claim_notifications t with
  | Error _ -> None
  | Ok lease ->
    Exn.protect
      ~f:(fun () -> Result.ok (next_owned_notification lease) |> Option.join)
      ~finally:(fun () -> release_notifications lease)
;;

let close t =
  if Atomic.compare_and_set t.closed false true then Transport.close t.transport
;;

let non_history_response = function
  | Ok (Agent_protocol.Public.Result.Non_history value) ->
    Ok (Agent_protocol.Public.Result.Non_history.value value)
  | Ok (Private_provider_challenge _) ->
    Error
      (Agent_protocol.Error.invalid_request
         "private provider challenge requires an explicit private consumer")
  | Ok (Session_get _ | Session_attach _ | Session_attach_observed _ | Session_create _)
    -> Error (Agent_protocol.Error.invalid_request "unexpected history-bearing result")
  | Error _ as failure -> failure
;;

let request_without_history t command = non_history_response (request t command)

module Selection_guard = struct
  type t =
    { initialized_as : P.Initialize.Response.t
    ; still_selected : unit -> bool
    }

  let create ~initialized_as ~still_selected = { initialized_as; still_selected }
end

let selection_changed () =
  P.Error.create
    Interrupted
    ~message:"session command selection or connection changed"
    ~retryable:false
    ()
;;

let selection_is_current t (guard : Selection_guard.t) =
  Option.exists (initialization t) ~f:(phys_equal guard.initialized_as)
  && guard.still_selected ()
;;

let request_selected_control t ~guard command =
  match command with
  | P.Command.Session_continue_history _ | Session_cancel_operation _ | Session_compact _
    ->
    with_request_lock t (fun () ->
      if selection_is_current t guard
      then non_history_response (request_locked t command)
      else Error (selection_changed ()))
  | _ -> Error (P.Error.invalid_request "expected selected session control")
;;

module Selected_session = struct
  module Policy = Selected_session_policy

  type access = Policy.access

  let read = Policy.read
  let write ?feature () = Policy.write ?feature ()
  let permission = Policy.permission
  let organize = Policy.organize
  let stop = Policy.stop
  let prompt_catalog = Policy.prompt_catalog
  let prompt_upgrade = Policy.prompt_upgrade
  let note_delivery_management = Policy.note_delivery_management ~writes:false

  type connection = t

  type t =
    { connection : connection
    ; guard : Selection_guard.t
    ; mode : P.Session.attachment_mode
    ; session : P.Session_ref.t
    ; attachment_id : P.Id.Attachment.t
    ; verify_dispatch : (unit -> (unit, P.Error.t) result) option
    }

  let create connection ~guard ~mode ~session ~attachment_id =
    { connection; guard; mode; session; attachment_id; verify_dispatch = None }
  ;;

  let with_dispatch_verification t ~verify = { t with verify_dispatch = Some verify }
  let is_current t = selection_is_current t.connection t.guard
  let admitted_as t = t.guard.initialized_as

  let require t access =
    if is_current t
    then Policy.check access t.guard.initialized_as t.mode
    else Error (selection_changed ())
  ;;

  let request_with_access t access command =
    let open Result.Let_syntax in
    with_request_lock t.connection (fun () ->
      let%bind () = require t access in
      let%bind () =
        match t.verify_dispatch with
        | None -> Ok ()
        | Some verify ->
          let%bind () = verify () in
          require t access
      in
      let result = non_history_response (request_locked t.connection command) in
      (* Discard read results after selection retirement. Mutation results
         still belong to the original admitted request and its receipt. *)
      if access.Policy.writes || is_current t
      then result
      else Error (selection_changed ()))
  ;;

  let request t command =
    let%bind.Result access =
      Policy.for_command ~session:t.session ~attachment_id:t.attachment_id command
    in
    request_with_access t access command
  ;;

  let request_occurrence_run
        t
        (occurrence : P.Recurrence_query.Occurrence_id.t)
        ~attempt
        ~target
    =
    let module Q = P.Recurrence_query in
    let open Result.Let_syntax in
    let request_history =
      P.Command.Recurrence_query
        { session = occurrence.definition.controller
        ; attachment_id = Some t.attachment_id
        ; selector = History occurrence.definition.recurrence_id
        }
    in
    let%bind response = request t request_history in
    let observed =
      match response with
      | Recurrence_query (History (Available history))
        when P.Session_ref.equal history.basis.session t.session
             && P.Id.Recurrence.equal
                  history.value.entry.id
                  occurrence.definition.recurrence_id ->
        let open Option.Let_syntax in
        let%bind row =
          List.find history.value.occurrences ~f:(fun (row : Q.Occurrence.t) ->
            Q.Occurrence_id.equal row.nominal.occurrence occurrence)
        in
        let%map item =
          List.find row.attempts ~f:(fun (item : Q.Attempt.t) ->
            Int.equal item.number attempt)
        in
        item.target
      | _ -> None
    in
    match (target : Q.Target.t), observed with
    | Visible { session; run = Some run; _ }, Some (Visible visible)
      when P.Id.Server.equal
             (P.Session_ref.server_id session)
             (P.Session_ref.server_id t.session)
           && P.Session_ref.equal session visible.session
           && Option.exists visible.run ~f:(fun current ->
             P.Id.Run.equal current.id run.id) ->
      let access = read ~feature:Q.Features.inspect () in
      request_with_access t access (P.Command.Session_run { session; run_id = run.id })
      |> Result.map ~f:Option.some
    | _ -> Ok None
  ;;

  let pending_commands t =
    Eio.Mutex.use_ro t.connection.mutex (fun () -> t.connection.pending)
  ;;
end

type recovery_command =
  | Enable of P.Recovery_query.Enable.t
  | List_windows of P.Recovery_query.List_windows.t
  | Query_history of P.Recovery_history_request.t
  | Read_text of P.Recovery_text_range.t
  | Read_asset of P.Recovery_asset_read.t
  | Inspect_context_facts of P.Recovery_context_facts.t
  | Inspect_rollover of P.Recovery_rollover_control.Inspect.t
  | Request_rollover of P.Recovery_rollover_control.Request.t
  | Checkpoint_and_rollover of P.Recovery_rollover_control.Checkpoint_request.t
  | Control_followup of P.Recovery_followup.t
  | Note_delivery of Agent_protocol.Recovery_note_delivery_control.Request.t
  | Note_shares of P.Recovery_note_share_control.Request.t

let recovery_command = function
  | Enable request -> P.Command.Recovery_enable request
  | List_windows request -> P.Command.Recovery_windows request
  | Query_history request -> P.Command.Recovery_history request
  | Read_text request -> P.Command.Recovery_range request
  | Read_asset request -> P.Command.Recovery_asset_read request
  | Inspect_context_facts request -> P.Command.Recovery_context_facts request
  | Inspect_rollover request -> P.Command.Recovery_status request
  | Request_rollover request -> P.Command.Recovery_rollover request
  | Checkpoint_and_rollover request -> P.Command.Recovery_checkpoint_rollover request
  | Control_followup request -> P.Command.Recovery_followup request
  | Note_delivery request -> P.Command.Recovery_note_delivery request
  | Note_shares request -> P.Command.Recovery_note_shares request
;;

let request_selected_recovery selected command =
  Selected_session.request selected (recovery_command command)
;;

let request_recovery t ~initialized_as command =
  let command = recovery_command command in
  let check () =
    if Option.exists (initialization t) ~f:(phys_equal initialized_as)
    then Ok ()
    else
      Error
        (P.Error.create
           Interrupted
           ~message:"recovery connection changed"
           ~retryable:false
           ())
  in
  with_request_lock t (fun () ->
    let open Result.Let_syntax in
    let%bind () = check () in
    let%bind result = non_history_response (request_locked t command) in
    let%map () = check () in
    result)
;;

let delete_retained_session t ~initialized_as request =
  with_request_lock t (fun () ->
    if not (Option.exists (initialization t) ~f:(phys_equal initialized_as))
    then
      Error
        (P.Error.create
           Interrupted
           ~message:
             "connection initialization changed before retained lifecycle admission"
           ~retryable:false
           ())
    else (
      match non_history_response (request_locked t (Session_retained_delete request)) with
      | Ok (Session_retained_delete result) -> Ok result
      | Ok _ ->
        Error (P.Error.invalid_request "unexpected session.retained_delete result")
      | Error _ as failure -> failure))
;;

let request_provider_observed t ~initialized_as request =
  with_request_lock t (fun () ->
    if Option.exists (initialization t) ~f:(phys_equal initialized_as)
    then non_history_response (request_locked t (Provider_observed request))
    else
      Error
        (P.Error.create
           Interrupted
           ~message:"connection initialization changed before provider admission"
           ~retryable:false
           ()))
;;

let pending_identity pending = pending.recovery_identity
let pending_commands t = Eio.Mutex.use_ro t.mutex (fun () -> t.pending)

let same_pending_authority item current =
  match item.identity, current with
  | Some original, Some (current : P.Initialize.Response.t) ->
    P.Id.Server.equal original.server_id current.server_id
    && P.Id.Principal.equal original.principal.id current.principal.id
    &&
      (match item.command with
      | Session_retained_delete _ | Provider_observed _ ->
        String.equal
          original.principal.authentication_kind
          current.principal.authentication_kind
      | _ -> true)
  | None, _ | _, None -> false
;;

let adopt_pending t pending =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    let same_identity item = same_pending_authority item (initialization t) in
    if Atomic.get t.closed
    then Error (closed_error ())
    else if not (List.for_all pending ~f:same_identity)
    then
      Error
        (P.Error.create
           Permission_denied
           ~message:"pending commands belong to another host or principal"
           ~retryable:false
           ())
    else (
      let combined =
        List.fold pending ~init:t.pending ~f:(fun existing item ->
          if List.exists existing ~f:(fun retained -> phys_equal retained item)
          then existing
          else item :: existing)
      in
      if
        List.length combined > maximum_pending_commands
        || List.sum (module Int) combined ~f:(fun item -> item.byte_count)
           > maximum_pending_bytes
      then
        Error
          (P.Error.create
             Resource_limit
             ~message:"unresolved command adoption exceeds retention budget"
             ~retryable:false
             ())
      else (
        t.pending <- combined;
        Ok ())))
;;

let retained_receipt_matches_request
      (request : P.Session_lifecycle.Retained_delete.t)
      receipt
  =
  let expected_session =
    P.Session_lifecycle.Retained_delete.reference request |> P.Session_ref.session_id
  in
  match request.policy, receipt with
  | Remove, P.Command_receipt.Deleted_session session_id ->
    P.Id.Session.equal expected_session session_id
  | Archive, Session_mutation { session_id; mutation } ->
    P.Id.Session.equal expected_session session_id
    && Int64.equal
         mutation.revision
         (P.Session_lifecycle.Expected.session_revision request.expected)
  | _, _ -> false
;;

let reconcile t pending =
  (* A concurrent adopter reads this ledger under the same request lock.
     Keep the terminal receipt and retirement in one admission interval. *)
  with_request_lock t (fun () ->
    let open Result.Let_syntax in
    let current = initialization t in
    let%bind () =
      if same_pending_authority pending current
      then Ok ()
      else
        Error
          (P.Error.create
             Permission_denied
             ~message:"receipt reconciliation requires the original host and principal"
             ~retryable:false
             ())
    in
    let%bind () =
      match pending.command with
      | Session_retained_delete request -> retained_lifecycle_admission current request
      | Provider_observed request -> Provider_observation.admit current request
      | _ -> Ok ()
    in
    let query =
      P.Command_receipt.Request.
        { method_name = P.Command.method_name pending.command
        ; original_params = P.Command.params pending.command
        }
    in
    let%bind result = non_history_response (request_locked t (Command_receipt query)) in
    match result with
    | Command_receipt receipt ->
      let%bind () =
        match pending.command, receipt with
        | ( P.Command.Prompt_dependencies_update request
          , P.Command_receipt.Committed (Prompt_dependencies_updated result) ) ->
          if P.Prompt_dependency_selection.Update_result.matches_request result request
          then Ok ()
          else
            Error
              (P.Error.create
                 Interrupted
                 ~message:"dependency receipt does not match its original request"
                 ~retryable:false
                 ())
        | P.Command.Prompt_dependencies_update _, P.Command_receipt.Committed _ ->
          Error
            (P.Error.create
               Interrupted
               ~message:"unexpected committed dependency receipt"
               ~retryable:false
               ())
        | Session_resume request, Committed outcome ->
          let expected = P.Session_lifecycle.Request.expected request in
          (match outcome with
           | Session_mutation { session_id; mutation }
             when P.Id.Session.equal
                    session_id
                    (P.Session_ref.session_id
                       (P.Session_lifecycle.Expected.reference expected))
                  && Int64.equal
                       mutation.revision
                       (P.Session_lifecycle.Expected.session_revision expected) -> Ok ()
           | _ ->
             Error
               (P.Error.create
                  Interrupted
                  ~message:"Resume receipt does not match the selected session revision."
                  ~retryable:false
                  ()))
        | Session_delete request, Committed receipt ->
          (match receipt with
           | Deleted_session session_id
             when P.Id.Session.equal request.session_id session_id -> Ok ()
           | _ ->
             Error
               (P.Error.create
                  Interrupted
                  ~message:"delete receipt does not match its original session"
                  ~retryable:false
                  ()))
        | Session_retained_delete request, Committed receipt ->
          if retained_receipt_matches_request request receipt
          then Ok ()
          else
            Error
              (P.Error.create
                 Interrupted
                 ~message:"retained lifecycle receipt does not match its original request"
                 ~retryable:false
                 ())
        | Provider_observed request, Committed outcome ->
          if Provider_observation.receipt_matches request outcome
          then Ok ()
          else
            Error
              (P.Error.create
                 Interrupted
                 ~message:"provider receipt does not match its original observation"
                 ~retryable:false
                 ())
        | Session_run_start request, Committed outcome ->
          if Run_receipt_guard.receipt_matches ~initialized:current request outcome
          then Ok ()
          else Error (unmatched_run_receipt ())
        | _, _ -> Ok ()
      in
      (match receipt with
       | Committed _ | Failed _ ->
         t.pending <- List.filter t.pending ~f:(fun item -> not (phys_equal item pending))
       | Missing | Unavailable | Pending _ -> ());
      Ok receipt
    | _ -> Error (P.Error.invalid_request "unexpected command receipt response"))
;;

let abandon_pending t pending =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    t.pending <- List.filter t.pending ~f:(fun item -> not (phys_equal item pending)))
;;
