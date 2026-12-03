open! Core
module P = Agent_protocol
module A = Agent_session

type t =
  { principal : P.Principal.t
  ; operator_input_checkpoint : bool
  ; server_id : P.Id.Server.t
  ; read : P.Id.Session.t -> (A.Session_state.t, P.Error.t) result
  ; pagination : Pagination.t
  }

let denied () =
  Error
    (P.Error.create
       Permission_denied
       ~message:"run inspection requires current transcript and security visibility"
       ~retryable:false
       ())
;;

let has_scope principal =
  P.Principal.has_scope principal View_session_transcript
  && P.Principal.has_scope principal View_security_state
;;

let can_view principal ~run_owner =
  has_scope principal
  && (P.Id.Principal.equal run_owner principal.P.Principal.id
      || P.Principal.has_scope principal Administer_configuration)
;;

let create ?(operator_input_checkpoint = false) principal ~server_id ~read ~pagination =
  if has_scope principal
  then Ok { principal; operator_input_checkpoint; server_id; read; pagination }
  else denied ()
;;

let visible t (run : P.Run.t) =
  can_view t.principal ~run_owner:run.principal_id
  &&
  match run.lifecycle with
  | Waiting wake ->
    t.operator_input_checkpoint || Option.is_none (P.Run_wake.operator_input wake)
  | Admitted | Active | Terminal _ -> true
;;

let read t reference =
  let open Result.Let_syntax in
  if not (P.Id.Server.equal (P.Session_ref.server_id reference) t.server_id)
  then Error (P.Error.invalid_request "run reference belongs to another host")
  else (
    let session_id = P.Session_ref.session_id reference in
    let%bind state = t.read session_id in
    if
      P.Id.Session.equal state.A.Session_state.identity.session_id session_id
      && Authorization.session_visible_to t.principal (A.Session_state.summary state)
    then Ok state
    else denied ())
;;

let index state = Option.value state.A.Session_state.run_state ~default:A.Run_state.empty

let result_references state index (run : P.Run.t) =
  let open Result.Let_syntax in
  let owned_job id generation attempt =
    List.exists run.terminal_work ~f:(fun proof ->
      Int.equal proof.P.Run_work.Terminal.work.generation generation
      && P.Run_work.Key.equal proof.work.key (Retained (Job { id; attempt })))
  in
  let%bind current =
    state.A.Session_state.jobs
    |> List.filter ~f:(fun job -> owned_job job.P.Job.id job.generation job.attempt)
    |> List.fold_result ~init:[] ~f:(fun references job ->
      let%bind result = P.Job.terminal_result job in
      match result with
      | None -> Ok references
      | Some _ ->
        let%map reference = P.Run_result_reference.of_job job in
        reference :: references)
  in
  let%bind retained =
    A.Run_state.job_deliveries index
    |> List.filter ~f:(fun carrier ->
      P.Id.Run.equal (A.Run_job_delivery.run_id carrier) run.id
      && P.Run_source.equal (A.Run_job_delivery.source carrier) run.source)
    |> List.map ~f:(fun carrier ->
      let frame = A.Run_job_delivery.frame carrier in
      let%bind reference =
        P.Job_result_reference.of_completion
          frame.result
          ~session_id:frame.session_id
          ~job_id:frame.job_id
          ~generation:frame.generation
          ~attempt:frame.attempt
      in
      P.Run_result_reference.of_job_result reference)
    |> Result.all
  in
  let completed =
    match run.lifecycle with
    | Terminal (Completed (Some reference)) -> [ reference ]
    | Admitted | Active | Waiting _
    | Terminal (Completed None | Failed _ | Cancelled | Limited | Interrupted) -> []
  in
  Ok
    (List.fold
       (completed @ retained @ current)
       ~init:[]
       ~f:(fun references reference ->
         if List.exists references ~f:(P.Run_result_reference.equal reference)
         then references
         else reference :: references)
     |> List.rev)
;;

module Current_permission = struct
  type t =
    { offer : P.Permission.t
    ; invocation_origin : P.Inference_origin.t option
    }

  let find (state : A.Session_state.t) =
    match state.lifecycle.observed with
    | Waiting_for_permission id ->
      Option.map
        (List.find state.permissions ~f:(fun offer ->
           P.Id.Permission.equal offer.id id
           && P.Id.Session.equal offer.session_id state.identity.session_id
           && Int.equal offer.generation state.identity.generation
           && P.Permission.equal_state offer.state Pending))
        ~f:(fun offer ->
          let invocation_origin =
            match offer.owner with
            | Operation _ -> None
            | Invocation id ->
              (* Model tools are attributed at actor admission, even when only
                 their parent operation appears in the Run's owned work. *)
              List.find_map state.invocations ~f:(fun invocation ->
                if
                  P.Id.Invocation.equal id invocation.context.id
                  && P.Id.Session.equal offer.session_id invocation.context.session_id
                  && Int.equal offer.generation invocation.context.generation
                then (
                  match invocation.status with
                  | Admitted | Dispatching -> invocation.inference_origin
                  | Resolved _ | Published _ -> None)
                else None)
          in
          { offer; invocation_origin })
    | _ -> None
  ;;

  let for_run t (run : P.Run.t) =
    let directly_owned =
      let key : P.Run_work.Key.t =
        match t.offer.owner with
        | Operation id -> Operation id
        | Invocation id -> Retained (Invocation id)
      in
      List.exists run.owned_work ~f:(fun work ->
        Int.equal work.generation t.offer.generation && P.Run_work.Key.equal work.key key)
    in
    let owned =
      directly_owned
      || Option.exists t.invocation_origin ~f:(function
        | Unbound -> false
        | Run id -> P.Id.Run.equal id run.id)
    in
    match run.lifecycle with
    | Terminal _ -> None
    | Admitted | Active | Waiting _ ->
      Option.some_if
        (Int.equal run.source.generation t.offer.generation && owned)
        t.offer.id
  ;;
end

let view t reference state index current_permission (run : P.Run.t) =
  let open Result.Let_syntax in
  let%bind () =
    if
      P.Session_ref.equal run.session reference
      && P.Id.Server.equal (P.Session_ref.server_id run.session) t.server_id
    then Ok ()
    else Error (P.Error.invalid_request "retained run belongs to another session host")
  in
  let receipts =
    List.filter (A.Run_state.receipts index) ~f:(fun receipt ->
      P.Id.Run.equal receipt.P.Run_receipt.run_id run.id)
  in
  let receipt kind =
    List.find receipts ~f:(fun receipt -> P.Run_receipt.Kind.equal receipt.kind kind)
  in
  let%bind pending_action =
    List.fold (A.Run_state.intents index) ~init:(Ok None) ~f:(fun accumulated intent ->
      let%bind previous = accumulated in
      if
        P.Id.Run.equal intent.A.Run_intent.receipt.run_id run.id
        && A.Run_intent.Disposition.equal intent.disposition Pending
      then P.Run_action.combine previous (Some intent.action)
      else Ok previous)
  in
  let%bind result_references = result_references state index run in
  let%bind view =
    P.Run_query.View.create
      ~run
      ~result_references
      ~pending_action
      ~admission_receipt:(receipt Admission)
      ~terminal_receipt:(receipt Terminal)
      ~session_revision:state.counters.revision
      ~event_sequence:state.counters.event_sequence
  in
  match
    Option.bind current_permission ~f:(fun current ->
      Current_permission.for_run current run)
  with
  | None -> Ok view
  | Some permission -> P.Run_query.View.with_current_permission view permission
;;

let list t (request : P.Run_query.Request.t) =
  let open Result.Let_syntax in
  let%bind state = read t request.session in
  let index = index state in
  let current_permission = Current_permission.find state in
  let%bind values =
    List.filter (A.Run_state.runs index) ~f:(visible t)
    |> List.map ~f:(view t request.session state index current_permission)
    |> Result.all
  in
  Pagination.runs t.pagination t.principal request values
;;

let lookup t (request : P.Run_query.Lookup_request.t) =
  let open Result.Let_syntax in
  let%bind state = read t request.session in
  let index = index state in
  match A.Run_state.find index request.run_id with
  | None -> Ok (P.Run_query.Outcome.unavailable request.run_id)
  | Some run ->
    if visible t run
    then (
      let current_permission = Current_permission.find state in
      Result.map
        (view t request.session state index current_permission run)
        ~f:P.Run_query.Outcome.available)
    else Ok (P.Run_query.Outcome.unavailable request.run_id)
;;
