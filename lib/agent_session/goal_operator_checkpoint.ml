open! Core
module P = Agent_protocol

let conflict message = Error (P.Error.create Conflict ~message ~retryable:false ())

let goal_matches (state : Session_state.t) ~index (run : P.Run.t) =
  Option.exists (Run_state.goal_link index run.id) ~f:(fun link ->
    P.Goal_episode.matches_run (Run_goal_link.episode link) run
    && Option.exists state.goal_catalog ~f:(fun catalog ->
      Option.exists
        (Goal_catalog.find catalog (Run_goal_link.goal_id link))
        ~f:(fun goal ->
          P.Id.Principal.equal (P.Goal.creator goal) run.principal_id
          && P.Run_source.equal (P.Goal.source goal) run.source
          && (match P.Goal.state goal with
              | Open _ -> true
              | Closed _ -> false)
          && Option.exists
               (P.Goal.episode goal)
               ~f:(P.Goal_episode.equal (Run_goal_link.episode link)))))
;;

let successful_work_settled ?ending_work (run : P.Run.t) =
  List.for_all run.owned_work ~f:(fun work ->
    Option.exists ending_work ~f:(P.Run_work.equal work)
    || List.exists run.terminal_work ~f:(fun proof -> P.Run_work.equal proof.work work))
  && List.for_all run.terminal_work ~f:(fun proof ->
    P.Run_work.Terminal.equal_outcome proof.outcome Succeeded)
;;

let ending_operation (run : P.Run.t) (context : P.Moderator_execution.context) =
  let open Result.Let_syntax in
  match context.phase, context.operation_id with
  | Session_start, None -> Ok None
  | Turn_end, Some operation_id ->
    let%bind work =
      P.Run_work.create ~key:(Operation operation_id) ~generation:run.source.generation
    in
    if List.mem run.owned_work work ~equal:P.Run_work.equal
    then Ok (Some work)
    else conflict "operator input checkpoint requires the owned ending Turn"
  | _, _ -> conflict "operator input requires Goal startup or the end of its owned Turn"
;;

let validate
      (state : Session_state.t)
      ~index
      ~(run : P.Run.t)
      ~wake
      ~(executing : P.Moderator_execution.t)
      ~(completed : P.Moderator_execution.t option)
  =
  let open Result.Let_syntax in
  let%bind installed =
    Run_source_installation.captured
      (Run_state.installation index)
      ~generation:state.identity.generation
  in
  let%bind () =
    if
      P.Run.Mode.equal run.mode Workflow
      && P.Run_source.equal run.source installed
      && P.Run_source.equal run.source wake.P.Run_wake.source
      && P.Id.Run.equal run.id wake.run_id
      && goal_matches state ~index run
    then Ok ()
    else conflict "operator input checkpoint requires the current Goal Workflow owner"
  in
  let%bind checkpoint =
    P.Run_wake.operator_input wake
    |> Result.of_option
         ~error:(P.Error.invalid_request "not an operator input checkpoint")
  in
  let%bind () =
    match run.lifecycle, completed with
    | (Admitted | Active), Some completed
      when P.Id.Moderator_execution.equal checkpoint.checkpoint executing.context.id
           && P.Moderator_execution.equal_context executing.context completed.context ->
      (match executing.status, completed.status with
       | Running, Completed _ -> Ok ()
       | _, _ -> conflict "operator input requires a successfully completed Goal callback")
    | _, _ -> conflict "operator input checkpoint differs from its owning Goal callback"
  in
  let%bind ending_work = ending_operation run executing.context in
  if successful_work_settled ?ending_work run
  then Ok ()
  else conflict "operator input checkpoint has unrelated or failed owned work"
;;

let preserves_on_recovery (state : Session_state.t) ~index =
  let digest =
    lazy
      (Moderator_checkpoint.decode state.moderator
       |> Result.ok
       |> Option.join
       |> Option.map ~f:Moderator_checkpoint.digest)
  in
  fun (run : P.Run.t) ->
    match run.lifecycle with
    | Admitted | Active | Terminal _ -> false
    | Waiting wake ->
      Option.exists (P.Run_wake.operator_input wake) ~f:(fun checkpoint ->
        successful_work_settled run
        && goal_matches state ~index run
        && Run_source_installation.captured
             (Run_state.installation index)
             ~generation:state.identity.generation
           |> Result.ok
           |> Option.exists ~f:(P.Run_source.equal run.source)
        && List.exists state.moderator_executions ~f:(fun execution ->
          let context = execution.P.Moderator_execution.context in
          P.Id.Moderator_execution.equal context.id checkpoint.checkpoint
          && P.Id.Session.equal context.session_id state.identity.session_id
          && Int.equal context.generation state.identity.generation
          && P.Invocation.equal_observer context.source run.source.observer
          && Result.is_ok (ending_operation run context)
          &&
          match execution.status with
          | Completed sha256 -> Option.exists (Lazy.force digest) ~f:(String.equal sha256)
          | Running | Failed _ | Interrupted _ -> false))
;;
