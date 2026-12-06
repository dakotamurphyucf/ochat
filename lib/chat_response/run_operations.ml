open! Core
module P = Agent_protocol
module L = Chatml.Chatml_lang
module V = Chatml.Chatml_value_codec
module R = Chatml_host_runtime

type handlers =
  { stage : P.Run_action.t -> (int, string) result
  ; stage_operator_input : P.Goal_text.Reason.t -> (int, string) result
  ; stage_goal_finish : P.Goal_achievement.Intent.t -> (int, string) result
  ; rollback : int -> unit
  }

type transaction =
  { handlers : handlers
  ; prepare : int list -> (P.Run_action.t option, string) result
  }

let dynamic_handlers current =
  { stage =
      (fun action ->
        match current () with
        | None -> Error "run callback scope is not installed"
        | Some transaction -> transaction.handlers.stage action)
  ; stage_operator_input =
      (fun reason ->
        match current () with
        | None -> Error "operator input requires an owning Run callback scope"
        | Some transaction -> transaction.handlers.stage_operator_input reason)
  ; stage_goal_finish =
      (fun intent ->
        match current () with
        | None -> Error "goal finish requires an owning Run callback scope"
        | Some transaction -> transaction.handlers.stage_goal_finish intent)
  ; rollback =
      (fun receipt ->
        match current () with
        | None -> failwith "recorded run action lost its callback scope"
        | Some transaction -> transaction.handlers.rollback receipt)
  }
;;

let receipt (operation : L.eff) =
  match operation.op with
  | "Run.continue" | "Run.wait" | "Run.wait_for_input" | "Run.finish" | "Goal.finish" ->
    let expected_arity = if String.equal operation.op "Run.continue" then 1 else 2 in
    if List.length operation.args <> expected_arity
    then Error "invalid recorded run action arity"
    else (
      match operation.args with
      | L.VVariant ("Run_receipt", [ L.VInt ticket; L.VUnit ]) :: _ when ticket >= 0 ->
        Ok (Some ticket)
      | _ -> Error "invalid recorded run action receipt")
  | _ -> Ok None
;;

let split_actions effects =
  let open Result.Let_syntax in
  let seen = Hash_set.create (module Int) in
  let%map selected, ordinary =
    List.fold_result effects ~init:([], []) ~f:(fun (selected, ordinary) operation ->
      let%bind ticket = receipt operation in
      match ticket with
      | None -> Ok (selected, operation :: ordinary)
      | Some ticket ->
        if Hash_set.mem seen ticket
        then Error "duplicate recorded run action receipt"
        else (
          Hash_set.add seen ticket;
          Ok (ticket :: selected, ordinary)))
  in
  List.rev selected, List.rev ordinary
;;

let install ?control ~handlers (config : R.runtime_config) =
  let open Result.Let_syntax in
  let decode decoder value =
    let%bind json = V.export_json ?control value in
    Result.map_error (decoder json) ~f:(fun error -> error.P.Error.message)
  in
  let operation name ~stage action : R.op_def =
    { name
    ; kind =
        Local_transactional_with_result
          { rollback =
              (fun args ->
                match receipt L.{ op = name; args } with
                | Ok (Some ticket) -> handlers.rollback ticket
                | Ok None | Error _ ->
                  failwith "host recorded an invalid run action receipt")
          }
    ; phase_check = R.allow_all_phases
    ; perform =
        (fun _ args ->
          let%bind action = action args in
          let%bind ticket = stage action in
          if ticket < 0
          then Error "host returned an invalid run action receipt"
          else Ok (L.VVariant ("Run_receipt", [ L.VInt ticket; L.VUnit ])))
    }
  in
  let operations =
    [ operation "Run.continue" ~stage:handlers.stage (function
        | [] -> Ok P.Run_action.Continue
        | _ -> Error "Run.continue: expected no arguments")
    ; operation "Run.wait" ~stage:handlers.stage (function
        | [ value ] ->
          let%bind wake = decode P.Run_wake.of_json value in
          (match P.Run_wake.operator_input wake with
           | None -> Ok (P.Run_action.Wait wake)
           | Some _ -> Error "Run.wait accepts only automatic wake occurrences")
        | _ -> Error "Run.wait: expected an exact authorized wake")
    ; operation "Run.wait_for_input" ~stage:handlers.stage_operator_input (function
        | [ L.VString reason ] ->
          Result.map_error (P.Goal_text.Reason.of_string reason) ~f:(fun error ->
            error.P.Error.message)
        | _ -> Error "Run.wait_for_input: expected a nonblank text reason")
    ; operation "Run.finish" ~stage:handlers.stage (function
        | [ value ] ->
          let%bind action = decode P.Run_action.of_json value in
          (match action with
           | Finish _ -> Ok action
           | Continue | Wait _ -> Error "Run.finish: expected a finish decision")
        | _ -> Error "Run.finish: expected a finish decision")
    ; operation "Goal.finish" ~stage:handlers.stage_goal_finish (function
        | [ value ] -> decode P.Goal_achievement.Intent.of_json value
        | _ -> Error "Goal.finish: expected a scoped achievement intent")
    ]
  in
  { config with
    operations =
      operations
      @ List.filter config.operations ~f:(fun existing ->
        not
          (List.exists operations ~f:(fun operation ->
             String.equal operation.name existing.name)))
  }
;;
