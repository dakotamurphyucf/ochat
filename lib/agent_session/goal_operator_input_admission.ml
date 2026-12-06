open! Core
module P = Agent_protocol
module I = P.Goal_operator_input

type t =
  { observation : I.Offer.t
  ; index : Run_state.t
  ; run : P.Run.t
  ; action : Run_intent.t
  }

let observation t = t.observation
let run t = t.run
let conflict message = Error (P.Error.create Conflict ~message ~retryable:false ())

let select (state : Session_state.t) ~session ~principal_id ~goal_id ~now =
  let open Option.Let_syntax in
  let%bind catalog = state.goal_catalog in
  let%bind goal = Goal_catalog.find catalog goal_id in
  let%bind index = state.run_state in
  let%bind episode = P.Goal.episode goal in
  let%bind run = Run_state.find index (P.Goal_episode.admission episode).run_id in
  let%bind wake =
    match run.lifecycle with
    | Waiting wake -> Some wake
    | Admitted | Active | Terminal _ -> None
  in
  let%bind checkpoint = P.Run_wake.operator_input wake in
  let%bind () =
    if
      P.Session_ref.equal session run.session
      && P.Id.Principal.equal principal_id run.principal_id
      && P.Goal.State.equal (P.Goal.state goal) (Open Enabled)
      && Goal_operator_checkpoint.preserves_on_recovery state ~index run
    then Some ()
    else None
  in
  let%bind attribution =
    match Goal_work_attribution.of_run state run with
    | Ok (Some attribution) -> Some attribution
    | Ok None | Error _ -> None
  in
  let%bind () =
    match
      Goal_charge_admission.prepare
        state
        ~attribution:(Some attribution)
        ~now
        ~dimension:Host_turn
    with
    | Ok (Ready _) -> Some ()
    | Ok (Unbound | Deferred _ | Held _) | Error _ -> None
  in
  let%bind action =
    List.find (Run_state.intents index) ~f:(fun action ->
      P.Id.Moderator_execution.equal action.execution_id checkpoint.checkpoint
      && Run_intent.Disposition.equal action.disposition Pending
      && P.Run_action.equal action.action (Wait wake))
  in
  let%map selection =
    I.Selection.create
      ~session
      ~goal_id
      ~run_id:run.id
      ~source:run.source
      ~checkpoint:checkpoint.checkpoint
      ~event_sequence:state.counters.event_sequence
      ~configuration_revision:state.spec.configuration_revision
      ~catalog_revision:(Goal_catalog.revision catalog)
      ~goal_revision:(P.Goal.revision goal)
      ~run_revision:run.revision
    |> Result.ok
  in
  { observation = { selection; reason = checkpoint.reason }; index; run; action }
;;

let offer state ~session ~principal_id ~goal_id ~now =
  if
    List.is_empty state.Session_state.conversation.deferred_user_entries
    && Int64.(state.counters.revision < max_value)
  then select state ~session ~principal_id ~goal_id ~now
  else None
;;

let require state ~principal_id ~(intent : I.Intent.t) ~now =
  let expected = intent.selection in
  match
    offer state ~session:expected.session ~principal_id ~goal_id:expected.goal_id ~now
  with
  | Some selected when I.Selection.equal selected.observation.selection expected ->
    Ok selected
  | Some _ | None -> conflict "the selected Goal input checkpoint is no longer current"
;;

let validate_prepared_entry (entry : P.History.entry) (intent : I.Intent.t) =
  let module Payload = History_entry.Payload in
  let open Result.Let_syntax in
  let%bind history = History_codec.of_canonical entry in
  let semantic =
    History_entry.payload history |> Payload.semantic |> Payload.Semantic.view
  in
  match semantic with
  | Message { form = Input; role = User; content = [ Text { text; _ } ]; phase = Absent }
    when (not entry.redacted)
         && P.History.equal_provenance entry.provenance Canonical
         && P.History.Content_revision.equal
              entry.content_revision
              P.History.Content_revision.zero
         && String.equal text (P.Goal_text.Operator_input.to_string intent.input) -> Ok ()
  | _ -> conflict "Goal input does not match the host-prepared plain-text entry"
;;

let prepare
      t
      ~intent
      ~(entry : P.History.entry)
      ~(operation : P.Operation.t)
      ~(state : Session_state.t)
      ~now
  =
  let open Result.Let_syntax in
  let run = t.run in
  let%bind () = validate_prepared_entry entry intent in
  let%bind () =
    if Int64.(run.revision < max_value && state.counters.revision < max_value)
    then Ok ()
    else conflict "Goal input revision capacity exhausted"
  in
  let%bind () =
    match operation.kind, operation.state with
    | Turn User_submit, Starting when Int.equal operation.generation run.source.generation
      -> Ok ()
    | _ -> conflict "Goal input requires the selected fresh user Turn"
  in
  let%bind work =
    P.Run_work.create ~key:(Operation operation.id) ~generation:operation.generation
  in
  let%bind next =
    P.Run.create
      ~id:run.id
      ~session:run.session
      ~principal_id:run.principal_id
      ~source:run.source
      ~mode:run.mode
      ~lifecycle:Active
      ~revision:(Int64.succ run.revision)
      ~owned_work:(run.owned_work @ [ work ])
      ~relinquished_work:run.relinquished_work
      ~terminal_work:run.terminal_work
      ~created_at:run.created_at
      ~updated_at:now
  in
  let%bind action = Run_intent.consume t.action ~operation_id:(Some operation.id) in
  let%bind receipt =
    I.Receipt.create
      ~intent
      ~principal_id:run.principal_id
      ~history_id:entry.id
      ~operation_id:operation.id
      ~session_revision:(Int64.succ state.counters.revision)
  in
  Run_state.advance_with_goal_operator_input t.index ~run:next ~intent:action ~receipt
;;
