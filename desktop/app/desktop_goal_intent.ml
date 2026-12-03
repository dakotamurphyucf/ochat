open! Core
module P = Agent_protocol
module Controls = Agent_client.Goal_controls

type t =
  | Metadata of P.Goal_command.t
  | Start of P.Goal_control.Start.t
  | Resume of P.Goal_resume_request.t
  | Input of P.Goal_operator_input.Intent.t

type outcome =
  | Committed of
      { run : P.Id.Run.t option
      ; notice : string option
      }
  | Refused of P.Error.t
  | Uncertain of string

let key () =
  P.Id.Operation.create () |> P.Id.Operation.to_string |> P.Idempotency_key.of_string
;;

let criteria_label = "Success criteria"
let criteria_separator = "\n\n" ^ criteria_label ^ "\n"

let objective ~text ~criteria =
  let open Result.Let_syntax in
  let%bind _ = P.Goal.Objective.of_string text in
  let%bind _ = P.Goal.Objective.of_string criteria in
  P.Goal.Objective.of_string (text ^ criteria_separator ^ criteria)
;;

let objective_parts value =
  let text = P.Goal.Objective.to_string value in
  match String.substr_index text ~pattern:criteria_separator with
  | None -> text, None
  | Some split ->
    ( String.prefix text split
    , Some (String.drop_prefix text (split + String.length criteria_separator)) )
;;

let budget turns =
  let turns = String.strip turns in
  let invalid () =
    Error (P.Error.invalid_request "Enter a nonnegative whole number of admitted turns.")
  in
  if String.is_empty turns || not (String.for_all turns ~f:Char.is_digit)
  then invalid ()
  else (
    match Int64.of_string_opt turns with
    | None -> invalid ()
    | Some turns ->
      P.Goal.Budget.create
        ~admitted_turns:(Some turns)
        ~admitted_attempts:None
        ~observed_tokens:None
        ~deadline:None)
;;

let mutation (view : P.Goal_query.View.t) ?goal_revision action =
  let open Result.Let_syntax in
  let%bind key = key () in
  let source =
    if P.Goal_command.Mutation.needs_source action then view.source else None
  in
  let%map intent =
    P.Goal_command.create
      ~session_id:(P.Session_ref.session_id view.session)
      ~generation:view.generation
      ~source
      ~expected_catalog_revision:view.catalog_revision
      ~expected_goal_revision:goal_revision
      ~key
      ~mutation:action
  in
  Metadata intent
;;

let create view ~objective:text ~criteria ~turns =
  let open Result.Let_syntax in
  let%bind objective = objective ~text ~criteria in
  let%bind budget = budget turns in
  mutation view (Create { id = P.Id.Goal.create (); objective; budget })
;;

let hold view (row : P.Goal_query.View.row) =
  mutation view ~goal_revision:row.goal.revision (Hold (row.goal.id, Operator_pause))
;;

let start (view : P.Goal_query.View.t) (row : P.Goal_query.View.row) ~input =
  let open Result.Let_syntax in
  let%bind key = key () in
  let%bind input = P.Goal_text.Operator_input.of_string input in
  let input =
    P.Run_input.User_submission
      { kind = Plain_text
      ; text = P.Goal_text.Operator_input.to_string input
      ; attachments = []
      }
  in
  let%map intent =
    P.Goal_control.Start.create
      ~generation:view.generation
      ~expected_revision:view.session_revision
      ~source:row.goal.source
      ~goal_id:row.goal.id
      ~expected_goal_revision:row.goal.revision
      ~expected_catalog_revision:view.catalog_revision
      ~input
      ~key
  in
  Start intent
;;

let resume (view : P.Goal_query.View.t) (row : P.Goal_query.View.row) =
  let open Result.Let_syntax in
  match row.run with
  | No_episode | Unavailable | Observed { status = Terminal; _ } ->
    Error (P.Error.invalid_request "The Goal no longer has a resumable Run.")
  | Observed { run_id; revision; status = Admitted | Active | Waiting | Retained } ->
    let%bind key = key () in
    let%map intent =
      P.Goal_resume_request.create
        ~session_id:(P.Session_ref.session_id view.session)
        ~generation:view.generation
        ~goal_id:row.goal.id
        ~run_id
        ~source:row.goal.source
        ~expected_goal_revision:row.goal.revision
        ~expected_catalog_revision:view.catalog_revision
        ~expected_run_revision:revision
        ~key
    in
    Resume intent
;;

let input (offer : P.Goal_operator_input.Offer.t) text =
  let open Result.Let_syntax in
  let%bind key = key () in
  let%bind input = P.Goal_text.Operator_input.of_string text in
  let%map intent =
    P.Goal_operator_input.Intent.create ~selection:offer.selection ~key ~input
  in
  Input intent
;;

let committed ?run ?notice () = Committed { run; notice }

let interrupted =
  "The runtime did not confirm the original request. Keep this decision and check its \
   outcome."
;;

let refusal_or_uncertain t (failure : P.Error.t) =
  match t, failure.code with
  | Metadata _, (Command_queue_full | Lease_stale) ->
    (* The actor did not enqueue the command, or its writer lease failed
       before metadata persistence. *)
    Refused failure
  | ( _
    , ( Conflict
      | Invalid_state
      | Resource_limit
      | Method_not_found
      | Incompatible_protocol ) ) -> Refused failure
  (* The host can withhold a committed Goal response after publishing its
     audit. An outer authority error carries no evidence about admission. *)
  | _ -> Uncertain interrupted
;;

let execute t controls =
  match t with
  | Metadata intent ->
    (match Controls.command controls intent with
     | Ok _receipt -> committed ()
     | Error failure -> refusal_or_uncertain t failure)
  | Start intent ->
    (match Controls.start controls intent with
     | Ok
         ( Activated admission
         | Retained admission
         | Controlled { admission; _ }
         | Settled { admission; _ } ) -> committed ~run:admission.receipt.run_id ()
     | Ok (Activation_failed { admission; _ }) ->
       committed
         ~run:admission.receipt.run_id
         ~notice:
           "The Run was admitted, but the runtime could not activate it. Review its \
            receipt."
         ()
     | Ok (Admission_uncertain _) -> Uncertain interrupted
     | Error failure -> refusal_or_uncertain t failure)
  | Resume intent ->
    (match Controls.resume controls intent with
     | Ok (Resumed { continuation = Waiting; _ }) ->
       committed ~notice:"The original Run is still waiting for its wake." ()
     | Ok (Resumed { continuation = Started _ | Settled _ | Controlled _; _ } | Retained _)
       -> committed ()
     | Ok (Resume_failed _) ->
       committed ~notice:"The runtime recorded Resume but could not continue the Run." ()
     | Ok (Rejected failure) -> Refused failure
     | Ok (Uncertain _) -> Uncertain interrupted
     | Error failure -> refusal_or_uncertain t failure)
  | Input intent ->
    (match Controls.submit_operator_input controls intent with
     | Ok (Admitted _ | Retained _) -> committed ()
     | Ok (Rejected failure) -> Refused failure
     | Ok (Uncertain _) -> Uncertain interrupted
     | Error failure -> refusal_or_uncertain t failure)
;;

let reconcile t controls =
  match t with
  | Input intent ->
    (match Controls.operator_input_receipt controls intent with
     | Ok (Some _) -> committed ()
     | Ok None ->
       Uncertain
         "No receipt is available yet. The original input may still have been admitted."
     | Error _ -> Uncertain interrupted)
  | Metadata _ | Start _ | Resume _ ->
    (* Replays can return an exact retained ACK. An error after a lost response
       cannot prove the original command failed to commit. *)
    (match execute t controls with
     | Refused _ -> Uncertain interrupted
     | (Committed _ | Uncertain _) as outcome -> outcome)
;;

let describe = function
  | Metadata intent ->
    (match intent.mutation with
     | Create { objective; _ } ->
       "Create session goal", Some (P.Goal.Objective.to_string objective)
     | Hold _ -> "Hold goal", None
     | Revise_objective _
     | Record_progress _
     | Change_budget _
     | Adopt_source _
     | Abandon _ -> "Change goal", None)
  | Start intent ->
    let text =
      match intent.input with
      | P.Run_input.User_submission { text; _ } -> Some text
      | Authored_start -> None
    in
    "Start goal work", text
  | Resume _ -> "Resume goal", None
  | Input intent ->
    "Resume goal work", Some (P.Goal_text.Operator_input.to_string intent.input)
;;
