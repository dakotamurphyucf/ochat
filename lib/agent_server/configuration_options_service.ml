open! Core
module P = Agent_protocol
module S = Agent_session
module Options = P.Session_configuration_options
module State = S.Session_state
module Target = Inference.Request.Target

let conflict () =
  P.Error.create
    Conflict
    ~message:"session configuration options changed; refresh the selection"
    ~retryable:false
    ()
;;

let require_basis (request : Options.Request.t) (state : State.t) =
  if
    P.Id.Session.equal state.identity.session_id request.session_id
    && Int.equal state.identity.generation request.generation
    && Int64.equal state.spec.configuration_revision request.revision
  then Ok ()
  else Error (conflict ())
;;

let compatible_choices ~policy ~target ~history ~may_append choices =
  List.filter_map choices ~f:(fun choice ->
    let open Result.Let_syntax in
    (let%bind choice =
       Options.Choice.retain_reasoning choice ~settings:(Target.settings target)
     in
     let%bind patch = Options.Choice.patch choice in
     let%bind proposed =
       S.Configuration_transition.apply target ~patch ~profile_target:None
     in
     let%map context =
       S.Configuration_policy.validate
         policy
         ~current:target
         ~proposed
         ~history
         ~may_append
     in
     choice, proposed, context)
    |> Result.ok)
;;

let observe
      ~request
      ~(state : State.t)
      ~current_state
      ~can_edit
      ~declarations
      ~policy
      ~readiness
  =
  let open Result.Let_syntax in
  let%bind () = require_basis request state in
  let target = S.Configuration_transition.target state |> Result.ok in
  let may_append = S.Configuration_policy.may_append_history state in
  let candidates =
    if can_edit state
    then
      Option.bind target ~f:(fun target ->
        Option.bind declarations ~f:(fun declarations ->
          Configuration_choices.find declarations target)
        |> Option.map ~f:(fun choices -> target, choices))
    else None
  in
  let%bind compatible =
    match candidates with
    | None -> Ok None
    | Some (target, choices) ->
      let%map history =
        S.Configuration_policy.history state
        |> Result.map_error ~f:(fun _ ->
          P.Error.create
            Invalid_state
            ~message:"session history is unavailable for configuration preparation"
            ~retryable:false
            ())
      in
      Some (compatible_choices ~policy ~target ~history ~may_append choices)
  in
  let status, readiness_current =
    Option.value_map target ~default:(Options.Unknown, fun () -> true) ~f:readiness
  in
  let check () =
    let%bind current = current_state () in
    let%bind () = require_basis request current in
    let selection =
      Inference.Selection.equal state.spec.inference_target current.spec.inference_target
    in
    let choices_current =
      Option.for_all compatible ~f:(fun choices ->
        can_edit current
        && Bool.equal may_append (S.Configuration_policy.may_append_history current)
        (* Accepted state owns these immutable lists; a change can alter the
           adapter's preflight even without a new configuration revision. *)
        && phys_equal
             state.conversation.canonical_history
             current.conversation.canonical_history
        && phys_equal
             state.conversation.deferred_user_entries
             current.conversation.deferred_user_entries
        && List.for_all choices ~f:(fun (_, target, context) ->
          Result.is_ok (Inference_runtime.Context.derive context ~target)))
    in
    if selection && choices_current && readiness_current ()
    then Ok ()
    else Error (conflict ())
  in
  let%map options =
    Options.create
      ~generation:request.generation
      ~revision:request.revision
      ~choices:(Option.map compatible ~f:(List.map ~f:(fun (choice, _, _) -> choice)))
      ~readiness:status
  in
  options, check
;;
