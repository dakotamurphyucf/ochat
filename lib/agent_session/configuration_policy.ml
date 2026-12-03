open! Core

type t =
  { select_profile :
      current:Inference.Request.Target.t
      -> profile:string
      -> (Inference.Request.Target.t, Agent_protocol.Error.t) Result.t
  ; approve :
      current:Inference.Request.Target.t
      -> proposed:Inference.Request.Target.t
      -> (unit, Agent_protocol.Error.t) Result.t
  ; resolve :
      Inference.Request.Target.t
      -> (Inference_runtime.Context.t, Agent_protocol.Error.t) Result.t
  }

let history (state : Session_state.t) =
  History_codec.all_of_protocol
    (state.conversation.canonical_history
     @ List.map state.conversation.deferred_user_entries ~f:Pending_input_document.entry)
;;

let invalid _ =
  Agent_protocol.Error.invalid_request
    "selected model/settings or retained history are incompatible"
;;

let may_append_history (state : Session_state.t) =
  Option.exists state.active_operation ~f:Agent_protocol.Operation.is_active
;;

let require_open_history context ~current ~may_append =
  if
    (not may_append)
    || Inference_runtime.Context.retains_open_history context ~source:current
  then Ok ()
  else
    Error
      (Agent_protocol.Error.create
         Conflict
         ~message:
           "the current operation can still add history incompatible with this selection"
         ~retryable:false
         ())
;;

let validate t ~current ~proposed ~history ~may_append =
  let open Result.Let_syntax in
  let%bind () = t.approve ~current ~proposed in
  let%bind context = t.resolve proposed in
  let%bind () = require_open_history context ~current ~may_append in
  let%bind () =
    Inference_runtime.Context.preflight_history context history
    |> Result.map_error ~f:invalid
  in
  let%bind request =
    Inference.Request.create
      ~target:proposed
      ~history:[]
      ~tools:[]
      ~assets:[]
      ~limits:Transcript.Admission.default
    |> Result.map_error ~f:invalid
  in
  Inference_runtime.Context.prepare
    context
    ~preparation_id:"configuration-validation"
    request
  |> Result.map ~f:(fun _ -> context)
  |> Result.map_error ~f:invalid
;;
