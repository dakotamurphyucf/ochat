open! Core
module P = Agent_protocol
module Theme = Ochat_desktop_ui.Desktop_theme

type t =
  { title : string
  ; detail : string
  ; tone : Theme.tone
  }

let failure_reason (error : P.Error.t) =
  match error.code with
  | Permission_denied | Manifest_unauthorized ->
    "The host denied access needed for this operation."
  | Unauthenticated -> "The host could not authenticate the request."
  | Configuration_invalid -> "The host rejected the current configuration."
  | Resource_limit | Command_queue_full -> "The host reached a resource limit."
  | Workspace_unavailable | Workspace_not_found -> "The workspace is unavailable."
  | Prompt_unavailable | Prompt_not_found -> "The agent definition is unavailable."
  | Approval_required -> "The operation requires approval."
  | Persistence_error | Store_locked -> "The host could not save the operation."
  | Server_shutting_down -> "The host was shutting down."
  | _ -> "The host could not complete the operation."
;;

let of_operation (operation : P.Operation.t) =
  let subject =
    match operation.kind with
    | Turn _ -> "Turn"
    | Compaction -> "Compaction"
  in
  match operation.state with
  | Failed error ->
    Some { title = subject ^ " failure"; detail = failure_reason error; tone = Danger }
  | Interrupted _ ->
    Some
      { title = subject ^ " interrupted"
      ; detail = "The host lost the running operation before it finished."
      ; tone = Attention
      }
  | Cancelled ->
    Some
      { title = subject ^ " cancelled"
      ; detail = "The host confirmed cancellation."
      ; tone = Secondary
      }
  | Starting | Running | Cancelling | Completed -> None
;;
