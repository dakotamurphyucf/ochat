(** Native Testing content. All interaction routes back into the app's single
    [Testing_model] and service owner. Mount this below the developer tab strip. *)

module Receipt_action : sig
  type t =
    | Receipt
    | Trace
    | Unavailable
end

val render
  :  ?configure:'action Gpuio.View.t
  -> ?focus_request:int
  -> ?live_names:
       (Agent_protocol.Id.Prompt_definition.t
        -> Agent_protocol.Id.Workspace_definition.t
        -> (string * string) option)
  -> Studio_testing.Testing_model.t
  -> resources:Ochat_desktop_ui.Resources.registered
  -> compact:bool
  -> host_name:(Agent_protocol.Id.Server.t -> string option)
  -> receipt_action:(Studio_testing.Testing_service.Receipt_link.t -> Receipt_action.t)
  -> on_action:(Studio_testing.Testing_model.action -> 'action)
  -> 'action Gpuio.View.t
