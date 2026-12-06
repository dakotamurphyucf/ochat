(** Mount once per Studio window. The app owns producer selection, the trace
    endpoint and the editor. Only authorized, still-current source evidence
    reaches the typed workspace action. *)

module Service = Studio_trace.Trace_service
module Receipt = Studio_trace.Trace_receipt

type t
type action = unit Bonsai.Effect.t

val create
  :  Gpuio_eio.App.Window.t
  -> service:Service.t
  -> reveal:
       (Receipt.t
        -> Service.Wire.Location.t
        -> still_selected:(unit -> bool)
        -> Service.Source.reveal Bonsai.Effect.t)
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t

val show : t -> Service.Wire.Locator.t -> action
val show_receipt : t -> Receipt.t -> action
val set_receipts : t -> ?select:Receipt.t -> Receipt.t list -> action
val activate : t -> Receipt.t list -> action
val deactivate : t -> action

val render
  :  t
  -> width:float
  -> resources:Ochat_desktop_ui.Resources.registered
  -> on_testing:(unit -> action)
  -> action Gpuio.View.t

(** Render as the window overlay, leaving the receipt picker and event rows
    mounted underneath so native dismissal can restore invoking focus. *)
val overlay
  :  t
  -> width:float
  -> resources:Ochat_desktop_ui.Resources.registered
  -> action Gpuio.View.t option
