module Receipt = Studio_trace.Trace_receipt
module Testing = Studio_testing.Testing_service

type t
type action = unit Bonsai.Effect.t

val component
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> clock:_ Eio.Time.Mono.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t

val show : t -> Receipt.t -> action
val show_testing : t -> Testing.Receipt_link.t -> action
val activate : t -> action
val deactivate : t -> action

val render
  :  t
  -> width:float
  -> resources:Ochat_desktop_ui.Resources.registered
  -> on_testing:(unit -> action)
  -> action Gpuio.View.t

val overlay
  :  t
  -> width:float
  -> resources:Ochat_desktop_ui.Resources.registered
  -> action Gpuio.View.t option
