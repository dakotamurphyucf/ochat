open Ochat_desktop_ui

val component
  :  Desktop_state.t
  -> app:Gpuio_eio.App.t
  -> resources:Resources.t
  -> window:Gpuio_eio.App.Window.t
  -> width:float
  -> height:float
  -> Bonsai.Cont.graph
  -> Workbench.action Gpuio.View.t Bonsai.Cont.t
