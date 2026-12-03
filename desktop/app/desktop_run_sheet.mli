val component
  :  Desktop_state.t
  -> window:Gpuio_eio.App.Window.t
  -> changes:'a Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> (compact:bool -> Ochat_desktop_ui.Workbench.action Gpuio.View.t option) Bonsai.Cont.t
