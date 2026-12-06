val component
  :  Desktop_state.t
  -> window:Gpuio_eio.App.Window.t
  -> changes:int Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> (compact:bool
      -> resources:Ochat_desktop_ui.Resources.registered
      -> Ochat_desktop_ui.Workbench.action Gpuio.View.t option)
       Bonsai.Cont.t
