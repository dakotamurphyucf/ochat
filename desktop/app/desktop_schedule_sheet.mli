val component
  :  Desktop_state.t
  -> window:Gpuio_eio.App.Window.t
  -> changes:'a Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> (layout:Ochat_desktop_ui.Workbench.Layout.t
      -> resources:Ochat_desktop_ui.Resources.registered
      -> Ochat_desktop_ui.Workbench.action Gpuio.View.t option)
       Bonsai.Cont.t
