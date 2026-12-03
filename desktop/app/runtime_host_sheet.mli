open Ochat_desktop_ui

val overlay
  :  Desktop_hosts.t
  -> window:Gpuio_eio.App.Window.t
  -> Bonsai.Cont.graph
  -> (layout:Workbench.Layout.t
      -> resources:Resources.registered
      -> Workbench.action Gpuio.View.t option)
       Bonsai.Cont.t
