val component
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> Bonsai.Cont.graph
  -> (origin:Ochat_desktop_ui.Workbench.Route.selection option
      -> Ochat_desktop_ui.Workbench.context
      -> Ochat_desktop_ui.Resources.registered
      -> Ochat_desktop_ui.Workbench.content)
       Bonsai.Cont.t

val close_sheet
  :  Desktop_studio.t
  -> compact:bool
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t option
