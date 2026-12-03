val rows
  :  Desktop_conversation.t
  -> (Gpuio.Key.t * Ochat_desktop_ui.Workbench.action Gpuio.View.t) list

val sheet
  :  Desktop_conversation.t
  -> resources:Ochat_desktop_ui.Resources.registered
  -> compact:bool
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t option
