val rows
  :  Desktop_conversation.t
  -> compact:bool
  -> open_fresh:(Agent_protocol.Fresh_run.Receipt.t -> Ochat_desktop_ui.Workbench.action)
  -> (Gpuio.Key.t * Ochat_desktop_ui.Workbench.action Gpuio.View.t) list
