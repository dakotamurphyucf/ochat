val view
  :  appearance:Ochat_desktop_ui.Library_appearance.t
  -> resources:Ochat_desktop_ui.Resources.registered
  -> compact:bool
  -> enabled:bool
  -> permitted:bool
  -> exported:bool
  -> on_export:(unit -> 'action)
  -> 'action Gpuio.View.t
