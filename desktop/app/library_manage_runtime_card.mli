open Ochat_desktop_ui

val view
  :  Resources.registered
  -> Library_manage_runtime.t
  -> Library_manage_status.presentation
  -> appearance:Library_appearance.t
  -> compact:bool
  -> local:bool
  -> view_security_state:bool
  -> Workbench.action Gpuio.View.t
