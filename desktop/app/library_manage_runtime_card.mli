open Ochat_desktop_ui

val view
  :  Resources.registered
  -> Library_manage_runtime.t
  -> Library_manage_status.presentation
  -> compact:bool
  -> local:bool
  -> Workbench.action Gpuio.View.t
