open Ochat_desktop_ui

val render
  :  Desktop_hosts.t
  -> provider:Provider_window.t
  -> local:Local_host.t option
  -> layout:Workbench.Layout.t
  -> resources:Resources.registered
  -> browse:(Library_hosts.selection -> Workbench.action)
  -> setup_local:(unit -> Workbench.action)
  -> Workbench.content
