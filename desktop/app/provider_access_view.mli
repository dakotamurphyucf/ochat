open Ochat_desktop_ui

val card
  :  Provider_window.t
  -> resources:Resources.registered
  -> compact:bool
  -> fallback:string
  -> Workbench.action Gpuio.View.t list

val overlay
  :  Provider_window.t
  -> layout:Workbench.Layout.t
  -> resources:Resources.registered
  -> Workbench.action Gpuio.View.t option
