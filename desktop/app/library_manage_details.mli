open Ochat_desktop_ui

val view
  :  Library_organizer.t
  -> Library_organizer.form
  -> Library_manage_runtime.t
  -> Library_browser.t
  -> Resources.registered
  -> Library_manage_status.presentation
  -> appearance:Library_appearance.t
  -> compact:bool
  -> name:Gpuio_eio.Text_input.t
  -> tags:Gpuio_eio.Text_input.t
  -> Workbench.action Gpuio.View.t
