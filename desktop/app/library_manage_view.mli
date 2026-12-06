open Ochat_desktop_ui

val view
  :  Library_organizer.t
  -> Library_organizer.form
  -> Library_manage_runtime.t
  -> appearance:Library_appearance.t
  -> library:Library_browser.t
  -> window:Gpuio_eio.App.Window.t
  -> layout:Workbench.Layout.t
  -> resources:Resources.registered
  -> name:Gpuio_eio.Text_input.t
  -> tags:Gpuio_eio.Text_input.t
  -> Workbench.action Gpuio.View.t
