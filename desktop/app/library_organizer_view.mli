open Ochat_desktop_ui

val component
  :  Library_organizer.t
  -> library:Library_browser.t
  -> appearance:Library_appearance.t Bonsai.Cont.t
  -> window:Gpuio_eio.App.Window.t
  -> changes:int Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> (Workbench.Layout.t -> Resources.registered -> Workbench.action Gpuio.View.t option)
       Bonsai.Cont.t
