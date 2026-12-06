open Ochat_desktop_ui

(** Only the current route’s verified runtime supplies labels and actions.
    The status line belongs to the surrounding workbench. *)
val render
  :  Desktop_state.t
  -> hosts:Desktop_hosts.t
  -> window:Gpuio_eio.App.Window.t
  -> resources:Resources.registered
  -> appearance:Library_appearance.t
  -> Workbench.context
  -> dismiss_drawer:(unit -> Workbench.action)
  -> Workbench.sidebar_content
