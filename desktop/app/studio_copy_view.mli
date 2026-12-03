(** The explicit local Studio copy chooser. Authority, directory custody and
    content hydration belong to the application controller. *)
type t =
  { open_ : unit -> Ochat_desktop_ui.Workbench.action
  ; sheet :
      resources:Ochat_desktop_ui.Resources.registered
      -> compact:bool
      -> Ochat_desktop_ui.Workbench.action Gpuio.View.t option
  }

val component
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t
