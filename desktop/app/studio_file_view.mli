type action = Ochat_desktop_ui.Workbench.action

type t =
  { open_copy : unit -> action
  ; publication_banner : compact:bool -> action Gpuio.View.t option
  ; controls : compact:bool -> action Gpuio.View.t list * action Gpuio.Command.Registry.t
  ; sheet :
      resources:Ochat_desktop_ui.Resources.registered
      -> compact:bool
      -> action Gpuio.View.t option
  }

val component
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t
