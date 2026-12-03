type action = Ochat_desktop_ui.Workbench.action

type t =
  { controls : unit -> action Gpuio.View.t * action Gpuio.Command.Registry.t
  ; sheet : compact:bool -> action Gpuio.View.t option
  }

val component
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> clock:_ Eio.Time.Mono.t
  -> open_copy:(unit -> action)
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t
