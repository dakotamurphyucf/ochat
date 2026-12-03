(** Studio's explicit saved Project publication review and status banner. *)
module UI = Ochat_desktop_ui

type t =
  { publish : unit -> UI.Workbench.action
  ; sheet :
      resources:UI.Resources.registered
      -> compact:bool
      -> UI.Workbench.action Gpuio.View.t option
  ; banner : compact:bool -> UI.Workbench.action Gpuio.View.t option
  }

val component : Desktop_studio.t -> Bonsai.Cont.graph -> t Bonsai.Cont.t
