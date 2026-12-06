open Ochat_desktop_ui

val panel : Workbench.action Gpuio.View.t list -> Workbench.action Gpuio.View.t

val icon
  :  Resources.registered
  -> Resources.Icon.t
  -> float
  -> int
  -> Workbench.action Gpuio.View.t

val copy : ?tone:Desktop_theme.tone -> string -> Workbench.action Gpuio.View.t

val heading
  :  Resources.registered
  -> Resources.Icon.t
  -> int
  -> string
  -> Workbench.action Gpuio.View.t

val button
  :  appearance:Library_appearance.t
  -> Resources.registered
  -> compact:bool
  -> enabled:bool
  -> token:Resources.Icon.t
  -> label:string
  -> on_press:(unit -> Workbench.action)
  -> Workbench.action Gpuio.View.t

val focus_on_mount : Workbench.action Gpuio.View.t -> Workbench.action Gpuio.View.t
