open! Core

val tone : Library_browser.group -> int
val blend : int -> int -> int -> int

val emblem
  :  Ochat_desktop_ui.Resources.registered
  -> Ochat_desktop_ui.Resources.Icon.t
  -> size:float
  -> glyph_size:float
  -> tone:int
  -> 'action Gpuio.View.t

val selection_style
  :  appearance:Ochat_desktop_ui.Library_appearance.t
  -> selected:bool
  -> tone:int
  -> Gpuio.Style.t

val heading : float -> string -> 'action Gpuio.View.t
val paragraph : string -> 'action Gpuio.View.t

val button
  :  ?appearance:Ochat_desktop_ui.Library_appearance.t
  -> ?disabled:bool
  -> ?kind:Ochat_desktop_ui.Desktop_theme.button_kind
  -> label:string
  -> (unit -> 'action)
  -> 'action Gpuio.View.t

val panel : 'action Gpuio.View.t list -> 'action Gpuio.View.t
