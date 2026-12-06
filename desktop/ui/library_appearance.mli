open Gpuio

type t =
  { increase_contrast : bool
  ; reduce_transparency : bool
  }
[@@deriving equal]

val default : t
val flat : t -> bool
val panel : t -> Background.t -> Background.t
val emblem : t -> Background.t -> Background.t
val request : t -> Background.t -> Background.t
val contrast : t -> normal:'a -> 'a -> 'a
val line : t -> normal:Color.t -> Color.t
val focus : t -> Color.t
val workspace_border : t -> normal:Color.t -> Color.t
val button_style : t -> kind:Desktop_theme.button_kind -> compact:bool -> Style.t
val compact_line : t -> compact:bool -> normal:Color.t -> Color.t

val button
  :  t
  -> ?key:Key.t
  -> ?kind:Desktop_theme.button_kind
  -> ?compact:bool
  -> ?enabled:bool
  -> label:string
  -> on_press:(unit -> 'action)
  -> unit
  -> 'action View.t

val backdrop : t -> normal:Color.t -> Color.t
