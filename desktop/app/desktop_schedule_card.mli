(** Shared visual treatment for schedule definitions and occurrence evidence. *)
val px : float -> Gpuio.Length.t

val style : Gpuio.Style.Property.t list -> Gpuio.Style.t
val gap : float -> Gpuio.Style.t
val key : string -> Gpuio.Key.t
val muted : string -> 'action Gpuio.View.t
val heading : string -> 'action Gpuio.View.t
val row_style : Gpuio.Style.t
val card : 'action Gpuio.View.t list -> 'action Gpuio.View.t
val fact : string -> string -> 'action Gpuio.View.t
val badge : Ochat_desktop_ui.Desktop_theme.tone -> string -> 'action Gpuio.View.t

val btn
  :  compact:bool
  -> ?kind:Ochat_desktop_ui.Desktop_theme.button_kind
  -> ?enabled:bool
  -> string
  -> (unit -> unit)
  -> unit Bonsai.Effect.t Gpuio.View.t
