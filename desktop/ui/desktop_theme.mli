open! Core

(** The common dark workbench palette and keyboard interaction treatment. *)
type tone =
  | Primary
  | Secondary
  | Muted
  | Accent
  | Success
  | Attention
  | Danger

val color : tone -> Gpuio.Color.t
val canvas : Gpuio.Color.t
val panel : Gpuio.Color.t
val raised : Gpuio.Color.t
val line : Gpuio.Color.t
val focus : Gpuio.Color.t
val text : ?size:float -> ?weight:int -> ?tone:tone -> string -> 'action Gpuio.View.t

type button_kind =
  | Default
  | Primary_button
  | Quiet
  | Danger_button

val button
  :  ?key:Gpuio.Key.t
  -> ?kind:button_kind
  -> ?compact:bool
  -> ?enabled:bool
  -> label:string
  -> on_press:(unit -> 'action)
  -> unit
  -> 'action Gpuio.View.t

val button_style : kind:button_kind -> compact:bool -> Gpuio.Style.t
val text_style : size:float -> weight:int -> tone:tone -> Gpuio.Style.Property.t list
val gradient : angle:float -> int -> int -> Gpuio.Background.t

type mono_face =
  | IBM_plex_mono
  | System_mono

(** Configure the process before GPUIO starts. Registers and validates both
    bundled Plex faces with CoreText, including their fixed glyph advance. If a
    face is unavailable, all code typography uses Menlo. *)
val configure_mono : resource_directory:string -> mono_face

val mono_style : size:float -> weight:int -> tone:tone -> Gpuio.Style.Property.t list
val mono : ?size:float -> ?weight:int -> ?tone:tone -> string -> 'action Gpuio.View.t
