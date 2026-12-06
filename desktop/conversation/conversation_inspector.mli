(** Native inspector presented below the Conversation header. The caller mounts
    it beside a single retained reading/composer track. *)

type placement =
  | Docked
  | Overlay
  | Full_track
[@@deriving equal, sexp_of]

val placement : width:float -> placement
val dock_width : float

(** Call [current] at UI delivery. It must check the original mounted binding,
    independently of whether another view for the same session now exists. *)
type t

val create
  :  state:Conversation_inspector_state.t
  -> details:Conversation_details.t
  -> current:(unit -> bool)
  -> changed:(unit -> unit)
  -> t

val is_open : t -> width:float -> bool

val trigger
  :  ?model_available:bool
  -> t
  -> width:float
  -> resources:Ochat_desktop_ui.Resources.registered
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t

val model_shortcut
  :  t
  -> resources:Ochat_desktop_ui.Resources.registered
  -> model:string option
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t

type section_rows =
  Conversation_inspector_state.Section.t
  -> (Gpuio.Key.t * Ochat_desktop_ui.Workbench.action Gpuio.View.t) list option

(** [section_rows] supplies authorized content for additional sections. It is
    called only against current Details and only for the selected section. *)
val pane
  :  t
  -> width:float
  -> resources:Ochat_desktop_ui.Resources.registered
  -> activity:string
  -> ?section_rows:section_rows
  -> ?controls:Ochat_desktop_ui.Workbench.action Gpuio.View.t list
  -> ?configuration:Conversation_configuration.t
  -> ?prompt_upgrade:Gpuio.Key.t * Ochat_desktop_ui.Workbench.action Gpuio.View.t
  -> unit
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t
