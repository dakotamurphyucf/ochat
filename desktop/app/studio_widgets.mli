(** Shared Studio palette and small native controls. These render the caller's
    observed choices and actions without owning a document or pane. *)

val base : Gpuio.Color.t
val toolbar : Gpuio.Color.t
val rule : Gpuio.Color.t
val heading : ?size:float -> string -> 'action Gpuio.View.t
val choice_id : string -> Gpuio.Choice.Id.t

val choice
  :  label:string
  -> values:(string * 'item) list
  -> selected:int option
  -> changed:('item -> Ochat_desktop_ui.Workbench.action)
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t

val runtime_choice
  :  compact:bool
  -> values:(string * 'item) list
  -> selected:int option
  -> changed:('item -> Ochat_desktop_ui.Workbench.action)
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t

val header_action
  :  ?key:Gpuio.Key.t
  -> ?enabled:bool
  -> compact:bool
  -> width:float
  -> kind:Ochat_desktop_ui.Desktop_theme.button_kind
  -> label:string
  -> on_press:(unit -> 'action)
  -> unit
  -> 'action Gpuio.View.t

val selected_index : 'item list -> 'item option -> ('item -> 'item -> bool) -> int option

val button
  :  ?compact:bool
  -> ?kind:Ochat_desktop_ui.Desktop_theme.button_kind
  -> ?enabled:bool
  -> string
  -> (unit -> 'action)
  -> 'action Gpuio.View.t

val icon
  :  Ochat_desktop_ui.Resources.registered
  -> Ochat_desktop_ui.Resources.Icon.t
  -> size:float
  -> Ochat_desktop_ui.Desktop_theme.tone
  -> 'action Gpuio.View.t

val sheet_glyph
  :  ?form:bool
  -> Ochat_desktop_ui.Resources.registered
  -> Ochat_desktop_ui.Resources.Icon.t
  -> 'action Gpuio.View.t

val identity_key : string -> Gpuio.Key.t

val glyph_button
  :  Ochat_desktop_ui.Resources.registered
  -> Ochat_desktop_ui.Resources.Icon.t
  -> label:string
  -> size:float
  -> (unit -> 'action)
  -> 'action Gpuio.View.t

val file_icon : Ochat_desktop_ui.Resources.registered -> string -> 'action Gpuio.View.t
