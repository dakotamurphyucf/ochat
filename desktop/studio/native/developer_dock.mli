(** A keyed developer dock frame. Selection, expansion and tool lifetimes belong
    to Studio. Supply mounted tools and the workbench's registered resources. *)

module Panel : sig
  type t =
    | Problems
    | Testing
    | Traces
    | Repl
  [@@deriving enumerate, equal, sexp_of]
end

(** The fixed height of the tab strip in logical points. *)
val tab_strip_height : float

(** Whether Studio needs the short-window arrangement around the dock. *)
val short_window : window_height:float -> bool

(** Preferred open height in logical points, before the workspace allocates space. *)
val height : selected:Panel.t -> width:float -> window_height:float -> float

(** The native tab strip when a retained body is mounted by the caller. *)
val header
  :  width:float
  -> selected:Panel.t
  -> expanded:bool
  -> available:(Panel.t -> bool)
  -> resources:Ochat_desktop_ui.Resources.registered
  -> on_select:(Panel.t -> 'action)
  -> on_toggle:(unit -> 'action)
  -> 'action Gpuio.View.t

val header_with_count
  :  problems_count:string option
  -> width:float
  -> selected:Panel.t
  -> expanded:bool
  -> available:(Panel.t -> bool)
  -> resources:Ochat_desktop_ui.Resources.registered
  -> on_select:(Panel.t -> 'action)
  -> on_toggle:(unit -> 'action)
  -> 'action Gpuio.View.t

val render
  :  selected:Panel.t
  -> expanded:bool
  -> width:float
  -> window_height:float
  -> available:(Panel.t -> bool)
  -> content:'action Gpuio.View.t
  -> resources:Ochat_desktop_ui.Resources.registered
  -> on_select:(Panel.t -> 'action)
  -> on_toggle:(unit -> 'action)
  -> 'action Gpuio.View.t

(** Supply the current authorized Problems count, if there is one. *)
val render_with_count
  :  problems_count:string option
  -> selected:Panel.t
  -> expanded:bool
  -> width:float
  -> window_height:float
  -> available:(Panel.t -> bool)
  -> content:'action Gpuio.View.t
  -> resources:Ochat_desktop_ui.Resources.registered
  -> on_select:(Panel.t -> 'action)
  -> on_toggle:(unit -> 'action)
  -> 'action Gpuio.View.t
