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
