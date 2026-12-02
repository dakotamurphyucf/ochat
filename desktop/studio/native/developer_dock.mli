(** A keyed developer dock frame. Selection, expansion and tool lifetimes belong
    to Studio. Supply only mounted tools and decorative, app-owned icons. *)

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
  -> tab_icon:(Panel.t -> 'action Gpuio.View.t option)
  -> on_select:(Panel.t -> 'action)
  -> on_toggle:(unit -> 'action)
  -> 'action Gpuio.View.t
