(** Native status and bounded read-only inspection of the current analysis.
    Precise editor navigation and decorations consume the typed evidence. *)

val render
  :  Studio_analysis.state
  -> expanded:bool
  -> toggle:(unit -> unit Bonsai.Effect.t)
  -> width:float
  -> Ochat_desktop_ui.Resources.registered
  -> unit Bonsai.Effect.t Gpuio.View.t option
