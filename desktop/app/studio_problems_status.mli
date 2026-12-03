(** Bounded Problems presentation using the shared native developer dock. *)

val render
  :  Studio_analysis.state
  -> actions:Studio_problem_actions.t
  -> expanded:bool
  -> toggle:(unit -> unit Bonsai.Effect.t)
  -> width:float
  -> window_height:float
  -> Ochat_desktop_ui.Resources.registered
  -> unit Bonsai.Effect.t Gpuio.View.t
