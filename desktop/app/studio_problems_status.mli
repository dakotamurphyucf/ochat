(** Bounded Problems presentation using the shared native developer dock. *)

val body
  :  Studio_analysis.state
  -> actions:Studio_problem_actions.t
  -> width:float
  -> Ochat_desktop_ui.Resources.registered
  -> string option * unit Bonsai.Effect.t Gpuio.View.t
