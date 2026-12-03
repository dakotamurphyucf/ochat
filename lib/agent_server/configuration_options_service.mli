open! Core

(** Materialize only operator-declared candidates compatible with the attached
    actor's exact selected target and retained inputs. The check must run again
    immediately before disclosure. The read performs no activation or mutation. *)
val observe
  :  request:Agent_protocol.Session_configuration_options.Request.t
  -> state:Agent_session.Session_state.t
  -> current_state:
       (unit -> (Agent_session.Session_state.t, Agent_protocol.Error.t) Result.t)
  -> can_edit:(Agent_session.Session_state.t -> bool)
  -> declarations:Configuration_choices.t option
  -> policy:Agent_session.Configuration_policy.t
  -> readiness:
       (Inference.Request.Target.t
        -> Agent_protocol.Session_configuration_options.readiness * (unit -> bool))
  -> ( Agent_protocol.Session_configuration_options.t
       * (unit -> (unit, Agent_protocol.Error.t) Result.t)
       , Agent_protocol.Error.t )
       Result.t
