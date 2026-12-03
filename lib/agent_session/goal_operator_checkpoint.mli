(** Check that an authored request can become a durable operator checkpoint in
    the same committed transition as this exact completed Goal callback. The
    Actor has already authenticated and selected the live Run callback scope. *)
val validate
  :  Session_state.t
  -> index:Run_state.t
  -> run:Agent_protocol.Run.t
  -> wake:Agent_protocol.Run_wake.t
  -> executing:Agent_protocol.Moderator_execution.t
  -> completed:Agent_protocol.Moderator_execution.t option
  -> (unit, Agent_protocol.Error.t) result

(** Select a passive committed wait during same-source recovery. Every owned
    occurrence must already have succeeded, and the exact completed callback
    must still identify the retained moderator state and current Goal episode.
    This preserves a durable observation and acquires no execution authority. *)
val preserves_on_recovery
  :  Session_state.t
  -> index:Run_state.t
  -> Agent_protocol.Run.t
  -> bool
