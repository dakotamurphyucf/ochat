(** Pure current checkpoint selection and canonical candidate construction. The
    actor owns serialization and the actual prepared Turn and authority. *)
type t

val offer
  :  Session_state.t
  -> session:Agent_protocol.Session_ref.t
  -> principal_id:Agent_protocol.Id.Principal.t
  -> goal_id:Agent_protocol.Id.Goal.t
  -> now:Agent_protocol.Timestamp.t
  -> t option

val observation : t -> Agent_protocol.Goal_operator_input.Offer.t
val run : t -> Agent_protocol.Run.t

val require
  :  Session_state.t
  -> principal_id:Agent_protocol.Id.Principal.t
  -> intent:Agent_protocol.Goal_operator_input.Intent.t
  -> now:Agent_protocol.Timestamp.t
  -> (t, Agent_protocol.Error.t) result

val prepare
  :  t
  -> intent:Agent_protocol.Goal_operator_input.Intent.t
  -> entry:Agent_protocol.History.entry
  -> operation:Agent_protocol.Operation.t
  -> state:Session_state.t
  -> now:Agent_protocol.Timestamp.t
  -> (Run_state.t, Agent_protocol.Error.t) result
