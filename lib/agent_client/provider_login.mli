(** Shared operator login calls on the connected runtime host. Credentials and
    provider exchanges stay on that host; this client owns no credential store,
    background polling or notification consumer. Ordinary mutations use the
    Connection original-command uncertainty and reconciliation discipline. *)

val status
  :  Connection.t
  -> Agent_protocol.Provider_operator.Status_request.t
  -> (Agent_protocol.Provider_operator.Status_result.t, Agent_protocol.Error.t) result

val begin_login
  :  Connection.t
  -> Agent_protocol.Provider_operator.Login_request.t
  -> (Agent_protocol.Provider_operator.Flow_ref.t, Agent_protocol.Error.t) result

(** Explicit private consumer for an owner-authorized, expiring live challenge.
    Display using Private_challenge accessors; never persist it in ordinary
    session state, logs or receipts. The host rechecks ownership and expiry. *)
val challenge
  :  Connection.t
  -> Agent_protocol.Provider_operator.Challenge_request.t
  -> (Agent_protocol.Provider_operator.Private_challenge.t, Agent_protocol.Error.t) result

val cancel
  :  Connection.t
  -> Agent_protocol.Provider_operator.Cancel_request.t
  -> (Agent_protocol.Provider_operator.Flow_result.t, Agent_protocol.Error.t) result

val logout
  :  Connection.t
  -> Agent_protocol.Provider_operator.Logout_request.t
  -> (Agent_protocol.Provider_operator.Logout_result.t, Agent_protocol.Error.t) result

(** Select the host's default profile using the exact selection revision from
    [status], not the setup or credential revision. The caller supplies the
    original idempotency key; lost replies remain in the same Connection for
    ordinary receipt reconciliation. No credential forwarding or session
    configuration/ownership change is implied by selection. *)
val select_profile
  :  Connection.t
  -> Agent_protocol.Provider_operator.Select_request.t
  -> (Agent_protocol.Provider_operator.Selection_result.t, Agent_protocol.Error.t) result

(** Observed provider operations require the exact physical initialization and
    [Agent_protocol.Provider_operator.observed_feature]. Uncertain mutations
    keep their original parameters and key in the Connection receipt ledger. *)
module Observed : sig
  val status
    :  Connection.t
    -> initialized_as:Agent_protocol.Initialize.Response.t
    -> Agent_protocol.Provider_operator.Status_request.t
    -> (Agent_protocol.Provider_operator.Status_result.t, Agent_protocol.Error.t) result

  val begin_login
    :  Connection.t
    -> initialized_as:Agent_protocol.Initialize.Response.t
    -> Agent_protocol.Provider_operator.Observation.t
    -> mode:Agent_protocol.Provider_operator.Login_mode.t
    -> idempotency_key:Agent_protocol.Idempotency_key.t
    -> (Agent_protocol.Provider_operator.Flow_ref.t, Agent_protocol.Error.t) result

  val logout
    :  Connection.t
    -> initialized_as:Agent_protocol.Initialize.Response.t
    -> Agent_protocol.Provider_operator.Observation.t
    -> idempotency_key:Agent_protocol.Idempotency_key.t
    -> (Agent_protocol.Provider_operator.Logout_result.t, Agent_protocol.Error.t) result

  (** A definite, pre-effect rejection for changed credential state. Refresh the
      profile and obtain a new explicit decision. *)
  val observation_changed : Agent_protocol.Error.t -> bool
end
