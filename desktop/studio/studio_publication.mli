(** One user-reviewed, immutable saved Project publication. Same-host status
    observation never publishes, sends bytes, or changes the original parent. *)
module P = Agent_protocol

module B = P.Authoring_bundle.Bundle
module Saved = Studio_workspace_files.Workspace_saved_capture

module Parent : sig
  type t =
    | Independent
    | Original of P.Authoring.Context.Expected.t
end

module State : sig
  type t =
    | Not_started
    | Outcome_unknown of P.Error.t option
    | Observed of B.Status.state
end

module Pre_commit_check : sig
  type t =
    | Begin_receipt_unavailable
    | Staging
end

type t

val prepare
  :  Saved.t
  -> connection:Agent_client.Connection.t
  -> parent:Parent.t
  -> begin_key:P.Idempotency_key.t
  -> commit_key:P.Idempotency_key.t
  -> (t, P.Error.t) result

val fingerprint : t -> Chatml_source.Digest.t
val saved : t -> Saved.t
val revision : t -> Chatml_source.Digest.t
val key : t -> P.Idempotency_key.t
val state : t -> State.t
val requires_original : t -> bool

(** Fresh evidence from [check] about an intent for which this client never
    dispatched Commit. An unavailable Begin receipt leaves the outcome open. *)
val pre_commit_check : t -> Pre_commit_check.t option

(** Keep the original intent and allow only [check]. No remote action occurs.
    The caller must verify the displayed intent and current approval before
    retiring it to make room for a separately reviewed publication. *)
val retain_for_check : t -> (unit, P.Error.t) result

(** Dispatch once, after the caller's explicit snapshot review. Before every
    RPC [authorize] must approve the current exact application selection and
    durable host approval. This module additionally checks physical Initialize. *)
val publish
  :  t
  -> connection:Agent_client.Connection.t
  -> authorize:(unit -> (unit, P.Error.t) result)
  -> (unit, P.Error.t) result

(** Resolve the exact original Begin via read_begin, then use known-ID Status.
    The independently authorized fresh connection may differ physically. *)
val check
  :  t
  -> connection:Agent_client.Connection.t
  -> authorize:(unit -> (unit, P.Error.t) result)
  -> (unit, P.Error.t) result

(** Proceed from a freshly observed staging/validating request with original
    bytes and commit key. A required original physical parent is never replaced. *)
val resume
  :  t
  -> connection:Agent_client.Connection.t
  -> authorize:(unit -> (unit, P.Error.t) result)
  -> (unit, P.Error.t) result

(** Require a freshly authorized matching Published status before opening the
    exact immutable bundle on the verified physical connection. When Developer
    is negotiated, bind the context to the exact Testing authoring client. *)
val open_published
  :  t
  -> connection:Agent_client.Connection.t
  -> authoring:Agent_client.Authoring.t
  -> expected:B.Receipt.t
  -> authorize:(unit -> (unit, P.Error.t) result)
  -> (Studio_testing.Run_capture.t, P.Error.t) result
