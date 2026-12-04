(** App-owned Testing service for one verified host authority. All operations
    run on its owning Eio domain. The app owns physical connections and the
    single notification reader and joins them separately from dock placement. *)

module Protocol = Agent_protocol
module Developer = Protocol.Developer_common

module Plan : sig
  type t =
    | Check
    | Fixture of
        { input : Jsonaf.t
        ; fixtures : Developer.Fixture.t
        }
    | Live of
        { input : Jsonaf.t
        ; prompt : Protocol.Id.Prompt_definition.t
        ; workspace : Protocol.Id.Workspace_definition.t
        }

  val kind : t -> Developer.Kind.t
  val equal : t -> t -> bool
end

module Attempt : sig
  type t

  val lookup : t -> Developer.Lookup.t
  val capture : t -> Run_capture.Summary.t
  val kind : t -> Developer.Kind.t
end

module Receipt_link : sig
  type outcome =
    | Passed
    | Failed
    | Cancelled
    | Interrupted

  type t

  val attempt : t -> Attempt.t
  val command_id : t -> Protocol.Developer_command_id.t
  val owner : t -> Protocol.Execution_owner.developer
  val capture_fingerprint : t -> Chatml_source.Digest.t
  val request_fingerprint : t -> Chatml_source.Digest.t
  val outcome : t -> outcome
  val graph_fingerprint : t -> Chatml_source.Digest.t option
end

module Activity : sig
  type observation =
    | Current
    | Cancelling
    | Observation_unavailable of Protocol.Error.t
    | Cancellation_unconfirmed of Protocol.Error.t

  type t =
    | Idle
    | Submitting of Attempt.t
    | Rejected of Attempt.t * Protocol.Error.t
    | Submission_unknown of
        { attempt : Attempt.t
        ; error : Protocol.Error.t
        ; observed : Developer.View.t option
        }
    | Tracked of
        { attempt : Attempt.t
        ; view : Developer.View.t
        ; observation : observation
        }

  val blocks_submission : t -> bool
end

module Snapshot : sig
  type t

  val unavailable : t
  val activity : t -> Activity.t
  val online : t -> bool
  val can_submit : t -> Developer.Kind.t -> bool
  val recent : t -> Receipt_link.t list
  val last_receipt : t -> (Receipt_link.t * Protocol.Developer_receipt.t) option
end

type t

(** Requires a host-verified Initialize selecting real authoring and Developer
    features. Does not claim notifications, open resources or change grants. *)
val create
  :  ?authoring:Agent_client.Authoring.t
  -> Agent_client.Connection.t
  -> (t, Protocol.Error.t) result

(** Install a fresh physical connection after verified same-origin reconnect.
    Transfers exact pending Submit custody; sends no Submit or Cancel. *)
val reconnect
  :  ?authoring:Agent_client.Authoring.t
  -> t
  -> connection:Agent_client.Connection.t
  -> (unit, Protocol.Error.t) result

(** Fence new admission and suspend observation after the app's sole reader
    detects closure. An already-retired physical connection cannot invalidate
    the current endpoint. Outstanding receipt and pending custody remain. *)
val disconnected : t -> connection:Agent_client.Connection.t -> unit

(** Open on the same physical authoring/Developer connection. Opening an exact
    saved selection is the source owner's responsibility. A failed capture
    validation closes the tentative context. Superseded captures must be closed
    by their owner after any dependent execution has settled. *)
val open_capture
  :  t
  -> request:Protocol.Authoring.Context.Open_request.t
  -> selection:Run_capture.Selection.t
  -> target:Developer.Target.t
  -> entrypoint:string
  -> (Run_capture.t, Protocol.Error.t) result

(** Verify the original admitted context on its exact client before retaining
    the capture. A failure or cancellation releases the tentative context. *)
val open_capture_checked
  :  t
  -> request:Protocol.Authoring.Context.Open_request.t
  -> selection:Run_capture.Selection.t
  -> target:Developer.Target.t
  -> entrypoint:string
  -> verify:
       (Agent_client.Authoring.t
        -> Protocol.Authoring.Context.t
        -> (unit, Protocol.Error.t) result)
  -> (Run_capture.t, Protocol.Error.t) result

val snapshot : t -> Snapshot.t
val is_on_connection : t -> Agent_client.Connection.t -> bool

(** Logical receipt-owner identity. Disclosure still requires a new host read. *)
val receipt_origin : t -> Protocol.Initialize.Response.t

val await_after : t -> Snapshot.t -> unit
val can_submit : t -> Developer.Kind.t -> bool
val retains_capture : t -> Run_capture.t -> bool

(** The optional synchronous [admit] rechecks the caller's selected owner
    after the service lock is acquired, immediately before recording Submit. *)
val submit
  :  ?admit:(unit -> bool)
  -> t
  -> capture:Run_capture.t
  -> Plan.t
  -> (unit, Protocol.Error.t) result

val cancel : t -> Developer.Lookup.t -> (unit, Protocol.Error.t) result
val read_original : t -> Developer.Lookup.t -> (unit, Protocol.Error.t) result
val retry_original : t -> Developer.Lookup.t -> (unit, Protocol.Error.t) result

(** Pass an envelope from the caller's existing sole notification reader.
    Ignore envelopes from retired physical connections. Matching state-change
    hints invalidate one outstanding observation; they do not assert a result. *)
val notify
  :  t
  -> connection:Agent_client.Connection.t
  -> Protocol.Envelope.t
  -> (unit, Protocol.Error.t) result

(** One Eio observer per Testing owner. Watch then Observe for the exact active
    command, reobserve on invalidation, fall back to a bounded Observe cadence
    when events are unavailable. Cancel/join this fiber with the app's service
    switch. This does not read the physical notification queue. *)
val run_observer : t -> clock:_ Eio.Time.clock -> unit
