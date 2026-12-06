(** Typed request connection with one serialized transport owner. *)

type t

(** Uncertain original command identity, retained across lost replies. It may
    contain private attachment data and is never a serializable public profile. *)
type pending_command

val create : Transport.t -> t

val request
  :  t
  -> Agent_protocol.Command.t
  -> (Agent_protocol.Public.Result.t, Agent_protocol.Error.t) result

(** Accepts only the public Non_history response whitelist. Excludes the inline
    snapshot/history containers in get/create/attach, not authority or disclosure:
    export can still reference a history artifact. *)
val request_without_history
  :  t
  -> Agent_protocol.Command.t
  -> (Agent_protocol.Method_result.t, Agent_protocol.Error.t) result

(** A preflight for a selected session control. [still_selected] must be a
    read-only, non-yielding check of the caller's current observation. *)
module Selection_guard : sig
  type t

  val create
    :  initialized_as:Agent_protocol.Initialize.Response.t
    -> still_selected:(unit -> bool)
    -> t
end

(** Recheck the exact Initialize and current selection on the serialized request
    lane. Only continue-history, cancel-operation and compact are accepted. The
    ordinary receipt and authorization paths remain in effect. *)
val request_selected_control
  :  t
  -> guard:Selection_guard.t
  -> Agent_protocol.Command.t
  -> (Agent_protocol.Method_result.t, Agent_protocol.Error.t) result

(** A finite set of typed session clients can share the same guarded request
    lane. The selected value carries no transport or lifecycle API. *)
module Selected_session : sig
  type connection = t
  type t
  type access

  val read : ?feature:string -> unit -> access
  val write : ?feature:string -> unit -> access
  val permission : access
  val organize : access
  val stop : access
  val prompt_catalog : access
  val prompt_upgrade : access
  val note_delivery_management : access

  val create
    :  connection
    -> guard:Selection_guard.t
    -> mode:Agent_protocol.Session.attachment_mode
    -> session:Agent_protocol.Session_ref.t
    -> attachment_id:Agent_protocol.Id.Attachment.t
    -> t

  (** Verify the external authority inside the physical request lane immediately
      before dispatch. [verify] may suspend, must not use this connection, and
      never substitutes for the non-suspending selection check. The lane checks
      the selection again before writing. *)
  val with_dispatch_verification
    :  t
    -> verify:(unit -> (unit, Agent_protocol.Error.t) result)
    -> t

  val is_current : t -> bool

  (** The immutable proof at attachment admission. It supplies reply affinity
      and must never be used independently to admit a request. *)
  val admitted_as : t -> Agent_protocol.Initialize.Response.t

  val require : t -> access -> (unit, Agent_protocol.Error.t) result

  val request
    :  t
    -> Agent_protocol.Command.t
    -> (Agent_protocol.Method_result.t, Agent_protocol.Error.t) result

  (** Revalidate the exact retained occurrence and attempt on the selected
      controller. Its resolved Run also requires current target authorization. *)
  val request_occurrence_run
    :  t
    -> Agent_protocol.Recurrence_query.Occurrence_id.t
    -> attempt:int
    -> target:Agent_protocol.Recurrence_query.Target.t
    -> (Agent_protocol.Method_result.t option, Agent_protocol.Error.t) result

  (** Intents remain in the physical owner's ledger even after retirement.
      The caller settles them through the reconnecting owner. *)
  val pending_commands : t -> pending_command list
end

type recovery_command =
  | Enable of Agent_protocol.Recovery_query.Enable.t
  | List_windows of Agent_protocol.Recovery_query.List_windows.t
  | Query_history of Agent_protocol.Recovery_history_request.t
  | Read_text of Agent_protocol.Recovery_text_range.t
  | Read_asset of Agent_protocol.Recovery_asset_read.t
  | Inspect_context_facts of Agent_protocol.Recovery_context_facts.t
  | Inspect_rollover of Agent_protocol.Recovery_rollover_control.Inspect.t
  | Request_rollover of Agent_protocol.Recovery_rollover_control.Request.t
  | Checkpoint_and_rollover of
      Agent_protocol.Recovery_rollover_control.Checkpoint_request.t
  | Control_followup of Agent_protocol.Recovery_followup.t
  | Note_delivery of Agent_protocol.Recovery_note_delivery_control.Request.t
  | Note_shares of Agent_protocol.Recovery_note_share_control.Request.t

val request_selected_recovery
  :  Selected_session.t
  -> recovery_command
  -> (Agent_protocol.Method_result.t, Agent_protocol.Error.t) result

(** Process a recovery command on the ordinary request lane under the same
    successful physical Initialize, including after a suspended reply. *)
val request_recovery
  :  t
  -> initialized_as:Agent_protocol.Initialize.Response.t
  -> recovery_command
  -> (Agent_protocol.Method_result.t, Agent_protocol.Error.t) result

(** The last validated successful initialize response on this transport. Failed
    initialization and unrelated responses do not establish support; closed
    connections expose None. Capability selection does not grant authority. *)
val initialization : t -> Agent_protocol.Initialize.Response.t option

(** On the ordinary serialized request lane, check any supplied exact
    [initialized_as] proof before admitting the attachment. *)
val attach_session
  :  t
  -> ?initialized_as:Agent_protocol.Initialize.Response.t
  -> Agent_protocol.Session.Attach_request.t
  -> (Agent_protocol.Public.Result.Attach.t, Agent_protocol.Error.t) result

(** Return the exact physical Initialize present at serialized admission.
    A handle derived from the returned attachment may only use that proof. *)
val attach_session_with_identity
  :  t
  -> ?initialized_as:Agent_protocol.Initialize.Response.t
  -> Agent_protocol.Session.Attach_request.t
  -> ( Agent_protocol.Public.Result.Attach.t * Agent_protocol.Initialize.Response.t option
       , Agent_protocol.Error.t )
       result

(** Admit only on the initialized physical client that negotiated the observed
    attach and bounded history features. Check the returned bounded snapshot
    against the expected host, incarnation, revision floor and nonowner mode.
    The immutable request owns its key. *)
val attach_observed_session
  :  t
  -> initialized_as:Agent_protocol.Initialize.Response.t
  -> Agent_protocol.Session_lifecycle.Observed_attach.t
  -> (Agent_protocol.Public.Result.Attach.t, Agent_protocol.Error.t) result

val create_session_with_identity
  :  t
  -> Agent_protocol.Session.Create_request.t
  -> ( Agent_protocol.Public.Result.Create.t * Agent_protocol.Initialize.Response.t option
       , Agent_protocol.Error.t )
       result

(** Use the exact physical initialization on the serialized request lane.
    Negotiation, target host and response affinity are checked with ordinary
    provider receipt custody. *)
val request_provider_observed
  :  t
  -> initialized_as:Agent_protocol.Initialize.Response.t
  -> Agent_protocol.Provider_operator.Observed_request.t
  -> (Agent_protocol.Method_result.t, Agent_protocol.Error.t) result

(** Fixed-bound bootstrap for the actual installed Developer handler inventory.
    A successful Initialize selecting developer.run is required; no peer-supplied
    limits govern decoding of this first response. *)
val developer_capabilities
  :  t
  -> (Agent_protocol.Developer_common.Capabilities.t, Agent_protocol.Error.t) result

(** Same serialized request lane and physical initialization as [request].
    [Capabilities] uses [developer_capabilities]; all other closed Developer
    requests are redecoded and their method-affine responses validated against
    the effective limits from that same connection. This call may block: a
    same-connection Cancel cannot overtake Await_terminal. *)
val request_developer
  :  t
  -> limits:Agent_protocol.Developer_common.Limits.t
  -> Agent_protocol.Developer_wire.Request.t
  -> (Agent_protocol.Developer_wire.Response.t, Agent_protocol.Error.t) result

(** Fixed-bound bootstrap for the actual installed REPL handler inventory.
    Requires this physical Initialize to select [developer.repl]. The cached
    Capabilities expire when that Initialize identity changes or on close. *)
val repl_capabilities
  :  t
  -> (Agent_protocol.Developer_repl_wire.Capabilities.t, Agent_protocol.Error.t) result

(** Ordinary REPL requests share the serialized request lane and current Initialize with
    ordinary Developer calls. Except for Capabilities, this revalidates the
    closed request, selected feature, advertised method and exact installed
    limits, then decodes a method-affine bounded response. It owns no mutation
    recovery state: callers retain uncertain Create/Submit/Task/Reset/Close
    requests before calling it. The caller owns the one notification lease. *)
val request_repl
  :  t
  -> limits:Agent_protocol.Developer_repl_wire.Limits.t
  -> Agent_protocol.Developer_repl_wire.Request.t
  -> (Agent_protocol.Developer_repl_wire.Response.t, Agent_protocol.Error.t) result

(** Fixed-bound bootstrap for installed trace handlers on this physical
    Initialize. The cache expires at reinitialize or close. The selected trace
    feature and advertised Capabilities/Page methods are required. *)
val trace_capabilities
  :  t
  -> (Agent_protocol.Developer_trace_wire.Capabilities.t, Agent_protocol.Error.t) result

(** Closed read-only trace request on the ordinary serialized lane. Rechecks
    this physical Initialize generation, selected feature, advertised method,
    and exact installed limits before handoff and after response. Params and
    method-affine response are decoded under negotiated finite bounds. *)
val request_trace
  :  t
  -> limits:Agent_protocol.Developer_trace_wire.Limits.t
  -> Agent_protocol.Developer_trace_wire.Request.t
  -> (Agent_protocol.Developer_trace_wire.Response.t, Agent_protocol.Error.t) result

module Repl_control : sig
  (** The only REPL operations permitted to overtake a blocked ordinary request.
      Neither carries a new idempotency key or grants authority. *)
  type t =
    | Cancel_submission of Agent_protocol.Developer_repl_wire.Lookup.t
    | Task_cancel_and_wait of Agent_protocol.Developer_common.Lookup.t
end

(** Bounded same-connection control lane. [initialized_as] must be the exact
    successful physical Initialize captured by the upper client. Before and
    after a yield, check that generation, selected feature, advertised method,
    installed limits and close state. Response decoding remains method-affine
    and bounded; the server still performs current actor/lease authorization.
    A busy control lane fails with Resource_limit without queueing a waiter. *)
val request_repl_control
  :  t
  -> initialized_as:Agent_protocol.Initialize.Response.t
  -> limits:Agent_protocol.Developer_repl_wire.Limits.t
  -> Repl_control.t
  -> (Agent_protocol.Developer_repl_wire.Response.t, Agent_protocol.Error.t) result

(** Exclusive asynchronous consumer, claimed before session admission. *)
type notification_lease

val claim_notifications : t -> (notification_lease, Agent_protocol.Error.t) result

val next_owned_notification
  :  notification_lease
  -> (Agent_protocol.Envelope.t option, Agent_protocol.Error.t) result

val release_notifications : notification_lease -> unit

(** Legacy unowned drain returns None while an exclusive consumer is claimed. *)
val next_notification : t -> Agent_protocol.Envelope.t option

val close : t -> unit

module Pending_identity : sig
  (** Non-authority recovery coordinates from the retained original request.
      No params, attachment credentials or submitted content are exposed. *)
  type t =
    { method_name : string
    ; idempotency_key : Agent_protocol.Idempotency_key.t option
    }
end

(** Constant-time immutable projection, captured during the original bounded
    parameter admission; does not rebuild or serialize private request data. *)
val pending_identity : pending_command -> Pending_identity.t

(** Send an immutable retained lifecycle request under the exact current
    initialize proof. Unconfirmed outcomes remain in [pending_commands]. *)
val delete_retained_session
  :  t
  -> initialized_as:Agent_protocol.Initialize.Response.t
  -> Agent_protocol.Session_lifecycle.Retained_delete.t
  -> (Agent_protocol.Session_lifecycle.Result.t, Agent_protocol.Error.t) result

val pending_commands : t -> pending_command list

(** Transfer in-memory unresolved intents only after confirming the same host and
    principal. No request is executed. *)
val adopt_pending : t -> pending_command list -> (unit, Agent_protocol.Error.t) result

(** Read the existing receipt and retire a resolved original before a concurrent
    [pending_commands] can copy it. Missing, unavailable and pending receipts
    keep the original unresolved. *)
val reconcile
  :  t
  -> pending_command
  -> (Agent_protocol.Command_receipt.t, Agent_protocol.Error.t) result

(** Explicit operator choice to relinquish this client's uncertainty guard.
    Does not cancel or undo admitted work, nor establish whether it committed.
    Call only after presenting that uncertainty to the operator. *)
val abandon_pending : t -> pending_command -> unit
