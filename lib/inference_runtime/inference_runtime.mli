open! Core
module Context_capacity = Context_capacity
module Protected_delivery = Protected_delivery

module Recovery_input : sig
  type t

  type row = private
    { ordinal : int
    ; occurrence : History_entry.Id.t
    ; digest : Chatml_source.Digest.t
    }

  val preparation_id : t -> string
  val configuration_digest : t -> Chatml_source.Digest.t
  val input_count : t -> int
  val rows : t -> row list
  val max_input_count : int
  val max_projection_bytes : int

  (** Use only for an already admitted neutral source row. Protected occurrence
      filtering precedes digests on [Prepared.recovery_input]. *)
  val projected_digest
    :  ?charge_work:(int -> unit)
    -> ?checkpoint:(unit -> unit)
    -> History_entry.t
    -> remaining_bytes:int
    -> Chatml_source.Digest.t option * int
end

(** Trusted per-attempt application-submission checkpoint. A guard contains a
    host-owned [refresh] callback, not authority created by this module. Refresh
    may yield to read the real owner/Claim and returns a fresh, attempt-local
    final check closure. The returned closure must not yield and must validate
    the current actor, owner, parent, selection and deadline after all such
    reads. Composition keeps both guards: every refresh runs before every
    nonyielding final check. No refreshed witness is stored on a shared Context,
    so concurrent sibling attempts cannot overwrite one another. Exceptions
    and cancellation retain their original cause.
    The selected backend invokes [with_submission] after transport selection.
    It holds any source custody for the application write only. After acquisition,
    every refresh precedes the synchronous final checks, followed immediately by
    the actual write. [check] remains available to ordinary backends and rejects
    guarded source custody before running any callbacks. *)
module Submission_guard : sig
  type t

  val empty : t
  val create : refresh:(unit -> unit -> unit) -> t

  (** Hold grouped host source custody across refresh, any actual application
      admission, and the first write. A valid refresh returns a nonyielding
      check that can be performed both sides of that admission. *)
  val create_scoped
    :  leases:Protected_delivery.Lease.t list
    -> refresh:(unit -> unit -> unit)
    -> t

  (** Run a host writer only after the selected credential, operation and
      source guards pass. The returned check and ordinary final checks run
      synchronously again immediately before the actual application write.
      A writer must be idempotent for the same physical attempt. *)
  val create_admission : refresh:(unit -> unit -> unit) -> t

  (** Application-only admission after all ordinary admissions and their
      rechecks. The adapter performs its last transport authorization before
      this writer is called and again before application bytes. [check] rejects
      this guard because an inspection is not a write boundary. *)
  val create_write_admission : refresh:(unit -> unit -> unit) -> t

  val compose : t -> t -> t
  val check : t -> unit
  val with_submission : ?check_transport:(unit -> unit) -> t -> f:(unit -> 'a) -> 'a
end

(** Effectful inference boundary. A prepared value owns its actual adapter and
    host credential resolver; callers cannot pair it with another backend or
    account at dispatch. No canonical history or tool execution lives here. *)
module Preparation_error : sig
  type t =
    | Invalid_request of Inference.Request.Error.t
    | Target_mismatch
    | Target_unavailable
    | Target_denied
    | Reauthorization_required
    | Unsupported_input
    | Unsupported_setting
    | Incompatible_replay
    | Asset_unavailable
    | Transport_unavailable
    | Session_closed
    | Invalid_preparation
    | Protected_delivery of Protected_delivery.error
    | Request_limit of Document_schema.Error.t
  [@@deriving equal, sexp_of]
end

module Contract_error : sig
  type t =
    | Scope_mismatch
    | Accounting_identity_mismatch
    | Configuration_mismatch
    | Conflicting_candidate
    | Missing_candidate
    | Invalid_candidate
    | Missing_transport
    | Conflicting_transport
    | Invalid_usage
    | Conflicting_usage
    | Backend_terminal
    | Delivery_regression
    | Evidence_limit
  [@@deriving equal, sexp_of]
end

(** A trusted adapter violated its declared contract. Contains no provider body,
    exception message, endpoint or request data. This is not a transport retry
    signal. Strict caller callback exceptions propagate as their original values
    and backtraces, rather than being converted to this exception. *)
exception Contract_violation of Contract_error.t

module Limits : sig
  type t

  (** Positive bounds. Byte limits count encoded evidence, not OCaml heap size.
      A candidate is admitted under [event_limits] before publication; retained
      candidates additionally share [max_evidence_bytes]. *)
  val create
    :  event_limits:Document_schema.Limits.t
    -> max_candidates:int
    -> max_evidence_bytes:int
    -> (t, Preparation_error.t) Result.t

  (** 16 MiB per event, 64 MiB retained candidate evidence, 100,000 candidates. *)
  val default : t

  val event_limits : t -> Document_schema.Limits.t
  val max_candidates : t -> int
  val max_evidence_bytes : t -> int
end

module Receipt : sig
  (** [Response_output] covers the validated terminal output positions and order.
      Authoritative completed stream-item candidates can supply those positions:
      provider adapters may preserve exact item.done replay bytes after their
      provider-specific tracker validates a terminal envelope. Coverage does not
      claim candidate captures equal the raw terminal envelope. Generic candidate
      equality, eligibility and ownership remain exact. *)
  type output_coverage =
    | Response_output
    | Observed_prefix
  [@@deriving equal, sexp_of]

  type t

  (** Trusted adapter construction. Output contains only unique Candidate_ready
      events in actual response order, with the terminal's full scope. Usage is
      one authoritative Usage observation in that scope. Response_output means
      the complete supplied response array, including an incomplete/failed
      response; it does not imply successful generation. Observed_prefix retains
      only actually validated evidence when no complete response was received.
      No history commit or tool admission is asserted. *)
  val create
    :  terminal:Inference.Event.Terminal.t
    -> usage:Inference.Observation.t
    -> output:Inference.Event.t list
    -> output_coverage:output_coverage
    -> limits:Limits.t
    -> (t, Contract_error.t) Result.t

  val terminal : t -> Inference.Event.Terminal.t
  val usage : t -> Inference.Observation.t
  val output : t -> Inference.Event.t list
  val output_coverage : t -> output_coverage
end

module Plan : sig
  type t

  type run =
    sw:Eio.Switch.t
    -> scope:Transcript.Scope.t
    -> accounting_id:Inference.Observation.Observation_id.t
    -> note_delivery:(Inference.Event.Terminal.delivery -> unit)
    -> on_event:(Inference.Event.t -> unit)
    -> on_observation:(Inference.Observation.t -> unit)
    -> submission_guard:Submission_guard.t
    -> Receipt.t

  (** Trusted backend preparation. The closure captures the immutable lowered
      request, selected driver and exact host auth resolver. Its request is
      private. Configuration is the safe projection of this request's target,
      with the actual opaque preparation identity, transport and declarations.
      Fingerprint is private admission evidence, never public configuration.

      [run] emits only provisional Live/Candidate_ready events. It returns the
      terminal receipt; the outer Attempt owns final usage and terminal callback
      publication. [note_delivery] records conservative monotonic progress, with
      Response_started requiring actual response evidence. Missing progress is
      conservatively Possibly_submitted once backend execution begins.

      Expected auth/transport/provider failures return a truthful receipt.
      Unexpected exceptions, Eio cancellation and observer failures propagate.
      The closure performs no retry or interactive login. Explicit prefer-WS policy
      may select SSE only before any WS inference application submission; actual
      selected transport is published independently of immutable configuration.
      It delivers callbacks serially in this attempt's dynamic lifetime; none may
      escape after return. When policy is explicitly captured, normal submitted
      receipts require exactly one matching transport selection before response
      evidence. Concurrent or detached callbacks violate ownership.
      [submission_guard] is forwarded to the actual backend application-effect
      boundary; it is never inferred from transport observations. *)
  val create
    :  request:Inference.Request.t
    -> configuration:Inference.Observation.Configuration.t
    -> fingerprint:string
    -> run:run
    -> (t, Preparation_error.t) Result.t

  (** Trusted protected adapter. Configuration reflects omission of optional
      prompt-cache settings. Capacity is withheld when live results are present. *)
  val create_isolated
    :  request:Inference.Request.t
    -> configuration:Inference.Observation.Configuration.t
    -> fingerprint:string
    -> run:run
    -> (t, Preparation_error.t) Result.t

  (** Attest the encoder and coverage of the same finalized input captured by
      this plan. The callback runs only for explicit capacity assessment. *)
  val with_capacity_source : t -> Context_capacity.Source.t -> t
end

module Session = Session

module Adapter : sig
  module Session_binding : sig
    type t

    val create
      :  prepare:
           (preparation_id:string
            -> Inference.Request.t
            -> (Plan.t, Preparation_error.t) Result.t)
      -> close:(unit -> unit)
      -> t

    (** Closed resources reject preparation. Already admitted execution retains
        original adapter evidence/cancellation, never a fabricated receipt. *)
    val prepare
      :  t
      -> preparation_id:string
      -> Inference.Request.t
      -> (Plan.t, Preparation_error.t) Result.t

    val close : t -> unit
  end

  type t

  (** Trusted composition-root registration, not an ambient global registry.
      Binding/preparation perform no credential lookup or provider I/O. [bind]
      checks the actual captured profile/account/endpoint/revision against host
      policy. [prepare] returns a plan bound to this exact request and identity.

      Request-only guidance is denied by default, before adapter preparation.
      Opt-in asserts actual fixed User-level lowering, complete wire/provenance
      fingerprinting and private-data protection on every transport/session
      path. It is a trusted adapter contract, never source authorization.

      [model_independent_history] certifies that all future output remains
      replayable across the adapter's qualified models within the same
      binding. This is false by default, permitting settings edits within that
      origin and requiring the model to remain unchanged while output may
      still arrive. The closed guarantee composes across repeated edits;
      a directed compatibility check for particular retained items is not
      enough here. Preflight of existing history is independently required. *)
  val create
    :  ?supports_request_guidance:bool
    -> ?model_independent_history:bool
    -> ?prepare_with_policy:
         (policy:Inference.Observation.Transport_policy.t
          -> preparation_id:string
          -> Inference.Request.t
          -> (Plan.t, Preparation_error.t) Result.t)
    -> ?prepare_protected:
         (policy:Inference.Observation.Transport_policy.t
          -> materialized:Protected_delivery.Materialized.t
          -> preparation_id:string
          -> Inference.Request.t
          -> (Plan.t, Preparation_error.t) Result.t)
    -> ?open_session:
         (Session.t
          -> policy:Inference.Observation.Transport_policy.t
          -> (Session_binding.t, Preparation_error.t) Result.t)
    -> id:string
    -> limits:Limits.t
    -> bind:(Inference.Request.Target.t -> (unit, Preparation_error.t) Result.t)
    -> preflight_history:
         (target:Inference.Request.Target.t
          -> History_entry.t list
          -> (unit, Preparation_error.t) Result.t)
    -> prepare:
         (preparation_id:string
          -> Inference.Request.t
          -> (Plan.t, Preparation_error.t) Result.t)
    -> unit
    -> (t, Preparation_error.t) Result.t
end

module Attempt : sig
  type t
  type run_error = Already_started [@@deriving equal, sexp_of]

  val scope : t -> Transcript.Scope.t
  val accounting_id : t -> Inference.Observation.Observation_id.t
  val configuration : t -> Inference.Observation.Configuration.t

  (** Conservative delivery evidence remains inspectable after cancellation or
      observer failure. A normal receipt may establish definitely-not-submitted
      more precisely than the conservative state during execution. *)
  val delivery : t -> Inference.Event.Terminal.delivery

  (** Single use, under the caller's switch and cancellation context. No lazy
      stream escapes. Final receipt candidates reconcile exact prior evidence;
      unseen terminal-only candidates publish before final usage and exactly one
      matching terminal. Duplicate callback/receipt evidence never represents a
      second call. Callback failures retain their exception and backtrace.
      A normal return's usage is the same ID/revision/value published to the
      observer, not another consumption increment. No local Source_finished,
      canonical commit, tool effect or host-turn completion occurs here. *)
  val run
    :  ?submission_guard:Submission_guard.t
    -> t
    -> sw:Eio.Switch.t
    -> on_event:(Inference.Event.t -> unit)
    -> on_observation:(Inference.Observation.t -> unit)
    -> (Receipt.t, run_error) Result.t
end

module Prepared : sig
  type t

  val target : t -> Inference.Request.Target.t
  val preparation_id : t -> string
  val configuration : t -> Inference.Observation.Configuration.t
  val fingerprint : t -> string

  (** Physical association created by [start], including protected plans. *)
  val owns_attempt : t -> Attempt.t -> bool

  (** Check ordered, exact admitted history occurrences without returning any
      request data. Fails when a selected occurrence has a different payload. *)
  val includes_history : t -> History_entry.t list -> bool

  (** Inspect final positions in the admitted neutral request, excluding both
      ends of protected tool delivery before computing evidence. No request
      body, authority or provider materialization can escape. Oversized
      history yields no evidence. A preparation does not prove submission. *)
  val recovery_input : t -> Recovery_input.t option

  (** Nonyielding check of the same adapter/profile binding and resource owner.
      The returned closure retains no prepared request or source-count input. *)
  val binding_guard : t -> unit -> bool

  (** Explicit, local assessment of this accepted prepared request under the
      host policy. It allocates no attempt, does not authorize dispatch, and
      never performs authentication or provider I/O. No policy means unknown. *)
  val assess_capacity
    :  ?policy:Context_capacity.Policy.t
    -> t
    -> Context_capacity.Assessment.t

  (** Reject attempts to reuse a result from a different preparation or policy,
      including after independent preparation with the same display ID. *)
  val capacity_assessment_is_current
    :  ?policy:Context_capacity.Policy.t
    -> t
    -> Context_capacity.Assessment.t
    -> bool

  (** Local allocation only, before credential resolution or network effects.
      The trusted host supplies fresh actual scope/accounting identities and
      durably admits tracking before run. Reusing a scope across attempts is a
      host ownership error; this value is not a durable identity allocator.
      Repeated starts are explicit new attempts for ordinary requests. Protected
      preparation admits at most one actual root scope and one submission. *)
  val start
    :  t
    -> scope:Transcript.Scope.t
    -> accounting_id:Inference.Observation.Observation_id.t
    -> (Attempt.t, Preparation_error.t) Result.t
end

module Context : sig
  type t

  val create
    :  Adapter.t
    -> target:Inference.Request.Target.t
    -> (t, Preparation_error.t) Result.t

  (** Pure retained-history compatibility check for administration. Checks the
      exact target binding; allocates no plan/attempt and performs no auth/I/O.
      Final preparation must independently enforce the same history policy. *)
  val preflight_history
    :  t
    -> History_entry.t list
    -> (unit, Preparation_error.t) Result.t

  (** Pure check covering output the active source has yet to append. *)
  val retains_open_history : t -> source:Inference.Request.Target.t -> bool

  val target : t -> Inference.Request.Target.t
  val transport_policy : t -> Inference.Observation.Transport_policy.t

  (** Comparison/configuration data from this context's actual immutable
      adapter. It does not authorize a provider, actor, credential or effect.
      A physical host can use the admitted candidate ceiling when bounding
      retained call provenance without accepting a caller-supplied integer. *)
  val limits : t -> Limits.t

  (** Retains requested policy when detaching. Auxiliary/child execution uses an
      ephemeral per-attempt WS owner where supported; require never becomes SSE. *)
  val detach : t -> t

  val with_transport_policy : t -> Inference.Observation.Transport_policy.t -> t

  module Owned_binding : sig
    type context = t
    type t

    val context : t -> context

    (** Retires only this adapter resource/registration; never graph Session.
        Bounded cancellation-protected teardown may yield. *)
    val close : t -> unit
  end

  val open_owned_binding
    :  t
    -> Session.t
    -> (Owned_binding.t, Preparation_error.t) Result.t

  val with_session : t -> Session.t -> (t, Preparation_error.t) Result.t

  (** After current host resolution, retain the qualified graph context only for
      complete unchanged target/policy and the adapter's pure current-binding
      validation. Existing live authority/epoch checks still run at actual preparation
      and dispatch. Changed selection stays on the freshly resolved context. *)
  val reuse_unchanged : t -> previous:t -> t

  (** Restricts NEW preparation to an owning resource lifetime. Does not alter
      already prepared/admitted plans or their evidence/cancellation. No authority
      granted by this lifecycle guard. Callback must be pure/non-yielding. *)
  val with_preparation_lifetime : t -> is_open:(unit -> bool) -> t

  val derive_in_session
    :  t
    -> target:Inference.Request.Target.t
    -> (t, Preparation_error.t) Result.t

  (** The request must match this complete selected target. Final history,
      guidance, tools and immutable assets are already captured. A plan with a
      different request, preparation identity or safe configuration rejects.
      A protected plan must match the exact committed output in effective
      history. [protect_tool_arguments] also isolates a turn which may generate
      protected call arguments, before the tool has produced a delivery plan. *)
  val prepare
    :  ?protected_delivery:Protected_delivery.t list
    -> ?protect_tool_arguments:bool
    -> t
    -> preparation_id:string
    -> Inference.Request.t
    -> (Prepared.t, Preparation_error.t) Result.t

  (** Same adapter/profile/revision/account/endpoint; explicit model/settings
      edits only. Omitted child overrides inherit by making no edit. A different
      provider/account/endpoint requires an explicit host resolver/policy. This
      operation detaches graph resources; [derive_in_session] explicitly retains
      them for sequential turns in the same graph. *)
  val derive : t -> target:Inference.Request.Target.t -> (t, Preparation_error.t) Result.t
end

type resolver = Inference.Request.Target.t -> (Context.t, Preparation_error.t) Result.t
