(** Bounded actor-owned local run index. The enclosing named carrier retains
    historical absence and every unknown field. No runtime/callback is retained. *)
type t [@@deriving sexp]

(** Compare the complete native index, including private job-delivery disposition
    and optional-child wire presence. Unknown JSON remains with its document owner. *)
val equal : t -> t -> bool

(** Compare public run evidence and pending action state with typed equality.
    Private delivery-frame retention/disposition and wire-presence bookkeeping
    do not change the client observation. No IO or validation is performed. *)
val equal_observation : t -> t -> bool

val empty : t
val installation : t -> Run_source_installation.t

(** Optional current-installation lifecycle DATA. Historical absence and explicit
    null remain distinct in the wire carrier. No execution permission is issued. *)
val moderator_lifecycle : t -> Moderator_lifecycle.t option

val clear_moderator_lifecycle : t -> t

(** Only paired actual lifecycle claim application selects a new pointer. The
    enclosing State validates receipt/new-admission custody independently. *)
val capture_moderator_lifecycle
  :  t
  -> Moderator_lifecycle.t
  -> (t, Agent_protocol.Error.t) result

val runs : t -> Agent_protocol.Run.t list
val intents : t -> Run_intent.t list
val receipts : t -> Agent_protocol.Run_receipt.t list

(** Derived known terminal obligations. Capacity-only JSON projections never
    become index entries, runtime proof or admission authority. *)
val terminal_capacity : t -> (Run_terminal_capacity.t, Agent_protocol.Error.t) result

(** Existing exact job-frame and disposition byte credits, additive to shared
    terminal proof/receipt capacity. *)
val reserved_delivery_bytes : t -> int

val goal_links : t -> Run_goal_link.t list
val goal_link : t -> Agent_protocol.Id.Run.t -> Run_goal_link.t option

(** Pure association candidate, never authority. Exact actual retained Workflow
    admission is required; final transition validation additionally requires that
    the Run itself is newly admitted in that same transition. Immutable links
    survive terminal/source/reset/recovery and cannot be reassigned or removed. *)
val bind_goal : t -> Run_goal_link.t -> (t, Agent_protocol.Error.t) result

(** Immutable reciprocal origins follow the existing bounded Run/receipt
    retention policy. Complete nested carriers and wrapper unknowns are retained.
    These values are data, never current execution authority. *)
val recurrence_origins : t -> Recurrence_run_origin.t list

val recurrence_origin : t -> Agent_protocol.Id.Run.t -> Recurrence_run_origin.t option

(** One pure admission candidate: a new revision-zero Admitted Run, its exact new
    Admission receipt and origin. No independent late-attach writer is exposed.
    Exact retained origins retry as no-ops; conflicting or reassigned evidence
    rejects. Final transition and complete index/terminal capacity are validated
    before return. The actor still authenticates the real prepared owner. *)
val commit_recurrence_admission
  :  t
  -> run:Agent_protocol.Run.t
  -> receipt:Agent_protocol.Run_receipt.t
  -> origin:Recurrence_run_origin.t
  -> (t, Agent_protocol.Error.t) result

val job_deliveries : t -> Run_job_delivery.t list
val find_job_delivery : t -> Run_job_delivery.Key.t -> Run_job_delivery.t option

val enqueued_job_frame
  :  t
  -> frame:Chat_response.Background_delivery.t
  -> (Run_job_delivery.t option, Agent_protocol.Error.t) result

(** Internal immutable occurrence custody. Actor planners prove current source,
    actual completion and host authority before capture/enqueue/claim commits. *)
val add_job_delivery : t -> Run_job_delivery.t -> (t, Agent_protocol.Error.t) result

val replace_job_delivery : t -> Run_job_delivery.t -> (t, Agent_protocol.Error.t) result
val find : t -> Agent_protocol.Id.Run.t -> Agent_protocol.Run.t option

(** Same principal+request key returns the exact retained receipt only for the
    original digest. Source replacement never converts an old receipt to current
    authority; callers perform current visibility admission before lookup. *)
val receipt
  :  t
  -> principal_id:Agent_protocol.Id.Principal.t
  -> key:Agent_protocol.Idempotency_key.t
  -> request_sha256:string
  -> (Agent_protocol.Run_receipt.t option, Agent_protocol.Error.t) result

(** Pending Continue decisions may coalesce at one actual admission. Wait/Finish
    cannot supersede unresolved earlier decisions or silently erase their intent. *)
val check_action
  :  t
  -> run_id:Agent_protocol.Id.Run.t
  -> action:Agent_protocol.Run_action.t
  -> (unit, Agent_protocol.Error.t) result

val commit
  :  t
  -> run:Agent_protocol.Run.t
  -> receipt:Agent_protocol.Run_receipt.t
  -> intent:Run_intent.t option
  -> (t, Agent_protocol.Error.t) result

(** Advance retained owner evidence/dispositions without issuing a new action.
    Every run and intent must already exist; immutable receipts are preserved and
    the complete index transition is validated before admission. *)
val advance
  :  t
  -> run:Agent_protocol.Run.t
  -> intents:Run_intent.t list
  -> (t, Agent_protocol.Error.t) result

(** Lookup and atomic index candidate for using one actual operator checkpoint.
    The caller separately authenticates, commits canonical input and dispatches
    the actual operation. Receipt data confers no writer or runtime authority. *)
val goal_operator_input_receipt
  :  t
  -> principal_id:Agent_protocol.Id.Principal.t
  -> query:Agent_protocol.Goal_operator_input.Receipt_query.t
  -> (Agent_protocol.Goal_operator_input.Receipt.t option, Agent_protocol.Error.t) result

val advance_with_goal_operator_input
  :  t
  -> run:Agent_protocol.Run.t
  -> intent:Run_intent.t
  -> receipt:Agent_protocol.Goal_operator_input.Receipt.t
  -> (t, Agent_protocol.Error.t) result

(** Atomically claim a retained exact job delivery and consume its owning Wait.
    Both run evidence and carrier transition are validated as one final index. *)
val advance_claim
  :  t
  -> job_delivery:Run_job_delivery.t
  -> run:Agent_protocol.Run.t
  -> intents:Run_intent.t list
  -> (t, Agent_protocol.Error.t) result

(** One atomic source replacement retires all obsolete run scopes and pending
    action obligations. Checked ownership disposition is constructed by the actor
    from its actual owner state, not inferred by this index. *)
val replace_installation
  :  t
  -> installation:Run_source_installation.t
  -> retired_runs:Agent_protocol.Run.t list
  -> (t, Agent_protocol.Error.t) result

val to_jsonaf : t -> Jsonaf.t
val of_jsonaf : Jsonaf.t -> (t, Agent_protocol.Error.t) result
val shape : Document_schema.Shape.t

(** Check the actual structurally preserved run subtree against its outstanding
    occurrence reserves. Document adapters call this after adoption, so future
    metadata cannot consume space promised to an unresolved job Wait. *)
val validate_encoded_capacity : t -> Jsonaf.t -> (unit, Agent_protocol.Error.t) result

(** Host capacity adapter adds a nonnegative reserve derived from existing durable
    job retry policy. Uses the same actual raw subtree and outstanding Wait and
    carrier disposition reserves. *)
val validate_encoded_capacity_with_reserve
  :  t
  -> additional_bytes:int
  -> Jsonaf.t
  -> (unit, Agent_protocol.Error.t) result

val validate
  :  t
  -> session_id:Agent_protocol.Id.Session.t
  -> generation:int
  -> (unit, Agent_protocol.Error.t) result

val validate_transition : previous:t -> t -> (unit, Agent_protocol.Error.t) result

(** Complete an administrative candidate's already-planned single installation
    rotation with its final captured source. Validates [previous] -> candidate
    retirement first and [previous] -> final again; preserves every run, intent
    and immutable receipt. The candidate must be exactly one epoch ahead. This
    joins planning within one replacement commit, not two durable installations. *)
val complete_replacement
  :  t
  -> previous:t
  -> source:Agent_protocol.Invocation.observer option
  -> (t, Agent_protocol.Error.t) result
