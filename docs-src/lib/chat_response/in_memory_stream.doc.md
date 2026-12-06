# in_memory_stream

Shared streaming/moderation boundary. Cancellation and sourced/history-correlated deltas are distinct from durable actor history; adapters must not replay finalized rows as duplicate tool progress.

See [agent-core embedding](../../agent-server/embedding.md),
[session/history behavior](../../agent-server/sessions-and-workspaces.md),
and [protocol synchronization](../../agent-server/protocol.md).

## Public contract

[Interface](../../../lib/chat_response/in_memory_stream.mli) · [implementation](../../../lib/chat_response/in_memory_stream.ml)

The following excerpt is the current callable contract. Eio switches own active
resources; preserve typed errors/cancellation and the host's authorization
boundary rather than bypassing the actor from a presentation adapter.

```ocaml
open! Core

(** Expected provider failure after preserving the accepted canonical prefix and
    completing already-admitted local outputs. No automatic retry is performed. *)
exception Inference_failed of Inference.Event.Terminal.t

(** Internal turn-driver implementation for moderated in-memory streams.

    The preferred public wrapper is {!Chat_response.Chatml_turn_driver}. For
    the canonical safe-point and effective-history semantics, see
    [docs-src/chatml-safe-point-and-effective-history.md].

    The Phase 2 bounded-turn contract that this module enforces in part is
    documented in [docs-src/chatml-budget-policy.md].

    Forked turns keep child history, moderator boundaries and input queues
    isolated from the root. They forward source-attributed live events and
    tool progress, but only the completed tool result enters root history. *)

module Safe_point_input : sig
  (** Inserted data and continuation requests are independent. Only genuine
      deferred user input follows the user-driven continuation path; notification
      wake requests must use the normal runtime policy and self-trigger budget. *)
  type batch = private
    { entries : History_entry.t list
    ; user_input : bool
    ; request_turn : bool
    }

  val empty : batch
  val user_entries : History_entry.t list -> batch

  (** The host supplies entries committed at this safe point and owns their
      disclosure, provenance and deduplication. The driver does not commit them
      again. True requests a continuation under policy; it is not acceptance of
      a durable wake receipt. Empty entries can request a wake for data already
      present in history. Idle scheduling and receipt disposition belong to the host. *)
  val notification_entries : request_turn:bool -> History_entry.t list -> batch

  val append : batch -> batch -> batch

  type t =
    { consume_entries : unit -> batch
    ; consume_compatibility_text : unit -> string option
    }
end

type post_stream =
  sw:Eio.Switch.t
  -> inputs:Openai.Responses.Item.t list
  -> Openai.Responses.Response_stream.t Seq.t

module Tool_dispatch : sig
  (** Trusted driver adapter. The host supplies its original, revalidated
      binding with invocation-local effect checks as one value. This adapter
      neither admits tools nor grants authority. Use [Tool_call.run_tool] to
      preserve currentness checks, observers and built-in fork substitution. *)
  type native_runner =
    Tool_call.Native.t -> payload:string -> Openai.Responses.Tool_output.Output.t

  (** Scheduling for a parallel provider-response batch. An [Operation_barrier]
      candidate may need operation-wide authorization. It starts after response
      ingestion and earlier results and their hooks, and later sibling dispatch
      waits for this call's result and hooks. Each provider response, including
      each nested response, has its own ordering. *)
  type batch_order =
    | Concurrent
    | Operation_barrier

  type rejection =
    | Invalid_input
    | Pre_tool
    | Pre_tool_failed
    | Session_ended
    (** The moderator has halted; do not start the requested implementation. *)

  type request =
    { kind : Tool_call.Kind.t
    ; original_name : string
    ; original_payload : string
    ; name : string
    ; payload : string
    ; rejection : rejection option
    ; call : History_entry.t
    ; history : History_entry.t list
    ; source : string option
    ; parent_call_id : string option
    }

  type result =
    { output : Openai.Responses.Tool_output.Output.t
    ; commit_output : (History_entry.t -> unit) option
    ; runtime_requests : Moderation.Runtime_request.t list
    }

  (** [run] dispatches after pre-tool moderation and canonical call commit.
      Service callbacks are trusted host code.
      With a service installed, failed pre-tool scripts produce [Pre_tool_failed]
      with bounded diagnostics; cancellation still propagates. Without a service,
      legacy pre-tool error propagation is unchanged.
      Original/final arguments are execution inputs, not display-redacted text.
      [Some] supplies a validated result; [None] selects normal native execution.
      A routed implementation must validate its final target/schema and call
      [authorize] before effects, including again after an owner-queue wait.
      Requests with [rejection] may only record that failure; they must not run an
      implementation or invoke [authorize]. Returning [None] preserves the
      native synthetic rejection without execution. Fork requests retain their
      separate [source] and [parent_call_id]; hosts must use the correct owner.
      [commit_output] replaces generic history append and must persist the output
      and receipt before returning. Failure skips publication and post hooks.
      Pre-tool and implementation runtime requests are surfaced after publication.
      End-session requests
      suppress further moderator hooks and follow-up turns after pending outputs
      are handled. Other requests participate in the normal turn-end decision. *)
  type protection =
    { claims : name:string -> bool
    ; take : unit -> Inference_runtime.Protected_delivery.t list
    ; close : unit -> unit
    }

  type t =
    { protection : protection option
    ; for_fork : (source:string -> parent_call_id:string -> t) option
      (** Called inside the executing built-in fork to capture its actual owner.
          The returned service owns child tool admission, not root provider
          history. It must validate the branch identity and expiring parent
          authority on each call. Recursive forks acquire their own parent scope. *)
    ; commit_call : request -> bool
      (** Runs before appending a canonical call or observing it. A root service
          atomically saves the call and invocation intent. A fork service claims
          its temporary child entry without appending root history; [run] admits
          its child invocation before effects. Both return true. False uses the
          ordinary history append. Failure aborts the turn. No policy or
          implementation callback runs here. *)
    ; prepare_call :
        (request -> (Moderation.Tool_moderation.t option, string) Result.t) option
      (** Optional host policy after the canonical history identity is allocated,
          before the call is saved or observed. Input contains the child's already
          moderated call. Rewrites update both canonical history and dispatch;
          identity and original request evidence are retained. Rejected/invalid
          calls skip this callback. The host must validate its delegation and final
          selected capability; this callback grants no execution authority.
          Requests using this policy cannot fall back to a legacy dispatcher. *)
    ; validate_original :
        kind:Tool_call.Kind.t -> name:string -> payload:string -> (unit, string) Result.t
      (** Pure validation of the original target and arguments before pre-tool
          moderation. Unknown targets may pass to another host service. An error
          skips pre moderation and reaches [run] as [Invalid_input], with the
          original canonical call retained. Diagnostic text is not published. *)
    ; run :
        ?run_native:native_runner -> request -> authorize:(unit -> unit) -> result option
    }

  (** Compose host services with disjoint registered names. Every original-input
      validator runs (unknown names must pass); the first service claiming a
      final target owns execution/publication. Errors propagate, never fall
      through. The host must reject conflicting registrations before composing. *)
  val chain : t list -> t

  (** Install one host preparation policy on the composed dispatch service.
      Composing or replacing multiple such policies is rejected; the host must
      explicitly coordinate ancestor decisions in its single callback. *)
  val with_preparation
    :  t
    -> prepare:(request -> (Moderation.Tool_moderation.t option, string) Result.t)
    -> t
end

(** A post-tool observer failed after the initial output was committed. Hosts
    must record this separately; never re-execute the tool or replace its output. *)
exception Post_tool_moderation_failed of History_entry.t * string

(** Raised when an OpenAI stream emits no next event before its idle
    deadline. Each received event resets the deadline. *)
exception Openai_stream_idle_timeout of float

(** Host-owned event routing for identity-bearing streams. The host must claim
    durable event ownership, install the prospective checkpoint atomically, and
    define how returned runtime requests are consumed. Legacy raw-item APIs reject
    these handlers rather than discarding identity or bypassing ownership.
    Typed host effect rejection may raise [Ctx.Effect_rejected]; pre/post-tool
    observer exception adapters preserve it for the owning worker. Already
    committed calls/results remain factual when a later observer rejects. *)
type moderator_event_handlers =
  { before_model_call : unit -> (unit, string) result
    (** Called once before provider dispatch, after turn preparation and budget
        checks. A failed acknowledgement prevents the provider call. Transient
        model forks have no moderator and never invoke this callback. *)
  ; handle :
      history:History_entry.t list
      -> available_tools:Openai.Responses.Request.Tool.t list
      -> now_ms:int
      -> event:Moderation.Event.t
      -> (Moderation.Outcome.t option, string) result
  ; drain :
      history:History_entry.t list
      -> available_tools:Openai.Responses.Request.Tool.t list
      -> now_ms:int
      -> max_events:int
      -> (Moderation.Outcome.t list, string) result
  }

type moderator =
  { manager : Moderator_manager.t
  ; session_id : string
  ; session_meta : Jsonaf.t
  ; runtime_policy : Runtime_semantics.policy
  ; event_handlers : moderator_event_handlers option
  }

type pending_ui_request = Moderator_manager.pending_ui_request =
  | Ask_text of { prompt : string }
  | Ask_choice of
      { prompt : string
      ; choices : string array
      }

type moderated_tool_call =
  { call_item : Openai.Responses.Item.t
  ; kind : Tool_call.Kind.t
  ; name : string
  ; payload : string
  ; synthetic_result : Openai.Responses.Tool_output.Output.t option
  ; runtime_requests : Moderation.Runtime_request.t list
  }

val pending_ui_request : moderator -> pending_ui_request option

val resume_ui_request
  :  moderator
  -> response:string
  -> (Moderation.Outcome.t list, string) result

(** [prepare_turn_inputs ?safe_point_input ?moderator ~available_tools ~now_ms ~history]
    applies the explicit turn-start safe point before the next model call.

    The helper:
    {ol
    {- runs the moderator [turn_start] hook;}
    {- drains queued moderator internal events at the turn-start boundary;}
    {- computes effective request history through the moderator overlay; and}
    {- appends any compatibility-only safe-point text to the request after the
       turn-start boundary has decided the turn may proceed.}}

    [consume_entries] is used by the entry-native streaming loop after tool
    outputs complete; its batch separates canonical entries from user continuation
    and notification wake requests. Quiet notification data does not itself start
    another provider turn. [consume_compatibility_text] remains a request-only adapter
    for embedders using this raw helper.

    Without a moderator, [history] is forwarded unchanged unless
    [?safe_point_input] yields compatibility request text. *)
val prepare_turn_inputs
  :  moderator:moderator option
  -> ?safe_point_input:Safe_point_input.t
  -> available_tools:Openai.Responses.Request.Tool.t list
  -> now_ms:int
  -> history:Openai.Responses.Item.t list
  -> unit
  -> (Openai.Responses.Item.t list, string) result

(** [finish_turn ?moderator ~available_tools ~now_ms ~history] applies the
    explicit end-of-turn safe point after a streamed turn completes.

    The helper runs the moderator [turn_end] hook, then drains queued
    moderator internal events before returning surfaced runtime requests.
    Without a moderator, it is a no-op returning [[]]. *)
val finish_turn
  :  moderator:moderator option
  -> available_tools:Openai.Responses.Request.Tool.t list
  -> now_ms:int
  -> history:Openai.Responses.Item.t list
  -> (Moderation.Runtime_request.t list, string) result

(** [moderate_tool_call ...] applies the [pre_tool_call] moderation hook and
    returns the effective tool invocation together with any surfaced runtime
    requests. Rejected calls return a synthetic output payload instead of an
    executable invocation. *)
val moderate_tool_call
  :  moderator:moderator option
  -> available_tools:Openai.Responses.Request.Tool.t list
  -> now_ms:int
  -> history:Openai.Responses.Item.t list
  -> kind:Tool_call.Kind.t
  -> name:string
  -> payload:string
  -> call_id:string
  -> item_id:string option
  -> (moderated_tool_call, string) result

(** [handle_tool_result ...] applies the post-tool safe point for [item].

    The helper runs [post_tool_response], emits [message_appended] for the
    canonical tool output when appropriate, drains queued moderator internal
    events at that safe point, and returns surfaced runtime requests. *)
val handle_tool_result
  :  moderator:moderator option
  -> available_tools:Openai.Responses.Request.Tool.t list
  -> now_ms:int
  -> history:Openai.Responses.Item.t list
  -> name:string
  -> kind:Tool_call.Kind.t
  -> item:Openai.Responses.Item.t
  -> (Moderation.Runtime_request.t list, string) result

module Admitted_call : sig
  type t

  (** Comparison evidence for the actual attempt acknowledged by this request.
      A consumer must compare physical identity with its own retained attempt;
      this value alone grants no authority to execute a tool or child inference. *)
  val attempt : t -> Inference_runtime.Attempt.t

  (** The committed direct parent call. Its scope, entry ID and alias are
      correlation data and must be checked against the consumer's owned state. *)
  val parent : t -> Transcript.Scope.parent
end

(** [run_completion_stream_in_memory_entries ~env ~allocator ~history
    ~tools ()] streams a canonical conversation held entirely in memory.

    Compared to {!run_completion_stream} this helper:

    • Accepts an explicit identity-bearing [history] instead of reading a
      `.chatmd` file from disk.
    • Returns the *complete* history after all assistant turns and tool
      calls have been resolved.
    • Never touches the filesystem except for the persistent cache under
      `[~/.chatmd]`, making it suitable for unit-tests or server back-ends
      where direct file IO is undesirable.

    Optional callbacks mirror the streaming variant:

    • [?on_event] – receives published streaming events (token deltas,
      item completions, …), subject to the tool-argument delivery contract
      below. Defaults to a no-op. Ordinary callback exceptions are suppressed.
    • [?on_sourced_event] – receives the same transient events with source
      attribution. It is isolated independently from [?on_event], and ordinary
      callback exceptions are suppressed.
    • [?on_fn_out] – executed after each tool call completes, allowing the
      caller to react to side-effects without waiting for the final assistant
      answer. This and [?on_tool_out] are canonical publication callbacks;
      their exceptions propagate.

    Tool-argument delivery to [on_event], [on_sourced_event] and
    [on_history_event] is completion-only, even with the identity redactor.
    Function/custom tool items are announced with empty arguments/input;
    incremental argument/input fragments are withheld so a configured secret
    cannot be reconstructed across published chunks. Each argument/input
    completion publishes its fully redacted payload as one synthetic delta,
    followed by the redacted completion event. Missing tool metadata produces
    [<redacted>] instead of exposing an unfilterable completion payload.
    Assistant text and reasoning deltas retain incremental delivery. Display
    redaction does not replace the input used for tool execution.

    @param env      Standard Eio runtime environment.
    @param allocator Sole allocator for newly accepted canonical occurrences.
    @param history  Initial canonical conversation state.
    @param tools    Compile-time list of tool definitions visible to the
                    model.  Pass [[]] for none.
    @param tool_tbl Optional lookup table generated from [tools].  The
                    default builds a fresh table via
                    {!Ochat_function.functions} when omitted.
    @param temperature Temperature override forwarded the OpenAI request.
    @param max_output_tokens Hard cap on the number of tokens generated by
           the model per request.
    @param reasoning Optional reasoning settings forwarded to the API.
    @param moderator Optional session-scoped moderator runtime. When present,
           the driver applies [turn_start] before each model request,
           [message_appended] as canonical history items are produced,
           [pre_tool_call] and [post_tool_response] around tool execution,
           and [turn_end] after each streamed turn, using the moderator
           overlay to compute the effective request history. The Phase 2 budget
           contract for self-triggered turn limits and internal-event drain
           limits is documented in [docs-src/chatml-budget-policy.md].
    @param on_transcript_event Neutral transient read observations scoped to each
           actual execution/attempt. Finalized carries the exact entry only after
           its owning commit succeeds. Nested source entries never append parent
           canonical history. Observer exceptions and cancellation propagate;
           durable committed history remains authoritative for repair.
    @param on_scoped_tool_execution Strict transient tool delivery stamped with
           the actual execution/attempt captured when its runner starts. Direct
           child callbacks retain their child scope; duplicate built-in fork
           bridge traces are suppressed only on this channel. Other native-agent
           Trace observations retain the parent scope and do not claim a child
           source or attempt. Errors and cancellation propagate. On cancellation
           no strict Finished callback runs: the authoritative operation terminal
           fences live activity without claiming a tool output/outcome.
    @param on_admitted_call Strict callback for an eligible tool call after its
           canonical call entry and host admission have committed, before its
           execution can be scheduled. The opaque value binds this stream's
           exact acknowledged inference attempt to that entry and alias.
           Rejected, synthetic and duplicate candidates do not call it.
           Exceptions and cancellation propagate unchanged and prevent that
           tool effect. The default is a no-op for ordinary conversations.
    @param on_runtime_request Optional callback invoked for surfaced moderator
           runtime requests such as compaction or end-session notifications.

    @param history_compaction If [true], the function will compact the
           history so that multiple calls to the same file are replaced with a
           single call that points to the latest file content. Outputs for older calls are replaced with a
           place holder that points to the latest call output (stale) file content removed — see newer read_file output later

    @return The updated [history], i.e. the concatenation of the original
            [history] and every item produced during the streaming loop.

    @raise Any exception bubbled-up by the OpenAI client or user-supplied
           tool functions.  The function does **not** swallow errors. *)
val run_completion_stream_in_memory_entries
  :  env:Eio_unix.Stdenv.base
  -> inference_context:Inference_runtime.Context.t
  -> ?root_context:Root_context.t
  -> ?foreground_capacity:Foreground_capacity.t
  -> ?ordinary_write_admission:
       (Inference_runtime.Prepared.t -> Inference_runtime.Attempt.t -> unit -> unit)
  -> ?on_settled_batch:(Settled_tool_batch.t -> Settled_tool_batch.decision)
  -> ?successor:Root_context.Successor.t
  -> inference_identity:Neutral_turn.Identity.t
  -> on_inference_attempt:(Inference_runtime.Attempt.t -> unit)
  -> on_inference_completion:(Inference_client.Completion.t -> unit)
  -> ?agent_guidance:Agent_guidance.t
  -> ?take_protected_delivery:(unit -> Inference_runtime.Protected_delivery.t list)
  -> ?protect_tool_arguments:bool
  -> ?submission_guard:Inference_runtime.Submission_guard.t
  -> ?inference_relation:Transcript.Scope.relation
  -> ?on_inference_observation:(Inference.Observation.t -> unit)
  -> ?on_admitted_call:(Admitted_call.t -> unit)
  -> ?before_tool_effect:(unit -> unit)
       (** Strict selected-owner check after Started and before each native runner,
      including delayed calls. Existing admission and moderation still apply. *)
  -> ?before_inference_dispatch:(Inference_runtime.Prepared.t -> unit)
  -> ?resolve_inference_assets:(History_entry.t list -> Inference.Request.Asset.t list)
  -> ?datadir:Eio.Fs.dir_ty Eio.Path.t
  -> allocator:History_entry.Allocator.t
  -> ?id_source:History_entry.Id_source.t
  -> history:History_entry.t list
  -> ?on_transcript_event:(Transcript.Stream.t -> unit)
  -> ?on_scoped_tool_execution:
       (scope:Transcript.Scope.t -> Tool_execution_event.t -> unit)
  -> ?on_history_item_appended:(History_entry.t -> unit)
  -> ?on_fn_out:(Openai.Responses.Function_call_output.t -> unit)
  -> ?on_tool_out:(Openai.Responses.Item.t -> unit)
  -> ?on_history_tool_out:(History_entry.t -> unit)
  -> ?on_tool_execution:(Tool_execution_event.t -> unit)
  -> ?tool_batch_order:(name:string -> Tool_dispatch.batch_order)
       (** Pure scheduling classification of the final name after moderation and
           host preparation. Called only for executable parallel candidates.
           Defaults to [Concurrent] and grants no authority. *)
  -> ?authorize_tool:
       (kind:Tool_call.Kind.t -> name:string -> payload:string -> call_id:string -> unit)
  -> ?dispatch_tool:Tool_dispatch.t
  -> ?redact_tool_payload:(name:string -> string -> string)
  -> tools:Openai.Responses.Request.Tool.t list option
  -> ?tool_tbl:(string, Ochat_function.runner) Hashtbl.t
  -> ?temperature:float
  -> ?max_output_tokens:int
  -> ?reasoning:Openai.Responses.Request.Reasoning.t
  -> ?moderator:moderator
  -> ?before_model_call:(unit -> unit)
  -> ?prepare_model_input:
       (history:History_entry.t list
        -> effective:Moderation.Effective_entry.t list
        -> History_entry.t list)
  -> ?runtime_policy:Runtime_semantics.policy
  -> ?on_runtime_request:(Moderation.Runtime_request.t -> unit)
  -> ?history_compaction:bool
  -> ?fork_depth:int
  -> ?parallel_tool_calls:bool
  -> ?meta_refine:bool
  -> ?safe_point_input:Safe_point_input.t
  -> ?model:Openai.Responses.Request.model
  -> ?prompt_cache_key:string
  -> ?prompt_cache_retention:string
  -> ?post_stream:post_stream
  -> ?source:string
  -> ?parent_call_id:string
  -> ?sw:Eio.Switch.t
  -> unit
  -> History_entry.t list
(** [run_completion_stream_in_memory_entries ~allocator ~history ...] uses
    [id_source] as the source of canonical IDs when supplied and otherwise
    adapts [allocator]. Each identity-bearing
    stream callback is emitted only after its ID has been reserved, and the
    same ID appears in the returned history. Tool-call and tool-output entries
    remain distinct despite sharing a provider [call_id].

    [fork_depth] is the legacy wrapper's explicit recursion counter. Supplied
    depths 0 and 1 permit a built-in fork and increment the child counter; other
    depths return the legacy tool error without starting another model attempt.
    Omission retains the standalone engine's existing fork policy.

    [before_model_call] runs before each root provider request, after moderator
    admission and outside provider retries. Hosts use it to persist notification
    wake acceptance; an exception prevents the request. Forks do not inherit it.
    [prepare_model_input] follows that admission and receives identity-bearing
    effective history after moderator projection. The trusted host returns only
    newly committed reference entries; these are appended to both canonical
    history and this request, without user-submission/item-appended moderation.
    The hook runs once outside provider retries, never for forks or halted turns.
    An exception prevents the request. Hosts own atomic persistence, provenance
    and deduplication; returned IDs must already be durably reserved.
    [runtime_policy] overrides the moderator/default continuation policy for the
    root stream, including sessions without a moderator. *)

(** [handle_item_appended_entries ...] notifies the moderator about the final
    already-committed entry in [history]. Hosts call it once for a newly
    submitted user entry before starting a turn. It preserves canonical
    history, applies moderator projections, and reports runtime requests. *)
val handle_item_appended_entries
  :  moderator:moderator option
  -> on_runtime_request:(Moderation.Runtime_request.t -> unit)
  -> available_tools:Openai.Responses.Request.Tool.t list
  -> now_ms:int
  -> history:History_entry.t list
  -> (unit, string) result

module For_testing : sig
  (** Legacy parsing utility only; selected inference execution never retries
      transport, parsing or authentication failures automatically. *)
  val retry_request : sleep:(float -> unit) -> f:(unit -> 'a) -> 'a

  (** [retry_stream_start ~sleep create_stream] retries parsing failures raised
      before the first event is available. Once an event is published, later
      failures propagate rather than replaying visible output. *)
  val retry_stream_start : sleep:(float -> unit) -> (unit -> 'a Seq.t) -> 'a Seq.t

  (** [with_stream_idle_timeout ~clock ~seconds events] times out each wait for
      the next event independently. *)
  val with_stream_idle_timeout
    :  clock:_ Eio.Time.clock
    -> seconds:float
    -> 'a Seq.t
    -> 'a Seq.t

  (** [notify_each observers value] invokes every observer despite ordinary
      observer failures. Eio cancellation propagates. *)
  val notify_each : ('a -> unit) list -> 'a -> unit

  (** [emit_tool_output] exposes canonical callback behavior for regression
      tests. Callback exceptions propagate. *)
  val emit_tool_output
    :  on_fn_out:(Openai.Responses.Function_call_output.t -> unit)
    -> on_tool_out:(Openai.Responses.Item.t -> unit)
    -> kind:[ `Function | `Custom ]
    -> call_id:string
    -> result:Openai.Responses.Tool_output.Output.t
    -> Openai.Responses.Item.t
end
```
