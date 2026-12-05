open! Core

(** A synchronized attached-session client used by terminal and automation
    front-ends. At most one subscribed handle owns notification reduction per
    connection. Unsubscribed handles may coexist, including with that reader;
    they do not consume events or update their projection from notifications.
    Each handle owns renewal of its own attachment lease. *)

type t

val initialize
  :  ?bounded_history:bool
  -> ?observed_attachment:bool
  -> ?max_inbound_event_bytes:int
  -> Connection.t
  -> implementation_name:string
  -> implementation_version:string
  -> (Agent_protocol.Initialize.Response.t, Agent_protocol.Error.t) result

(** Send one physical Initialize with explicit requested features. The
    response remains the authority for actually selected features; callers
    must check it before using a feature-specific client. The ordinary
    [initialize] retains its inference feature set. *)
val initialize_with_features
  :  ?max_inbound_event_bytes:int
  -> Connection.t
  -> implementation_name:string
  -> implementation_version:string
  -> features:string list
  -> (Agent_protocol.Initialize.Response.t, Agent_protocol.Error.t) result

(** When supplied, [initialized_as] must still be the exact current proof
    in the serialized request lane when attach is admitted. *)
val attach
  :  sw:Eio.Switch.t
  -> clock:_ Eio.Time.clock
  -> connection:Connection.t
  -> ?initialized_as:Agent_protocol.Initialize.Response.t
  -> session_id:Agent_protocol.Id.Session.t
  -> mode:Agent_protocol.Session.attachment_mode
  -> ?subscribe:bool
  -> ?after_sequence:int64
  -> ?reclaim_token:string
  -> ?previous_projection:Projection.t
  -> ?history_budget:Agent_protocol.History_budget.t
  -> ?on_update:(Projection.t -> unit)
  -> ?on_error:(Agent_protocol.Error.t -> unit)
  -> unit
  -> (t, Agent_protocol.Error.t) result

(** Open and subscribe to one exact observed, nonowner session incarnation.
    The caller owns the candidate connection and closes it on rejected or
    interrupted admission. *)
val attach_observed
  :  sw:Eio.Switch.t
  -> clock:_ Eio.Time.clock
  -> connection:Connection.t
  -> initialized_as:Agent_protocol.Initialize.Response.t
  -> request:Agent_protocol.Session_lifecycle.Observed_attach.t
  -> ?on_update:(Projection.t -> unit)
  -> ?on_error:(Agent_protocol.Error.t -> unit)
  -> unit
  -> (t, Agent_protocol.Error.t) result

val create
  :  sw:Eio.Switch.t
  -> clock:_ Eio.Time.clock
  -> connection:Connection.t
  -> spec:Agent_protocol.Session.Spec.t
  -> mode:Agent_protocol.Session.attachment_mode
  -> ?subscribe:bool
  -> ?on_update:(Projection.t -> unit)
  -> ?on_error:(Agent_protocol.Error.t -> unit)
  -> unit
  -> (t, Agent_protocol.Error.t) result

(** Submit one complete original stopped seed without attachment or activation.
    The request owns its idempotency key and already-converted neutral transcript.
    Connection retains uncertain original commands for ordinary receipt recovery;
    retry never selects new code or implicitly starts a session. *)
val seed
  :  Connection.t
  -> Agent_protocol.Session_seed.Request.t
  -> (Agent_protocol.Session_seed.Result.t, Agent_protocol.Error.t) result

val session_id : t -> Agent_protocol.Id.Session.t

module Command_observation : sig
  type t =
    { initialized_as : Agent_protocol.Initialize.Response.t
    ; attachment : Agent_protocol.Session.Attachment.t
    }
end

(** A non-suspending observation of the attached physical initialization.
    Reinitializing or closing its connection withdraws the observation. *)
val command_observation : t -> Command_observation.t option

val attachment : t -> Agent_protocol.Session.Attachment.t

(** [reclaim_token t] returns the one-time owner credential issued for the
    current owner attachment. Clients that need reconnect across a changed
    authenticated identity must protect this value as a secret. *)
val reclaim_token : t -> string option

val projection : t -> Projection.t

type history_page = private
  { window : Agent_protocol.Public.History.Window.t
  ; generation : int
  ; revision : int64
  ; latest_event_sequence : int64
  ; basis : Projection.history_basis
  }

type history_page_status =
  | Current
  | Awaiting_projection
  | Stale

(** A page never confers authority beyond the current synchronized projection.
    Keep a page with a newer durable sequence private until notifications reach
    that sequence on the same lineage. A revision can advance independently of
    the notification sequence. Discard a stale page and request its exact anchor
    again if the current authority allows it. *)
val history_page_status : history_page -> projection:Projection.t -> history_page_status

(** Read a separate canonical page on this bounded attachment. Its editing
    and reading anchor lives in the caller. [Cursor_expired] calls for an
    exact saved anchor or a fresh [Latest] page. A reply must cover both
    counters already observed at read admission. *)
val history_page
  :  t
  -> position:Agent_protocol.History.Window_request.subscribed_position
  -> (history_page, Agent_protocol.Error.t) result

val last_error : t -> Agent_protocol.Error.t option

(** An explicit close releases a blocked notification reader and preserves its
    last projection and error. Unexpected stream closure records an error and
    marks the projection stale. [close] attempts server detach once, including
    for a handle already closed by a stream error. *)
val await_closed : t -> unit

val is_closed : t -> bool

val start
  :  t
  -> queue_if_limited:bool
  -> (Agent_protocol.Session.t, Agent_protocol.Error.t) result

val stop
  :  t
  -> mode:Agent_protocol.Session.stop_mode
  -> (Agent_protocol.Session.t, Agent_protocol.Error.t) result

val send_message
  :  t
  -> ?timing:Agent_protocol.Pending_input.Timing.t
  -> Agent_protocol.Session.Message_content.t
  -> (Agent_protocol.Method_result.Send_message.t, Agent_protocol.Error.t) result

(** Nonactivating, bounded inspection under the current host authorization.
    Unknown or expired disposition evidence is [Unavailable], never permission
    to resubmit. Private ownership and storage custody are not projected. *)
val pending_inputs
  :  t
  -> Agent_protocol.Page.Request.t
  -> (Agent_protocol.Pending_query.View.t, Agent_protocol.Error.t) Result.t

val pending_input
  :  t
  -> Agent_protocol.History.Id.t
  -> (Agent_protocol.Pending_query.Outcome.t, Agent_protocol.Error.t) Result.t

(** Control one occurrence using independent queue and content revisions. Uses
    the connection's retained original command and ordinary receipt recovery;
    an adopted winner is returned without altering canonical history. *)
val cancel_pending_input
  :  t
  -> expected_generation:int
  -> expected_pending_revision:Agent_protocol.Pending_input.Revision.t
  -> history_id:Agent_protocol.History.Id.t
  -> expected_content_revision:Agent_protocol.History.Content_revision.t
  -> (Agent_protocol.Pending_control.Result.t, Agent_protocol.Error.t) Result.t

val replace_pending_input
  :  t
  -> expected_generation:int
  -> expected_pending_revision:Agent_protocol.Pending_input.Revision.t
  -> history_id:Agent_protocol.History.Id.t
  -> expected_content_revision:Agent_protocol.History.Content_revision.t
  -> text:string
  -> (Agent_protocol.Pending_control.Result.t, Agent_protocol.Error.t) Result.t

(** Explicit run admission, retained by the connection for lost-reply reconciliation.
    Authored_start requires a genuine unconsumed startup capability. *)
val start_run
  :  t
  -> generation:int
  -> expected_revision:int64
  -> mode:Agent_protocol.Run.Mode.t
  -> input:Agent_protocol.Run_start.Input.t
  -> (Agent_protocol.Run_receipt.t, Agent_protocol.Error.t) result

(** Replace one saved canonical user-text occurrence at the exact advertised
    session/content revisions. Uses the connection's existing retained original
    command and receipt reconciliation for uncertain admissions. *)
val edit_history
  :  t
  -> expected_generation:int
  -> expected_revision:int64
  -> Agent_protocol.History_edit.t
  -> (Agent_protocol.Method_result.History_edit.t, Agent_protocol.Error.t) Result.t

(** Continue the saved current history without appending a new user occurrence
    or implicitly activating a stopped/unloaded runtime. *)
val continue_history
  :  t
  -> expected_generation:int
  -> expected_revision:int64
  -> (Agent_protocol.Method_result.History_continue.t, Agent_protocol.Error.t) Result.t

(** [delete_history t ~expected_revision id] requests a writer-authorized history
    mutation. The actor rejects stale revisions or active work. Projection
    replacement arrives through subscription events, not optimistic local edits. *)
val delete_history
  :  t
  -> expected_revision:int64
  -> Agent_protocol.History.Id.t
  -> (Agent_protocol.Session.t, Agent_protocol.Error.t) result

val compact
  :  t
  -> expected_revision:int64 option
  -> (Agent_protocol.Session.t, Agent_protocol.Error.t) result

val cancel_operation
  :  t
  -> Agent_protocol.Id.Operation.t
  -> (Agent_protocol.Session.t, Agent_protocol.Error.t) result

(** These variants retain ordinary command receipts while checking selection and
    authority at serialized admission. They do not create an attachment. *)
module Selected_control : sig
  module Request : sig
    type t =
      | Continue of
          { generation : int
          ; revision : int64
          }
      | Cancel of Agent_protocol.Id.Operation.t
      | Compact of { revision : int64 }
    [@@deriving equal]
  end

  module Outcome : sig
    type t =
      | Continued of Agent_protocol.Method_result.History_continue.t
      | Cancellation_requested of Agent_protocol.Session.t
      | Compacted of Agent_protocol.Session.t
  end

  val execute
    :  t
    -> guard:Connection.Selection_guard.t
    -> attachment_id:Agent_protocol.Id.Attachment.t
    -> Request.t
    -> (Outcome.t, Agent_protocol.Error.t) result
end

val respond_permission
  :  t
  -> permission_id:Agent_protocol.Id.Permission.t
  -> permission_generation:int
  -> choice:Agent_protocol.Permission.choice
  -> reason:string option
  -> (Agent_protocol.Permission.t, Agent_protocol.Error.t) result

(** [revoke_grant t ~grant_id ~reason] revokes an active session grant through
    the current write attachment. *)
val revoke_grant
  :  t
  -> grant_id:Agent_protocol.Id.Grant.t
  -> reason:string
  -> (Agent_protocol.Grant.t, Agent_protocol.Error.t) result

(** [read_audit t ~limit] reads the newest authorized audit page scoped to the
    attached session. *)
val read_audit
  :  t
  -> limit:int
  -> (Agent_protocol.Audit.t Agent_protocol.Page.t, Agent_protocol.Error.t) result

val reset
  :  t
  -> expected_revision:int64
  -> keep_history:bool
  -> keep_tasks:bool
  -> keep_cache:bool
  -> keep_workspace:bool
  -> keep_grants:bool
  -> keep_labels:bool
  -> (Agent_protocol.Session.t, Agent_protocol.Error.t) result

val rebuild
  :  t
  -> expected_revision:int64
  -> prompt_choice:Agent_protocol.Session.Rebuild_request.prompt_choice
  -> (Agent_protocol.Session.t, Agent_protocol.Error.t) result

val export
  :  t
  -> format:Agent_protocol.Session.Export_request.format
  -> revision:int64 option
  -> (Agent_protocol.Method_result.Export.t, Agent_protocol.Error.t) result

(** [download_blob t ~blob ~output] streams and validates a session-owned blob
    through transport-neutral bounded protocol reads. *)
val download_blob
  :  t
  -> blob:Agent_protocol.Blob.Metadata.t
  -> output:_ Eio.Flow.sink
  -> (unit, Agent_protocol.Error.t) result

val delete
  :  t
  -> expected_revision:int64
  -> policy:Agent_protocol.Session.Delete_request.policy
  -> confirmation:string
  -> (Agent_protocol.Method_result.Delete.t, Agent_protocol.Error.t) result

(** Explicit detach attempts on this handle share one idempotency key. *)
val detach : t -> (unit, Agent_protocol.Error.t) result

val close : t -> unit

(** Revision-aware organization edit using the handle's retained command identity.
    Streaming execution does not advance this metadata revision. *)
val update_metadata
  :  t
  -> expected_metadata_revision:int64
  -> patch:Agent_protocol.Session_metadata.Patch.t
  -> (Agent_protocol.Session.t, Agent_protocol.Error.t) result

(** Host-authorized selected/pending/root-capture configuration. Unloaded reads
    do not activate a runtime or credential resolver. *)
val configuration
  :  t
  -> (Agent_protocol.Session_configuration.t, Agent_protocol.Error.t) Result.t

(** Explicit authorized instruction identity/control requests. This bound view
    has no local selection mirror; activation/removal retain caller-supplied
    keys for exact lost-reply retry. Refresh is discovery-only. *)
val instructions : t -> Instruction_controls.t

(** Authorized Goal operator calls bound to this handle's current attachment.
    Take a fresh Goal view after attaching before constructing a new control. *)
val goals : t -> (Goal_controls.t, Agent_protocol.Error.t) result

val fresh_runs : t -> (Fresh_runs.t, Agent_protocol.Error.t) result
val recurrences : t -> (Recurrence_controls.t, Agent_protocol.Error.t) result

val update_configuration
  :  t
  -> expected_generation:int
  -> expected_revision:int64
  -> Agent_protocol.Session_configuration.Patch.t
  -> (Agent_protocol.Session_configuration.t, Agent_protocol.Error.t) Result.t

(** Update historical logical membership under current writer and organization
    authority. Shares metadata CAS with name/labels; execution is unchanged. *)
val update_organization
  :  t
  -> host_id:Agent_protocol.Id.Server.t
  -> expected_metadata_revision:int64
  -> patch:Agent_protocol.Session_organization.Patch.t
  -> (Agent_protocol.Session.t, Agent_protocol.Error.t) result

(** The selected handle is rooted in one verified physical Initialize and one
    attachment generation. A successor attachment requires a new capability.
    [still_selected] is checked under the OCH-790 request admission lane and
    must never suspend. Typed child clients only use that lane. *)
module Selected : sig
  type handle = t
  type t

  type pending_target =
    { expected_generation : int
    ; expected_pending_revision : Agent_protocol.Pending_input.Revision.t
    ; history_id : Agent_protocol.History.Id.t
    ; expected_content_revision : Agent_protocol.History.Content_revision.t
    }

  type _ read =
    | Pending_inputs :
        Agent_protocol.Page.Request.t
        -> Agent_protocol.Pending_query.View.t read
    | Pending_input :
        Agent_protocol.History.Id.t
        -> Agent_protocol.Pending_query.Outcome.t read
    | Configuration : Agent_protocol.Session_configuration.t read
    | Prompt_upgrade_target :
        Agent_protocol.Id.Prompt_definition.t
        -> Agent_protocol.Prompt.t read
    | Configuration_options :
        { generation : int
        ; revision : int64
        }
        -> Agent_protocol.Session_configuration_options.t read

  type _ write =
    | Start : { queue_if_limited : bool } -> Agent_protocol.Session.t write
    | Stop_gracefully : { generation : int } -> Agent_protocol.Session.t write
    | Cancel_operation :
        { generation : int
        ; operation_id : Agent_protocol.Id.Operation.t
        }
        -> Agent_protocol.Session.t write
    | Send :
        Agent_protocol.Pending_input.Timing.t * Agent_protocol.Session.Message_content.t
        -> Agent_protocol.Method_result.Send_message.t write
    | Cancel_pending : pending_target -> Agent_protocol.Pending_control.Result.t write
    | Replace_pending :
        pending_target * string
        -> Agent_protocol.Pending_control.Result.t write
    | Edit_history :
        { generation : int
        ; revision : int64
        ; edit : Agent_protocol.History_edit.t
        }
        -> Agent_protocol.Method_result.History_edit.t write
    | Continue_history :
        { generation : int
        ; revision : int64
        }
        -> Agent_protocol.Method_result.History_continue.t write
    | Update_configuration :
        { generation : int
        ; revision : int64
        ; patch : Agent_protocol.Session_configuration.Patch.t
        }
        -> Agent_protocol.Session_configuration.t write
    | Upgrade_prompt :
        { generation : int
        ; revision : int64
        ; prompt_id : Agent_protocol.Id.Prompt_definition.t
        ; target_revision : Agent_protocol.Id.Prompt_revision.t
        ; allow_migration : bool
        }
        -> Agent_protocol.Session.t write
    | Update_metadata :
        { metadata_revision : int64
        ; patch : Agent_protocol.Session_metadata.Patch.t
        }
        -> Agent_protocol.Session.t write
    | Update_organization :
        { metadata_revision : int64
        ; patch : Agent_protocol.Session_organization.Patch.t
        }
        -> Agent_protocol.Session.t write
    | Respond_permission :
        { id : Agent_protocol.Id.Permission.t
        ; generation : int
        ; choice : Agent_protocol.Permission.choice
        ; reason : string option
        }
        -> Agent_protocol.Permission.t write
    | Start_run :
        { generation : int
        ; revision : int64
        ; mode : Agent_protocol.Run.Mode.t
        ; input : Agent_protocol.Run_start.Input.t
        }
        -> Agent_protocol.Run_receipt.t write

  val create
    :  handle
    -> still_selected:(unit -> bool)
    -> (t, Agent_protocol.Error.t) result

  (** The verifier may suspend without using this connection. The physical lane
      runs it before dispatch and rechecks the selected attachment afterward. *)
  val with_dispatch_verification
    :  t
    -> verify:(unit -> (unit, Agent_protocol.Error.t) result)
    -> t

  val reference : t -> Agent_protocol.Session_ref.t
  val generation : t -> int

  (** The admitted identifier for building recovery requests. The active
      selected capability is still required at actual admission. *)
  val attachment_id : t -> Agent_protocol.Id.Attachment.t

  val is_current : t -> bool

  (** Detach exactly the selected writer through the guarded request lane. A
      retired selection or retryable conflict leaves the handle available. *)
  val detach : t -> (unit, Agent_protocol.Error.t) result

  (** Delete using this exact current attachment and the reviewed revision.
      The policy is retained with the original receipt request. *)
  val delete
    :  t
    -> expected_revision:int64
    -> policy:Agent_protocol.Session.Delete_request.policy
    -> (Agent_protocol.Method_result.Delete.t, Agent_protocol.Error.t) result

  val archive
    :  t
    -> expected_revision:int64
    -> (Agent_protocol.Method_result.Delete.t, Agent_protocol.Error.t) result

  val can_read : t -> (unit, Agent_protocol.Error.t) result
  val can_review_prompt_upgrade : t -> (unit, Agent_protocol.Error.t) result

  (** Current selected authority can see full canonical payloads. Individual
      window entries can still be redacted or omitted by the host. *)
  val can_inspect_full_history : t -> bool

  val can_write : t -> 'a write -> (unit, Agent_protocol.Error.t) result
  val read : t -> 'a read -> ('a, Agent_protocol.Error.t) result

  type 'a prepared

  (** A fresh user action fixes its key and exact selection before scheduling. *)
  val prepare : t -> 'a write -> ('a prepared, Agent_protocol.Error.t) result

  val key : _ prepared -> Agent_protocol.Idempotency_key.t
  val execute : 'a prepared -> ('a, Agent_protocol.Error.t) result
  val pending_commands : t -> Connection.pending_command list

  (** A family is available when any of its features was negotiated. Each
      operation independently checks its own feature and authority. *)
  val goals : t -> (Goal_controls.t, Agent_protocol.Error.t) result

  val fresh_runs : t -> (Fresh_runs.t, Agent_protocol.Error.t) result
  val recurrences : t -> (Recurrence_controls.t, Agent_protocol.Error.t) result
  val instructions : t -> (Instruction_controls.t, Agent_protocol.Error.t) result
  val runs : t -> (Run_views.t, Agent_protocol.Error.t) result
  val recovery_windows : t -> (Recovery_windows.Selected.t, Agent_protocol.Error.t) result
end
