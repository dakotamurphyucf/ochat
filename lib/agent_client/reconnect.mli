open! Core

(** Connection-loss recovery for an attached agent session. The manager owns
    the current connection and session handle, preserves the last durable
    projection, and reattaches with its replay cursor after transport loss. *)

type status =
  | Connected
  | Reconnecting of { attempt : int }
  | Disconnected
  | Failed of Agent_protocol.Error.t
[@@deriving sexp]

type policy =
  { initial_delay : Time_ns.Span.t
  ; maximum_delay : Time_ns.Span.t
  ; multiplier : float
  ; jitter_ratio : float
  ; maximum_attempts : int option
  }

type t

val default_policy : policy

val attach
  :  sw:Eio.Switch.t
  -> clock:_ Eio.Time.clock
  -> connection:Connection.t
  -> reconnect:(unit -> (Connection.t, Agent_protocol.Error.t) result) option
  -> session_id:Agent_protocol.Id.Session.t
  -> mode:Agent_protocol.Session.attachment_mode
  -> ?history_budget:Agent_protocol.History_budget.t
  -> ?max_inbound_event_bytes:int
  -> ?policy:policy
  -> ?on_update:(Projection.t -> unit)
  -> ?on_status:(status -> unit)
  -> ?on_error:(Agent_protocol.Error.t -> unit)
  -> unit
  -> (t, Agent_protocol.Error.t) result

(** Transfer freshly initialized connections that have already passed the
    caller's verification. The manager requires the supplied proof from
    [Connection.initialization] at actual serialized attachment admission.
    Reconnection checks the original host and principal and reuses the fresh
    connection's negotiated features and limits. *)
val attach_initialized
  :  sw:Eio.Switch.t
  -> clock:_ Eio.Time.clock
  -> connection:Connection.t * Agent_protocol.Initialize.Response.t
  -> reconnect:
       (unit
        -> ( Connection.t * Agent_protocol.Initialize.Response.t
             , Agent_protocol.Error.t )
             result)
         option
  -> session_id:Agent_protocol.Id.Session.t
  -> mode:Agent_protocol.Session.attachment_mode
  -> ?history_budget:Agent_protocol.History_budget.t
  -> ?policy:policy
  -> ?on_update:(Projection.t -> unit)
  -> ?on_status:(status -> unit)
  -> ?on_error:(Agent_protocol.Error.t -> unit)
  -> unit
  -> (t, Agent_protocol.Error.t) result

(** One bounded guarded attachment. Recovery is explicit: a replacement
    physical connection needs a fresh verified observation and admission. *)
val attach_observed_initialized
  :  sw:Eio.Switch.t
  -> clock:_ Eio.Time.clock
  -> connection:Connection.t * Agent_protocol.Initialize.Response.t
  -> request:Agent_protocol.Session_lifecycle.Observed_attach.t
  -> ?on_update:(Projection.t -> unit)
  -> ?on_status:(status -> unit)
  -> ?on_error:(Agent_protocol.Error.t -> unit)
  -> unit
  -> (t, Agent_protocol.Error.t) result

val create
  :  sw:Eio.Switch.t
  -> clock:_ Eio.Time.clock
  -> connection:Connection.t
  -> reconnect:(unit -> (Connection.t, Agent_protocol.Error.t) result) option
  -> spec:Agent_protocol.Session.Spec.t
  -> mode:Agent_protocol.Session.attachment_mode
  -> ?policy:policy
  -> ?on_update:(Projection.t -> unit)
  -> ?on_status:(status -> unit)
  -> ?on_error:(Agent_protocol.Error.t -> unit)
  -> unit
  -> (t, Agent_protocol.Error.t) result

val session_ref : t -> Agent_protocol.Session_ref.t
val session_id : t -> Agent_protocol.Id.Session.t

(** A bounded, separately read canonical page on the current verified
    attachment. Reattachment leaves the caller's exact reading anchor intact. *)
val history_page
  :  t
  -> position:Agent_protocol.History.Window_request.subscribed_position
  -> (Session_handle.history_page, Agent_protocol.Error.t) result

(** The current connected attachment and physical Initialize proof. Returns
    [None] if a reconnect/close or concurrent update prevents an immediate
    observation. Does not suspend or take the connection request lock. *)
val command_observation : t -> Session_handle.Command_observation.t option

val attachment : t -> Agent_protocol.Session.Attachment.t option
val reclaim_token : t -> string option
val projection : t -> Projection.t
val status : t -> status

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
  -> Agent_protocol.Session.Message_content.t
  -> (Agent_protocol.Method_result.Send_message.t, Agent_protocol.Error.t) result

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

(** Use the already-owned handle under a selected command's exact physical
    initialization/attachment guard. A reattach never retargets this command. *)
val execute_selected_control
  :  t
  -> guard:Connection.Selection_guard.t
  -> attachment_id:Agent_protocol.Id.Attachment.t
  -> Session_handle.Selected_control.Request.t
  -> (Session_handle.Selected_control.Outcome.t, Agent_protocol.Error.t) result

val respond_permission
  :  t
  -> permission_id:Agent_protocol.Id.Permission.t
  -> permission_generation:int
  -> choice:Agent_protocol.Permission.choice
  -> reason:string option
  -> (Agent_protocol.Permission.t, Agent_protocol.Error.t) result

val revoke_grant
  :  t
  -> grant_id:Agent_protocol.Id.Grant.t
  -> reason:string
  -> (Agent_protocol.Grant.t, Agent_protocol.Error.t) result

val read_audit
  :  t
  -> limit:int
  -> (Agent_protocol.Audit.t Agent_protocol.Page.t, Agent_protocol.Error.t) result

(** Read complete canonical history through the currently attached handle. The
    complete export/download uses that one handle even if reconnection occurs;
    transport loss is returned without retrying against another revision. No
    attachment, reader, or connection is created. See [Canonical_export.read]. *)
val read_canonical
  :  t
  -> revision:int64
  -> limits:Document_schema.Limits.t
  -> checkpoint:(unit -> unit)
  -> (Canonical_export.t, Agent_protocol.Error.t) Result.t

(** A retryable lifecycle conflict leaves the attachment available for another attempt. *)
val detach : t -> (unit, Agent_protocol.Error.t) result

val close : t -> unit
val pending_commands : t -> Connection.pending_command list

val reconcile
  :  t
  -> Connection.pending_command
  -> (Agent_protocol.Command_receipt.t, Agent_protocol.Error.t) result

module Selected = Session_handle.Selected

(** Acquire a capability from the current attached handle. No future
    reconnect can retarget this capability or an operation already queued on it. *)
val select
  :  t
  -> still_selected:(unit -> bool)
  -> (Selected.t, Agent_protocol.Error.t) result
