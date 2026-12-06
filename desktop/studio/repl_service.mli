open! Core
module Protocol = Agent_protocol
module Wire = Protocol.Developer_repl_wire
module Capture = Studio_testing.Run_capture

(** One app-owned logical REPL on its owning Eio domain. The app provides the
    verified physical endpoint and its sole notification reader. The service
    retains wire custody independently of the native view and placement. *)
type t

module Selection : sig
  type t

  (** Opens an exact saved/reobserved or published/verified-and-rebound capture
      before this constructor. Prompt and workspace are authorized catalog IDs;
      the host checks their scopes and capture again on Create. *)
  val create
    :  Capture.t
    -> prompt:Protocol.Id.Prompt_definition.t
    -> workspace:Protocol.Id.Workspace_definition.t
    -> t

  val capture : t -> Capture.Summary.t
  val uses_capture : t -> Capture.t -> bool

  val uses_target
    :  t
    -> prompt:Protocol.Id.Prompt_definition.t
    -> workspace:Protocol.Id.Workspace_definition.t
    -> bool
end

module Instance : sig
  type t

  val captured : t -> Capture.Summary.t
  val wire : t -> Wire.View.t
  val revision : t -> Wire.Wire_id.Revision.t
end

module Operation : sig
  type kind =
    | Create
    | Statement
    | Run_task
    | Reset
    | Close
  [@@deriving equal]

  type t =
    | Idle
    | Sending of kind
    | Uncertain of kind * Protocol.Error.t
end

module Task : sig
  type t

  val reference : t -> Repl_transcript.Task.t
  val view : t -> Wire.Task_view.t
  val active : t -> bool
  val observation_available : t -> bool
end

module Snapshot : sig
  type t

  (** Safe presentation while no authorized physical binding is available. *)
  val unavailable : string -> t

  val online : t -> bool

  (** An unverified authorization, epoch or revision withholds the instance,
      receipts, tasks and continuation from this presentation snapshot. *)
  val withheld : t -> string option

  val instance : t -> Instance.t option
  val transcript : t -> Repl_transcript.t

  (** The exact bounded prefix the host acknowledged as incomplete. The next
      submitted line is a suffix; terminal settlement or Reset retires it. *)
  val continuation : t -> string option

  val operation : t -> Operation.t
  val tasks : t -> Task.t list
  val notice : t -> string option
end

module Action : sig
  type t =
    | Create of Selection.t
    | Submit of
        { instance : Instance.t
        ; source : string
        }
    | Run_task of Repl_transcript.Task.t
    | Reset of Instance.t
    | Close of Instance.t
end

type acknowledgement =
  | Applied
  | Statement of { clear_draft : bool }

(** The app owns initialization and retirement of this connection. Install
    replacements through [reconnect] rather than reinitializing it in place. *)
val create
  :  ?authoring:Agent_client.Authoring.t
  -> Agent_client.Connection.t
  -> (t, Protocol.Error.t) result

(** Revalidate the retained capture, instance, epoch and revision through the
    same host, principal and authentication kind. The original calls move
    through the existing typed custody client. Unverified state stays hidden
    until an exact authorized observation or receipt can establish its current
    revision. This transition only reads host state. *)
val reconnect
  :  ?authoring:Agent_client.Authoring.t
  -> t
  -> connection:Agent_client.Connection.t
  -> (unit, Protocol.Error.t) result

val disconnected : t -> connection:Agent_client.Connection.t -> unit

(** After physical closure, join the old local request waiter before attempting
    to adopt its pending ledger. No request is resent by this wait. *)
val await_retired_request : t -> (unit, Protocol.Error.t) result

val open_capture
  :  t
  -> request:Protocol.Authoring.Context.Open_request.t
  -> selection:Capture.Selection.t
  -> target:Protocol.Developer_common.Target.t
  -> entrypoint:string
  -> (Capture.t, Protocol.Error.t) result

val snapshot : t -> Snapshot.t

(** Logical receipt-owner identity. Disclosure still requires a new host read. *)
val receipt_origin : t -> Protocol.Initialize.Response.t

val await_after : t -> Snapshot.t -> unit
val authorized : t -> bool
val close_supported : t -> bool
val can_retry : t -> bool
val can_create : t -> bool
val blocks_replacement : t -> bool

(** Includes an idle or withheld evaluator, and a Create with uncertain outcome. *)
val owns_console : t -> bool

(** Local custody metadata for a definitively retired owner. Includes the
    original unresolved request and accepted active Tasks without source data
    or any read of the retired endpoint. *)
val unresolved_keys : t -> Protocol.Idempotency_key.t list

val retains_capture : t -> Capture.t -> bool

(** Check admission at the action boundary. Successful Create and Reset bind
    fresh instance/epoch state. Close releases it on authoritative acknowledgement.
    A cancelled waiter leaves its original key intact when custody was acquired.
    Statement semantic rejection preserves the draft and returns its transcript.
    A Need_more receipt saves the exact prefix and acknowledges its draft. *)
val perform
  :  ?admit:(unit -> bool)
  -> t
  -> Action.t
  -> (acknowledgement, Protocol.Error.t) result

(** Deliberately resends only the retained original. Observing a command or
    reconnecting never does this. A caller must retain its exact draft stamp if
    it wants to conditionally clear after a delayed success. *)
val retry : t -> (acknowledgement, Protocol.Error.t) result

(** Distinct from cancelling the local waiter. The corresponding target can be
    cancelled while its ordinary serialized request is still awaiting a reply. *)
val cancel_statement : t -> observed:Snapshot.t -> (unit, Protocol.Error.t) result

val cancel_task : t -> observed:Snapshot.t -> (unit, Protocol.Error.t) result

val inspect
  :  t
  -> Repl_transcript.Entry.t
  -> statement_index:int
  -> selector:Wire.Type_selector.t
  -> (Wire.Type_inspection.t, Protocol.Error.t) result

val complete
  :  t
  -> instance:Instance.t
  -> path:string list
  -> prefix:string
  -> (Wire.Completion_page.t, Protocol.Error.t) result

(** Task hints only wake the sole observer. A result is established by
    Watch/Observe on the exact lookup. End both loops with the app owner. *)
val notify
  :  t
  -> connection:Agent_client.Connection.t
  -> Protocol.Envelope.t
  -> (unit, Protocol.Error.t) result

val run_observer : t -> clock:_ Eio.Time.clock -> unit
