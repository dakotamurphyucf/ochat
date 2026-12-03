open! Core
module P = Agent_protocol

(** Shared command discovery and admission for the workbench launcher, Conversation
    composer and terminal. Input-mode selection belongs to each frontend. The
    registry works from existing authorized observations and performs no reads or
    effects during discovery. *)
module Surface : sig
  type t =
    | Launcher
    | Composer
    | Terminal
end

module Id : sig
  type t =
    | Sessions
    | Attention
    | New_session
    | Runtime_hosts
    | Organize
    | Studio
    | Testing
    | Repl
    | Find
    | Details
    | Runs
    | Goals
    | Schedules
    | Skills
    | Recovery
    | Source
    | Continue
    | Cancel
    | Compact
    | Work
  [@@deriving compare, equal, sexp_of]

  val name : t -> string
end

module Argument : sig
  type t =
    | No_arguments
    | Optional_find_query
  [@@deriving equal, sexp_of]
end

module Metadata : sig
  type t = private
    { id : Id.t
    ; aliases : string list
    ; title : string
    ; help : string
    ; argument : Argument.t
    }
end

module Section : sig
  type t =
    | Details
    | Runs
    | Goals
    | Schedules
    | Skills
    | Recovery
  [@@deriving compare, equal, sexp]

  include Comparable.S with type t := t
end

module Source : sig
  (** A source pin already resolved by the caller's authorized source workflow.
      The member is a portable case-sensitive path relative to its granted root. *)
  type t = private
    { revision : P.Id.Prompt_revision.t
    ; read : P.Authoring.Source_read.Host_read_request.t
    }
  [@@deriving sexp_of]

  val create
    :  revision:P.Id.Prompt_revision.t
    -> P.Authoring.Source_read.Host_read_request.t
    -> t
end

module Epoch : sig
  (** Keep this token while refreshing ordinary observations. Replace it when
      changing route/selection, even when returning to the same session. *)
  type t

  val create : unit -> t
end

module Selection : sig
  (** [sections] is the consumer's installed and authorized inspector inventory.
      [source] comes from the existing guarded source resolver. The readiness
      observations inform command availability. The host checks them at admission. *)
  type t =
    { session_ref : P.Session_ref.t
    ; session : P.Session.t
    ; attachment : P.Session.Attachment.t option
    ; sections : Section.Set.t
    ; source : Source.t option
    ; has_saved_user_history : bool
    ; provider_ready : bool
    ; admission_resolved : bool
    }
end

module Context : sig
  type t

  (** [initialized_as] is the exact verified [Connection.initialization] value.
      Use None when host authority cannot currently be verified. *)
  val create
    :  epoch:Epoch.t
    -> initialized_as:P.Initialize.Response.t option
    -> selection:Selection.t option
    -> t
end

module Unavailable : sig
  type t =
    | Host_unavailable
    | Session_required
    | Selection_changed
    | Missing_scope of P.Scope.t
    | Section_unavailable
    | Attachment_required
    | Read_only
    | Session_not_idle
    | Session_not_ready_to_compact
    | Admission_unresolved
    | No_saved_user_history
    | Provider_unavailable
    | No_cancellable_operation
    | Source_unavailable
  [@@deriving equal, sexp_of]

  val message : t -> string
end

module Availability : sig
  type t =
    | Available
    | Unavailable of Unavailable.t
  [@@deriving equal, sexp_of]
end

module Row : sig
  type t =
    { metadata : Metadata.t
    ; availability : Availability.t
    }
end

(** Static rows for the selected surface, in stable display order. *)
val help : Context.t -> surface:Surface.t -> Row.t list

(** Launcher matches names and help. Composer/terminal match the first command
    word and aliases. Completion never resolves or suggests argument values. *)
val complete : Context.t -> surface:Surface.t -> query:string -> Row.t list

module Input : sig
  type t =
    | Literal of string
    | Command of string
end

module Navigation : sig
  type t =
    | Sessions
    | Attention
    | New_session of P.Id.Server.t
    | Runtime_hosts
    | Organize of P.Id.Server.t
    | Studio
    | Testing
    | Repl
    | Work of P.Session_ref.t
    | Find of P.Session_ref.t * string option
    | Inspect of P.Session_ref.t * Section.t
    | Source of P.Session_ref.t * Source.t
  [@@deriving sexp_of]
end

module Control : sig
  type t

  val id : t -> Id.t

  module Outcome = Session_handle.Selected_control.Outcome

  (** Execute only on the caller's already-owned session handle. Admission uses
      the original Initialize, attachment, target and a fresh selection check on
      the serialized request lane. The normal host authorization and receipts apply. *)
  val execute : t -> Session_handle.t -> (Outcome.t, P.Error.t) Result.t

  (** The same admission on the reconnect manager's current handle. *)
  val execute_reconnecting : t -> Reconnect.t -> (Outcome.t, P.Error.t) Result.t
end

module Action : sig
  type t =
    | Navigate of Navigation.t
    | Control of Control.t
end

module Invocation : sig
  type t

  (** A control can leave an original operation receipt. *)
  val is_control : t -> bool

  (** Check before applying a deferred UI result. Normal revisions/operation
      progress may change after dispatch. Identity, route, session generation and
      attachment must stay current. Navigation also checks its original target. *)
  val is_current : t -> Context.t -> bool
end

module Error : sig
  type t =
    | Empty_command
    | Invalid_command_line
    | Unknown_command
    | Wrong_surface
    | Unexpected_argument of Id.t
    | Unavailable of Unavailable.t
    | Context_changed
    | Service of P.Error.t
  [@@deriving sexp_of]

  val message : t -> string
end

module Parsed : sig
  type t =
    | Literal of string
    | Invocation of Invocation.t
end

(** Explicit commands accept names with or without a leading slash. Terminal
    also accepts a leading colon. After the first separating space/tab, Find
    keeps the entire original query. *)
val prepare : Context.t -> surface:Surface.t -> Input.t -> (Parsed.t, Error.t) Result.t

(** Select a visible row by stable ID. The arguments are the already isolated
    original argument bytes, if applicable. *)
val select
  :  Context.t
  -> surface:Surface.t
  -> Id.t
  -> ?argument:string
  -> unit
  -> (Invocation.t, Error.t) Result.t

(** Activate a visible composer or terminal completion. A partial command
    word may select the row, and the original argument bytes are retained. *)
val select_completion
  :  Context.t
  -> surface:Surface.t
  -> query:string
  -> Id.t
  -> (Invocation.t, Error.t) Result.t

module Delivery : sig
  type 'a t =
    | Current of 'a
    | Superseded of ('a, P.Error.t) Result.t
    (** Keep a superseded outcome with its original command. It may be a success
      or an uncertain reply. It must not update the new selection or cause a retry. *)
end

(** Recheck the original context and exact action before calling [run], and
    check identity again before returning its result. [current] is a read-only
    snapshot getter which must neither yield nor take the connection lock.
    [run] routes navigation to its ordinary authorized read path or calls
    [Control.execute] on the selected handle. A yielded navigation completion
    must still be bound to the invocation when applied. *)
val dispatch
  :  Invocation.t
  -> current:(unit -> Context.t)
  -> run:(Action.t -> ('a, P.Error.t) Result.t)
  -> ('a Delivery.t, Error.t) Result.t
