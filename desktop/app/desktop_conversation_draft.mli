open! Core

module Bookmark : sig
  type t = Desktop_drafts.Entry.bookmark

  (** A canonical history occurrence and its logical-point viewport offset. *)
  val create
    :  ?trailing:Agent_protocol.History.Window_request.anchor
    -> Agent_protocol.History.Window_request.anchor
    -> offset:float
    -> t option

  val anchor : t -> Agent_protocol.History.Window_request.anchor
  val offset : t -> float
end

module Payload : sig
  type t

  (** Committed nonempty composer text and directed UTF-8 byte offsets, as used
      by GPUIO. Only validated selections over the exact stored text are admitted. *)
  val create
    :  text:string
    -> selection:Gpuio.Text_input.Selection.t
    -> bookmark:Bookmark.t option
    -> (t, Agent_protocol.Error.t) result

  val text : t -> string
  val selection : t -> Gpuio.Text_input.Selection.t
  val bookmark : t -> Bookmark.t option

  (** The bounded versioned header precedes an exact raw UTF-8 body. *)
  val encode : t -> (string, Agent_protocol.Error.t) result

  val decode : string -> (t, Agent_protocol.Error.t) result
end

(** Checkpoint keys are derived only from a destination admitted by the caller. *)
val key
  :  Desktop_route_checkpoint.Session.t
  -> (Desktop_draft_checkpoint.Key.t, Agent_protocol.Error.t) result

val unavailable : string
val composing : string

(** Observe and read only while the exact writable owner is still admitted.
    No saved contents are installed by this operation. *)
val load
  :  Desktop_draft_checkpoint.t
  -> Desktop_drafts.Entry.authority
  -> Desktop_drafts.Entry.t
  -> still_mounted:(unit -> bool)
  -> (Desktop_drafts.Entry.checkpoint * Payload.t option) option

(** Retire any restored predecessor before a possibly delivered native send
    can enter the transport. A recovered body cannot return after an ambiguous
    admitted send. *)
val retire_before_send
  :  Desktop_draft_checkpoint.t
  -> Desktop_drafts.Entry.t
  -> still_current:(unit -> bool)
  -> (unit, string) result

type plan

val plan_quit
  :  Desktop_drafts.t
  -> Desktop_draft_checkpoint.t
  -> keep:bool
  -> (plan, string) result

val changes : plan -> Desktop_draft_checkpoint.change list
val still_current : plan -> unit -> bool
