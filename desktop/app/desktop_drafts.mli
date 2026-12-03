open! Core

module Stamp : sig
  type t

  val of_snapshot : Gpuio.Text_input.Snapshot.t -> t
  val equal : t -> t -> bool
  val same_editor : t -> t -> bool
end

module Entry : sig
  type t
  type edit

  (** Text identity survives a native remount and caret changes. A real text
      edit, including editing away and back, retires the original identity. *)
  val create : on_change:(unit -> unit) -> t

  val edit : t -> edit
  val matches_edit : t -> edit -> bool
  val text : t -> string
  val selection : t -> Gpuio.Text_input.Selection.t option
  val stamp : t -> Stamp.t option
  val update : t -> Gpuio.Text_input.Snapshot.t -> unit
  val clear_if_unchanged : t -> Stamp.t -> unit
  val reading : t -> Ochat_desktop_conversation.Conversation_view.Reading.t
  val timing : t -> Agent_protocol.Pending_input.Timing.t
  val set_timing : t -> Agent_protocol.Pending_input.Timing.t -> unit
  val history_edit : t -> Desktop_history_review.t option
  val set_history_edit : t -> Desktop_history_review.t option -> unit
  val pending_edit : t -> Desktop_pending_review.t option
  val set_pending_edit : t -> Desktop_pending_review.t option -> unit
  val inspector : t -> Ochat_desktop_conversation.Conversation_inspector_state.t
end

type t

(** Keep at most eight session placements. Native text snapshots guarantee a
    256 KiB per-entry byte ceiling. An empty draft can make room for another
    placement; unsent text is never evicted. Keys are exact verified principals
    and host-qualified session references, within one exact runtime approval. *)
val create : unit -> t

val capacity : int
val has_unsent : t -> bool

val forget
  :  t
  -> origin:Desktop_session_pool.Origin.t
  -> principal:Agent_protocol.Id.Principal.t
  -> Agent_protocol.Session_ref.t
  -> unit

val can_open
  :  t
  -> origin:Desktop_session_pool.Origin.t
  -> principal:Agent_protocol.Id.Principal.t
  -> reference:Agent_protocol.Session_ref.t option
  -> bool

(** Call after verified admission and [can_open]; [None] leaves saved entries
    untouched. Opening an existing placement makes it most recently visited. *)
val open_entry
  :  t
  -> origin:Desktop_session_pool.Origin.t
  -> principal:Agent_protocol.Id.Principal.t
  -> reference:Agent_protocol.Session_ref.t
  -> on_change:(unit -> unit)
  -> Entry.t option
