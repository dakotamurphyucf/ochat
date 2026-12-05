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

  type bookmark =
    { anchor : Agent_protocol.History.Window_request.anchor
    ; offset : float
    ; trailing : Agent_protocol.History.Window_request.anchor option
    }

  (** The mounted adapter supplies exact current admission and outgoing-action
      checks. [current] samples known custody without IO. [check] also confirms
      a named profile with its durable approval store in the app's Eio scope. *)
  type authority =
    { key : Desktop_draft_checkpoint.Key.t
    ; current : unit -> bool
    ; check : unit -> bool
    ; unsent : unit -> bool
    }

  type checkpoint =
    | Pending
    | Unavailable
    | Known of Desktop_draft_checkpoint.revision option

  val authority : t -> authority option
  val bind : t -> authority -> unit
  val checkpoint : t -> checkpoint
  val set_checkpoint : t -> checkpoint -> unit
  val preedit : t -> bool
  val finish_editor : t -> unit

  (** Open history and queue form edits stay live until explicitly resolved.
      These forms do not belong to the unsent composer checkpoint. *)
  val has_unkept_edit : t -> bool

  val bookmark : t -> bookmark option
  val set_bookmark : t -> bookmark option -> unit
  val restored : t -> bool

  (** Exact predecessor of a delivered body, including after an edit.
      Observing a stored revision alone does not claim it. *)
  val restored_revision : t -> Desktop_draft_checkpoint.revision option

  (** A previously restored body became empty and its predecessor still needs a
      reviewed Quit decision. Merely observing a revision does not adopt it. *)
  val has_cleared_restored_draft : t -> bool

  val restore
    :  t
    -> text:string
    -> selection:Gpuio.Text_input.Selection.t
    -> bookmark:bookmark option
    -> unit

  (** Detect editor, text, directed selection, composition, authority, checkpoint
      and reading changes after a Quit plan was captured. *)
  val unchanged : t -> unit -> bool

  (** Initial transcript viewport reports may arrive during a cold composer read. *)
  val editor_unchanged : t -> unit -> bool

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
    placement unless it still owns the decision for a cleared restored draft.
    Unsent text is never evicted. Keys are exact verified principals and
    host-qualified session references, within one exact runtime approval. *)
val create : unit -> t

val capacity : int
val requires_quit_review : t -> bool
val entries : t -> Entry.t list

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
