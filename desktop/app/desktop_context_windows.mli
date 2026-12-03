(** Recovery inspector state for one verified Conversation. The mount owns
    observations and confirmation focus. The session owner retains at most one
    unsettled rollover, including its original key, across a mount replacement.
    All callbacks and state transitions run on the application domain. *)

module P = Agent_protocol
module W = P.Recovery_rollover_control
module Facts = P.Recovery_context_facts.Reply

type basis =
  { generation : int
  ; attachment : P.Id.Attachment.t
  ; revision : int64
  ; writer : bool
  ; can_enable : bool
  }
[@@deriving equal]

type access =
  { visible : unit -> bool
  ; basis : unit -> basis option
  ; changed : unit -> unit
  ; open_history : close_inspector:bool -> unit
  ; restore_history : unit -> unit
  ; request :
      'a.
      still_selected:(unit -> bool)
      -> (Agent_client.Recovery_windows.Selected.t -> ('a, P.Error.t) result)
      -> deliver:(('a, P.Error.t) result -> unit)
      -> unit
  }

type owner
type t

val own : reference:P.Session_ref.t -> owner
val has_receipt_custody : owner -> bool
val mount : owner -> t
val hide : t -> unit
val observe : t -> access -> unit

type window =
  { index : int
  ; summary : P.Recovery_query.Summary.t
  ; expanded : bool
  ; facts : Facts.previous option
  ; commit : Facts.commit option
  }

type available =
  { current : W.Basis.t
  ; index : int option
  ; message_count : int option
  ; previous : window list
  ; commit : Facts.commit option
  ; checkpoint : W.Status.checkpoint option
  ; revealing : bool
  ; can_load_more : bool
  ; can_review : bool
  }

type status =
  | Checking
  | Unavailable of string
  | Disabled of { can_enable : bool }
  | Available of available

type attempt_status =
  | Idle
  | Sending
  | Unsettled of { can_retry : bool }
  | Settled of W.Receipt.t

type presentation =
  { status : status
  ; attempt : attempt_status
  ; notice : string option
  }

val present : t -> access -> presentation
val refresh : t -> access -> unit Bonsai.Effect.t
val enable : t -> access -> unit Bonsai.Effect.t
val load_more : t -> access -> unit Bonsai.Effect.t
val toggle : t -> access -> P.Recovery_window.Scope.t -> unit Bonsai.Effect.t

type review

val review : t -> access -> review option
val open_review : t -> access -> unit Bonsai.Effect.t
val reviewed_cut : review -> W.Basis.t
val reviewed_window_index : t -> access -> review -> int option
val dismiss : t -> access -> review -> unit Bonsai.Effect.t
val confirm : t -> access -> review -> unit Bonsai.Effect.t
val retry : t -> access -> unit Bonsai.Effect.t

type historical =
  | Current of Desktop_checkpoint_history.t
  | Stale

val historical : t -> access -> historical option
val return_to_history : t -> access -> unit Bonsai.Effect.t
val show_checkpoint : t -> access -> close_inspector:bool -> unit Bonsai.Effect.t
