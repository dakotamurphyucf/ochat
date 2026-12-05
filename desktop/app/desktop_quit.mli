open! Core

type draft_choice =
  | Keep
  | Discard

module Consequences : sig
  type t =
    { local_work : bool
    ; local_turn : bool
    ; session_request : bool
    ; library_change : bool
    }

  val empty : t -> bool

  (** A late consequence may have resolved. A newly consequential action
      needs a fresh Quit review. *)
  val covers : t -> current:t -> bool
end

type drafts_review =
  | No_drafts
  | Drafts of Desktop_draft_checkpoint.review
  | Unavailable of string

type review =
  { consequences : Consequences.t
  ; drafts : drafts_review
  }

val needs_confirmation : review -> bool
val describe : review -> string * string
val draft_changed : string

(** Capture the exact metadata revision before reviewing either draft owner. *)
val review_drafts
  :  Desktop_draft_checkpoint.t
  -> scope:Gpuio_eio.Scope.t
  -> drafts_review Bonsai.Effect.t

val prepare_conversation
  :  Desktop_conversation.t option
  -> (unit, string) result Bonsai.Effect.t

(** Review both native owners and perform one local transaction in the
    application scope. On uncertainty, reobserve only the affected revisions.
    The action stays unconfirmed and any explicit retry reviews both owners
    again. [mounted] exposes the current Conversation view, if there is one.
    On success the returned guard belongs to this exact reviewed decision. *)
val commit_drafts
  :  Desktop_draft_checkpoint.t
  -> review:Desktop_draft_checkpoint.review
  -> scope:Gpuio_eio.Scope.t
  -> drafts:Desktop_drafts.t
  -> studio:Desktop_studio.t
  -> mounted:(unit -> Desktop_conversation.t option)
  -> draft_choice
  -> still_current:(unit -> bool)
  -> (unit -> bool, string) result Bonsai.Effect.t

(** Route metadata has the existing best-effort flush policy. Draft publication
    must have a separate successful acknowledgement before allowing Quit. *)
val flush_route
  :  Desktop_route_store.Writer.t
  -> scope:Gpuio_eio.Scope.t
  -> unit Bonsai.Effect.t
