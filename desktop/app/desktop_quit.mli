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

type draft_review

type drafts_review =
  | No_drafts
  | Drafts of draft_review
  | Unavailable of string

type review =
  { consequences : Consequences.t
  ; drafts : drafts_review
  }

val describe : review -> string * string
val draft_changed : string

(** Capture the exact store and live owner revisions for the displayed sheet.
    No draft body is retained in this review. *)
val review_drafts
  :  Desktop_draft_checkpoint.t
  -> scope:Gpuio_eio.Scope.t
  -> documents:Desktop_studio.Documents.Draft_review.t
  -> drafts:Desktop_drafts.t
  -> studio:Desktop_studio.t
  -> still_current:(unit -> bool)
  -> drafts_review Bonsai.Effect.t

val prepare_conversation
  :  Desktop_conversation.t option
  -> (unit, string) result Bonsai.Effect.t

(** Review both native owners and perform one local transaction in the
    application scope. On error or uncertainty, keep the live drafts and
    require a freshly observed store and owner review before the next choice. [mounted] exposes the current Conversation view, if there is one.
    On success the returned guard belongs to this exact reviewed decision. *)
val commit_drafts
  :  Desktop_draft_checkpoint.t
  -> review:draft_review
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
