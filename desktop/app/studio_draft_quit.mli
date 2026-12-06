(** Translate one exact working-copy review to an atomic private store plan. *)
module Checkpoint = Desktop_draft_checkpoint

module Files = Studio_workspace_files.Workspace_files
module Documents = Studio_workspace_native.Workspace_documents
module Recovery = Studio_draft_recovery

type copy =
  { id : int
  ; files : Files.t
  ; origin :
      action:[ `Keep | `Discard ]
      -> Recovery.member list
      -> (Recovery.origin option, string) result
  }

type t

(** Include a recovered edit which has been reverted to its saved backing. *)
val requires_review : Documents.Draft_review.t -> edits:Studio_file_edit.t -> bool

val prepare
  :  Checkpoint.t
  -> native:Documents.Draft_review.t
  -> edits:Studio_file_edit.t
  -> current:(unit -> bool)
  -> copies:copy list
  -> [ `Keep | `Discard ]
  -> (t, string) result

val changes : t -> Checkpoint.change list
val still_current : t -> bool
val recheck : t -> bool Bonsai.Effect.t
