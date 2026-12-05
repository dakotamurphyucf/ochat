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

val prepare
  :  Checkpoint.t
  -> native:Documents.Draft_review.t
  -> backups:Studio_file_edit.Draft_backup.t list
  -> current:(unit -> bool)
  -> copies:copy list
  -> [ `Keep | `Discard ]
  -> (t, string) result

val changes : t -> Checkpoint.change list
val still_current : t -> bool
val recheck : t -> bool Bonsai.Effect.t
