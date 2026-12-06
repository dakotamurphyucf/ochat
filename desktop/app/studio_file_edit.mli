(** Coordinates exact editor requests with one admitted local file. All entry
    points and completions are delivered on the application's Eio/UI domain. *)
module Documents = Studio_workspace_native.Workspace_documents

module Files = Documents.Files

type t
type target

val create : Documents.t -> changed:(unit -> unit) -> t

(** [on_admit] runs only after the captured target and its editor operation
    have both been admitted. *)
val target
  :  copy:int
  -> scope:Gpuio_eio.Scope.t
  -> files:Files.t
  -> Documents.Tab.t
  -> still_current:(unit -> bool)
  -> on_admit:(unit -> unit)
  -> target option

val notice : t -> target -> string option
val save : t -> target -> unit Bonsai.Effect.t
val compare_disk : t -> target -> unit Bonsai.Effect.t
val restore : t -> target -> unit Bonsai.Effect.t
val has_backup : t -> target -> bool
val has_backups : t -> bool

type draft_checkpoint

val draft_lineage : t -> Documents.Tab.t -> Studio_draft_recovery.lineage option
val checkpoint_current : t -> unit -> bool

val remember_checkpoint
  :  t
  -> Documents.Tab.t
  -> Studio_draft_recovery.lineage
  -> retire:(current:(unit -> bool) -> (unit, string) result Bonsai.Effect.t)
  -> unit

module Draft_backup : sig
  type t = private
    { copy : int
    ; member : Source.Portable_path.t
    ; backing : Files.Observation.t
    ; contents : Gpuio.Editor_document.Contents.t
    ; selection : Gpuio.Text_input.Selection.t
    ; checkpoint : draft_checkpoint option
    }

  val lineage : t -> Studio_draft_recovery.lineage option
end

val draft_backups : t -> Draft_backup.t list

(** A definite name collision leaves disk unchanged and calls for a different
    spelling. Other failures carry their operation or recovery diagnostic. *)
module Name_error : sig
  type t =
    | Collision
    | Failed of string

  val message : t -> string
  val of_files : Files.Error.t -> t
end

val rename
  :  t
  -> target
  -> Files.Name.t
  -> check:(Files.t -> Source.Portable_path.t -> (unit, string) result)
  -> on_result:((unit, Name_error.t) result -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

module Review : sig
  type t

  val member : t -> string
  val draft : t -> string
  val on_disk : t -> string
  val dirty : t -> bool
  val conflict : t -> bool
  val notice : t -> string option
end

val review : t -> Review.t option
val dismiss : t -> Review.t -> unit Bonsai.Effect.t
val reload : t -> Review.t -> unit Bonsai.Effect.t
val describe : Files.Error.t -> string

module Retained_review : sig
  type t

  val member : t -> string
  val draft : t -> string
  val on_disk : t -> string
end

val retained_review : t -> Retained_review.t option

val review_retained
  :  t
  -> target
  -> draft:string
  -> still_current:(unit -> bool)
  -> restore:(unit -> unit Bonsai.Effect.t)
  -> discard:(unit -> unit Bonsai.Effect.t)
  -> unit

val decide_retained
  :  t
  -> Retained_review.t
  -> [ `Cancel | `Restore | `Discard ]
  -> unit Bonsai.Effect.t

module For_testing : sig
  (** Keep the production preparation, dispatch and acknowledgement, with
      control over when the actual filesystem write starts. *)
  val save_using
    :  t
    -> target
    -> replace:
         (Files.t
          -> expected:Files.Observation.t
          -> contents:string
          -> (Files.Observation.t, Files.Error.t) result)
    -> unit Bonsai.Effect.t
end
