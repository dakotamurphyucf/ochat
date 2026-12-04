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
