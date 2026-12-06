open Core

(** File custody for one explicitly selected local working copy. The owner
    contains one retained Eio directory. Host authoring roots and capture
    identifiers never grant access to this owner. *)
type t

module Error : sig
  type code =
    | Missing
    | Exists
    | Changed
    | Denied
    | Unsupported_kind
    | Unsupported_permissions
    | Unsupported_provider
    | Unsupported_filesystem
    | Invalid_member
    | Invalid_contents
    | Limit_exceeded
    | Unavailable
  [@@deriving equal, sexp_of]

  type progress =
    | Unchanged
    | Commit_unverified
  [@@deriving equal, sexp_of]

  type t [@@deriving sexp_of]

  val code : t -> code
  val progress : t -> progress

  (** Exact location of the displaced name relative to the authorized working
      copy. It is [<member-directory>/.ochat-save-<nonce>/previous]. It can have
      an unsupported kind and must never be followed. The editor's candidate
      may already occupy the original member. No automatic swap-back occurs. *)
  val recovery : t -> Source.Portable_path.t option
end

module Name : sig
  (** A validated basename for New ChatMD and Rename. The original spelling and
      suffix are retained. The filesystem decides equivalence at commit. *)
  type t

  val create : string -> t Or_error.t
  val to_string : t -> string
end

module Observation : sig
  (** The exact bytes and supported attributes of a regular, singly linked
      member, affiliated with the owner that observed it. *)
  type t

  val member : t -> Source.Portable_path.t
  val contents : t -> string
  val mode : t -> int
  val digest : t -> Chatml_source.Digest.t

  (** Opaque backing evidence for the editor. Stable across a successful rename
      that preserves backing identity, bytes and mode. *)
  val backing_version : t -> string

  (** The saved checkpoint plus its backing object's verified birth time.
      Recovery refuses to identify a saved backing if this is unavailable. *)
  val recovery_version : t -> string option
end

(** Admit an already-open empty-path Eio directory. The caller keeps its switch
    alive until all users have joined. The owner borrows that capability for
    each native operation and never reopens it by absolute path. *)
val create
  :  [ `Close | Eio.Fs.dir_ty ] Eio.Path.t
  -> max_bytes:int
  -> (t, Error.t) Result.t

(** Compare the live directory objects borrowed by the callers. Does not depend
    on a display name or an absolute pathname. *)
val same_directory : t -> t -> bool

(** An opaque cold-recovery address obtained only from the admitted live
    directory object. It contains no path and confers no file access. A
    filesystem with no reliable birth time has no recovery address. *)
val recovery_identity : t -> string option

(** Read a bounded manifest-selected source inventory through the retained
    directory. The returned package owns only immutable sources. *)
val capture_package
  :  t
  -> Chatml_project.t
  -> request:Chatml_project.Selection.request
  -> limits:Chatml_local_capture.Limits.t
  -> (Chatml_local_capture.t, Chatml_local_capture.Error.t) Result.t

(** Borrow this working copy as one Project preparation anchor. The prefix is
    lexical only and the anchor keeps the existing retained directory bound. *)
val project_anchor
  :  t
  -> max_path_components:int
  -> limits:Chatml_local_roots.Limits.t
  -> checkpoint:(unit -> unit)
  -> (string * Chatml_local_roots.Anchor.t, Chatml_local_roots.Error.t) Result.t

(** Bounded one-level inventory. Returns validated root-relative members.
    The member open always checks the actual current kind and backing. *)
module Entry : sig
  type kind =
    | Unknown
    | File
    | Directory
    | Unsupported

  type t =
    { member : Source.Portable_path.t
    ; kind : kind
    }

  val compare : t -> t -> int
end

val list_entries
  :  t
  -> directory:Source.Portable_path.t option
  -> (Entry.t list, Error.t) Result.t

val list_members
  :  t
  -> directory:Source.Portable_path.t option
  -> (Source.Portable_path.t list, Error.t) Result.t

val observe : t -> Source.Portable_path.t -> (Observation.t, Error.t) Result.t

(** Serialize mutations through this owner. Admission compares the exact prior
    bytes, identity and supported permissions. Commit uses a same-directory
    private staging directory and an atomic name exchange. Verify the exact new
    member and the old object displaced into the private directory. A changed
    or unverifiable displaced object stays available there and returns
    [Commit_unverified]. Never fall back to an overwriting rename. An already
    open external descriptor continues to address the old inode after exchange.
    Writes after verification of an unchanged displaced inode can no longer
    affect the new member and may not be recoverable by this adapter. *)
val replace
  :  t
  -> expected:Observation.t
  -> contents:string
  -> (Observation.t, Error.t) Result.t

(** Create a new standalone ChatMD file at the root, with kernel no-replace
    admission. Existing files, directories and dangling links are collisions. *)
val create_chatmd : t -> Name.t -> (Observation.t, Error.t) Result.t

(** Rename an observed root ChatMD file. The caller also excludes any project
    entry from this command. Commit preserves the backing object and never
    replaces any existing destination. *)
val rename_chatmd
  :  t
  -> expected:Observation.t
  -> Name.t
  -> (Observation.t, Error.t) Result.t

module Copy_name : sig
  (** A fresh single-component local folder name. *)
  type t

  val create : string -> t Or_error.t
  val to_string : t -> string
end

type copy_member =
  { path : Source.Portable_path.t
  ; contents : string
  }

(** Install a bounded, complete text inventory as one new child directory.
    Only the explicitly retained parent is used. Stage privately and commit
    without replacing an existing file, directory or link. [still_current]
    is a non-suspending caller selection check around that boundary. The
    caller may suspend in [authorize_publish] to revalidate the original
    authority immediately before admission.
    Verify the installed file identities and bytes. The returned owner
    borrows the caller's switch and supports ordinary observe/replace.
    After a committed directory cannot be reverified, [Error.recovery] names
    that exact destination for user review. *)
val materialize
  :  t
  -> sw:Eio.Switch.t
  -> name:Copy_name.t
  -> members:copy_member list
  -> still_current:(unit -> bool)
  -> authorize_publish:(unit -> bool)
  -> (t, Error.t) Result.t

module For_testing : sig
  (** Calls hooks in the exact external-writer gap and after rename but before
      reobservation. Hooks run in the caller's Eio fiber. *)
  val replace_at_boundary
    :  t
    -> expected:Observation.t
    -> contents:string
    -> exchange_allowed:bool
    -> parent_sync_allowed:bool
    -> before_rename:(unit -> unit)
    -> after_rename:(unit -> unit)
    -> (Observation.t, Error.t) Result.t

  (** Invoke after lstat accepts an ordinary file and before opening its leaf. *)
  val observe_at_open
    :  t
    -> Source.Portable_path.t
    -> before_open:(unit -> unit)
    -> (Observation.t, Error.t) Result.t
end
