(** Atomic replacement and bounded reads for caller-owned files. *)

(** Shared persistence diagnostics keep publication errors compatible with
    existing store clients. Only the data types are shared. Journal codecs,
    protocol mapping and store operations belong to the agent. *)
module Error : sig
  type frame_error =
    | Invalid_offset of int
    | Invalid_magic
    | Unsupported_version of int
    | Invalid_flags of int
    | Payload_too_large of int64
    | Checksum_mismatch
  [@@deriving sexp]

  type t =
    | Locked of string option
    | Missing of string
    | Schema_too_new of int
    | Migration_required of int
    | Admission_capacity of Document_schema.Error.t
    | Document of Document_schema.Error.t
    | Framing of frame_error
    | Corrupt of string
    | Io of
        { operation : string
        ; path : string
        ; message : string
        }
  [@@deriving sexp]

  (** [of_exn ~operation ~path exn] records the exception text as an I/O error. *)
  val of_exn : operation:string -> path:string -> exn -> t
end

type durability =
  | Flush_file
  | Flush_file_and_directory
[@@deriving compare, equal, sexp]

(** Recognize a basename produced by the atomic writer and return its intended
    target basename. Callers must validate that target in their own namespace.
    Recognition grants no ownership or deletion authority. *)
val temporary_target : string -> string option

(** [replace ~env ~durability ~path contents] atomically replaces [path].
    The target must be an absolute path whose parent already exists.
    [before_rename] has the same final-admission contract as [replace_in]. *)
val replace
  :  ?before_rename:(unit -> unit)
  -> env:Eio_unix.Stdenv.base
  -> durability:durability
  -> path:string
  -> string
  -> (unit, Error.t) result

(** Atomic replacement relative to a caller-owned, opened directory capability.
    [basename] must be one child name. The caller retains the directory and its
    ownership lock throughout this operation; no absolute path is reopened.
    [before_rename] is a trusted, non-yielding final admission hook after the
    temporary file is synced and immediately before entering the authoritative
    rename operation. A raised exception is preserved with its original
    backtrace and the temporary file is cleaned; the callback must not recurse
    into this writer. No external authorization change can be made atomic with
    the kernel rename itself. *)
val replace_in
  :  ?before_rename:(unit -> unit)
  -> directory:_ Eio.Path.t
  -> durability:durability
  -> basename:string
  -> string
  -> (unit, Error.t) result

(** [load ~env ~path] reads the complete file through Eio and reports a typed
    [Missing] error when the path does not exist. *)
val load : env:Eio_unix.Stdenv.base -> path:string -> (string, Error.t) result

(** Bound allocation/read bytes before document parsing, including file growth.
    Missing files retain their typed error; cancellation propagates. *)
val load_bounded
  :  env:Eio_unix.Stdenv.base
  -> path:string
  -> max_bytes:int
  -> (string, Error.t) result

(** Bounded regular-file read relative to the retained owned directory.
    Rejects a symlink or a basename outside that directory; cancellation propagates. *)
val load_bounded_in
  :  directory:_ Eio.Path.t
  -> basename:string
  -> max_bytes:int
  -> (string, Error.t) result

(** [sync_directory ~env ~path] durably records prior directory-entry changes.
    [path] must be an absolute directory path. Opens an Eio-owned read-only
    file descriptor for the directory and performs fsync in an Eio system
    thread. Providers without a native descriptor fail explicitly; directory
    sync is never silently skipped. *)
val sync_directory : env:Eio_unix.Stdenv.base -> path:string -> (unit, Error.t) result

(** Sync the caller's retained owned directory capability after namespace edits. *)
val sync_directory_in : directory:_ Eio.Path.t -> (unit, Error.t) result
