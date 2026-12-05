(** Process-scoped advisory ownership locks with inspectable owner metadata. *)

type owner =
  { server_id : Agent_protocol.Id.Server.t
  ; process_id : int
  ; process_start_identity : string option
  ; hostname : string
  ; acquired_at : Agent_protocol.Timestamp.t
  ; nonce : string
  }
[@@deriving sexp]

type t

val owner : t -> owner
val path : t -> string

(** Whether this local handle has neither completed [release] nor had its
    switch-owned descriptor closed. This is a lifecycle check, not an
    independent proof of kernel lock ownership; the host must keep the handle
    alive while dependent stores operate. *)
val is_live : t -> bool

(** Check that the actual lock descriptor is still the single-linked regular
    file inside an already opened directory. This check may yield. *)
val matches_directory : t -> _ Eio.Path.t -> bool

(** [acquire] obtains a nonblocking exclusive kernel lock. Stale metadata is
    overwritten only after the kernel grants ownership. *)
val acquire
  :  env:Eio_unix.Stdenv.base
  -> sw:Eio.Switch.t
  -> path:string
  -> server_id:Agent_protocol.Id.Server.t
  -> process_start_identity:string option
  -> nonce:string
  -> (t, Store_error.t) result

(** [read_owner] reads owner metadata without attempting to acquire the lock. *)
val read_owner
  :  env:Eio_unix.Stdenv.base
  -> path:string
  -> (owner option, Store_error.t) result

(** [release t] clears metadata and releases owned kernel/file resources. Cleanup
    still runs when clearing or syncing metadata fails. It is idempotent after
    release. Expected filesystem failures return [Error]; cancellation and
    unexpected exceptions retain their original backtrace. A secondary cleanup
    failure never replaces an earlier metadata failure. *)
val release : env:Eio_unix.Stdenv.base -> t -> (unit, Store_error.t) result
