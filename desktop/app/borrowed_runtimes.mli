(** Stable borrowed runtime owners. This registry owns logical clients only. *)

type t

val create : env:Eio_unix.Stdenv.base -> scope:Gpuio_eio.Scope.t -> t

(** One app-scoped reader reconciles all open approvals once per second while
    borrowed owners exist, and immediately after an app-owned publication.
    Dispatch and native delivery separately require a current exact approval.
    A failed worker retires its live owners and closes named admission. *)
val watch
  :  t
  -> revoked:(Borrowed_host.t -> unit)
  -> confirmed:(Borrowed_host.t -> unit)
  -> unavailable:(Agent_protocol.Error.t -> unit)
  -> failed:(Borrowed_host.t -> Agent_protocol.Error.t -> unit)
  -> unit

val request_refresh : t -> unit

(** Reuse only the exact stored approval. Retirement of the originating
    Library selection cannot publish a newly opened runtime into that view. *)
val open_
  :  t
  -> Borrowed_host.Profile.t
  -> features:string list
  -> still_selecting:(unit -> bool)
  -> (Borrowed_host.t, Agent_protocol.Error.t) result
