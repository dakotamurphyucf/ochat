(** Stable borrowed runtime owners. This registry owns logical clients only. *)

type t
type approval_update = Ochat_desktop_hosts.Profile_observation.update

val create
  :  ?home:string option
  -> env:Eio_unix.Stdenv.base
  -> scope:Gpuio_eio.Scope.t
  -> unit
  -> t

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

(** Observe one exact approval alongside the app's other named clients.
    Registration wakes the existing watcher, including when no Conversation is
    open. The returned function retires only this subscription. [still_visible]
    and [notify] run on the application domain and must not suspend or raise. *)
val observe_approval
  :  t
  -> profile:Borrowed_host.Profile.t
  -> still_visible:(unit -> bool)
  -> notify:(approval_update -> unit)
  -> unit
  -> unit

(** In-memory lookup of an existing owner for this exact approval. Callers
    must separately verify authority before publishing or dispatching. *)
val current : t -> Borrowed_host.Profile.t -> Borrowed_host.t option

(** Reuse only the exact stored approval. Retirement of the originating
    Library selection cannot publish a newly opened runtime into that view. *)
val open_
  :  t
  -> Borrowed_host.Profile.t
  -> features:string list
  -> still_selecting:(unit -> bool)
  -> (Borrowed_host.t, Agent_protocol.Error.t) result
