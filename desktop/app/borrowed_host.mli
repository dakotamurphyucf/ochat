(** App-lifetime custody of clients borrowed from one named durable approval. *)
module Profile = Ochat_desktop_hosts.Runtime_profile

module Profiles = Ochat_desktop_hosts.Runtime_profiles
module Runtime = Ochat_desktop_session.Session_runtime

type t

val profile : t -> Profile.t
val origin : t -> Desktop_session_pool.Origin.t
val approval_id : t -> Ochat_desktop_ui.Workbench.Route.Approval_id.t
val runtime : t -> Runtime.t

(** The watch and lifetime fence. Use [check_approval] for a durable read. *)
val current : t -> bool

val retire : t -> unit
val watch_unavailable : unit -> Agent_protocol.Error.t
val changed : unit -> Agent_protocol.Error.t
val check_approval : t -> (unit, Agent_protocol.Error.t) result

type approval_check =
  | Confirmed
  | Approval_changed
  | Unavailable of Agent_protocol.Error.t

(** Keep durable replacement or removal distinct from a read or watch failure.
    The callback runs within the same non-suspending publication boundary. *)
val reconcile_approval
  :  t
  -> still_selecting:(unit -> bool)
  -> apply:(approval_check -> unit)
  -> unit

(** Confirm exact approval and still-current selection while installing an
    admitted model update. Called in Eio after the mailbox delivery. The apply
    callback does not suspend and runs before the short lease is released. *)
val publish_current
  :  t
  -> still_selecting:(unit -> bool)
  -> apply:((unit, Agent_protocol.Error.t) result -> unit)
  -> unit

(** Run in the application's Eio scope. Initial selection can retire before an
    owner is handed off. Thereafter the owner survives a window or route and
    the app scope joins its borrowed clients during shutdown. *)
val run_scoped
  :  scope:Gpuio_eio.Scope.t
  -> env:Eio_unix.Stdenv.base
  -> store:Profiles.t
  -> Profile.t
  -> features:string list
  -> watching:(unit -> bool)
  -> still_selecting:(unit -> bool)
  -> on_open:(t -> unit)
  -> (unit, Agent_protocol.Error.t) result
