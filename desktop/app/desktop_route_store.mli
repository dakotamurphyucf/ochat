open! Core
module Checkpoint = Desktop_route_checkpoint

(** Bounded atomic Workbench metadata in the local private Desktop directory. *)
val load : env:Eio_unix.Stdenv.base -> home:string option -> Checkpoint.t

val save : Checkpoint.t -> env:Eio_unix.Stdenv.base -> home:string option -> bool

type restoration =
  | Sessions_route
  | Runtime_hosts_route
  | Studio_route of Checkpoint.Session.t option
  | Saved_history of Checkpoint.Session.t * Agent_client.Projection.t
  | Recover_session of Checkpoint.Session.t

(** Verify the exact Embedded authority before returning a read-only history
    projection. Named sessions wait for explicit reconnect. *)
val restore
  :  Checkpoint.t
  -> env:Eio_unix.Stdenv.base
  -> home:string option
  -> restoration

module Writer : sig
  type t

  val create : env:Eio_unix.Stdenv.base -> home:string option -> Checkpoint.t -> t

  (** Requests originate in the UI scheduler. Writes take one app-owned lease,
      recheck the most recent destination, and never record draft content. *)
  val update : t -> scope:Gpuio_eio.Scope.t -> Checkpoint.t -> unit

  val flush : t -> unit
end
