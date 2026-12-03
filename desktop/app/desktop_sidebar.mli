open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module Authority = Library_service.Scope

type t

type section =
  | Recent
  | Collections

val expanded : t -> section -> bool
val toggle : t -> section -> unit
val create : unit -> t
val clear : t -> unit
val browser : t -> Library_browser.t

(** Mount a bounded, unfiltered set of shortcuts for exactly one active host.
    The caller's scope includes the current route, window and mounted host. *)
val mount
  :  t
  -> app_scope:Gpuio_eio.Scope.t
  -> selection:Library_hosts.selection
  -> authority:Authority.t
  -> changed:(unit -> unit)
  -> unit

val selection : t -> Library_hosts.selection option

(** A collection click across navigation keeps only its typed ID and the
    original approval. The receiving Library must independently reobserve it. *)
val select_collection
  :  t
  -> authority:Authority.t
  -> P.Id.Collection.t
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> Workbench.action

val take_collection
  :  t
  -> (Library_hosts.selection * Authority.t * P.Id.Collection.t) option

val cancel_collection : t -> unit
