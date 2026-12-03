open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module Authority = Library_service.Scope

type t

val create
  :  owners:Desktop_manage_owners.t
  -> scope:Gpuio_eio.Scope.t
  -> authority:Authority.t
  -> row:P.Session_catalog.t
  -> current:(unit -> bool)
  -> changed:(unit -> unit)
  -> refresh:(unit -> unit)
  -> t

(** Open is observation only. Retiring the form fences further dispatch and
    releases its view binding, while admitted work settles in app custody. *)
val observe : t -> unit

val resume : t -> review:bool -> unit
val suspend : t -> unit
val retire : t -> unit
val presentation : t -> Library_manage_status.presentation
val review_epoch : t -> int
val focus_reviewed_name : t -> bool
val reviewed : t -> P.Session_catalog.t
val act : t -> Library_manage_status.action -> Workbench.action

val save
  :  t
  -> name:string
  -> tags:string
  -> project:P.Id.Project.t option
  -> collections:P.Id.Collection.t list
  -> Workbench.action

val archive_pending : t -> bool

val archive
  :  t
  -> P.Session_catalog.t
  -> current:(unit -> bool)
  -> (unit, P.Error.t) result

type removal

(** A confirmation remembers the observed incarnation and, for a loaded
    session, the actual selected writer. It never changes to another path. *)
val can_remove : t -> bool

val review_removal : t -> (removal, P.Error.t) result
val removal_row : removal -> P.Session_catalog.t
val removal_expected : removal -> P.Session_lifecycle.Expected.t
val removal_current : t -> removal -> bool
val removal_pending : removal -> bool
val remove : t -> removal -> current:(unit -> bool) -> unit Authority.outcome
val retire_removed : t -> removal -> unit
