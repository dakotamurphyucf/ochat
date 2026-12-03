open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module Authority = Library_service.Scope

type t

type connection =
  | Checking
  | Attached
  | Read_only
  | Detached
  | Disconnected
  | Unavailable

type action =
  | Attach
  | Detach
  | Start
  | Stop
  | Check_receipt
  | Reload

type presentation =
  { row : P.Session_catalog.t
  ; connection : connection
  ; busy : bool
  ; editable : bool
  ; can_organize : bool
  ; browse_only : bool
  ; saved : bool
  ; actions : action list
  ; error : P.Error.t option
  }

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
val presentation : t -> presentation
val review_epoch : t -> int
val focus_reviewed_name : t -> bool
val reviewed : t -> P.Session_catalog.t
val act : t -> action -> Workbench.action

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
