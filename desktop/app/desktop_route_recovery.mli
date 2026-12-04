open! Core
open Ochat_desktop_ui
module Checkpoint = Desktop_route_checkpoint
module Route = Workbench.Route

type t

type saved_view = private
  { target : Checkpoint.Session.t
  ; projection : Agent_client.Projection.t
  ; reading : Ochat_desktop_conversation.Conversation_view.Reading.t
  }

val create : Desktop_route_store.restoration -> t * Route.t
val local_route : Checkpoint.Session.t -> Route.t
val saved : t -> route:Route.t -> Agent_protocol.Session_ref.t -> saved_view option
val previous : t -> Checkpoint.Session.t option
val is_previous : t -> Checkpoint.Session.t -> bool
val local_target : t -> route:Route.t -> Checkpoint.Session.t option
val matches_local_target : t -> route:Route.t -> Checkpoint.Session.t -> bool
val busy : t -> bool
val start_local : t -> unit
val finish_local : t -> unit
val fail : t -> unit
val mounted : t -> unit
val close_window : t -> unit
val dismiss : t -> Checkpoint.Session.t -> bool
val detail : t -> checking:bool -> has_action:bool -> string
val studio_origin : t -> Checkpoint.Session.t option
val return_to_origin : t -> Checkpoint.Session.t -> bool

(** The live route change owns the next checkpoint. An earlier recovery result
    cannot change it unless the original operator effect is still current. *)
val visit
  :  t
  -> Route.t
  -> selection:(Route.selection -> Checkpoint.Session.t option)
  -> Checkpoint.t option

(** Recheck a previous target on the actual verified Library authority. The
    caller must provide a scope that expires with that recovery action. *)
val admit
  :  Checkpoint.Session.t
  -> Library_service.Scope.t
  -> (Library_service.Selection.admission, Agent_protocol.Error.t) result
