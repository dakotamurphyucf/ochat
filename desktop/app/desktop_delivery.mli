open! Core
open Ochat_desktop_ui
module Controller = Desktop_session.Controller
module Send_recovery = Desktop_send_recovery
module Attempt = Send_recovery.Attempt
module P = Agent_protocol
module C = Agent_client

type t

type access =
  { state : unit -> Controller.State.t option
  ; host : string
  ; recovery : Send_recovery.t
  ; last_settled : unit -> (Attempt.t * Send_recovery.settlement) option
  ; history_status :
      C.Session_handle.history_page -> C.Session_handle.history_page_status option
  ; read_latest :
      current:(unit -> bool)
      -> on_read:(C.Session_handle.history_page -> unit)
      -> Workbench.action
  ; read_at : P.History.Window_request.anchor -> Workbench.action
  ; reveal_latest : unit -> unit
  ; publish_read : apply:((unit, P.Error.t) result -> unit) -> unit
  ; reconcile : Send_recovery.original -> Workbench.action
  ; new_session : (unit -> Workbench.action) option
  ; after_aside : unit -> unit
  ; changed : unit -> unit
  }

(** Presentation and history consent belong to one mounted view. Each admitted
    request and its exact attempted text stay with the app-owned session. *)
val create : unit -> t

val suspend : t -> unit

val separate
  :  t
  -> current:(unit -> bool)
  -> confirm:(unit -> Workbench.action)
  -> changed:(unit -> unit)
  -> unit

val sheet
  :  t
  -> compact:bool
  -> changed:(unit -> unit)
  -> Workbench.action Gpuio.View.t option

val shelf_actions : t -> access -> (string * (unit -> Workbench.action)) list
val rows : t -> access -> (Gpuio.Key.t * Workbench.action Gpuio.View.t) list option
