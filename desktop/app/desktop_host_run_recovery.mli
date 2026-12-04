(** Window-owned readback of original run admission. Navigating away or losing
    authority retires the presentation; the original command stays in its
    session controller. *)
open! Core

module Request = Desktop_host_run_request
module P = Agent_protocol

type access =
  { authority :
      Desktop_hosts.Profile.t -> current:(unit -> bool) -> Library_service.Scope.t
  ; pending : Desktop_hosts.Profile.t -> Request.t list
  ; owns : Desktop_hosts.Profile.t -> Request.t -> bool
  }

type status =
  | Unknown
  | Checking
  | Observed of Request.outcome

type row =
  { key : P.Idempotency_key.t
  ; status : status
  ; check : (unit -> Ochat_desktop_ui.Workbench.action) option
  }

val component
  :  hosts:Desktop_hosts.t
  -> window:Gpuio_eio.App.Window.t
  -> model_changes:int Bonsai.Cont.t
  -> access:access
  -> Bonsai.Cont.graph
  -> row list Bonsai.Cont.t
