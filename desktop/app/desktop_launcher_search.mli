open! Core
open Ochat_desktop_ui

(** A producer belongs to one window. A command retains its original result
    and rechecks its authority on activation, including after native dismissal. *)
val component
  :  window:Gpuio_eio.App.Window.t
  -> clock:_ Eio.Time.clock
  -> changes:_ Bonsai.Cont.t
  -> capture:(Workbench.Route.t -> Desktop_launcher_origin.t option)
  -> open_admitted:
       (Library_service.Selection.admission
        -> Agent_protocol.History.Window_request.anchor option
        -> still_selected:(unit -> bool)
        -> failed:(Agent_protocol.Error.t -> Workbench.action)
        -> navigate:(Workbench.Route.t -> Workbench.action)
        -> Workbench.action)
  -> Bonsai.Cont.graph
  -> Workbench.launcher_search Bonsai.Cont.t
