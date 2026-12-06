open Ochat_desktop_ui

(** Renders the current setup and the caller-owned Quit review. A Quit review
    temporarily hides setup while keeping its form-scoped native name editor. *)
val component
  :  Desktop_state.t
  -> window:Gpuio_eio.App.Window.t
  -> changes:'a Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> (layout:Workbench.Layout.t
      -> resources:Resources.registered
      -> quit:Workbench.action Gpuio.View.t option
      -> Workbench.action Gpuio.View.t option)
       Bonsai.Cont.t
