type t =
  { render :
      origin:Studio_header.origin option
      -> Ochat_desktop_ui.Workbench.context
      -> Ochat_desktop_ui.Resources.registered
      -> Ochat_desktop_ui.Workbench.content
  ; repl_expanded : bool
  ; tool_overlay :
      width:float
      -> resources:Ochat_desktop_ui.Resources.registered
      -> Ochat_desktop_ui.Workbench.action Gpuio.View.t option
  }

val component
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> clock:_ Eio.Time.Mono.t
  -> files:Studio_file_view.t Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t
