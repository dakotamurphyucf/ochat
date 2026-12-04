(** Retained native source placement for one Studio window. The component
    associates native editors with document IDs and delivers current focus
    requests. Pane toggles and viewport changes render the same placements. *)
type t

val editor
  :  t
  -> Desktop_studio.Documents.Tab.t
  -> Gpuio_eio.Editor_document.View.t option

val component
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t

val render
  :  t
  -> Desktop_studio.Documents.t
  -> Ochat_desktop_ui.Resources.registered
  -> source_host_visible:bool
  -> compact:bool
  -> leading_tool:Ochat_desktop_ui.Workbench.action Gpuio.View.t option
  -> trailing_tools:Ochat_desktop_ui.Workbench.action Gpuio.View.t list
  -> developer_dock:Ochat_desktop_ui.Workbench.action Gpuio.View.t option
  -> developer_body_open:bool
  -> repl:Studio_repl_native.Repl_workspace.t
  -> console:Ochat_desktop_ui.Workbench.action Gpuio.View.t
  -> diagnostic:string option
  -> assistance:Studio_editor_assistance.t
  -> assistance_message:string option
  -> assistance_popover:Studio_editor_assistance.popover option
  -> editor_left:float
  -> editor_width:float
  -> window_height:float
  -> open_copy:(unit -> Ochat_desktop_ui.Workbench.action)
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t

val close_sheet
  :  Desktop_studio.t
  -> resources:Ochat_desktop_ui.Resources.registered
  -> compact:bool
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t option
