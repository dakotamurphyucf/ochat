(** Context rows and the associated native review sheet. The caller places the
    rows between the Recovery connection summary and independently owned notes. *)
val rows
  :  Desktop_context_windows.t
  -> Desktop_context_windows.access
  -> close_inspector:bool
  -> ?find:(unit -> Ochat_desktop_ui.Workbench.action)
  -> unit
  -> (Gpuio.Key.t * Ochat_desktop_ui.Workbench.action Gpuio.View.t) list

val sheet
  :  Desktop_context_windows.t
  -> Desktop_context_windows.access
  -> compact:bool
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t option
