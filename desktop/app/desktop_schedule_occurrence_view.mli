val rows
  :  Desktop_schedules.t
  -> Desktop_schedules.access
  -> host:string
  -> compact:bool
  -> zone:string
  -> Agent_protocol.Recurrence_query.Status.t
  -> Agent_protocol.Recurrence_query.History.t
  -> (Gpuio.Key.t * Ochat_desktop_ui.Workbench.action Gpuio.View.t) list
