module Service = Studio_trace.Trace_service

val render
  :  Service.Snapshot.t
  -> width:float
  -> resources:Ochat_desktop_ui.Resources.registered
  -> on_select:(Service.Wire.Locator.t -> 'action)
  -> on_previous:(unit -> 'action)
  -> on_next:(unit -> 'action)
  -> on_resume:(unit -> 'action)
  -> on_site:(int64 -> 'action)
  -> on_testing:(unit -> 'action)
  -> 'action Gpuio.View.t

val excerpt
  :  Studio_trace.Trace_source.t
  -> receipt:Studio_trace.Trace_receipt.t
  -> width:float
  -> content:'action Gpuio.View.t
  -> resources:Ochat_desktop_ui.Resources.registered
  -> dismiss:(unit -> 'action)
  -> 'action Gpuio.View.t
