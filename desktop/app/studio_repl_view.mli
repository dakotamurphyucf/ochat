type t

(** Retains one native console and independent target selection. Studio owns
    its physical binding and notification observer. *)
val component
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t

val workspace : t -> Studio_repl_native.Repl_workspace.t
val dismiss : t -> unit Bonsai.Effect.t

val render
  :  ?on_trace:(Studio_trace.Trace_receipt.t -> unit Bonsai.Effect.t)
  -> t
  -> width:float
  -> window_height:float
  -> resources:Ochat_desktop_ui.Resources.registered
  -> unit Bonsai.Effect.t Gpuio.View.t

val overlay
  :  t
  -> width:float
  -> resources:Ochat_desktop_ui.Resources.registered
  -> unit Bonsai.Effect.t Gpuio.View.t option
