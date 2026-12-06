(** Installed Testing view and its explicit input review. The Studio workspace
    retains its editor and owns placement separately. *)

module Access = Studio_testing_dock.Access

type t

val component
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t

val close_review : t -> unit Bonsai.Effect.t

val render
  :  t
  -> ?focus_request:int
  -> width:float
  -> visible:(unit -> bool)
  -> on_trace:(Studio_testing.Testing_service.Receipt_link.t -> unit Bonsai.Effect.t)
  -> Ochat_desktop_ui.Resources.registered
  -> unit Bonsai.Effect.t Gpuio.View.t

(** Downstream panels use only the current authorized producer and host
    selection. They still acquire an authorized exact receipt/source read. *)
val live_target : t -> Access.t -> Studio_testing_inputs.Live_target.t option

val receipts : t -> Studio_trace.Trace_receipt.t list
