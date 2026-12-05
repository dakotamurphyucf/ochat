open! Core
module Service = Studio_repl.Repl_service

type action = unit Bonsai.Effect.t
type t

type trace_target =
  | Statement of Studio_repl.Repl_transcript.Entry.t
  | Task of Studio_repl.Repl_transcript.Task.t

module Access : sig
  type t

  (** A capability for one verified physical binding. Recheck [current]
      after a potentially yielding verification before issuing an RPC. *)
  val create
    :  service:Service.t
    -> current:(unit -> bool)
    -> verify:(unit -> (unit, Agent_protocol.Error.t) result)
    -> perform:
         (Service.Action.t -> (Service.acknowledgement, Agent_protocol.Error.t) result)
    -> t
end

(** One console per Studio window. Create this graph once outside route or pane
    branches. The service and sole developer endpoint observer are app-owned. *)
val create
  :  window:Gpuio_eio.App.Window.t
  -> service:Service.t
  -> selected:Service.Selection.t option Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t

val create_retained
  :  window:Gpuio_eio.App.Window.t
  -> access:(unit -> (Access.t, string) result)
  -> offline:(unit -> Service.t option)
  -> changes:int Bonsai.Cont.t
  -> selected:Service.Selection.t option Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t

val placement : t -> Repl_placement.t
val current_placement : t -> Repl_placement.t
val expanded : t -> bool
val has_tab : t -> bool
val place : t -> Repl_placement.t -> action
val close_tab : t -> action

(** Replace the retired console's native editor, dropping its draft, marked text
    and undo history. Ordinary hide and reconnect keep the same editor. *)
val discard_retired_draft : t -> action

val request_focus : t -> action

(** The console is a stable child of the installed source editor's layout. *)
val render_console
  :  ?capture:Service.Capture.Summary.t
  -> ?setup:action Gpuio.View.t
  -> ?trace:(trace_target -> (unit -> action) option)
  -> t
  -> width:float
  -> window_height:float
  -> resources:Ochat_desktop_ui.Resources.registered
  -> host_name:(Agent_protocol.Id.Server.t -> string)
  -> action Gpuio.View.t

(** The mounted native draft and transcript geometry. These are observations;
    they grant no editing, focus, scroll or host authority. *)
val composer_snapshot : t -> Gpuio.Text_input.Snapshot.t option

val transcript_viewport : t -> Gpuio.Virtual_list.Viewport.t option

(** Keep the source views on their existing native keys. The rendered console,
    source, and transcript stay mounted through all placement transitions. *)
val render
  :  t
  -> layout:Ochat_desktop_ui.Workbench.Layout.t
  -> resources:Ochat_desktop_ui.Resources.registered
  -> host_name:(Agent_protocol.Id.Server.t -> string)
  -> source_label:string
  -> source:action Gpuio.View.t
  -> ?explorer:action Gpuio.View.t
  -> ?inspector:action Gpuio.View.t
  -> unit
  -> Ochat_desktop_ui.Workbench.content
