open! Core
module Service = Studio_repl.Repl_service

type action = unit Bonsai.Effect.t
type t

(** One console per Studio window. Create this graph once outside route or pane
    branches. The service and sole developer endpoint observer are app-owned. *)
val create
  :  window:Gpuio_eio.App.Window.t
  -> service:Service.t
  -> selected:Service.Selection.t option Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t

val expanded : t -> bool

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
