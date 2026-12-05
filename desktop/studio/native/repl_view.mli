open! Core
module Service = Studio_repl.Repl_service
module Transcript = Studio_repl.Repl_transcript

type action =
  | Move of Repl_placement.t
  | Close_tab
  | Create
  | Close
  | Reset
  | Submit
  | Run_task of Transcript.Task.t
  | Cancel_statement
  | Cancel_task
  | Stop_waiting
  | Retry
  | Inspect of Transcript.Entry.t
  | Complete
  | Accept_completion of string
  | Transcript_viewport of Gpuio.Virtual_list.Viewport.t
  | Show_latest

type details =
  | No_details
  | Inspected of string
  | Completions of string list

type trace_target =
  | Statement of Transcript.Entry.t
  | Task of Transcript.Task.t

(** A single keyed REPL console. The view owner keeps it under the same parent
    in every placement and supplies the retained input once a REPL has one. *)
val render
  :  placement:Repl_placement.t
  -> focus_header:int option
  -> width:float
  -> short_window:bool
  -> resources:Ochat_desktop_ui.Resources.registered
  -> snapshot:Service.Snapshot.t
  -> capture:Service.Capture.Summary.t option
  -> setup:'action Gpuio.View.t option
  -> host_name:(Agent_protocol.Id.Server.t -> string)
  -> create_available:bool
  -> authorized:bool
  -> close_supported:bool
  -> retry_available:bool
  -> working:bool
  -> has_draft:bool
  -> notice:string option
  -> details:details
  -> viewport:Gpuio.Virtual_list.Viewport.t option
  -> has_reading_anchor:bool
  -> scroll:Gpuio.Virtual_list.Scroll_request.t option
  -> input:(Gpuio.Style.t -> 'action Gpuio.View.t) option
  -> on_action:(action -> 'action)
  -> trace:(trace_target -> (unit -> 'action) option)
  -> 'action Gpuio.View.t
