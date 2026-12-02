open! Core
open Ochat_desktop_ui
module Controller = Local_session.Controller
module Input = Gpuio.Text_input

type t

type callbacks =
  { changed : unit -> unit
  ; is_current : t -> bool
  ; owns_window : Gpuio_eio.App.Window.t -> bool
  ; notice : title:string -> tone:Desktop_theme.tone -> string -> unit
  ; clear_notice : unit -> unit
  ; describe_error : Agent_protocol.Error.t -> string
  }

val create
  :  scope:Gpuio_eio.Scope.t
  -> session:Local_session.t
  -> reference:Agent_protocol.Session_ref.t
  -> agent:string
  -> workspace:string
  -> draft:Desktop_drafts.Entry.t
  -> callbacks:callbacks
  -> t

val local : t -> Local_session.t
val reference : t -> Agent_protocol.Session_ref.t
val agent : t -> string
val workspace : t -> string
val current : t -> bool
val state : t -> Controller.State.t option
val may_own_work : t -> bool
val can_show_draft : t -> bool
val draft : t -> string
val restore_reading : t -> unit

val reading_presentation
  :  t
  -> Ochat_desktop_conversation.Conversation_view.Reading.presentation

val has_draft : t -> bool
val is_submitting : t -> bool
val is_cancelling : t -> bool
val can_send : t -> bool
val can_start : t -> bool
val can_cancel : t -> bool
val can_reattach : t -> bool
val can_reconcile : t -> bool
val can_read_older : t -> bool
val history_page : t -> Agent_client.Session_handle.history_page option
val retire_stale_history : t -> unit

type clear =
  Desktop_drafts.Stamp.t
  -> (Input.Snapshot.t, Input.Command_error.t) result Bonsai.Effect.t

val clear_editor : Gpuio_eio.Text_input.t -> clear

val observe_draft
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> editor:Gpuio_eio.Text_input.t
  -> Input.Event.t
  -> Workbench.action

val submit
  :  t
  -> Input.Submission.t
  -> window:Gpuio_eio.App.Window.t
  -> clear:clear
  -> Workbench.action

val start : t -> Workbench.action
val cancel : t -> Workbench.action
val reattach : t -> Workbench.action
val reconcile : t -> clear:clear -> Workbench.action
val read_older : t -> Workbench.action
val latest : t -> Workbench.action
