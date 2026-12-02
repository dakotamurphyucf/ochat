open! Core
open Ochat_desktop_ui
module Controller = Local_session.Controller

type t
type form
type mounted

type notice =
  { title : string
  ; detail : string
  ; tone : Desktop_theme.tone
  }

val create : env:Eio_unix.Stdenv.base -> app:Gpuio_eio.App.t -> t
val changes : t -> int Bonsai.Cont.t
val status : t -> string
val workspace : t -> string option

val catalog
  :  t
  -> open_session:(Agent_protocol.Session_ref.t -> Workbench.action)
  -> Session_library.catalog

val form : t -> form option
val form_fields : t -> form -> New_session.fields

val new_session
  :  t
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> Workbench.action

val configure : t -> navigate:(Workbench.Route.t -> Workbench.action) -> Workbench.action
val dismiss_form : t -> form -> Workbench.action
val pick_workspace : t -> form -> Gpuio_eio.App.Window.t -> Workbench.action
val pick_definition : t -> form -> Gpuio_eio.App.Window.t -> Workbench.action
val submit_form : t -> string -> Workbench.action
val active : t -> Agent_protocol.Session_ref.t -> mounted option
val mounted : t -> mounted option
val notice : t -> notice option
val select_retained : t -> Agent_protocol.Session_ref.t -> Workbench.action
val last_route : t -> Workbench.Route.t
val visit : t -> Workbench.Route.t -> Workbench.action
val bind_window : t -> Gpuio_eio.App.Window.t -> unit

val request_quit
  :  t
  -> reveal:(unit -> unit)
  -> Gpuio.Window.Close_decision.t Bonsai.Effect.t

val close_window
  :  t
  -> Gpuio.Window.Close_reason.t
  -> Gpuio.Window.Close_decision.t Bonsai.Effect.t

val quit_confirmation : t -> (string * string) option
val keep_open : t -> Workbench.action
val confirm_quit : t -> Workbench.action
val state : mounted -> Controller.State.t option
val reference : mounted -> Agent_protocol.Session_ref.t
val agent : mounted -> string
val session_workspace : mounted -> string
val draft : mounted -> string

val reading_presentation
  :  mounted
  -> Ochat_desktop_conversation.Conversation_view.Reading.presentation

val has_draft : mounted -> bool
val is_submitting : mounted -> bool
val is_cancelling : mounted -> bool
val can_send : mounted -> bool
val can_start : mounted -> bool
val can_cancel : mounted -> bool
val can_reattach : mounted -> bool
val can_reconcile : mounted -> bool
val can_read_older : mounted -> bool
val history_page : mounted -> Agent_client.Session_handle.history_page option

val observe_draft
  :  t
  -> mounted
  -> window:Gpuio_eio.App.Window.t
  -> Gpuio.Text_input.Event.t
  -> Workbench.action

val submit
  :  t
  -> mounted
  -> Gpuio.Text_input.Submission.t
  -> window:Gpuio_eio.App.Window.t
  -> clear:
       (Gpuio.Text_input.Submission.t
        -> (Gpuio.Text_input.Snapshot.t, Gpuio.Text_input.Command_error.t) result
             Bonsai.Effect.t)
  -> Workbench.action

val start : t -> mounted -> Workbench.action
val cancel : t -> mounted -> Workbench.action
val reattach : t -> mounted -> Workbench.action

val reconcile
  :  clear:
       (Gpuio.Text_input.Submission.t
        -> (Gpuio.Text_input.Snapshot.t, Gpuio.Text_input.Command_error.t) result
             Bonsai.Effect.t)
  -> t
  -> mounted
  -> Workbench.action

val read_older : t -> mounted -> Workbench.action
val latest : t -> mounted -> Workbench.action
