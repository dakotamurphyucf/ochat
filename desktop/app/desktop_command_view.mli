open! Core
open Ochat_desktop_ui

type composer =
  { editor : style:Gpuio.Style.t -> Workbench.action Gpuio.View.t
  ; button : Workbench.action Gpuio.View.t
  ; menu : Workbench.action Gpuio.View.t option
  ; submit : (unit -> Workbench.action) option
  }

val composer
  :  Desktop_conversation.t
  -> window:Gpuio_eio.App.Window.t
  -> editor:Gpuio_eio.Text_input.t
  -> find_editor:Gpuio_eio.Text_input.t option
  -> layout:Workbench.Layout.t
  -> resources:Resources.registered
  -> close_inspector:bool
  -> composer

(** Shared workbench commands plus actions for the current conversation, when
    available. Opening Studio Testing or REPL selects an existing surface. *)
val launcher
  :  Desktop_conversation.t option
  -> open_testing:(unit -> Workbench.action)
  -> open_repl:(unit -> Workbench.action)
  -> find_editor:Gpuio_eio.Text_input.t option
  -> resources:Resources.registered
  -> close_inspector:bool
  -> Workbench.launcher_action list
