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

val launcher
  :  Desktop_conversation.t
  -> find_editor:Gpuio_eio.Text_input.t option
  -> resources:Resources.registered
  -> close_inspector:bool
  -> Workbench.launcher_action list

(** The shared, host-independent Studio Testing command. Its invocation opens
    the panel; the shell owns the guarded destination. *)
val testing_launcher
  :  resources:Resources.registered
  -> invoke:(unit -> Workbench.action)
  -> Workbench.launcher_action option
