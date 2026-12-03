open! Core
open Ochat_desktop_ui

val rows
  :  Desktop_conversation.t
  -> resources:Resources.registered
  -> (Gpuio.Key.t * Workbench.action Gpuio.View.t) list
