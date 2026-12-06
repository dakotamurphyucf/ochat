open! Core
open Ochat_desktop_ui

type intent =
  | Connect
  | Create

type runtime =
  | This_mac
  | Named of string

type fields =
  { intent : intent
  ; runtime : runtime
  ; workspace_name : string option
  ; agent_name : string option
  ; agent_detail : string option
  ; legacy : Library_browser.legacy_labels option
  ; locked : bool
  ; busy : bool
  ; checking_creation : bool
  ; selection_available : bool
  ; receipt_only : bool
  ; error : string option
  }

type actions =
  { choose_workspace : unit -> Workbench.action
  ; choose_agent : unit -> Workbench.action
  ; cancel : unit -> Workbench.action
  ; create : unit -> Workbench.action
  }

val render
  :  layout:Workbench.Layout.t
  -> resources:Resources.registered
  -> fields:fields
  -> ?catalog:Library_chooser.t
  -> ?runtime_picker:Gpuio.Choice.Config.t * (Gpuio.Choice.Id.t -> Workbench.action)
  -> name:Workbench.action Gpuio.View.t option
  -> actions:actions
  -> unit
  -> Workbench.action Gpuio.View.t

val input_style : compact:bool -> Gpuio.Style.t
