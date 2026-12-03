open! Core
open Ochat_desktop_ui
module Options = Agent_protocol.Session_configuration_options

type action = unit -> Workbench.action

type selection =
  | Fixed of string option
  | Available of
      { label : string
      ; selected : Options.Choice.t option
      ; choices : Options.Choice.t list
      ; disabled : bool
      ; choose : Options.Choice.t -> Workbench.action
      }

type feedback =
  | Loading
  | Saving
  | Saved
  | Committed_before_latest
  | Conflict
  | Rejected
  | Unconfirmed
  | Read_unavailable
  | No_supported_change

type t =
  { model : string option
  ; effective : (string * Agent_protocol.Session_configuration.phase) option
  ; selection : selection
  ; proposed : Options.Choice.t option
  ; readiness : Options.readiness
  ; feedback : feedback option
  ; retry : action option
  ; check_receipt : action option
  }

val row_key : Gpuio.Key.t
val model_label : t -> string option
val model_with_effort : model:string -> Options.Choice.effort option -> string
val card : resources:Resources.registered -> t -> Workbench.action Gpuio.View.t

val shortcut
  :  resources:Resources.registered
  -> key:Gpuio.Key.t
  -> model:string option
  -> focus:bool
  -> open_details:action
  -> Workbench.action Gpuio.View.t
