open! Core

type action = Ochat_desktop_ui.Workbench.action

type origin =
  { session_name : string option
  ; return_to_session : unit -> action
  }

type working_copy =
  { name : string
  ; runtime_name : string
  }

(** Renders Studio's title and, when present, one strip below it for the exact
    origin. The caller supplies verified display metadata and the shell's
    guarded return. The compact local view can place the provenance in its
    inspector and keep the chooser in File actions. *)
val render
  :  Ochat_desktop_ui.Resources.registered
  -> width:float
  -> title_detail:string
  -> runtime_selector:action Gpuio.View.t option
  -> file_actions:action Gpuio.View.t list
  -> open_working_copy:(unit -> action) option
  -> origin:origin option
  -> origin_note:string option
  -> action Gpuio.View.t

(** Describe the actual source independently of the conversation's pin. *)
val origin_note : working_copy option -> string
