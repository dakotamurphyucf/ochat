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
    guarded return. [working_copy] describes the actual source selected in
    Studio independently of the conversation's pin. *)
val render
  :  Ochat_desktop_ui.Resources.registered
  -> width:float
  -> title_detail:string
  -> runtime_selector:action Gpuio.View.t option
  -> file_actions:action Gpuio.View.t list
  -> open_working_copy:(unit -> action)
  -> origin:origin option
  -> working_copy:working_copy option
  -> action Gpuio.View.t
