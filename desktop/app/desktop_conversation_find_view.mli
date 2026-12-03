(** Adapter from the retained native single-line input to the exact selected
    Conversation Find interaction. *)

module Mounted = Desktop_conversation
module Workbench = Ochat_desktop_ui.Workbench
module Input = Gpuio_eio.Text_input
module View = Ochat_desktop_conversation.Conversation_find_view

val editor : Gpuio_eio.App.Window.t -> Bonsai.Cont.graph -> Input.t Bonsai.Cont.t
val open_ : Mounted.t -> editor:Input.t option -> close_inspector:bool -> Workbench.action
val render : Mounted.t -> editor:Input.t option -> close_inspector:bool -> View.t option

val open_command
  :  Mounted.t
  -> editor:Input.t option
  -> close_inspector:bool
  -> from_draft:bool
  -> string option
  -> Workbench.action
