(** A review tied to this mount and its observed session, generation and active
    operation. Stop changes desired state without cancelling a foreground turn. *)
type t

val create : unit -> t

val action
  :  t
  -> Desktop_conversation_input.access
  -> (unit -> Ochat_desktop_ui.Workbench.action) option

val review
  :  t
  -> Desktop_conversation_input.access
  -> compact:bool
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t option
