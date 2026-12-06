(** Explorer and agent definition presentation. The route owns pane visibility
    and supplies the actions run by each native focus scope. *)

type t =
  | Explorer
  | Inspector
[@@deriving equal]

val width : t -> available:float -> overlaid:bool -> float

val render
  :  t
  -> Desktop_studio.t
  -> Desktop_studio.view
  -> Ochat_desktop_ui.Resources.registered
  -> width:float
  -> overlaid:bool
  -> notice:string option
  -> origin_note:string option
  -> on_selected:(unit -> Ochat_desktop_ui.Workbench.action)
  -> choose_folder:(unit -> Ochat_desktop_ui.Workbench.action)
  -> close:(unit -> Ochat_desktop_ui.Workbench.action)
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t

(** [restored] identifies one close request that restored focus to this control. *)
val toggle
  :  Ochat_desktop_ui.Resources.registered
  -> t
  -> restored:int option
  -> on_open:(unit -> Ochat_desktop_ui.Workbench.action)
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t
