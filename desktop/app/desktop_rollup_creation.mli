(** A host choice for one aggregate Library visit. Its choices retain the
    original authority until that visit or the corresponding peer is retired. *)

type catalog =
  { scope : Library_service.Scope.t
  ; profile : Library_hosts.Profile.t option
  ; current : unit -> bool
  ; initial_workspace : Library_chooser.initial_workspace
  }

type t

val create
  :  revision:int
  -> current:(unit -> bool)
  -> navigate:(Ochat_desktop_ui.Workbench.Route.t -> Ochat_desktop_ui.Workbench.action)
  -> workspace:Agent_protocol.Id.Workspace_definition.t option
  -> embedded:Library_service.Scope.t option
  -> peers:Library_read_peers.t
  -> t option

val is_current : t -> bool
val selected : t -> catalog option

val navigate
  :  t
  -> Ochat_desktop_ui.Workbench.Route.t
  -> Ochat_desktop_ui.Workbench.action

val render
  :  t
  -> compact:bool
  -> active:(unit -> bool)
  -> changed:(unit -> unit)
  -> cancel:(unit -> Ochat_desktop_ui.Workbench.action)
  -> confirm:(unit -> Ochat_desktop_ui.Workbench.action)
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t
