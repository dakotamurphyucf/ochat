open Ochat_desktop_ui

type source =
  { scope : Library_service.Scope.t
  ; host : string
  ; selected : Agent_protocol.Id.Workspace_definition.t option
  ; known_name : string option
  ; legacy : Library_browser.legacy_labels option
  ; select : Agent_protocol.Id.Workspace_definition.t -> string -> Workbench.action
  }

type t

val create : unit -> t
val retire : t -> unit

val render
  :  t
  -> app_scope:Gpuio_eio.Scope.t
  -> resources:Resources.registered
  -> layout:Workbench.Layout.t
  -> source:source option
  -> changed:(unit -> unit)
  -> dismiss_drawer:(unit -> Workbench.action)
  -> Workbench.workspace_controls
