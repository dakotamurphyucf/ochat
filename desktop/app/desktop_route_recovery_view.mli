open Ochat_desktop_ui

val saved
  :  Desktop_route_recovery.saved_view
  -> layout:Workbench.Layout.t
  -> resources:Resources.registered
  -> overview:(unit -> Workbench.action)
  -> connect:(unit -> Workbench.action)
  -> Workbench.content

val banner
  :  Workbench.content
  -> layout:Workbench.Layout.t
  -> detail:string
  -> primary:(string * (unit -> Workbench.action)) option
  -> dismiss:(unit -> Workbench.action)
  -> Workbench.content
