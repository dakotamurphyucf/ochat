open! Core
open Ochat_desktop_ui

val input_style : Gpuio.Style.t
val label : string -> 'action Gpuio.View.t -> 'action Gpuio.View.t
val note : tone:Desktop_theme.tone -> string -> 'action Gpuio.View.t
val button : ?enabled:bool -> string -> (unit -> 'action) -> 'action Gpuio.View.t
val group_kind : Library_mutations.group_kind -> string
val group : Library_mutations.group -> string * string
val session_name : Agent_protocol.Session_catalog.t -> string

val membership
  :  ?editable:bool
  -> Library_organizer.t
  -> Library_browser.t
  -> Library_organizer.form
  -> Workbench.action Gpuio.View.t list

val organizer_body
  :  Library_organizer.t
  -> Library_browser.t
  -> Library_organizer.form
  -> resources:Resources.registered
  -> kind:Library_mutations.group_kind
  -> selected:Library_mutations.group option
  -> compact:bool
  -> Workbench.action Gpuio.View.t list
