open! Core
module P = Agent_protocol

val workspace : Library_browser.presentation -> P.Session.t -> string option

val workspace_name
  :  legacy:Library_browser.legacy_labels option
  -> P.Workspace.t
  -> string

val agent_name : legacy:Library_browser.legacy_labels option -> P.Prompt.t -> string
val revision : P.Id.Prompt_revision.t -> string
val project : Library_browser.presentation -> P.Id.Project.t -> string option
val session : Library_browser.presentation -> P.Session.t -> string
