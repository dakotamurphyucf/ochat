open! Core
module P = Agent_protocol

val workspace : Library_browser.presentation -> P.Session.t -> string option
val project : Library_browser.presentation -> P.Id.Project.t -> string option
val session : Library_browser.presentation -> P.Session.t -> string
