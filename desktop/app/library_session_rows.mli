open! Core
open Ochat_desktop_ui
module P = Agent_protocol

val table_header : unit -> Workbench.action Gpuio.View.t

val session_row
  :  ?qualified_key:string
  -> activity:Library_service.Catalog_activity.t
  -> metadata:(P.Session.t -> string)
  -> compact:bool
  -> resources:Resources.registered
  -> host_name:string
  -> open_session:(P.Session_catalog.t -> Workbench.action) option
  -> manage:(P.Session_catalog.t -> Workbench.action) option
  -> focus_settings:bool
  -> P.Session_catalog.t
  -> Workbench.action Gpuio.View.t

val permission_request
  :  Library_browser.t
  -> authority:Library_service.Scope.t
  -> resources:Resources.registered
  -> host_name:string
  -> open_session:(P.Session_catalog.t -> Workbench.action) option
  -> Library_browser.presentation
  -> Workbench.action Gpuio.View.t option
