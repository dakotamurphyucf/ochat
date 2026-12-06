open! Core
open Ochat_desktop_ui
module P = Agent_protocol

val render
  :  Library_browser.t
  -> appearance:Library_appearance.t
  -> resources:Resources.registered
  -> layout:Workbench.Layout.t
  -> host_name:string
  -> host_picker:Workbench.action Gpuio.View.t option
  -> search:Workbench.action Gpuio.View.t
  -> new_session:(unit -> Workbench.action) option
  -> open_session:(P.Session_catalog.t -> Workbench.action) option
  -> open_at:
       (Library_browser.activation
        -> P.History.Window_request.anchor option
        -> Workbench.action)
         option
  -> manage:(P.Session_catalog.t -> Workbench.action) option
  -> organize:Library_organizer.t option
  -> Workbench.content option

val sidebar
  :  Library_browser.t
  -> appearance:Library_appearance.t
  -> resources:Resources.registered
  -> organize:Library_organizer.t option
  -> (dismiss_drawer:(unit -> Workbench.action) -> Workbench.action Gpuio.View.t) option
