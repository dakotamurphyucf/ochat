open! Core
open Ochat_desktop_ui
module P = Agent_protocol

val hit_row
  :  Library_browser.t
  -> appearance:Library_appearance.t
  -> P.Search_hit.t
  -> Workbench.action Gpuio.View.t

val context_view
  :  Library_browser.t
  -> appearance:Library_appearance.t
  -> Library_browser.hit
  -> open_at:
       (Library_browser.activation
        -> P.History.Window_request.anchor option
        -> Workbench.action)
         option
  -> Workbench.action Gpuio.View.t
