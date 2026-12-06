open! Core
open Ochat_desktop_ui

type catalog =
  | Single of
      { authority : Library_service.Scope.t
      ; query : Agent_protocol.Session.List_request.t
      ; selection : Library_hosts.selection
      }
  | All_hosts of Library_aggregate.Search.scope

type t =
  { catalog : catalog
  ; embedded_workspace : string option
  ; more :
      Agent_protocol.Search_term.t
      -> still_selected:(unit -> bool)
      -> Workbench.context
      -> Workbench.action
  }

val current : catalog -> bool

(** Capture the selected Studio endpoint, working copy, originating session and
    workspace. The returned scope retires when any of its owners changes. *)
val studio
  :  Desktop_studio.t
  -> origin:Workbench.Route.selection option
  -> local:(unit -> (Library_hosts.selection * Library_service.Scope.t) option)
  -> named:
       (Library_hosts.Profile.t
        -> selected:(unit -> bool)
        -> Library_hosts.selection * Library_service.Scope.t)
  -> host:(unit -> Local_host.t option)
  -> borrowed:Borrowed_conversations.t
  -> approval_readable:(unit -> bool)
  -> session:(Workbench.Route.selection -> Agent_protocol.Session.t option)
  -> (Library_hosts.selection
     * Library_service.Scope.t
     * Agent_protocol.Id.Workspace_definition.t option)
       option
