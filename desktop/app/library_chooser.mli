open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module S = Library_service

type t
type review

type initial_workspace =
  | No_preference
  | Embedded_default
  | Original of P.Id.Workspace_definition.t option

type 'a choices =
  { page : 'a S.Offered.t Library_pages.state
  ; selected : 'a S.Offered.t option
  ; restart : bool
  ; previous : bool
  ; next : bool
  }

val create
  :  scope:S.Scope.t
  -> app_scope:Gpuio_eio.Scope.t
  -> current:(unit -> bool)
  -> changed:(unit -> unit)
  -> initial_workspace:initial_workspace
  -> t

val is_current : t -> bool
val check : t -> (unit, P.Error.t) Result.t

(** The last selected configured workspace, excluding an embedded-only
    default. Its ID must be looked up again under any replacement scope. *)
val configured_workspace : t -> P.Id.Workspace_definition.t option

val workspaces : t -> P.Workspace.t choices
val agents : t -> P.Prompt.t choices
val workspace_usable : P.Workspace.t -> bool
val workspace_notice : t -> string option
val no_ready_agent : t -> bool
val agent_problem : t -> P.Prompt.t -> string option
val select_workspace : t -> P.Workspace.t S.Offered.t -> Workbench.action
val select_agent : t -> P.Prompt.t S.Offered.t -> Workbench.action
val move_workspaces : t -> Library_pages.direction -> Workbench.action
val move_agents : t -> Library_pages.direction -> Workbench.action
val refresh : t -> unit

(** Identifies the exact local workspace and agent selection, including its
    lifetime across a replacement, Reset, or deselect/reselect. *)
val review : t -> review

val equal_review : review -> review -> bool

(** Re-fetch both reviewed IDs and compare the displayed revision. A review
    superseded before or during that lookup cannot be used. *)
val selection : t -> review -> (S.Selection.t, P.Error.t) Result.t
