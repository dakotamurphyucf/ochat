open! Core
module P = Agent_protocol

type filter =
  | All
  | Running
  | Needs_input
  | Archived
[@@deriving equal]

type group =
  | Sessions
  | Project of P.Id.Project.t
  | Collection of P.Id.Collection.t
[@@deriving equal]

(** An in-memory Library destination. Cursor positions belong to this exact
    query and authority. This snapshot contains no result page or open service. *)
type t = private
  { authority : Library_service.Scope.identity
  ; filter : filter
  ; group : group
  ; workspace : P.Id.Workspace_definition.t option
  ; term : string
  ; sessions : Library_pages.position
  ; hits : Library_pages.position
  }

val create
  :  authority:Library_service.Scope.identity
  -> filter:filter
  -> group:group
  -> workspace:P.Id.Workspace_definition.t option
  -> term:string
  -> sessions:Library_pages.position
  -> hits:Library_pages.position
  -> t

(** Revalidate the same current actor, workspace and group through the ordinary
    read surface. The caller separately reloads its saved page with new rows. *)
val recheck
  :  t
  -> authority:Library_service.Scope.t
  -> (P.Workspace.t option * string, P.Error.t) result
