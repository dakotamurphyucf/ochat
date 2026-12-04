open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module View_id : Unique_id.Id

type t

type filter = Library_history_view.filter =
  | All
  | Running
  | Needs_input
  | Archived
[@@deriving equal]

type group = Library_history_view.group =
  | Sessions
  | Project of P.Id.Project.t
  | Collection of P.Id.Collection.t
[@@deriving equal]

type hit =
  { hit : P.Search_hit.t
  ; context : P.Search_navigation.Entry.t list
  ; anchor : P.History.Window_request.anchor
  }

type activation = private
  { admission : Library_service.Selection.admission
  ; still_selected : unit -> bool
  ; failed : P.Error.t -> Workbench.action
  }

type results =
  | Sessions_page
  | Search_page

type group_list =
  | Projects
  | Collections
  | Workspaces

type search_handoff =
  { from : Library_service.Scope.t
  ; workspace : P.Id.Workspace_definition.t option
  ; term : P.Search_term.t
  }

type legacy_labels =
  { workspace_name : string
  ; agent_name : string
  }

type presentation =
  { filter : filter
  ; group : group
  ; group_title : string
  ; term : string
  ; results : results
  ; sessions : P.Session_catalog.t Library_pages.state
  ; hits : P.Search_hit.t Library_pages.state
  ; name_restart : bool
  ; name_previous : bool
  ; name_next : bool
  ; context : hit option
  ; notice : P.Error.t option
  ; page_number : int
  ; restart : bool
  ; previous : bool
  ; next : bool
  ; projects : P.Organization_group.Project.t Library_pages.state
  ; collections : P.Organization_group.Collection.t Library_pages.state
  ; workspaces : P.Workspace.t Library_service.Offered.t Library_pages.state
  ; prompts : P.Prompt.t Library_service.Offered.t Library_pages.state
  ; workspace : (P.Id.Workspace_definition.t * string) option
  ; legacy_labels : legacy_labels option
  }

val create : unit -> t

(** Independent bounded recent-session and collection pages. Selecting a host
    here does not change the Library filters, cursors, or search. Row activation
    uses the same observed-incarnation and runtime approval as the Library. *)
val create_sidebar : unit -> t

(** A process-local query and its committed page locators. This value contains
    no loaded rows, live connection or authority lease. *)
type snapshot

val snapshot : t -> snapshot option
val workspace_label : legacy:legacy_labels option -> P.Workspace.t -> string
val snapshot_approval : snapshot -> Library_service.Scope.approval
val set_scope_navigation : t -> ((unit -> unit) -> unit) -> unit
val navigate_scope : t -> (unit -> unit) -> unit
val unavailable_restore : t -> snapshot -> P.Error.t -> unit
val restore_error : t -> P.Error.t option

val select_host
  :  ?search:search_handoff
  -> ?restore:snapshot
  -> ?workspace:P.Id.Workspace_definition.t
  -> t
  -> app_scope:Gpuio_eio.Scope.t
  -> label:string
  -> local:bool
  -> legacy_labels:legacy_labels option
  -> authority:(current:(unit -> bool) -> Library_service.Scope.t)
  -> changed:(unit -> unit)
  -> unit

val clear : t -> unit
val hide : t -> unit
val show : t -> unit
val deny : t -> P.Error.t -> unit
val fence_retired_authority : t -> unit
val refresh : t -> unit

val organizer_committed
  :  t
  -> authority:Library_service.Scope.t
  -> deleted:group option
  -> unit

(** Refresh the remaining rows and any scoped search after a confirmed removal. *)
val session_removed
  :  t
  -> authority:Library_service.Scope.t
  -> P.Session_lifecycle.Expected.t
  -> unit

val view : t -> presentation option
val host : t -> (string * bool * P.Id.Server.t) option
val verified_host : t -> string option
val authority : t -> Library_service.Scope.t option

(** Capture the current catalog selectors. A host, collection, workspace or
    filter change retires this authority even if the window stays in Library. *)
val launcher_catalog : t -> (Library_service.Scope.t * P.Session.List_request.t) option

(** Identity of the visible, admitted view. Hidden views retain their history but
    do not mount a search editor. *)
val id : t -> View_id.t option

val filter : t -> filter -> Workbench.action

val group
  :  t
  -> authority:Library_service.Scope.t
  -> group
  -> title:string
  -> Workbench.action

(** Select only the returned collection identity under the freshly mounted
    Library authority, ignoring a stale route, approval or newer selection. *)
val open_collection : t -> from:Library_service.Scope.t -> P.Id.Collection.t -> unit

val search : t -> id:View_id.t -> string -> Workbench.action
val move : t -> Library_pages.direction -> Workbench.action
val move_names : t -> Library_pages.direction -> Workbench.action
val move_projects : t -> Library_pages.direction -> Workbench.action
val move_collections : t -> Library_pages.direction -> Workbench.action
val move_workspaces : t -> Library_pages.direction -> Workbench.action

val workspace
  :  t
  -> authority:Library_service.Scope.t
  -> (P.Id.Workspace_definition.t * string) option
  -> Workbench.action

val group_paging : t -> group_list -> bool * bool * bool
val preview : t -> P.Search_hit.t -> Workbench.action
val close_context : t -> Workbench.action

(** Freshly check the hit and install the route effect under exact host custody.
    The open callback does not run for retired or changed search hits. *)
val open_hit
  :  t
  -> P.Search_hit.t
  -> activate:(activation -> P.History.Window_request.anchor option -> Workbench.action)
  -> Workbench.action

val open_session
  :  t
  -> authority:Library_service.Scope.t
  -> P.Session_catalog.t
  -> activate:(activation -> P.History.Window_request.anchor option -> Workbench.action)
  -> Workbench.action
