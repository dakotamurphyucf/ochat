open! Core
module P = Agent_protocol

type workspace =
  | Authorized_catalog
  | Configured of P.Id.Workspace_definition.t
  | Embedded_workspace
[@@deriving equal]

type source

(** A source without authority remains visible as unavailable. This function
    only captures a retained peer or an already-open Embedded runtime. *)
val source
  :  ?still_current:(unit -> bool)
  -> ?legacy_labels:Library_browser.legacy_labels
  -> Library_hosts.selection
  -> Library_service.Scope.t option
  -> source

val selection : source -> Library_hosts.selection
val label : source -> string
val is_local : source -> bool
val same_source : source -> source -> bool

(** Validate a typed workspace on each host before returning an actual query.
    The physical local workspace has no meaning on named runtimes. *)
val catalog
  :  source
  -> workspace:workspace
  -> archive:P.Session_catalog_query.Archive_filter.t
  -> (Library_service.Scope.t * P.Session.List_request.t, P.Error.t) Result.t

type row = private
  { source : source
  ; summary : P.Session_catalog.t
  ; reference : P.Session_ref.t
  ; configured_workspace_name : string option
  }

val row_key : row -> string
val workspace_name : row -> string option
val activity : row -> Library_service.Catalog_activity.t
val permission : row -> P.Id.Permission.t option
val can_open : row -> bool

(** Read admission is tied to the exact captured physical peer and selection. *)
val admit
  :  row
  -> still_selected:(unit -> bool)
  -> (Library_service.Selection.admission, P.Error.t) Result.t

type cursor
type position

(** Detach a page position from its rows, seen counts and physical authorities.
    Resume with current peers; an unavailable or changed lane remains distinct. *)
val position : cursor -> position

val resume : position -> source list -> cursor

type count =
  | Complete of int
  | At_least of int

type page

type presentation =
  { rows : row list
  ; total : count
  ; running : count
  ; needs_input : count
  ; unavailable : (source * P.Error.t) list
  ; next : cursor option
  }

val first : source list -> workspace:workspace -> filter:Library_browser.filter -> cursor

(** Merge ordered host heads, retaining cursor provenance and at most one
    server page of lookahead per source. Sparse filters may yield short pages
    with a cursor. [read] never opens a named connection. *)
val read : cursor -> page

(** Immediately suppress rows and counts belonging to retired peers, even if
    the async replacement page has not yet completed. *)
val current : page -> presentation

(** An authenticated cursor conflict invalidates ordering for the next page.
    Keep the previous authorized rows available for ordinary rechecked opening
    until the operator refreshes. Lost authority always withdraws its rows. *)
val preserve_on_conflict : previous:page -> attempted:page -> page option

module Search : sig
  type item
  type scope
  type cursor
  type position
  type page

  (** Preserve independent name/passage cursors and the buffered item's offset. *)
  val position : cursor -> position

  val resume : scope -> position -> cursor

  type presentation =
    { items : item list
    ; unavailable : (source * P.Error.t) list
    ; next : cursor option
    }

  val capture
    :  source list
    -> workspace:workspace
    -> filter:Library_browser.filter
    -> current:(unit -> bool)
    -> scope

  val is_current : scope -> bool
  val first : scope -> term:P.Search_term.t -> cursor
  val read : cursor -> page
  val current : page -> presentation
  val preserve_on_conflict : previous:page -> attempted:page -> page option
  val is_readable : item -> bool
  val key : item -> string
  val origin : item -> string
  val result : item -> Launcher_search_results.item

  val admit
    :  item
    -> still_selected:(unit -> bool)
    -> ( Library_service.Selection.admission * P.History.Window_request.anchor option
         , P.Error.t )
         Result.t
end
