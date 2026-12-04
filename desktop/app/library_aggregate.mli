open! Core
module P = Agent_protocol

type workspace =
  | Authorized_catalog
  | Configured of P.Id.Workspace_definition.t
  | Embedded_workspace

type source

(** A source without authority remains visible as unavailable. This function
    only captures a retained peer or an already-open Embedded runtime. *)
val source : Library_hosts.selection -> Library_service.Scope.t option -> source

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
  }

val row_key : row -> string
val permission : row -> P.Id.Permission.t option

(** Read admission is tied to the exact captured physical peer and selection. *)
val admit
  :  row
  -> still_selected:(unit -> bool)
  -> (Library_service.Selection.admission, P.Error.t) Result.t

type cursor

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
