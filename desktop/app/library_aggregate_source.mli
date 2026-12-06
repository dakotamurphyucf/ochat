open! Core
module P = Agent_protocol
module Authority = Library_service.Scope

type workspace =
  | Authorized_catalog
  | Configured of P.Id.Workspace_definition.t
  | Embedded_workspace
[@@deriving equal]

type source = private
  { selection : Library_hosts.selection
  ; authority : Authority.t option
  ; legacy_labels : Library_browser.legacy_labels option
  ; still_current : unit -> bool
  }

val source
  :  ?still_current:(unit -> bool)
  -> ?legacy_labels:Library_browser.legacy_labels
  -> Library_hosts.selection
  -> Authority.t option
  -> source

val selection : source -> Library_hosts.selection
val label : source -> string
val is_local : source -> bool
val same_source : source -> source -> bool
val active : source -> bool

type 'token point =
  | Start
  | Token of 'token
  | Exhausted
  | Lost

(** A detached lane retains source identity and paging locators. The current
    authority must be rebound before either consumer can read it. *)
type 'token saved_lane = private
  { selection : Library_hosts.selection
  ; identity : Authority.identity option
  ; point : 'token point
  ; lookahead : 'token option Library_lookahead.position option
  }

val detach
  :  source
  -> 'token point
  -> loaded:'token option Library_lookahead.t option
  -> remaining:int
  -> 'token saved_lane

val rebound : 'token saved_lane -> source list -> (source, P.Error.t) Result.t

val catalog
  :  source
  -> workspace:workspace
  -> archive:P.Session_catalog_query.Archive_filter.t
  -> (Authority.t * P.Session.List_request.t, P.Error.t) Result.t

val source_query
  :  ?current:(unit -> bool)
  -> source
  -> workspace:workspace
  -> filter:Library_browser.filter
  -> (Authority.t * P.Session.List_request.t, P.Error.t) Result.t

val unavailable : unit -> P.Error.t
val missing_position : (Authority.t * 'query, P.Error.t) Result.t -> P.Error.t
val cursor_conflict : P.Error.t -> bool
