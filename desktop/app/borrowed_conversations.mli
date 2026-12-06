module P = Agent_protocol

type t

type approval_update = Ochat_desktop_hosts.Profile_observation.update =
  | Current
  | Changed of Borrowed_host.Profile.t option
  | Unavailable of P.Error.t
  | Monitoring_failed of P.Error.t

type destination =
  { host : Borrowed_host.t
  ; reference : P.Session_ref.t
  ; generation : int
  }

type custody

type opened = private
  { session : Desktop_session.t
  ; reference : P.Session_ref.t
  ; agent : string
  ; workspace : string
  ; custody : custody
  }

val create
  :  env:Eio_unix.Stdenv.base
  -> scope:Gpuio_eio.Scope.t
  -> pool:Desktop_conversation.owned Desktop_session_pool.t
  -> drafts:Desktop_drafts.t
  -> t

val watch
  :  t
  -> revoked:(Borrowed_host.t -> unit)
  -> confirmed:(Borrowed_host.t -> unit)
  -> unavailable:(P.Error.t -> unit)
  -> failed:(Borrowed_host.t -> P.Error.t -> unit)
  -> unit

val profiles_changed : t -> unit

val observe_approval
  :  t
  -> profile:Borrowed_host.Profile.t
  -> still_visible:(unit -> bool)
  -> notify:(approval_update -> unit)
  -> unit
  -> unit

val find
  :  t
  -> approval:Ochat_desktop_ui.Workbench.Route.Approval_id.t
  -> reference:P.Session_ref.t
  -> generation:int
  -> destination option

val destination : Borrowed_host.t -> opened -> (destination, P.Error.t) result
val close_uninstalled : t -> opened -> unit
val route : destination -> Ochat_desktop_ui.Workbench.Route.t
val remember : t -> destination -> unit
val is_current : t -> destination -> bool
val principal : Borrowed_host.t -> P.Id.Principal.t

val find_owner
  :  t
  -> Borrowed_host.t
  -> P.Session_ref.t
  -> Desktop_conversation.owned option

val find_profile_owner
  :  t
  -> Borrowed_host.Profile.t
  -> P.Session_ref.t
  -> Desktop_conversation.owned option

(** Original managed run requests of the exact, still-watched named approval.
    Fresh session visibility must be checked before exposing their keys. *)
val pending_host_runs : t -> Borrowed_host.Profile.t -> Desktop_host_run_request.t list

val owns_host_run : t -> Borrowed_host.Profile.t -> Desktop_host_run_request.t -> bool

(** Retire the exact remembered route and return the approved pool origin. *)
val forget_removed
  :  t
  -> Borrowed_host.Profile.t
  -> Agent_protocol.Session_lifecycle.Expected.t
  -> Desktop_session_pool.Origin.t option

val editable : Desktop_conversation.owned -> bool

(** Check pressure without evicting an owner. An outstanding Create for this
    approval can still be checked when its held place fills the pool. *)
val preflight
  :  t
  -> Borrowed_host.t
  -> reference:P.Session_ref.t option
  -> (unit, P.Error.t) result

(** Install a verified admission by consuming its held place or renewing its
    existing owner. An unresolved Create retains its own place. *)
val install
  :  t
  -> Borrowed_host.t
  -> opened
  -> changed:(unit -> unit)
  -> describe_error:(P.Error.t -> string)
  -> before_renew:(Desktop_conversation.owned -> unit)
  -> (Desktop_conversation.owned, P.Error.t) result

val with_selection
  :  t
  -> Borrowed_target.t
  -> still_selected:(unit -> bool)
  -> f:(Borrowed_host.t -> (opened, P.Error.t) result)
  -> (Borrowed_host.t * opened, P.Error.t) result

val has_pending_creation : t -> profile:Borrowed_host.Profile.t -> bool

(** Whether quitting would discard a creation in flight or its unresolved
    receipt under a retained original approval. This snapshot exposes no
    receipt details and does not admit a host action. *)
val has_creation_custody : t -> bool

val check_current_creation
  :  t
  -> Borrowed_host.Profile.t
  -> still_selected:(unit -> bool)
  -> on_creation_changed:(unit -> unit)
  -> (Borrowed_host.t * opened, P.Error.t) result

val select
  :  ?require_writer:bool
  -> ?on_creation_changed:(unit -> unit)
  -> t
  -> Borrowed_host.t
  -> Borrowed_target.t
  -> still_selected:(unit -> bool)
  -> (opened, P.Error.t) result

val reopen
  :  t
  -> destination
  -> previous:Desktop_session.t
  -> expected:P.Session_lifecycle.Expected.t
  -> agent:string
  -> workspace:string
  -> still_selected:(unit -> bool)
  -> (opened, P.Error.t) result
