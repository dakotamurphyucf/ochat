open! Core
module P = Agent_protocol

(** Capabilities offered on dedicated physical Library connections. *)
val features : string list

module Scope : sig
  type t

  type approval =
    | Embedded
    | Named of Ochat_desktop_hosts.Runtime_profile.t

  (** The connector transfers an exclusively owned initialized client. The
      scope verifies the canonical Initialize on it and closes it after each
      bounded read. [with_approval] checks the current exact approval and can
      apply a non-suspending action under its lease. *)

  val create
    :  server_id:P.Id.Server.t
    -> principal_id:P.Id.Principal.t
    -> authentication_kind:string
    -> approval:approval
    -> current:(unit -> bool)
    -> with_approval:((unit -> unit) -> (unit, P.Error.t) Result.t)
    -> connect:(sw:Eio.Switch.t -> (Agent_client.Connection.t, P.Error.t) Result.t)
    -> t

  (** Browse the exact verified authority of a runtime already opened by this app. *)
  val embedded : Ochat_desktop_session.Session_runtime.t -> current:(unit -> bool) -> t

  type identity = private
    { approval : approval
    ; server_id : P.Id.Server.t
    ; principal_id : P.Id.Principal.t
    ; authentication_kind : string
    }

  val identity : t -> identity
  val matches_identity : t -> identity -> bool
  val server_id : t -> P.Id.Server.t
  val is_current : t -> bool
  val has_scope : t -> P.Scope.t -> bool
  val has_feature : t -> string -> bool
  val is_verified : t -> bool
  val same_approval : t -> t -> bool
  val restrict : t -> current:(unit -> bool) -> t
  val check : t -> (unit, P.Error.t) Result.t

  (** Apply exact current-authority results without yielding from the callback.
      Remote presentation must use this at the point of model installation. *)
  val publish : t -> (unit -> unit) -> (unit, P.Error.t) Result.t

  (** Use a caller-owned initialized catalog connection for reads. The scope
      never opens or closes it. The original [current] must also retire this
      peer on replacement or disconnect. Derived scopes share its read lane.
      An admitted read has its own deadline and does not close the peer when
      a caller retires. Explicit writes still use the original fresh connector. *)
  val with_read_peer
    :  t
    -> clock:float Eio.Time.clock_ty Eio.Time.clock
    -> Agent_client.Connection.t
    -> (t, P.Error.t) Result.t

  val read
    :  t
    -> (Agent_client.Connection.t -> ('a, P.Error.t) Result.t)
    -> ('a, P.Error.t) Result.t

  type pending

  type 'a outcome =
    | Settled of ('a, P.Error.t) Result.t
    | Uncertain of pending

  (** Each writer owns an initialized, otherwise unused physical connection.
      An uncertain original is returned even if the selecting view retires. *)
  val write
    :  t
    -> method_name:string
    -> (Agent_client.Connection.t -> ('a, P.Error.t) Result.t)
    -> 'a outcome

  val reconcile : t -> pending -> (P.Command_receipt.t, P.Error.t) Result.t
end

module Catalog_activity : sig
  type t = private
    | Active
    | Observed of P.Session.observed_state

  (** Current accounts without the security grant have the same catalog
      activity for a running turn and a turn waiting on approval. *)
  val project : view_security_state:bool -> P.Session.t -> t

  val for_scope : Scope.t -> P.Session.t -> t
  val require_security : Scope.t -> (unit, P.Error.t) Result.t
  val is_running : t -> bool
  val pending : t -> P.Id.Permission.t option
end

(** Verify the exact indexed/active lifecycle using a bounded non-activating
    observation. Transcript data from the response is not retained. *)
val session_status
  :  Scope.t
  -> P.Session_ref.t
  -> (P.Session.t * P.Session_lifecycle.Observation.t, P.Error.t) Result.t

module Offered : sig
  (** A catalog row received for a particular verified authority incarnation. *)
  type 'a t

  val row : 'a t -> 'a option
end

module Selection : sig
  (** A freshly admitted pair or a retained session, bound to one authority. *)
  type t

  type subject =
    | New_session of
        { prompt : P.Prompt.t
        ; workspace : P.Workspace.t
        }
    | Retained of
        { expected : P.Session_lifecycle.Expected.t
        ; session : P.Session.t
        }

  type admission = private
    { approval : Scope.approval
    ; server_id : P.Id.Server.t
    ; principal_id : P.Id.Principal.t
    ; authentication_kind : string
    ; subject : subject
    }

  (** Seal the selection during the live Library route after checking exact
      durable approval. A later runtime owner must verify the same approval
      and actual connection before admitting the operation. *)
  val admission : t -> (admission, P.Error.t) Result.t

  val for_create
    :  Scope.t
    -> prompt:P.Prompt.t Offered.t
    -> workspace:P.Workspace.t Offered.t
    -> (t, P.Error.t) Result.t

  val for_retained : Scope.t -> P.Session_ref.t -> (t, P.Error.t) Result.t

  (** A current transcript reader can open a catalog conversation read-only.
      Organization, resume review and other management actions use their own grants. *)
  val can_read_transcript : Scope.t -> bool

  val can_open_catalog_row : Scope.t -> P.Session_catalog.t -> bool
  val for_catalog_row : Scope.t -> P.Session_catalog.t -> (t, P.Error.t) Result.t
  val subject : t -> (subject, P.Error.t) Result.t

  (** The observed revision is rechecked before constructing this spec. The host
      still owns new-session pinning and reports the actual accepted revision. *)
  val create_spec
    :  t
    -> defaults:P.Session.Spec.t
    -> name:string
    -> (P.Session.Spec.t, P.Error.t) Result.t
end

val catalog_query
  :  organization:P.Session_organization.Query.t
  -> workspace_id:P.Id.Workspace_definition.t option
  -> archive:P.Session_catalog_query.Archive_filter.t
  -> P.Session.List_request.t

(** Same literal matching for names and label keys in Library and the launcher. *)
val matches_name_or_tag : P.Session_catalog.t -> term:string -> bool

val sessions
  :  Scope.t
  -> P.Session.List_request.t
  -> (P.Session_catalog.t P.Page.t, P.Error.t) Result.t

val prompts
  :  Scope.t
  -> P.Page.Request.t
  -> (P.Prompt.t Offered.t P.Page.t, P.Error.t) Result.t

val workspaces
  :  Scope.t
  -> P.Page.Request.t
  -> (P.Workspace.t Offered.t P.Page.t, P.Error.t) Result.t

(** The original host's configured definition, independent of its display name
    or concrete workspace instance. *)
val original_workspace_id : P.Session.t -> P.Id.Workspace_definition.t option

(** Resolve an exact current workspace independently of catalog pagination. *)
val workspace
  :  Scope.t
  -> P.Id.Workspace_definition.t
  -> (P.Workspace.t Offered.t, P.Error.t) Result.t

val projects
  :  Scope.t
  -> P.Page.Request.t
  -> (P.Organization_group.Project.t P.Page.t, P.Error.t) Result.t

val collections
  :  Scope.t
  -> P.Page.Request.t
  -> (P.Organization_group.Collection.t P.Page.t, P.Error.t) Result.t

module Search : sig
  type t

  (** Search owns the normalized catalog selectors, term and exactly one host
      scope for its entire cursor chain. Use a new search when a filter changes. *)
  val create
    :  Scope.t
    -> P.Session.List_request.t
    -> term:P.Search_term.t
    -> (t, P.Error.t) Result.t

  val page : t -> P.Page.Cursor.t option -> (P.Search_page.t, P.Error.t) Result.t

  (** Reauthorize and compare returned hit identity before admitting context. *)
  val open_hit
    :  t
    -> P.Search_hit.t
    -> (P.Search_navigation.Response.t, P.Error.t) Result.t

  (** Resolve the original occurrence and admit its exact host and generation.
      The supplied authority may narrow the originating scope for a UI action. *)
  val admit_hit
    :  t
    -> authority:Scope.t
    -> P.Search_hit.t
    -> (Selection.admission * P.History.Window_request.anchor, P.Error.t) Result.t

  val anchor : P.Search_hit.t -> P.History.Window_request.anchor
end
