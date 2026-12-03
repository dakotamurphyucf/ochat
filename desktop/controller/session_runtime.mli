(** App-scoped custody of the session controller fibers and their client
    connections. Call on the Eio domain that owns the runtime. An owned local
    host outlives these fibers. A borrowed host stays under its original owner. *)

module Authority : sig
  type t

  val of_initialized : Agent_protocol.Initialize.Response.t -> t
  val server_id : t -> Agent_protocol.Id.Server.t
  val principal : t -> Agent_protocol.Principal.t
  val principal_id : t -> Agent_protocol.Id.Principal.t
end

type t

val with_local
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> ?daemon_options:Agent_server.Daemon.options
  -> ?local_policy:Agent_server.Config_validator.Embedded_local.t
  -> Agent_server.Embedded.options
  -> f:(t -> ('a, Agent_protocol.Error.t) result)
  -> ('a, Agent_protocol.Error.t) result

(** Own an explicit durable Embedded catalog for the same controller lifecycle
    as [with_local]. Discover rows through a verified [connect] and the existing
    catalog client. The runtime joins controllers before releasing the host. *)
val with_local_catalog
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> ?daemon_options:Agent_server.Daemon.options
  -> ?local_policy:Agent_server.Config_validator.Embedded_local.t
  -> Agent_server.Embedded.Local_catalog.t
  -> f:(t -> ('a, Agent_protocol.Error.t) result)
  -> ('a, Agent_protocol.Error.t) result

(** [connect] supplies a fresh, exclusively owned client on every successful
    call, closing any partially opened connection if it is cancelled.
    [authority] comes from trusted discovery or an earlier verified connection.
    A callback may supply an already initialized physical connection. [connect]
    verifies its exact host, account and limits without a second Initialize. *)
val with_borrowed
  :  authority:Authority.t
  -> connect:(unit -> (Agent_client.Connection.t, Agent_protocol.Error.t) result)
  -> f:(t -> 'a)
  -> 'a

(** Open borrowed clients in the runtime's client scope with the requested
    decoder ceiling. The owner supplies a fresh exact Initialize from the
    verified profile. The runtime supervises and joins its clients only. *)
val with_borrowed_scoped
  :  authority:Authority.t
  -> verify:(unit -> (unit, Agent_protocol.Error.t) result)
  -> connect:
       (sw:Eio.Switch.t
        -> max_inbound_event_bytes:int option
        -> (Agent_client.Connection.t, Agent_protocol.Error.t) result)
  -> f:(t -> 'a)
  -> 'a

val authority : t -> Authority.t

(** Check current admission before a borrowed operation or visible readback.
    Named runtimes perform this on their owning Eio domain. *)
val verify : t -> (unit, Agent_protocol.Error.t) result

val guarded_attachment : t -> bool
val is_local : t -> bool

(** Supervise work until the app runtime quits. The callback must observe
    [quitting] and return after closing its clients. *)
val supervise
  :  t
  -> (quitting:unit Eio.Promise.t -> unit)
  -> (unit, Agent_protocol.Error.t) result

type connection_failure =
  | Unavailable of Agent_protocol.Error.t
  | Authority_changed of Agent_protocol.Error.t

(** A fresh bounded connection, verified against the expected identity and
    transferred to the caller. [observed_attachment] also requires that the
    physical connection negotiate guarded attachment. On failure the candidate
    is closed here. *)
val connect
  :  ?observed_attachment:bool
  -> t
  -> max_inbound_event_bytes:int option
  -> ( Agent_client.Connection.t * Agent_protocol.Initialize.Response.t
       , connection_failure )
       result

(** Use an explicit negotiation offer when a fresh physical connection still
    needs Initialize. Include the bounded history capability. An already
    initialized connection retains its accepted offer. *)
val connect_with_features
  :  t
  -> features:string list
  -> max_inbound_event_bytes:int option
  -> ( Agent_client.Connection.t * Agent_protocol.Initialize.Response.t
       , connection_failure )
       result

(** Open a distinct Studio connection on this runtime with the same verified
    server, principal and authentication kind. Negotiate Studio features on
    this fresh, exclusively owned connection. The caller closes the connection
    and owns its notification lease. *)
val connect_studio
  :  t
  -> ( Agent_client.Connection.t * Agent_protocol.Initialize.Response.t
       , connection_failure )
       result

(** Open an exclusive authoring connection to the desktop-owned Embedded
    host. A borrowed runtime is rejected before any transport is opened. *)
val connect_local_analysis
  :  t
  -> ( Agent_client.Connection.t * Agent_protocol.Initialize.Response.t
       , connection_failure )
       result

(** An independently owned physical operator connection for the exact runtime
    authority. The caller must check its provider feature and current grants. *)
val connect_provider
  :  t
  -> ( Agent_client.Connection.t * Agent_protocol.Initialize.Response.t
       , connection_failure )
       result

val select_retained
  :  t
  -> Agent_protocol.Session_lifecycle.Expected.t
  -> (unit, Agent_protocol.Error.t) result
