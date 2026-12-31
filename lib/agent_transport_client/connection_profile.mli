open! Core

(** Nonsecret named daemon target. Credential references are filenames, never
    provider profiles or bearer values. A profile does not grant authority. *)
type t

val create
  :  home:string option
  -> name:string
  -> endpoint:string
  -> expected_server:Agent_protocol.Id.Server.t option
  -> daemon_credential_file:string option
  -> (t, Agent_protocol.Error.t) result

val name : t -> string
val description : t -> string
val expected_server : t -> Agent_protocol.Id.Server.t option

type transport =
  | Unix_socket
  | Http
  | Https

val transport : t -> transport

(** Endpoint classification for clients that require TLS off loopback.
    Existing profile operations accept the shared transport's usual endpoints. *)
val is_local_or_tls : t -> bool

type initialized_connection =
  { connection : Agent_client.Connection.t
  ; initialized : Agent_protocol.Initialize.Response.t
  }

type verification =
  | Connected of initialized_connection
  | Different_server of
      { expected : Agent_protocol.Id.Server.t
      ; received : Agent_protocol.Id.Server.t
      }

(** Send one Initialize with the caller's requested features and inbound event
    ceiling. [Connected] transfers the client and its exact current proof to
    the caller. It matches the profile's expected server when one is present.
    [Different_server] returns safe identifiers after closing the candidate.
    The caller remains responsible for its own account and capability checks.
    [admit] rechecks an optional caller fence before credentials, before dialing
    and before Initialize. [probe_only] omits HTTP event/control lanes and only
    supports Initialize on that transport. *)
val connect_checked
  :  t
  -> sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> notification_capacity:int
  -> ?max_inbound_event_bytes:int
  -> ?probe_only:bool
  -> ?admit:(unit -> (unit, Agent_protocol.Error.t) result)
  -> features:string list
  -> unit
  -> (verification, Agent_protocol.Error.t) result

(** Open an owned connection, initialize it and validate pinned host identity
    before returning it. Failure closes the opened connection. *)
val connect
  :  t
  -> sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> notification_capacity:int
  -> (Agent_client.Connection.t, Agent_protocol.Error.t) result

(** One initialized connection with explicit requested features and the same
    pinned-host comparison as [connect]. The profile's endpoint and credential
    reference are unchanged; no second Initialize or new authority is minted.
    The caller must check the selected feature through its typed client. *)
val connect_with_features
  :  t
  -> sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> notification_capacity:int
  -> features:string list
  -> (Agent_client.Connection.t, Agent_protocol.Error.t) result

(** Versioned nonsecret profile document. Required-null optional fields retain
    absence/null distinctions at admission; unknown fields are preserved by
    callers retaining the original document. Unsupported kinds/versions fail. *)
val to_document : t -> (Document_schema.Document.t, Agent_protocol.Error.t) result

val of_document
  :  home:string option
  -> Document_schema.Document.t
  -> (t, Agent_protocol.Error.t) result

(** Explicit nonsecret profile file operations through Eio. Save atomically
    replaces the selected file and preserves restored unknown fields.
    The document is limited to 65,536 bytes on both read and write. Replacement
    uses a private file (mode 0600) and syncs the file and its directory. A
    directory sync failure can be reported after replacement. Paths must be
    absolute. These operations do not open the referenced credential file. *)
val load
  :  home:string option
  -> env:Eio_unix.Stdenv.base
  -> path:string
  -> (t, Agent_protocol.Error.t) result

val save
  :  t
  -> env:Eio_unix.Stdenv.base
  -> path:string
  -> (unit, Agent_protocol.Error.t) result
