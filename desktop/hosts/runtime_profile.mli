(** A named daemon profile and the desktop account confirmed for it. The
    record contains the shared nonsecret descriptor and no bearer value. *)

module Descriptor = Agent_transport_client.Connection_profile
module Protocol = Agent_protocol

module Account : sig
  type t = private
    { principal : Protocol.Id.Principal.t
    ; authentication_kind : string
    }
  [@@deriving equal]
end

module Authority : sig
  type t = private
    { server : Protocol.Id.Server.t
    ; account : Account.t
    }
  [@@deriving equal]

  val of_identity : server:Protocol.Id.Server.t -> principal:Protocol.Principal.t -> t
  val of_initialize : Protocol.Initialize.Response.t -> t
end

type t
type proposal

(** Start an unsaved proposal. Desktop endpoints require TLS except for Unix
    sockets and literal loopback addresses. Validation reads no credentials. *)
val create_descriptor
  :  home:string option
  -> name:string
  -> endpoint:string
  -> daemon_credential_file:string option
  -> (Descriptor.t, Protocol.Error.t) result

(** Record a confirmed observation. The shared descriptor's expected server,
    when present, must agree with the confirmed server. *)
val confirm : Descriptor.t -> authority:Authority.t -> (proposal, Protocol.Error.t) result

(** Mint a new approval for one storage publication. Even an identical
    re-pairing is a distinct durable record. *)
val approve : proposal -> env:Eio_unix.Stdenv.base -> t

val same_approval : t -> t -> (bool, Protocol.Error.t) result
val descriptor : t -> Descriptor.t
val authority : t -> Authority.t
val name : t -> string

type mismatch =
  | Server_changed of
      { expected : Protocol.Id.Server.t
      ; received : Protocol.Id.Server.t
      }
  | Account_changed of
      { expected : Account.t
      ; received : Account.t
      }

type 'a verification =
  | Verified of 'a
  | Mismatch of mismatch

(** Verify a pairing proposal without giving it a reusable client. Pass the
    first reviewed authority when confirming, to verify the same account again.
    [still_current] must be non-suspending. A retired probe returns no authority. *)
val probe
  :  Descriptor.t
  -> sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> still_current:(unit -> bool)
  -> ?recheck:(unit -> (unit, Protocol.Error.t) result)
  -> ?expected:Authority.t
  -> unit
  -> (Protocol.Initialize.Response.t verification, Protocol.Error.t) result

(** Open one scoped physical client and return its exact Initialize when it
    matches the paired profile. No feature is presumed: pass the intended
    request's features, and enforce the negotiated scope/feature at the caller.
    [still_current] is a non-suspending admission check before and after opening.
    [recheck] may perform a short durable authorization read before each
    transport admission and before returning. It must release any lease
    before the transport dials or waits for a reply. Mismatched and retired
    candidates are closed before returning. *)
val connect
  :  t
  -> sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> still_current:(unit -> bool)
  -> recheck:(unit -> (unit, Protocol.Error.t) result)
  -> notification_capacity:int
  -> ?max_inbound_event_bytes:int
  -> features:string list
  -> unit
  -> (Descriptor.initialized_connection verification, Protocol.Error.t) result

val to_json : t -> (Document_schema.Json.t, Protocol.Error.t) result
val of_json : home:string option -> Document_schema.Json.t -> (t, Protocol.Error.t) result
