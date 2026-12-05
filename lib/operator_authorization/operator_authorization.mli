open! Core

(** Host-only proof of the original authenticated actor. No wire codec, token,
    token digest, or reconstruction from client attributes/principal lookup. *)
type t

val principal : t -> Agent_protocol.Principal.t

(** Non-yielding currentness check. Unexpected host guard exceptions propagate;
    callers must not replace them with authorization success. *)
val is_current : t -> bool

(** Process-local discriminator for a signed continuation. Independent
    authentications can represent the same principal. This value conveys no
    authority and has no persistent meaning. *)
val origin : t -> int

(** Narrow the same credential. Both its original check and [is_current] must
    still succeed. A new invocation can narrow that credential independently. *)
val restrict : ?original_first:bool -> t -> is_current:(unit -> bool) -> t

(** A private in-process host identity. The owning Embedded composition passes
    the same physical value to its canonical session writer and its original
    local connection authentication. No value is decoded from a request. *)
module Durable_local_host : sig
  type t

  val create : unit -> t
end

module Local_recovery_host : sig
  type t =
    | Transient
    | Durable of Durable_local_host.t
end

val durable_local
  :  host:Durable_local_host.t
  -> server_id:Agent_protocol.Id.Server.t
  -> principal:Agent_protocol.Principal.t
  -> is_current:(unit -> bool)
  -> t

val is_durable_local : t -> bool

val current_durable_local
  :  t
  -> host:Durable_local_host.t
  -> server_id:Agent_protocol.Id.Server.t
  -> bool

(** Explicit local trusted contexts; never a remote authentication default. *)
val trusted_local : Agent_protocol.Principal.t -> t

(** Exact immutable static record with no expiry; separate explicit constructor
    prevents mistaking missing remote proof for a nonexpiring authentication. *)
val nonexpiring_static : Agent_protocol.Principal.t -> t

(** A domain-separated comparison input from an exact authenticated transport
    record, available only while its original actor is current. Custom/proxy
    validators and generic trusted actors have no such proof. Never expose this
    intermediate value on the wire or use it to authenticate an actor. *)
val recovery_credential : t -> Chatml_source.Digest.t option

(** The built-in static authenticator constructs this from the selected
    configured record. It must still enforce any expiration at use. *)
val static_bearer
  :  principal:Agent_protocol.Principal.t
  -> token_digest:string
  -> expires_at:Agent_protocol.Timestamp.t option
  -> t

(** The Unix socket authenticator constructs this only after real peer
    credentials and the same-effective-UID check. PID is deliberately excluded. *)
val unix_peer : principal:Agent_protocol.Principal.t -> uid:int -> gid:int -> t

(** Captures the exact record's expiry and host wall-clock callback. The callback
    must not yield. Construction checks the original expiry; later checks preserve
    that lifetime even if another credential has the same principal/scopes. *)
val bounded
  :  principal:Agent_protocol.Principal.t
  -> now:(unit -> Agent_protocol.Timestamp.t)
  -> expires_at:Agent_protocol.Timestamp.t
  -> (t, Agent_protocol.Error.t) result

(** Trusted custom bearer/reverse-proxy policy. Required currentness includes
    original authentication lifetime, not scope equality or a principal rematch. *)
val guarded : principal:Agent_protocol.Principal.t -> is_current:(unit -> bool) -> t
