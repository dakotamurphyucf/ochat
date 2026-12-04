open! Core
module P = Agent_protocol
module Profile = Ochat_desktop_hosts.Runtime_profile

(** Identity and incarnation of a previously visited conversation. This data
    can identify a candidate for recovery. Only a current authority and a fresh
    lifecycle observation can admit it. *)
module Session : sig
  type t [@@deriving equal]

  val embedded
    :  P.Session_ref.t
    -> generation:int
    -> principal:P.Id.Principal.t
    -> t option

  val named : P.Session_ref.t -> generation:int -> profile:Profile.t -> t option
  val reference : t -> P.Session_ref.t
  val generation : t -> int
  val embedded_principal : t -> P.Id.Principal.t option
  val matches_profile : t -> Profile.t -> bool

  val matches_embedded
    :  t
    -> server_id:P.Id.Server.t
    -> principal:P.Id.Principal.t
    -> bool
end

type t =
  | Sessions
  | Runtime_hosts
  | Studio of Session.t option
  | Conversation of Session.t
[@@deriving equal]

val max_bytes : int
val encode : t -> (bytes, Document_schema.Error.t) result
val decode : bytes -> (t, P.Error.t) result
