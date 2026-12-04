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

(** One bounded atomic private document containing route metadata only. Reads
    with no trusted result fall back to [Sessions]. *)
val load : env:Eio_unix.Stdenv.base -> home:string option -> t

(** A single app owner serializes writes. The checkpoint has no session
    operation, attachment, endpoint, source path or draft contents. *)
val save : t -> env:Eio_unix.Stdenv.base -> home:string option -> bool

(** The cold route decision after checking current Embedded authority. Named
    approvals require explicit reconnect through the ordinary selection flow. *)
type restoration =
  | Sessions_route
  | Runtime_hosts_route
  | Studio_route of Session.t option
  | Saved_history of Session.t * P.Public.Snapshot.t
  | Recover_session of Session.t

val restore : t -> env:Eio_unix.Stdenv.base -> home:string option -> restoration
