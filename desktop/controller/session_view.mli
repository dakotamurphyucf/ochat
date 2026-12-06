(** Latest-value observation for one controller on its owning Eio domain.
    Publication retains one shared immutable projection and never waits on a
    view. A binding has one independent retirement signal. *)

module State : sig
  type t
  type revision

  type view =
    | Opening
    | Unattached of Agent_protocol.Session_ref.t * Agent_protocol.Error.t option
    | Created_unattached of Agent_protocol.Session_ref.t * Agent_protocol.Error.t option
    | Ready of
        { projection : Agent_client.Projection.t
        ; mode : Agent_protocol.Session.attachment_mode
        }
    | Recovering of Agent_client.Projection.t option * Agent_client.Reconnect.status
    | Failed of Agent_protocol.Error.t
    | Access_fenced of Agent_protocol.Error.t
    | Detached

  val revision : t -> revision
  val compare_revision : revision -> revision -> int
  val session : t -> Agent_protocol.Session_ref.t option
  val view : t -> view
  val pending : t -> Session_intent.Pending.t list

  (** A custody-only signal. A failed observation or access fence does not
      clear previously observed work. It discloses no session or operation. *)
  val observed_work : t -> bool

  (** An authority fence prevented verification of an in-flight mutation or
      original receipt. No receipt data is retained in the observation. *)
  val fenced_command : t -> bool

  val can_reconnect_verified : t -> bool
end

type t

val create : unit -> t
val check_domain : t -> unit
val current : t -> State.view

val publish
  :  t
  -> session:Agent_protocol.Session_ref.t option
  -> pending:Session_intent.Pending.t list
  -> fenced_command:bool
  -> State.view
  -> unit

val fence
  :  t
  -> command_in_flight:bool
  -> ?can_reconnect_verified:bool
  -> Agent_protocol.Error.t
  -> unit

val is_fenced : t -> bool
val has_fenced_command : t -> bool
val can_reconnect_verified : t -> bool
val clear_fenced_command : t -> unit
val stop : t -> unit
val stopping : t -> unit Eio.Promise.t
val is_stopping : t -> bool

module Binding : sig
  type source = t
  type t

  val create : source -> t
  val belongs_to : t -> source -> bool
  val active : t -> bool
  val read : t -> State.t option
  val await_after : t -> State.revision -> State.t option
  val close : t -> unit
end

module Request : sig
  type 'a t

  val create : ?still_current:(unit -> bool) -> Binding.t -> 'a Eio.Promise.t -> 'a t
  val is_current : 'a t -> for_binding:Binding.t -> bool
  val await : 'a t -> for_binding:Binding.t -> 'a option

  (** The owning controller can preserve a mutation's settlement across loss
      of a presentation lease. It must separately verify disclosure. *)
  val await_custody : 'a t -> for_binding:Binding.t -> 'a option
end
