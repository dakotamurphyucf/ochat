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
end

type t

val create : unit -> t
val check_domain : t -> unit
val current : t -> State.view

val publish
  :  t
  -> session:Agent_protocol.Session_ref.t option
  -> pending:Session_intent.Pending.t list
  -> State.view
  -> unit

val fence : t -> Agent_protocol.Error.t -> unit
val is_fenced : t -> bool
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
end
