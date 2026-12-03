open! Core
module P = Agent_protocol
module C = Agent_client

module Timing : sig
  val for_session : P.Session.t -> bool
  val label : P.Pending_input.Timing.t -> string
  val pending_label : P.Pending_input.Binding.t -> string
end

module Approval : sig
  type t = P.Permission.t

  val current : P.Public.Snapshot.Fields.t -> t list
  val same_offer : t -> t -> bool
  val offers : t -> P.Permission.choice -> bool
  val label : P.Permission.choice -> string
  val terminal_label : P.Permission.state -> string option
end

module Pending : sig
  val target
    :  P.Pending_query.View.t
    -> P.Pending_query.Item.t
    -> C.Reconnect.Selected.pending_target

  (** An exact editable input exists only for visible canonical plain user text.
      Projected text, tool payloads and redacted items never seed an edit. *)
  val editable_text : P.Pending_query.Item.t -> string option

  val excerpt : P.Pending_query.Item.t -> string
end
