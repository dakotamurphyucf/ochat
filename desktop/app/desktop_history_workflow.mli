open! Core
module Access = Desktop_conversation_input
module Form = Desktop_history_review
module Offer = Ochat_desktop_conversation.History_edit_offer
module Effect = Bonsai.Effect

(** The opening action captures an exact observed offer. It rechecks the
    session, generation, revision and active write authority when dispatched. *)
val show : Access.access -> Offer.t -> (unit -> unit Effect.t) option

val form : Access.access -> Form.t option
val edit : Access.access -> Form.t -> string -> unit Effect.t
val dismiss : Access.access -> Form.t -> unit Effect.t

(** Save only. A recoverable lost reply retains the original request token. *)
val save : Access.access -> Form.t -> text:string -> unit Effect.t

val check : Access.access -> Form.t -> unit Effect.t

(** An explicit new turn at the current edited canonical tail. *)
val continuation : Access.access -> (unit -> unit Effect.t) option
