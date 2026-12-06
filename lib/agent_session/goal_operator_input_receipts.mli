(** The actor's bounded, immutable ledger of acknowledged Goal input, stored in
    the same Run index as the consumed checkpoint and its new owned operation. *)
type t

val empty : t
val equal : t -> t -> bool
val entries : t -> Agent_protocol.Goal_operator_input.Receipt.t list

val find
  :  t
  -> principal_id:Agent_protocol.Id.Principal.t
  -> query:Agent_protocol.Goal_operator_input.Receipt_query.t
  -> (Agent_protocol.Goal_operator_input.Receipt.t option, Agent_protocol.Error.t) result

val add
  :  t
  -> Agent_protocol.Goal_operator_input.Receipt.t
  -> (t, Agent_protocol.Error.t) result

val validate_transition
  :  previous:t
  -> t
  -> validate_new:
       (Agent_protocol.Goal_operator_input.Receipt.t
        -> (unit, Agent_protocol.Error.t) result)
  -> (unit, Agent_protocol.Error.t) result

val fields : t -> (string * Jsonaf.t) list
val of_field : Jsonaf.t option -> (t, Agent_protocol.Error.t) result
val shape : Document_schema.Shape.t
