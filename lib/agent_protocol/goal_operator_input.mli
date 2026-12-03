(** Explicit operator input for the exact durable checkpoint of an existing
    Goal Run. Every type in this module is data. The host still owns current
    authorization, source validation, admission and execution. *)

val feature : string

module Selection : sig
  type t = private
    { session : Session_ref.t
    ; goal_id : Id.Goal.t
    ; run_id : Id.Run.t
    ; source : Run_source.t
    ; checkpoint : Id.Moderator_execution.t
    ; event_sequence : int64
    ; configuration_revision : int64
    ; catalog_revision : int64
    ; goal_revision : int64
    ; run_revision : int64
    }
  [@@deriving equal]

  val create
    :  session:Session_ref.t
    -> goal_id:Id.Goal.t
    -> run_id:Id.Run.t
    -> source:Run_source.t
    -> checkpoint:Id.Moderator_execution.t
    -> event_sequence:int64
    -> configuration_revision:int64
    -> catalog_revision:int64
    -> goal_revision:int64
    -> run_revision:int64
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Offer : sig
  type t =
    { selection : Selection.t
    ; reason : Goal_text.Reason.t
    }
  [@@deriving equal]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Intent : sig
  type t = private
    { selection : Selection.t
    ; key : Idempotency_key.t
    ; input : Goal_text.Operator_input.t
    }
  [@@deriving equal]

  val create
    :  selection:Selection.t
    -> key:Idempotency_key.t
    -> input:Goal_text.Operator_input.t
    -> (t, Error.t) result

  (** Stable across new writer attachments. Includes the unmodified input
      bytes and the exact offered selection. *)
  val digest : t -> string

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Factual receipt lookup carries the original digest, without transmitting the
    submitted text again. *)
module Receipt_query : sig
  type t = private
    { selection : Selection.t
    ; key : Idempotency_key.t
    ; request_sha256 : string
    }

  val of_intent : Intent.t -> t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Receipt : sig
  type t = private
    { selection : Selection.t
    ; principal_id : Id.Principal.t
    ; key : Idempotency_key.t
    ; request_sha256 : string
    ; history_id : History.Id.t
    ; operation_id : Id.Operation.t
    ; session_revision : int64
    }
  [@@deriving equal]

  val create
    :  intent:Intent.t
    -> principal_id:Id.Principal.t
    -> history_id:History.Id.t
    -> operation_id:Id.Operation.t
    -> session_revision:int64
    -> (t, Error.t) result

  val matches_query : t -> Receipt_query.t -> bool
  val matches_intent : t -> Intent.t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Query : sig
  type t =
    | Offer of Id.Goal.t
    | Receipt of Receipt_query.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Observation : sig
  type t =
    | Offer of Offer.t option
    | Receipt of Receipt.t option

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Outcome : sig
  (** [Admitted] acknowledges canonical input and its operation. It does not
      report a completed model turn. [Retained] describes historical admission.
      [Rejected] is a definite refusal before commit. [Uncertain] preserves the
      original intent for a read-only receipt check. *)
  type t =
    | Admitted of Receipt.t
    | Retained of Receipt.t
    | Rejected of Error.t
    | Uncertain of Error.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
