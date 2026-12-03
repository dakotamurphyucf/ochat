(** Manual one-time startup of a host-declared authored worker in a fresh child.
    The selected source and returned receipts supply data, never authority. *)

val feature : string
val max_offers : int

module Parent : sig
  type t = private
    { session : Session_ref.t
    ; generation : int
    }
  [@@deriving equal]

  val create : session:Session_ref.t -> generation:int -> (t, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Offer : sig
  (** Exactly the public portion of an eligible capture. The hash binds the
      host's complete verified capture, including undisclosed authority facts. *)
  type t = private
    { parent : Parent.t
    ; parent_revision : Id.Prompt_revision.t
    ; worker : string
    ; capture_revision : Id.Prompt_revision.t
    ; capture_sha256 : string
    ; mode : Run.Mode.t
    }
  [@@deriving equal]

  val create
    :  parent:Parent.t
    -> parent_revision:Id.Prompt_revision.t
    -> worker:string
    -> capture_revision:Id.Prompt_revision.t
    -> capture_sha256:string
    -> mode:Run.Mode.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Intent : sig
  (** Selecting the offered authored startup carries no ordinary transcript
      message. The mode and exact capture are part of the keyed original. *)
  type t = private
    { offer : Offer.t
    ; key : Idempotency_key.t
    }
  [@@deriving equal]

  val create : offer:Offer.t -> key:Idempotency_key.t -> (t, Error.t) result
  val digest : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Start_request : sig
  type t = private
    { intent : Intent.t
    ; attachment_id : Id.Attachment.t
    }

  (** Physical writer custody is checked independently of the original intent. *)
  val create : intent:Intent.t -> attachment_id:Id.Attachment.t -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Read the original admission without sending another startup intent. *)
module Receipt_query : sig
  type t = private
    { parent : Parent.t
    ; key : Idempotency_key.t
    ; request_sha256 : string
    }
  [@@deriving equal]

  val of_intent : Intent.t -> t

  (** The internal child startup uses a separate deterministic key and digest. The
      expected live revision still gates admission but is not part of this digest. *)
  val child_run_key : t -> (Idempotency_key.t, Error.t) result

  val child_run_digest : t -> child:Session_ref.t -> string
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Receipt : sig
  type phase =
    | Reserved
    | Child_created
    | Run_admitted of
        { admission : Run_receipt.t
        ; terminal : Run_receipt.t option
        }
  [@@deriving equal]

  type t = private
    { original : Receipt_query.t
    ; child : Session_ref.t
    ; phase : phase
    }
  [@@deriving equal]

  (** The child is a different session on the same host. [Reserved] is durable
      identity reservation only. [Child_created] acknowledges the reciprocal
      durable association. An admitted Run may still be unfinished. *)
  val create
    :  original:Receipt_query.t
    -> child:Session_ref.t
    -> phase:phase
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Query : sig
  type t =
    | Offers of Parent.t
    | Receipt of Receipt_query.t

  val parent : t -> Parent.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Observation : sig
  (** No retained receipt does not prove that no effects occurred. *)
  type t =
    | Offers of Offer.t list
    | Receipt of Receipt.t option

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Outcome : sig
  (** [Rejected] is definitive before an admitted reservation. [Partial] has
      known durable progress and an exact reconciliation identity. [Uncertain]
      requires checking the original receipt. An [Admitted] receipt proves Run
      admission, not that work has completed. *)
  type t =
    | Admitted of Receipt.t
    | Partial of Receipt.t * Error.t
    | Rejected of Error.t
    | Uncertain of Error.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
