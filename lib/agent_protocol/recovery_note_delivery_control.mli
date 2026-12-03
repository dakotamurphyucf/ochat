(** Explicit private delivery of an exact recovery-note grant. Observe the
    selected recipient before confirmation. Neither a route nor a receipt
    grants access to note bytes. *)
open! Core

val feature : string
val max_envelope_bytes : int
val max_received : int
val max_issued : int

module Share = Recovery_note_share_control

module Recipient : sig
  type t [@@deriving equal]

  val create
    :  session:Session_ref.t
    -> nonce:Id.Session_incarnation.t
    -> generation:int
    -> (t, Protocol_error.t) result

  val session : t -> Session_ref.t
  val generation : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Status : sig
  type t =
    | Shared
    | Expired
    | Revoked
    | Unavailable
  [@@deriving equal]
end

module Issued : sig
  type t =
    { reference : Share.Reference.t
    ; recipient : Session_ref.t
    ; selection : Share.Selection.t
    ; expires_at : Timestamp.t
    ; status : Status.t
    }
  [@@deriving equal]
end

module Received : sig
  type t =
    { reference : Share.Reference.t
    ; expires_at : Timestamp.t
    }

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Request : sig
  type create =
    { source : Share.Source.t
    ; recipient : Recipient.t
    ; expected : Share.Basis.t
    ; selection : Share.Selection.t
    ; expires_at : Timestamp.t
    ; key : Idempotency_key.t
    }

  type t =
    | Observe_recipient of
        { source : Share.Source.t
        ; recipient : Session_lifecycle.Expected.t
        }
    | Share_and_deliver of create
    | List_issued of Share.Source.t
    | List_received of Share.Source.t

  (** The request's own selected session and current attachment, including for
      the recipient-side list. This is separate from the target of a share. *)
  val selected : t -> Share.Source.t

  val methods : string list
  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_params : method_:string -> Jsonaf.t -> (t, Protocol_error.t) result
end

module Response : sig
  type t =
    | Observed_recipient of Recipient.t
    | Delivered of Share.Receipt.t
    | Issued of Issued.t list
    | Received of Received.t list

  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_json : method_:string -> Jsonaf.t -> (t, Protocol_error.t) result
  val validate : t -> request:Request.t -> (unit, Protocol_error.t) result
end
