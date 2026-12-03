(** Read one intentionally chosen private share of the attached recipient. A
    reference routes a lookup and does not convey authority or grant access. *)
module Share = Recovery_note_share_control

val feature : string
val method_name : string
val max_request_bytes : int
val max_reply_bytes : int
val unavailable : unit -> Protocol_error.t

module Request : sig
  type t =
    { recipient : Share.Source.t
    ; reference : Share.Reference.t
    }

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Reply : sig
  type t = private
    { request : Request.t
    ; text : string
    }

  (** Bounded, valid UTF-8 with no NUL. Every byte of the selected note is
      returned, including line endings and any combining characters. *)
  val create : Request.t -> string -> (t, Protocol_error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result

  (** Bind the result to exactly the recipient incarnation, attachment and
      reference originally admitted by the selected client. *)
  val validate : t -> request:Request.t -> (unit, Protocol_error.t) result
end
