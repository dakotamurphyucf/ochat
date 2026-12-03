(** Selected-session reads of the current owned note catalog. Only an explicit
    read returns text. A reference to a different session is never followed. *)
module Share = Recovery_note_share_control

val feature : string
val max_notes : int
val max_note_bytes : int
val max_envelope_bytes : int

(** Shared with durable note admission. Preserves UTF-8 bytes and line endings. *)
val validate_text : string -> (unit, Protocol_error.t) result

module Request : sig
  type t =
    | List of Share.Source.t
    | Read of Share.Source.t * Share.Selection.t

  val source : t -> Share.Source.t
  val methods : string list
  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_params : method_:string -> Jsonaf.t -> (t, Protocol_error.t) result
end

module Metadata : sig
  type t = private
    { selection : Share.Selection.t
    ; path : Share.Path.t
    ; byte_length : int
    }

  val create
    :  Share.Selection.t
    -> path:Share.Path.t
    -> byte_length:int
    -> (t, Protocol_error.t) result
end

module Response : sig
  type t = private
    | Listed of
        { catalog_revision : int64
        ; notes : Metadata.t list
        }
    | Contents of
        { selection : Share.Selection.t
        ; text : string
        }

  (** Metadata is unique by ID and in strictly ascending path order. *)
  val listed : catalog_revision:int64 -> Metadata.t list -> (t, Protocol_error.t) result

  val contents : Share.Selection.t -> string -> (t, Protocol_error.t) result
  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_json : method_:string -> Jsonaf.t -> (t, Protocol_error.t) result
  val validate : t -> request:Request.t -> (unit, Protocol_error.t) result
end
