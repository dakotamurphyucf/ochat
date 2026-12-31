(** Versioned, checksummed binary framing for journals and snapshots. *)

type t

type decoded =
  | Complete of
      { frame : t
      ; next_offset : int
      }
  | Incomplete_tail of { offset : int }

type error = Ochat_durable_file.Error.frame_error =
  | Invalid_offset of int
  | Invalid_magic
  | Unsupported_version of int
  | Invalid_flags of int
  | Payload_too_large of int64
  | Checksum_mismatch
[@@deriving sexp]

val current_version : int
val header_length : int
val checksum_length : int

(** Length of the complete first frame from its fixed header, using the same
    magic/version/length validation as [decode]. A short header returns [None].
    Reject framed-length integer overflow before a reader allocates payload
    storage. This does not verify a payload or checksum; [decode] remains required. *)
val encoded_length_of_header
  :  max_payload_length:int
  -> string
  -> (int option, error) result

val flags : t -> int
val payload : t -> string
val checksum_raw : t -> string
val checksum_hex : t -> string

(** Authored complete frame bytes and their checksum, computed together once.
    Only [create] constructs this immutable pair. Stored bytes must still enter
    through [decode], which verifies their header and checksum. *)
module Encoded : sig
  type t

  val create : max_payload_length:int -> flags:int -> string -> (t, error) result
  val bytes : t -> string
  val checksum_hex : t -> string
end

(** [encode ~max_payload_length ~flags payload] returns one complete frame.
    Header integers use network byte order and the checksum is raw SHA-256. *)
val encode : max_payload_length:int -> flags:int -> string -> (string, error) result

(** [decode ~max_payload_length ~contents ~offset] decodes one frame. A short
    final header, payload, or checksum is reported as [Incomplete_tail]. *)
val decode
  :  max_payload_length:int
  -> contents:string
  -> offset:int
  -> (decoded, error) result
