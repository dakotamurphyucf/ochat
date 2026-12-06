open! Core

(** Compact display of authenticated REPL receipts. The UI can retain this value
    across placement and connection changes. Only current-epoch actions address
    the host; presentation truncation does not change their wire identities. *)
module Wire = Agent_protocol.Developer_repl_wire

module Task : sig
  type t

  val reference : t -> string
  val label : t -> string
  val equal : t -> t -> bool
end

module Output : sig
  type t =
    | Value of
        { typ : string option
        ; value : string option
        ; annotations : string
        }
    | Message of string

  val text : t -> string
end

module Entry : sig
  type outcome =
    | Awaiting_more
    | Finished
    | Rejected
    | Stopped

  type t

  val key : t -> Agent_protocol.Idempotency_key.t
  val epoch : t -> Wire.Wire_id.Epoch.t
  val outcome : t -> outcome
  val source : t -> string
  val output : t -> Output.t list
  val tasks : t -> Task.t list
  val can_inspect_expression : t -> bool
end

type t

val empty : t
val entries : t -> Entry.t list
val discarded : t -> int
val has_entry : t -> Entry.t -> bool
val has_task : t -> Task.t -> bool

(** Clip one displayed string at a UTF-8 boundary and indicate omitted bytes. *)
val preview : ?max_bytes:int -> string -> string

(** Keep at most 24 rows. Payload data is projected once; retained bytes do not
    grow with statement count, host budgets, or placement changes. *)
val append
  :  t
  -> key:Agent_protocol.Idempotency_key.t
  -> source:string
  -> Wire.Submission.t
  -> t
