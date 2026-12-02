(** Presentation-neutral canonical and moderated transcript projections.
    Entry equality preserves exact JSON payload structure and object field order. *)

type delivery_id = Id.Delivery.t [@@deriving equal, sexp]
type attachment_id = Id.Attachment.t [@@deriving sexp]

module Id : sig
  type t = History_entry.Id.t [@@deriving compare, equal, hash, sexp]

  val of_string : string -> (t, Error.t) result
  val to_string : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Content_revision : sig
  type t [@@deriving compare, equal, sexp]

  val zero : t
  val of_int64 : int64 -> (t, Error.t) result
  val to_int64 : t -> int64
  val succ : t -> (t, Error.t) result

  (** Canonical decimal strings avoid precision loss in public and stored data. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Error.t) result
end

type role =
  | System
  | User
  | Assistant
  | Tool
[@@deriving compare, equal, sexp]

type kind =
  | Message
  | Reasoning
  | Tool_call
  | Tool_output
  | Other
[@@deriving compare, equal, sexp]

(** Classification of the existing neutral semantic payload. No provider DTO
    lowering or execution occurs. Developer messages project as System while
    retaining their actual neutral role in the payload. *)
val classification : History_entry.Payload.Semantic.t -> role * kind

type provenance =
  | Canonical
  | Moderator_inserted
  | Moderator_replaced of Id.t
  | Runtime_notification of delivery_id
  | Runtime_authoring of Authoring_guidance.t
[@@deriving equal, sexp]

val provenance_to_json : provenance -> Jsonaf.t
val provenance_of_json : Jsonaf.t -> (provenance, Error.t) result

type entry =
  { id : Id.t
  ; content_revision : Content_revision.t
  ; role : role
  ; kind : kind
  ; payload : Jsonaf.t
  ; provenance : provenance
  ; redacted : bool
  }
[@@deriving equal, sexp]

val entry_to_json : entry -> Jsonaf.t

(** Validate host provenance metadata. This does not decode a provider item or
    claim the original guidance payload is still present; use the presence hook
    after applying effective-history edits to determine that. *)
val validate_entry : entry -> (unit, Error.t) result

val entry_of_json : Jsonaf.t -> (entry, Error.t) result

module Window_request : sig
  type anchor =
    { id : History_entry.Id.t
    ; content_revision : Content_revision.t
    ; generation : int
    }
  [@@deriving sexp]

  type subscribed_position =
    | Latest
    | At of anchor
    | Older of anchor
    | Continue of Page.Cursor.t
  [@@deriving sexp]

  type subscribed =
    { attachment_id : attachment_id
    ; budget : History_budget.t
    ; position : subscribed_position
    }
  [@@deriving sexp]

  type position =
    | Tail of int
    | After of History_entry.Id.t
    | Before of History_entry.Id.t
    | Cursor of Page.Cursor.t
    | Subscribed of subscribed
  [@@deriving sexp]

  type t =
    { position : position
    ; limit : int
    ; effective : bool
    }
  [@@deriving sexp]

  (** A separately read canonical page. It never changes the live subscription.
      An exact saved [At] anchor must still have the same generation and content
      revision. [Older] ends immediately before that verified anchor. *)
  val subscribed
    :  attachment_id:attachment_id
    -> budget:History_budget.t
    -> position:subscribed_position
    -> t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Window : sig
  type t =
    { entries : entry list
    ; previous_cursor : Page.Cursor.t option
    ; next_cursor : Page.Cursor.t option
    ; reached_start : bool
    ; reached_end : bool
    ; structurally_complete : bool
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
