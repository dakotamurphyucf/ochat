(** Portable, bounded lexical preview for Studio's bundled TextMate languages.
    The source is the original editor snapshot. Treat the result as a display hint. *)

module Kind : sig
  type t =
    | Python
    | Ocaml
    | Javascript
    | Jsx
    | Typescript
    | Tsx
    | Rust
  [@@deriving compare, equal, sexp_of]
end

module Ink : sig
  type t =
    | Keyword
    | String_literal
    | Number_literal
    | Constant
    | Type_name
    | Function_name
    | Comment
    | Operator
    | Tag
    | Attribute
  [@@deriving compare, equal, sexp_of]
end

module Span : sig
  type t =
    { byte_start : int
    ; byte_end : int
    ; ink : Ink.t
    }
  [@@deriving compare, equal, sexp_of]
end

module Cache : sig
  type t

  (** Create an empty cache. Confine it to one serialized highlighting worker. Loading
      the first document of a kind compiles just that kind's bundled grammar. *)
  val create : unit -> t
end

type outcome =
  | Complete of Span.t list
  | Prefix of
      { scanned_bytes : int
      ; spans : Span.t list
      }
  | Unavailable
  | Cancelled
[@@deriving sexp_of]

(** Range endpoints are strictly increasing, half-open byte offsets into [contents].
    Colors never bisect a UTF-8 scalar or CRLF. Lines have byte and delimiter limits. A partial result keeps fully
    scanned leading lines and leaves the suffix plain. Run on a background worker. Cancellation,
    budgets and elapsed time are checked between lines, including after cold loading.
    The native regex call for an individual bounded line is synchronous. *)
val highlight
  :  Cache.t
  -> Kind.t
  -> contents:string
  -> should_stop:(unit -> bool)
  -> outcome

(** Shared registration for the original terminal frontend. *)
module Registry = Registry

module Grammars = Grammars
