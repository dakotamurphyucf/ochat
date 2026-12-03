open! Core
module P = Agent_protocol
module Controller = Desktop_session.Controller

(** App-owned identity of an attempted message. A prepared key can correlate a
    later adopted receipt, including after a lost reply or view retirement. *)
module Attempt : sig
  type t

  val create : Desktop_drafts.Entry.t -> text:string -> t
  val draft : t -> Desktop_drafts.Entry.t
  val edit : t -> Desktop_drafts.Entry.edit
  val text : t -> string
  val prepared : t -> P.Idempotency_key.t -> unit
  val key : t -> P.Idempotency_key.t option
  val mark_sent : t -> unit
  val sent : t -> bool
  val matches : t -> Controller.Pending.t -> bool
end

type observation =
  | Unknown
  | Processing
  | Missing
  | Unavailable

type settlement =
  | Accepted of P.History.Id.t
  | Rejected of string

type original
type t

val create : unit -> t
val retain : t -> Attempt.t -> unit
val originals : t -> original list
val attempt : original -> Attempt.t
val observation : original -> observation
val is_aside : original -> bool
val find : t -> Controller.Pending.t -> original option
val observe : original -> observation -> unit

(** Only the exact still-unsettled request which most recently had a missing
    or unavailable receipt can be set aside. The caller supplies authority
    and its current, explicitly reviewed canonical history page. *)
val set_aside : t -> original -> bool

(** All outstanding send tokens must correspond to explicitly set-aside
    originals and conversely. Unknown or retired correlations block a new send. *)
val reviewed : t -> Controller.Pending.t list -> Controller.Pending.t list option

val retire : t -> original -> unit
