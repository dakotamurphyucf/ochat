open! Core

(** Private, bounded checkpoints on the Mac running Desktop. No runtime calls.
    The caller owns current authorization and native editor admission. Contents
    must be encoded and validated by the Conversation or Studio owner. *)
module Key : sig
  type t [@@deriving equal]

  (** Supply a canonical, unambiguous encoding of the destination already
      admitted by its owner. Display names and working paths alone are
      insufficient. The two constructors have separate key spaces. *)
  val conversation : identity:string -> t

  val studio : identity:string -> t
end

type t
type review
type revision [@@deriving equal]

type error =
  | Unavailable
  | Busy
  | Corrupt
  | Limit
  | Changed
  | Durability_unknown
[@@deriving equal, sexp_of]

type change =
  | Keep of
      { key : Key.t
      ; previous : revision option
      ; contents : string
      }
  | Discard of
      { key : Key.t
      ; previous : revision option
      }

(** Construction performs no IO. Only an explicitly supplied absolute local
    Home is admitted. The store supports at most 32 live records, with one
    private-storage block (1 MiB) per encoded record. *)
val create : env:Eio_unix.Stdenv.base -> home:string option -> t

(** Capture before collecting a Quit sheet's draft choices. A review expires on
    each committed mutation, including discard of an already absent record. *)
val review : t -> (review, error) result

(** Observe only a revision. Reading contents separately requires the exact key
    and current revision. Revalidate live admission before displaying a reply. *)
val observe : t -> Key.t -> (revision option, error) result

val read : t -> Key.t -> revision -> (string, error) result

(** Check every expected revision under one exclusive lease. Publish all changes
    through one durable reference. Discard of an absent record is idempotent.
    [still_current] is checked before publication and acknowledgement. On any
    error keep the live editor available. After cancellation or an uncertain
    result reobserve exact revisions before retrying.
    A Keep or mixed batch requires a current review. A per-record retirement
    may supply only its exact expected revision. *)
val apply
  :  ?review:review
  -> t
  -> change list
  -> still_current:(unit -> bool)
  -> (unit, error) result

module For_testing : sig
  exception Staging_interrupted

  (** Exercise the real batch transaction with a single injected native
      publication fault at its commit point. *)
  val apply_with_publication_fault
    :  review:review
    -> t
    -> change list
    -> still_current:(unit -> bool)
    -> fault:Private_storage.Directory.For_testing.fault
    -> (unit, error) result

  (** Leave the real reserved staging file and raise [Staging_interrupted]
      immediately before publishing the first body or the batch reference. *)
  val apply_with_abandoned_staging
    :  review:review
    -> t
    -> change list
    -> target:[ `Body | `Head ]
    -> (unit, error) result
end
