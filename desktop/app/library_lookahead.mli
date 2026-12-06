(** A bounded page fingerprint for an aggregate lane. It retains the producer
    request and a digest of typed locators, without retaining the results. *)

open! Core

type 'request t
type 'request position

val loaded : 'request -> 'a list -> locator:('a -> Sexp.t) -> 'request t
val position : 'request t -> remaining:int -> 'request position
val request : 'request position -> 'request

(** Restore only the original unconsumed suffix of a freshly authorized page. *)
val resume
  :  'request position
  -> 'a list
  -> locator:('a -> Sexp.t)
  -> ('a list, Agent_protocol.Error.t) result
