open! Core
module P = Agent_protocol

(** One bounded page and its scoped cursor trail. A new value is used for each
    exact host authority and filter combination. Read tickets are one-shot. *)
type 'a t

(** The last completed page's cursor and bounded cursor trail. It carries no
    rows or in-flight request and is meaningful only under the same query. *)
type position

type request

type direction =
  | First
  | Refresh
  | Previous
  | Next

type 'a state =
  | Unloaded
  | Loading of 'a P.Page.t option
  | Ready of 'a P.Page.t
  | Failed of
      { error : P.Error.t
      ; last_authorized : 'a P.Page.t option
      }

val create : ?position:position -> unit -> 'a t
val position : 'a t -> position
val state : 'a t -> 'a state
val number : 'a t -> int
val can_previous : 'a t -> bool
val can_restart : 'a t -> bool
val can_next : 'a t -> bool

(** Start one named page request. [First] reinstates the original scope, with
    no cursor. A failed or retired request never advances the cursor trail. *)
val open_page : 'a t -> direction -> request option

val cursor : request -> P.Page.Cursor.t option

(** Permission failures erase the prior projection; ordinary load failures
    carry the prior authorized page, if any. Returns whether this exact request
    supplied the new page state. *)
val finish : 'a t -> request -> ('a P.Page.t, P.Error.t) Result.t -> bool

(** Retire the outstanding delivery while retaining the last completed page. *)
val retire : 'a t -> unit

(** Remove a host-confirmed item from the current projection, including a
    failed refresh's prior page. Older in-flight reads can no longer publish. *)
val remove_committed : 'a t -> matches:('a -> bool) -> unit

(** Deny the current view immediately and retire all in-flight reads. *)
val fence : 'a t -> P.Error.t -> unit
