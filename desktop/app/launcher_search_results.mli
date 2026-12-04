(** Bounded suggestions from a single authorized Library catalog. A row keeps
    its original host, session and, for a conversation match, its exact passage. *)
open! Core

module P = Agent_protocol
module Service = Library_service

type item

val reference : item -> P.Session_ref.t
val generation : item -> int
val title : item -> string
val excerpt : item -> string option

(** The current catalog's authorized workspace display name. The embedded
    alias applies only to the reserved definition on the embedded runtime. *)
val workspace_name : item -> embedded:string option -> string option

(** Current transcript authority gates activation. A catalog match can remain
    visible as metadata when this account cannot open its conversation. *)
val can_open : item -> bool

(** Identity-only fingerprint input for an in-memory Library checkpoint. *)
val locator : item -> Sexp.t

type cursor
type position

(** Paired opaque catalog and passage cursors, detached from any actual connection. *)
val position : cursor -> position

val resume
  :  Service.Scope.t
  -> P.Session.List_request.t
  -> term:P.Search_term.t
  -> position
  -> (cursor, P.Error.t) result

type t = private
  { items : item list
  ; more : bool
  ; next : cursor option
  }

(** Read one page of session metadata and, when transcript access is admitted,
    one bounded page of canonical message hits under the same catalog filters.
    [more] includes unscanned eligible pages and does not describe a total. *)
val read
  :  Service.Scope.t
  -> P.Session.List_request.t
  -> term:P.Search_term.t
  -> (t, P.Error.t) result

val start
  :  Service.Scope.t
  -> P.Session.List_request.t
  -> term:P.Search_term.t
  -> (cursor, P.Error.t) result

(** Resume independently positioned name and passage pages on their original
    catalog. The page exposes each matching session at most once. *)
val page : cursor -> (t, P.Error.t) result

(** Reauthorize the original row before navigation. A changed passage never
    falls back to the current version of the message or a different session. *)
val admit
  :  item
  -> still_current:(unit -> bool)
  -> ( Service.Selection.admission * P.History.Window_request.anchor option
       , P.Error.t )
       result
