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

type cursor

type t = private
  { items : item list
  ; more : bool
  ; next : cursor option
  }

(** Read one page of session metadata and one bounded page of canonical message
    hits using the same catalog filters. [more] includes unscanned pages; it
    never implies a total count. *)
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
