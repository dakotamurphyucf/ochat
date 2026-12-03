open! Core
module P = Agent_protocol

(** A captured occurrence in a verified canonical window. The retained session
    binding remains responsible for authorization and host admission. *)
type t

val for_window
  :  P.Public.History.Window.t
  -> session_id:P.Id.Session.t
  -> generation:int
  -> revision:int64
  -> t list

val id : t -> P.History.Id.t
val session_id : t -> P.Id.Session.t
val generation : t -> int
val revision : t -> int64
val content_revision : t -> P.History.Content_revision.t
val intent : t -> P.History_edit.t
val original : t -> string

(** Counts canonical entries, including tool entries, only if the tail is known. *)
val later_entries : t -> int option

val edit : t -> text:string -> (P.History_edit.t, P.Error.t) result
