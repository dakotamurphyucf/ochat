open! Core
module P = Agent_protocol
module Authority = Library_service.Scope

type t

val create
  :  scope:Gpuio_eio.Scope.t
  -> clock:Eio_unix.Stdenv.base
  -> local:(unit -> Local_host.t option)
  -> borrowed:Borrowed_conversations.t
  -> pool:Desktop_conversation.owned Desktop_session_pool.t
  -> drafts:Desktop_drafts.t
  -> before_renew:(Desktop_conversation.owned -> unit)
  -> changed:(unit -> unit)
  -> t

(** Look up the exact authority without establishing a connection or an
    attachment. The form verifies current authority before using the result. *)
val find : t -> Authority.identity -> P.Session_ref.t -> Desktop_session.t option

(** Release the exact local placement after the host confirms permanent removal.
    Pass the original verified owner if dispatch used a live attachment. *)
val remove_committed
  :  t
  -> Authority.identity
  -> P.Session_lifecycle.Expected.t
  -> writer:Desktop_session.t option
  -> unit

(** Retain the original admitted controller under the exact authority. This is
    an explicit effect and can never navigate. Existing work and receipts
    prohibit eviction or replacement. *)
val attach
  :  t
  -> Authority.t
  -> P.Session_catalog.t
  -> still_selected:(unit -> bool)
  -> (Desktop_session.t, P.Error.t) Result.t
