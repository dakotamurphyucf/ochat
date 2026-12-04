(** A retained original Start managed run. The request stays with its session
    controller. Hosts receives only the safe request key after a fresh check of
    the same runtime, account and session incarnation. *)
open! Core

module P = Agent_protocol

type t

val pending
  :  Desktop_session.t
  -> reference:P.Session_ref.t
  -> on_admission:(P.Run_receipt.t -> unit)
  -> t list

val equal : t -> t -> bool
val key : t -> P.Idempotency_key.t
val session : t -> Desktop_session.t
val reference : t -> P.Session_ref.t

(** A local lifetime check, including access fences; [verify] also checks the
    live host before discovery or receipt disclosure. *)
val current : t -> bool

val verify : t -> Library_service.Scope.t -> (unit, P.Error.t) result

type outcome =
  | Missing
  | Pending
  | Unavailable
  | Failed of P.Error.t
  | Committed of P.Run_receipt.t * P.Run.Lifecycle.t option

(** Read the controller's retained request once. Concurrent checks of the same
    request share the controller's read. Only a validated admission advances
    local work custody. A committed admission carries an optional, independently
    observed execution state. *)
val check : t -> Library_service.Scope.t -> (outcome, P.Error.t) result
