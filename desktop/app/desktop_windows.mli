open! Core
module App = Gpuio_eio.App

type t

val create : unit -> t
val current : t -> App.Window.t option
val is_current : t -> App.Window.t -> bool
val bind : t -> App.Window.t -> on_close:(unit -> unit) -> unit
val retire_observer : t -> unit

val observe
  :  t
  -> window:App.Window.t
  -> session:Desktop_session.t
  -> is_current:(unit -> bool)
  -> changed:(unit -> unit)
  -> failed:(Agent_protocol.Error.t -> unit)
  -> unit

type review

(** A refreshed review starts a new modal focus scope. *)
val review_key : review -> Gpuio.Key.t

type review_status =
  | Ready of string option
  | Working

val review : t -> (review * Desktop_quit.review * review_status) option

(** Claim the single app Quit decision before any effect is dispatched.
    [finish] flushes ordinary route metadata and rechecks when there is
    initially nothing to review. Capture [review] only after revealing the
    window, so remounts do not predate the reviewed scope. *)
val request_quit
  :  t
  -> prepare:(unit -> bool Bonsai.Effect.t)
  -> reveal:(unit -> bool Bonsai.Effect.t)
  -> review:(unit -> Desktop_quit.review Bonsai.Effect.t)
  -> finish:(unit -> bool Bonsai.Effect.t)
  -> changed:(unit -> unit)
  -> Gpuio.Window.Close_decision.t Bonsai.Effect.t

val keep_open : t -> review -> unit Bonsai.Effect.t

(** Dispatch [commit] at most once for the current window review. The reviewed
    window and admission guard must still be current at Allow. Refresh creates
    a new review after a failure. Old actions cannot use the new review. *)
val confirm_quit
  :  t
  -> review
  -> commit:
       (still_current:(unit -> bool) -> (unit -> bool, string) result Bonsai.Effect.t)
  -> refresh:(unit -> Desktop_quit.review Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

val close_window
  :  t
  -> Gpuio.Window.Close_reason.t
  -> Gpuio.Window.Close_decision.t Bonsai.Effect.t
