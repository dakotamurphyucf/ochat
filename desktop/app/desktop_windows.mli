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

val confirming_quit : t -> bool

val request_quit
  :  t
  -> needs_confirmation:bool
  -> reveal:(unit -> bool Bonsai.Effect.t)
  -> changed:(unit -> unit)
  -> Gpuio.Window.Close_decision.t Bonsai.Effect.t

val keep_open : t -> unit Bonsai.Effect.t
val confirm_quit : t -> unit Bonsai.Effect.t

val close_window
  :  t
  -> Gpuio.Window.Close_reason.t
  -> Gpuio.Window.Close_decision.t Bonsai.Effect.t
