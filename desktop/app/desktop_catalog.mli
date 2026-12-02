open! Core
open Ochat_desktop_ui

type t

val create : unit -> t
val clear : t -> unit

val refresh
  :  t
  -> scope:Gpuio_eio.Scope.t
  -> Local_host.t
  -> is_current:(unit -> bool)
  -> changed:(unit -> unit)
  -> unit

val view
  :  t
  -> connected:bool
  -> opening:bool
  -> describe_error:(Agent_protocol.Error.t -> string)
  -> open_session:(Agent_protocol.Session_ref.t -> Workbench.action)
  -> Session_library.catalog
