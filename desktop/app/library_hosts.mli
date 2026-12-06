open! Core
open Ochat_desktop_ui
module Profile = Ochat_desktop_hosts.Runtime_profile

type t

type selection =
  | This_mac
  | Named of Profile.t

val display_name : selection -> string
val create : ?home:string option -> env:Eio_unix.Stdenv.base -> unit -> t
val profiles : t -> Profile.t list
val selection : t -> selection

(** An untouched first launch shows the workspace overview. A host chosen by the
    operator opens that runtime’s catalog across its workspaces. *)
val has_explicit_selection : t -> bool

val use : t -> selection -> unit
val use_overview : t -> unit
val selected_approval : t -> Profile.t -> bool
val retire : t -> Profile.t -> replacement:Profile.t option -> unit
val needs_reselection : t -> bool

val refresh
  :  t
  -> scope:Gpuio_eio.Scope.t
  -> current:(unit -> bool)
  -> changed:(unit -> unit)
  -> retired:(unit -> unit)
  -> unavailable:(Agent_protocol.Error.t -> unit)
  -> unit

val authority : t -> Profile.t -> current:(unit -> bool) -> Library_service.Scope.t

val selector
  :  t
  -> appearance:Ochat_desktop_ui.Library_appearance.t
  -> all_hosts:(unit -> Workbench.action) option
  -> showing_all:bool
  -> select:(selection -> Workbench.action)
  -> Workbench.action Gpuio.View.t
