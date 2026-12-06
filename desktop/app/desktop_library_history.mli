open! Core
open Ochat_desktop_ui

(** Snapshots belong to exactly one window's shell history. Dropped Back/Forward
    entries and a closed window release their saved view. *)
type 'a t

type 'a transition =
  | Open
  | Restore of 'a option
  | Change_scope of (unit -> unit)

val create : unit -> 'a t
val clear : 'a t -> unit
val current : 'a t -> Workbench.Visit.Id.t option
val is_current : 'a t -> Workbench.Visit.Id.t -> bool

(** Capture the departing Library before its authority or pages are retired. *)
val visit : 'a t -> Workbench.Visit.t -> capture:(unit -> 'a option) -> 'a transition

(** Pair an authorized UI scope change with a new shell entry for that exact
    current Library. A different navigation discards the pending change. *)
val change_scope : 'a t -> enter:(unit -> Workbench.action) -> (unit -> unit) -> unit
