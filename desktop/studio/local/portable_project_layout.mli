open Core
module Path = Source.Portable_path
module Id = Chatml_source.Id

type error =
  | Unrepresentable
  | Inconsistent_inventory
  | Limit_exceeded

type t

(** Follow checked owner-local dependency associations using the exact captured
    declaration bytes. The callback only receives declaration IDs from the
    checked inventory. Match aliases by directory and exact source version.
    The layout never opens a local file. *)
val create
  :  Chatml_project.Lock.t
  -> declaration:(Id.t -> (Chatml_source.t, 'error) Result.t)
  -> (t, [ `Layout of error | `Read of 'error ]) Result.t

val member_path : t -> Id.t -> Path.t option

(** One exact source per destination member. Logical aliases remain addressable
    by [member_path] and remain distinct in the admitted source inventory. *)
val files : t -> (Path.t * Chatml_project.Lock.Source_entry.t) list

val generated_lock_id : Id.t
