(** Shared serialization accounting and tail admission for subscribed history.
    The budget applies independently to canonical history, effective history
    and deferred entries. A clipped tail preserves contiguous order. *)

val entry_bytes : Public_history.t -> int

val admit_entry
  :  History_budget.t
  -> Public_history.t
  -> (Public_history.t * int, Error.t) result

(** Select a contiguous newest suffix. The input is newest first, the result
    oldest first. The boolean reports whether an older entry was omitted. *)
val take_tail
  :  History_budget.t
  -> 'a list
  -> project:('a -> (Public_history.t, Error.t) result)
  -> (Public_history.t list * bool, Error.t) result

val append
  :  History_budget.t
  -> Public_history.Window.t
  -> Public_history.t list
  -> discard_previous:bool
  -> (Public_history.Window.t, Error.t) result

val validate_entries : History_budget.t -> Public_history.t list -> (unit, Error.t) result
val validate_snapshot : History_budget.t -> Public_snapshot.t -> (unit, Error.t) result

val advance_deferred
  :  History_budget.t
  -> Public_history.t list
  -> Public_durable_event.t
  -> (Public_history.t list, Error.t) result
