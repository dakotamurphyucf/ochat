(** A desktop process may use named approvals while its watcher is registered.
    Failed registration or exit fences that capability before notifying views. *)
type t

val create : unit -> t
val available : t -> bool

(** Register once with the app's scope. [register] must not suspend. Call
    [on_exit] both before a worker returns and when its scheduler reports a
    failure before it starts. The failure callback runs once after fencing.
    Unexpected registration exceptions propagate with their backtraces. *)
val start
  :  t
  -> register:(on_exit:(unit -> unit) -> (unit, 'error) result)
  -> on_failure:(unit -> unit)
  -> unit
