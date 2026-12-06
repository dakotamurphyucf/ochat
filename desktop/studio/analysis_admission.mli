(** Admission for Studio's short-lived authoring transactions on the owning
    Eio domain. The server identity coordinates access only. Each call still
    opens and verifies its own authority and source. No result is shared. *)

type kind =
  | Interactive
  | Diagnostics

type t

val create : unit -> t

(** Wait for a turn on [host], then run [f] through transport cleanup. A
    diagnostic can yield once to an interactive waiter at its existing
    [current] checkpoints and is then eligible to reacquire if still current.
    After three interactive turns a waiting diagnostic goes first. Within
    a kind admission is FIFO. Other hosts have independent turns. [current]
    is a nonyielding observation of the caller’s authority and placement. *)
val with_turn
  :  t
  -> host:Agent_protocol.Id.Server.t
  -> kind:kind
  -> current:(unit -> bool)
  -> f:(current:(unit -> bool) -> ('a, Agent_protocol.Error.t) result)
  -> ('a, Agent_protocol.Error.t) result

(** Wake waiters when the retained Studio observation changes. Waiting fibers
    also leave immediately when canceled by their owning scope. *)
val wake_waiters : t -> unit
