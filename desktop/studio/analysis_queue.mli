(** Debounced analysis admission on one owning Eio domain. The queue retains
    one latest unsent observation and at most two independently admitted
    requests. Supersession never cancels an admitted transport request. *)

type 'input t

(** [run] shares the supplied switch's lifetime. It only publishes the
    newest observation, and [perform] can test [current] before sending more
    work for an observation that became obsolete. A receiver that queues
    delivery rechecks the observation when applying it. *)
val run
  :  'input t
  -> sw:Eio.Switch.t
  -> perform:('input -> current:(unit -> bool) -> 'result)
  -> deliver:('input -> 'result -> unit)
  -> unit

val create : clock:_ Eio.Time.Mono.t -> 'input t

(** Replace the unsent observation or withdraw the current observation.
    Equivalent input does not restart its debounce. *)
val offer : 'input t -> 'input option -> equal:('input -> 'input -> bool) -> unit
