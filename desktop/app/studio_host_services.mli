(** Testing and REPL admitted on one exact physical Studio connection. The saved
    and publication role owners each hold a separate binding and retire it
    before reusing either service on a replacement connection. *)

module Connection = Agent_client.Connection
module Testing = Studio_testing.Testing_service
module Repl = Studio_repl.Repl_service

type t

(** Admit independently and claim one lease when either service is available.
    The scope joins observation and releases the lease before returning.
    A previous binding may retain exact receipt custody after retirement.
    The caller still owns and closes the underlying connection. *)
val with_connection
  :  ?previous:t
  -> Connection.t
  -> f:(t -> ('a, Agent_protocol.Error.t) result)
  -> ('a, Agent_protocol.Error.t) result

val connection : t -> Connection.t
val authoring : t -> Agent_client.Authoring.t
val is_current : t -> bool
val testing : t -> Testing.t option
val repl : t -> Repl.t option
val can_prepare : t -> bool
val can_retry_testing : t -> bool
val can_retry_repl : t -> bool
val can_retry_admission : t -> bool

(** Revalidate missing retained services independently on this exact live
    connection without disrupting the installed service or replaying a request. *)
val retry_admission : t -> (unit, Agent_protocol.Error.t) result

val perform_repl
  :  t
  -> service:Repl.t
  -> current:(unit -> bool)
  -> admit:(unit -> bool)
  -> verify:(unit -> (unit, Agent_protocol.Error.t) result)
  -> Repl.Action.t
  -> (Repl.acknowledgement, Agent_protocol.Error.t) result

val owns_repl : t -> bool
val testing_blocks_replacement : t -> bool
val retire : t -> unit
val await_retired : t -> unit

val prepare_saved
  :  t
  -> root:Agent_protocol.Authoring.Source_read.Root.t
  -> Studio_saved_project.Saved.t
  -> (Studio_testing.Run_capture.t, Agent_protocol.Error.t) result

val retire_saved : t -> Studio_testing.Run_capture.t -> unit

val observe
  :  t
  -> clock:_ Eio.Time.clock
  -> changed:(unit -> unit)
  -> (unit, Agent_protocol.Error.t) result
