(** Durable list of named, paired desktop profiles. Files are coordination
    metadata. Credential bytes remain owned by the existing transport. *)

type t

(** Use the native app's trusted home anchor. A missing or nonabsolute home
    makes saved profiles unavailable independently of the local runtime. *)
val create : home:string option -> (t, Agent_protocol.Error.t) result

val load
  :  t
  -> env:Eio_unix.Stdenv.base
  -> (Runtime_profile.t list, Agent_protocol.Error.t) result

(** Read the durable profiles under a short, nonblocking shared lease and apply
    the model update before releasing it. The callback must not suspend. Call
    from an Eio task so filesystem I/O does not block a view turn. *)
val with_snapshot
  :  t
  -> env:Eio_unix.Stdenv.base
  -> (Runtime_profile.t list -> 'a)
  -> ('a, Agent_protocol.Error.t) result

type update =
  | Pair of
      { previous : Runtime_profile.t option
      ; paired : Runtime_profile.proposal
      }
  | Forget of Runtime_profile.t

(** Check this exact approval using a bounded, non-network store read. The
    shared lease is released before return. This is the admission point for a
    consumer that can subsequently suspend or dispatch a competing command. *)
val check_current
  :  t
  -> env:Eio_unix.Stdenv.base
  -> Runtime_profile.t
  -> (unit, Agent_protocol.Error.t) result

type durability =
  | Durable
  | Unconfirmed

type publication =
  { paired : Runtime_profile.t option
  ; durability : durability
  }

type settlement =
  { profiles : Runtime_profile.t list
  ; result : (publication, Agent_protocol.Error.t) result
  }

(** Reread the exact old approval under an exclusive lease. [admit] executes
    once when an intentional publication is ready. It must not suspend. An
    admitted write stays owned through exact authoritative readback, including
    a possible durability failure. A conflict also returns the current rows.

    [still_current] opts a live review into a short, cancellable wait for a
    contended exclusive lease. It is checked on every attempt and must not
    suspend. Callers must also check it at [admit]. The wait ends before
    reading, changing or publishing any rows. *)
val update
  :  t
  -> env:Eio_unix.Stdenv.base
  -> ?still_current:(unit -> bool)
  -> admit:(unit -> bool)
  -> update
  -> (settlement, Agent_protocol.Error.t) result

module For_testing : sig
  val update
    :  t
    -> env:Eio_unix.Stdenv.base
    -> admit:(unit -> bool)
    -> ?fault:Private_storage.Directory.For_testing.fault
    -> after_native:(unit -> unit)
    -> update
    -> (settlement, Agent_protocol.Error.t) result
end
