(** App-owned, previously admitted named catalog connections. All operations
    run on the application's Eio domain. *)

module P = Agent_protocol
module Profile = Ochat_desktop_hosts.Runtime_profile
module Observation = Ochat_desktop_hosts.Profile_observation

type t

val create
  :  env:Eio_unix.Stdenv.base
  -> scope:Gpuio_eio.Scope.t
  -> authority:(Profile.t -> current:(unit -> bool) -> Library_service.Scope.t)
  -> observe:
       (Profile.t
        -> still_visible:(unit -> bool)
        -> notify:(Observation.update -> unit)
        -> unit
        -> unit)
  -> changed:(unit -> unit)
  -> t

val changes : t -> int Bonsai.Cont.t

(** An explicit Connect or confirmed Pair. The verified peer can outlive the
    invoking view only after the exact current approval and invocation admit it.
    Explicit replacement fences the old reader before beginning the new one. *)
val connect
  :  t
  -> Profile.t
  -> still_selecting:(unit -> bool)
  -> (P.Initialize.Response.t Profile.verification, P.Error.t) result

(** Retire only the exact admitted catalog connection, under the current
    saved approval. A replaced connection or approval cannot be disconnected
    by an earlier control. No other physical role is owned by this service. *)
val disconnect
  :  t
  -> Profile.t
  -> P.Initialize.Response.t
  -> still_selecting:(unit -> bool)
  -> (unit, P.Error.t) result

(** No opens or disk I/O. A successful result borrows the original peer and
    retains its retirement check. Use Scope.read/publish to enforce current
    durable approval and the actual request's server authorization. *)
val authority : t -> Profile.t -> Library_service.Scope.t option

val initialization : t -> Profile.t -> P.Initialize.Response.t option
val profiles : t -> Profile.t list
