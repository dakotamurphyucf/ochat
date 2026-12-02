module P = Agent_protocol

type t

type destination =
  { host : Borrowed_host.t
  ; reference : P.Session_ref.t
  }

type opened =
  { session : Desktop_session.t
  ; reference : P.Session_ref.t
  ; agent : string
  ; workspace : string
  }

val create : env:Eio_unix.Stdenv.base -> scope:Gpuio_eio.Scope.t -> t

val watch
  :  t
  -> revoked:(Borrowed_host.t -> unit)
  -> confirmed:(Borrowed_host.t -> unit)
  -> unavailable:(P.Error.t -> unit)
  -> unit

val profiles_changed : t -> unit
val find : t -> P.Session_ref.t -> destination option
val remember : t -> destination -> unit
val is_current : t -> destination -> bool

val with_selection
  :  t
  -> Borrowed_target.t
  -> still_selected:(unit -> bool)
  -> f:(Borrowed_host.t -> (opened, P.Error.t) result)
  -> (Borrowed_host.t * opened, P.Error.t) result

val select
  :  t
  -> Borrowed_host.t
  -> Borrowed_target.t
  -> still_selected:(unit -> bool)
  -> (opened, P.Error.t) result

val reopen
  :  t
  -> destination
  -> expected:P.Session_lifecycle.Expected.t
  -> agent:string
  -> workspace:string
  -> still_selected:(unit -> bool)
  -> (opened, P.Error.t) result
