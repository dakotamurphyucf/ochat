(** Exercises a retained authored checkpoint through the real configured daemon. *)
type retained

val prompt : string

(** Reject any request to the scoped local provider endpoint and return its request count. *)
val start_provider
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> port:int
  -> unit
  -> int

val commit
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> Support.Config_fixture.t
  -> spec:Agent_protocol.Session.Spec.t
  -> retained

val inspect_restarted
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> Support.Config_fixture.t
  -> retained
  -> unit
