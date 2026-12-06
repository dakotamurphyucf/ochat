(** Configures one real authored binding with a private filesystem capability
    and drives the stock named host with a gated loopback Responses endpoint. *)

type retained

val configure : env:Eio_unix.Stdenv.base -> Support.Config_fixture.t -> unit

val exercise
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> fixture:Support.Config_fixture.t
  -> provider:Support.Background_provider.t
  -> spec:Agent_protocol.Session.Spec.t
  -> retained

val check_reopen
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> fixture:Support.Config_fixture.t
  -> daemon:Support.Daemon_process.t
  -> retained
  -> unit
