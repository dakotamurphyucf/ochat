(** Exercises a retained authored checkpoint through the real configured daemon. *)
type retained =
  { session : Agent_protocol.Session_ref.t
  ; goal_id : Agent_protocol.Id.Goal.t
  ; admission : Agent_protocol.Run_receipt.t
  ; wait : Agent_protocol.Run_wake.t
  }

val prompt : string
val operator_prompt : string

val initialize
  :  ?operator_input:bool
  -> Agent_client.Connection.t
  -> checkpoint:bool
  -> Agent_protocol.Initialize.Response.t

val with_client
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> Support.Config_fixture.t
  -> (Agent_client.Connection.t -> 'a)
  -> 'a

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

val lookup
  :  Agent_client.Run_views.t
  -> Agent_protocol.Run_receipt.t
  -> Agent_protocol.Session_ref.t
  -> Agent_protocol.Run_query.Outcome.t

val inspect_restarted
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> Support.Config_fixture.t
  -> retained
  -> unit
