(** Trusted projection of observed recovery custody. The caller holds the
    exact currently authorized Store/Handle and verifies the same state at
    transport release. All reads in one projection share a source allowance. *)
val read
  :  Agent_store.Session_store.t
  -> handle:Agent_store.Session_store.Handle.t
  -> checkpoint:(unit -> unit)
  -> current:(unit -> (Session_state.t, Agent_protocol.Error.t) result)
  -> max_frame_bytes:int
  -> max_payload_bytes:int
  -> Agent_protocol.Recovery_context_facts.t
  -> ( Agent_protocol.Recovery_context_facts.Reply.t * Session_state.t
       , Recovery_source_reader.error )
       result
