(** Explicit Developer inputs and host-verified Live target selection. The
    app keeps them with the exact capture and checks their authority again
    before admitting any execution. JSON is parsed under the installed limits. *)

module Live_target : sig
  type t

  val prompt : t -> Agent_protocol.Prompt.t
  val workspace : t -> Agent_protocol.Workspace.t
  val equal : t -> t -> bool

  (** Re-read the exact prompt and workspace on the admitting connection.
      A changed prompt revision or unavailable pair requires new review. *)
  val verify
    :  ?description:string
    -> t
    -> Agent_client.Connection.t
    -> (unit, Agent_protocol.Error.t) result
end

module Catalog : sig
  type t

  val read : Agent_client.Connection.t -> (t, Agent_protocol.Error.t) result
  val prompts : t -> Agent_protocol.Prompt.t list
  val targets : t -> Agent_protocol.Id.Prompt_definition.t -> Live_target.t list
end

(** A Fixture specification is an object with [input] and optional
    [fixtures]. Omitting [fixtures] explicitly means zero expected tool calls. *)
val fixture
  :  Agent_client.Connection.t
  -> string
  -> (Studio_testing.Testing_service.Plan.t, Agent_protocol.Error.t) result

(** Live uses the supplied JSON value as the one-off input. *)
val live
  :  Agent_client.Connection.t
  -> Live_target.t
  -> string
  -> (Studio_testing.Testing_service.Plan.t, Agent_protocol.Error.t) result
