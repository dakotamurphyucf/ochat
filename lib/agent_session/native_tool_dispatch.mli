open Core

(** A stamp for the exact current protected dispatch. It stores no private input.
    After the dispatch retires it cannot compute an identity. Only the Store's
    existing purpose-specific commitment leaves this boundary. *)
module Protected_approval : sig
  type t

  val prepare
    :  Agent_protocol.Invocation.t
    -> binding:Chat_response.Tool_capability.binding
    -> (t, Agent_protocol.Error.t) result

  val identity
    :  t
    -> store:Agent_store.Session_store.t
    -> profile_revision:string
    -> (string, Agent_protocol.Error.t) result
end

exception Dispatch_error of Agent_protocol.Error.t

(** Stream adapter for the native capabilities captured in [declared] when the
    runtime advertised its tools, before any moderator event or earlier turn.
    Known names remain claimed if the live registry is later narrowed/replaced;
    they cannot fall through to a legacy runner. Unknown names return [None].
    The registry callback must be a pure read of the current selection.
    Input validation runs before pre moderation and again for the final target.
    Rejected calls persist a failure without executing authorization or tools.

    Actual execution uses [Native_tool_invocation], including host admission,
    post-wait identity checks and disclosure. The stream supplies the existing
    final-target authorizer and post-tool observation. Results are published with
    an atomic actor receipt. Transient fork calls require their own persisted
    owner and are rejected here. This internal service does not enable features. *)
val create
  :  input:Operation_worker.Input.t
  -> capabilities:Operation_worker.Capabilities.t
  -> declared:Chat_response.Tool_capability.t
  -> registry:(unit -> Chat_response.Tool_capability.t)
  -> now:(unit -> Agent_protocol.Timestamp.t)
  -> is_halted:(unit -> bool)
  -> admit:
       (Agent_protocol.Invocation.t
        -> Chat_response.Tool_capability.binding
        -> (unit, Agent_protocol.Error.t) result)
  -> prepare_output:
       (Openai.Responses.Tool_output.Output.t
        -> (Jsonaf.t, Agent_protocol.Error.t) result)
  -> Chat_response.In_memory_stream.Tool_dispatch.t

(** Same adapter with exact actual-source negative currentness, used by the
    runtime services. Neither the field nor its presence admits an invocation. *)
val create_current
  :  execution_check:Native_tool_invocation.Execution_check.t
  -> input:Operation_worker.Input.t
  -> capabilities:Operation_worker.Capabilities.t
  -> declared:Chat_response.Tool_capability.t
  -> registry:(unit -> Chat_response.Tool_capability.t)
  -> now:(unit -> Agent_protocol.Timestamp.t)
  -> is_halted:(unit -> bool)
  -> admit:
       (Agent_protocol.Invocation.t
        -> Chat_response.Tool_capability.binding
        -> (unit, Agent_protocol.Error.t) result)
  -> prepare_output:
       (Openai.Responses.Tool_output.Output.t
        -> (Jsonaf.t, Agent_protocol.Error.t) result)
  -> Chat_response.In_memory_stream.Tool_dispatch.t
