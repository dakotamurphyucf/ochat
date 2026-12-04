(** Verified physical Developer endpoint for a retained Studio REPL. The client
    owns the capability generation and binds it when serializing actual RPCs. *)
module Protocol = Agent_protocol

module Wire = Protocol.Developer_repl_wire
module Developer = Protocol.Developer_common

type t = private
  { connection : Agent_client.Connection.t
  ; initialization : Protocol.Initialize.Response.t
  ; client : Agent_client.Developer_repl_connection.t
  ; authoring : Agent_client.Authoring.t
  }

val create
  :  ?authoring:Agent_client.Authoring.t
  -> Agent_client.Connection.t
  -> (t, Protocol.Error.t) result

val initialized
  :  Agent_client.Connection.t
  -> (Protocol.Initialize.Response.t, Protocol.Error.t) result

val same_origin : t -> Protocol.Initialize.Response.t -> bool
val has_repl_grant : Protocol.Initialize.Response.t -> bool
val current : t -> bool
val key : unit -> (Protocol.Idempotency_key.t, Protocol.Error.t) result

(** A read-only check of both exact instance and captured source authority. A
    new lookup key discloses no previous result and reserves no host state. *)
val authorize_instance : t -> Wire.View.t -> (unit, Protocol.Error.t) result

(** Confirm the original instance, current epoch and exact evaluation revision
    with the host's read-only completion admission. *)
val verify_revision
  :  t
  -> view:Wire.View.t
  -> revision:Wire.Wire_id.Revision.t
  -> (unit, Protocol.Error.t) result
