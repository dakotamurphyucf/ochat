open! Core

(** HTTP POST plus SSE client transport for the Ochat agent protocol. *)

(** [connect ~sw ~env ~uri ~bearer_token ~notification_capacity] creates a logical
    HTTP connection. SSE EOF, failed event requests, malformed event envelopes,
    body-reader failures and notification overflow terminate notification delivery
    after queued envelopes drain. Subsequent commands fail with [Interrupted].
    Transport-local retries never hide event-stream loss: the shared reconnect
    owner creates a new logical connection and reattaches with its durable cursor.
    Closing a failed connection does not send a network-dependent DELETE.
    Cancellation of an admitted request also retires the connection, joins its
    owned fibers and rethrows the original cancellation. Its uncertain command
    intent remains available to the shared receipt reconciliation owner.
    Each connection owns a child switch; close cancels and joins its reader,
    response monitors and transport fibers without cancelling the caller's switch.
    A separately owned HTTP RPC transport connection permits one closed REPL
    cancel POST to overlap a blocked ordinary POST under the same logical Ochat
    connection ID, physical Initialize identity and single event reader. It
    cannot initialize or establish a second logical connection. *)
val connect
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> uri:Uri.t
  -> bearer_token:string option
  -> notification_capacity:int
  -> (Agent_client.Connection.t, Agent_protocol.Error.t) result

(** Open only the RPC lane needed to verify an Initialize. The caller owns and
    closes the returned client. It cannot attach or receive notifications. *)
val connect_probe
  :  sw:Eio.Switch.t
  -> env:Eio_unix.Stdenv.base
  -> uri:Uri.t
  -> bearer_token:string option
  -> (Agent_client.Connection.t, Agent_protocol.Error.t) result
