open! Core

(** A complete, fully disclosed export of one exact session revision. This is
    presentation evidence, not permission to seed, edit or execute a session. *)
type t

(** Uses the handle's existing authorized JSON export and authenticated blob
    download. Rejects an advertised size beyond [limits] before downloading;
    validates the complete document under the same finite byte/depth/node/field
    limits before decoding its protocol values. The snapshot's canonical window
    must be complete and entirely Full, and the redundant history must agree
    under [Agent_protocol.Public.History.equal]. Session identity, requested
    revision and returned event sequence must match the export metadata.

    Borrows the handle without another attachment, reader, reducer or lifecycle
    command. No projection/latest-revision fallback is used. Checkpoints bracket
    bounded decoding and comparison stages, whose library internals are not
    preemptible. Existing transport/download operations retain Eio cancellation;
    checkpoint and unexpected exceptions propagate unchanged. Nothing is
    published or written outside private bounded download storage. *)
val read
  :  Session_handle.t
  -> revision:int64
  -> limits:Document_schema.Limits.t
  -> checkpoint:(unit -> unit)
  -> (t, Agent_protocol.Error.t) Result.t

(** Read the observed canonical revision of a retained catalog session without
    attaching or starting it. Validates the identity, completeness, byte bounds
    and digest with the same checks as [read]. The returned public snapshot
    preserves the host's disclosure on every occurrence, including visible or
    redacted entries. Requires the observed host and incarnation and rejects a
    changed initialization. The caller owns the connection and must recheck local
    selection and authority before publishing the returned bytes. The lifecycle
    revision does not select content. *)
val read_retained_view
  :  Connection.t
  -> expected:Agent_protocol.Session_lifecycle.Expected.t
  -> limits:Document_schema.Limits.t
  -> checkpoint:(unit -> unit)
  -> (Agent_protocol.Public.Snapshot.t, Agent_protocol.Error.t) Result.t

val snapshot : t -> Agent_protocol.Public.Snapshot.t
val metadata : t -> Agent_protocol.Method_result.Export.t
