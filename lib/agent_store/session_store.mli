(** High-level ownership of the daemon data root and durable session paths. *)

module Metadata = Session_metadata

module Initial_projection : sig
  (** Validated coherent metadata and complete scheduling projection selected by
      the initializer from the same state. No implicit zero hints for journals. *)
  type t

  val create
    :  metadata:Metadata.t
    -> entry:Session_index.Entry.t
    -> (t, Store_error.t) result

  (** Mutable creation evidence is confined to its creating Eio domain. This
      exact projection can be claimed by one creation attempt only; repeated
      claims reject before metadata/index publication. [installed] becomes true
      only at the store-owned protected successful layout rename and remains
      true after later sync/Handle failure. No callback or directory-existence
      inference supplies publication evidence. False grants no cleanup authority. *)
  val installed : t -> bool

  val metadata : t -> Metadata.t
  val entry : t -> Session_index.Entry.t
end

module Handle : sig
  type t

  (** Last validated observation. Use [metadata_checked] for current authority. *)
  val metadata : t -> Metadata.t

  (** Reject when an uncertain write could not be refreshed from disk. *)
  val metadata_checked : t -> (Metadata.t, Store_error.t) result

  val session_id : t -> Agent_protocol.Id.Session.t
  val directory : t -> string

  (** Exact live daemon-root layout for a conservative developer-evidence scan.
      Rechecks this Handle, its original filesystem capability and the bound
      Blob_store locations; returns a comparison path, not a result-root grant. *)
  val developer_evidence_directory
    :  t
    -> env:Eio_unix.Stdenv.base
    -> temporary_directory:string
    -> durable_directory:string
    -> (string, Store_error.t) result

  (** The sibling private result-intent namespace under the same checked root
      and filesystem capability. Presence is evidence, not a result grant. *)
  val developer_result_intents_directory
    :  t
    -> env:Eio_unix.Stdenv.base
    -> temporary_directory:string
    -> durable_directory:string
    -> (string, Store_error.t) result

  (** Hold the issuing daemon's developer-root gate through [f]. This must be
      called inside the Blob_store retention coordinator, before any reference
      proof or deletion. A live developer-root owner returns [Ok None], leaving
      conversation collection deferred. With no owner, new developer claims and
      leases cannot enter until [f] returns. Rejects stale Handles and recursive
      entry; preserves callback exceptions and cancellation. *)
  val with_developer_root_collection
    :  t
    -> f:(unit -> ('a, Store_error.t) result)
    -> ('a option, Store_error.t) result

  val snapshot_directory : t -> string
  val journal_directory : t -> string
  val cache_directory : t -> string
  val workspace_directory : t -> string
  val responses_directory : t -> string
  val audit_directory : t -> string
  val exports_directory : t -> string
  val archive_directory : t -> string
  val idempotency_directory : t -> string
end

type t

(** Root envelope version; independent of session side metadata and state versions. *)
val current_schema_version : int

val current_metadata_schema_version : int
val data_root : t -> Data_root.t
val server_id : t -> Agent_protocol.Id.Server.t

module Authoring_root_recovery : sig
  type store = t
  type t

  (** Load or create the private issuer under the exact current Store lock.
      Malformed or insecure identity storage makes recovery unavailable. *)
  val create : store -> sw:Eio.Switch.t -> (t, Store_error.t) result

  (** Host-only comparison. Re-observes the configured Store path and exact
      live lock on the retained Store directory. May yield. [None] on lost custody. *)
  val bind
    :  t
    -> credential:Chatml_source.Digest.t
    -> configured_root:string
    -> directory:string
    -> Chatml_source.Digest.t option
end

val session_index : t -> Session_index.t

(** A purpose-specific commitment for an authenticated session's actual
    schema-checked protected native input and selected resource. The Store
    supplies its own server identity and owns the private key under its
    live exclusive lock. Only the commitment may leave this boundary. *)
val protected_approval_identity
  :  t
  -> session_id:Agent_protocol.Id.Session.t
  -> generation:int
  -> profile_revision:string
  -> tool_name:string
  -> tool_revision:string
  -> resource_fingerprint:string
  -> input:Jsonaf.t
  -> (string, Store_error.t) result

module Command_receipts : sig
  type store = t

  (** The existing daemon command receipt cache opened under this owned Store's
      canonical root. Open once at daemon composition and share [cache].
      An unrelated cache cannot be attached to this owner. *)
  type t

  val open_or_create : store -> (t, Store_error.t) result
  val cache : t -> Idempotency_store.t

  module Removal : sig
    (** Verified protected receipt from one exact open Store owner. *)
    type t

    val fact : t -> Idempotency_store.Removal.t
    val belongs_to : t -> store -> bool
  end

  val removal : t -> session_id:Agent_protocol.Id.Session.t -> Removal.t option
end

(** Open one durable authoring-upload child using THIS Store's live exclusive
    daemon lock and Data_root. The lock remains privately owned here; no caller
    may reacquire it or supply an unrelated root. Reject a closed Store and a
    second live child before opening; register the child only after successful
    bounded recovery. The caller transfers it to one Authoring_upload_host.
    [close] refuses to release the daemon lock until that child reports
    [fully_closed], after all read leases and its root reservation are gone.
    A failed/cancelled open publishes no child slot. *)
val open_authoring_upload_store
  :  t
  -> sw:Eio.Switch.t
  -> limits:Authoring_upload_store.Limits.t
  -> checkpoint:(unit -> unit)
  -> (Authoring_upload_store.t, Authoring_upload_store.Error.t) result

(** Shared private child-creation ledger under this store's exclusive ownership. *)
val delegations : t -> Delegation_store.t

(** Host organization under this root's exclusive ownership; closed with store. *)
val organizations : t -> Organization_store.t

(** [index_was_rebuilt t] reports that a missing index was reconstructed and
    eager recovery remains required. Scheduling hints are unknown: the daemon
    must load every non-archived entry and recover its journal before scheduling
    work. A durable marker preserves this requirement across interrupted
    recovery attempts, even after the rebuilt index was installed. *)
val index_was_rebuilt : t -> bool

(** [complete_index_recovery t] durably clears the eager-recovery requirement.
    Call only after all non-archived sessions have been hydrated and their
    job/schedule/owner recovery transitions and accurate index hints persisted.
    A failed or interrupted daemon startup must leave the marker intact. *)
val complete_index_recovery : t -> (unit, Store_error.t) result

(** [is_closed t] reports whether [close] released the daemon-store lock. *)
val is_closed : t -> bool

(** Host-only affinity check for joining the existing Blob_store to this
    daemon-owned data root. Checks the live original daemon lock, the exact
    Eio filesystem capability and both canonical Data_root blob directories;
    equal native path strings in different filesystems are insufficient. This
    returns no new storage handle or authority. *)
val validate_blob_storage
  :  t
  -> env:Eio_unix.Stdenv.base
  -> temporary_directory:string
  -> durable_directory:string
  -> (unit, Store_error.t) result

(** One developer-run document owner under this store's existing daemon lock.
    The physical claim is unique per live Session_store. Every lease serializes
    developer-run I/O, checks the original lock and coordinates with [close],
    which waits for an active lease before releasing the daemon lock. A claim
    grants storage access only; it does not authenticate a run or principal. *)
module Developer_root : sig
  type owner

  val claim : t -> (owner, Store_error.t) result
  val issued_by : owner -> t -> bool

  val with_lease
    :  owner
    -> f:(env:Eio_unix.Stdenv.base -> root:Data_root.t -> 'a)
    -> ('a, Store_error.t) result

  (** Reject a same-fiber close before mutating the claimant. *)
  val check_not_active : owner -> (unit, Store_error.t) result

  val release : owner -> unit
end

(** [check_writable t] creates and removes an exclusive Eio-owned probe file
    beneath the data root. *)
val check_writable : t -> (unit, Store_error.t) result

(** [create] initializes a new store and holds its daemon lock until [close]. *)
val create
  :  env:Eio_unix.Stdenv.base
  -> sw:Eio.Switch.t
  -> root:string
  -> server_id:Agent_protocol.Id.Server.t
  -> process_start_identity:string option
  -> lock_nonce:string
  -> (t, Store_error.t) result

(** [open_existing] validates schema/server identity and acquires ownership.
    Rebuild a missing index atomically from valid [sessions/ses_*] layouts.
    Ignore staging directories and deleted tombstones outside that namespace;
    never follow session/layout symlinks. Invalid active metadata/layout and
    existing corrupt indexes fail closed without publishing an empty index.
    Existing archive markers own lifecycle authority. A cached archived/newer
    lifecycle entry without its marker fails closed; it cannot recreate authority. *)
val open_existing
  :  env:Eio_unix.Stdenv.base
  -> sw:Eio.Switch.t
  -> root:string
  -> process_start_identity:string option
  -> lock_nonce:string
  -> (t, Store_error.t) result

val close : t -> (unit, Store_error.t) result

(** [create_session] atomically installs a complete session directory, then
    acquires its actor lock. *)
val create_session
  :  t
  -> sw:Eio.Switch.t
  -> transaction_id:Agent_protocol.Id.Transaction.t
  -> actor_lock_nonce:string
  -> Metadata.t
  -> (Handle.t, Store_error.t) result

(** [create_session_initialized] creates the private staging layout first and
    lets [initialize] derive metadata from paths inside that layout before the
    directory is atomically installed. Its full validated scheduling projection
    is published in that same recoverable bracket after sessions-parent sync.
    Private staged journals remain unreachable until this installation. Failed
    acquisition never removes a pre-existing staging directory. Returned errors,
    cancellation and exceptions clean only this call's acquired staging; after
    rename, final evidence survives later failures. Original exceptions propagate
    after protected best-effort cleanup. Optional [before_publish] runs after
    yielding preparation and projection intent, immediately before final rename
    in the protected ownership transfer. It must be synchronous and non-yielding,
    including any authorization checks. Its exceptions propagate unchanged;
    existing projection/index failure fences remain conservative when intent
    already exists. The default adds no authorization policy. *)
val create_session_initialized
  :  ?before_publish:(unit -> unit)
  -> t
  -> sw:Eio.Switch.t
  -> transaction_id:Agent_protocol.Id.Transaction.t
  -> actor_lock_nonce:string
  -> initialize:(staging_directory:string -> (Initial_projection.t, Store_error.t) result)
  -> (Handle.t, Store_error.t) result

(** [open_session] validates metadata identity and acquires the actor lock. *)
val open_session
  :  t
  -> sw:Eio.Switch.t
  -> actor_lock_nonce:string
  -> Agent_protocol.Id.Session.t
  -> (Handle.t, Store_error.t) result

(** Prevalidate the full metadata/index carriers under the existing index locks
    without authoritative effects, then durably mark the
    existing projection owner before authoritative archive/journal I/O. Handle's
    serial actor owns one token across commits; newer targets advance it. A failed
    or uncertain authority acknowledgement retains recovery. Only matching full
    metadata/index publication retires it; stale summaries/hints cannot do so. *)
val prepare_canonical_projection
  :  t
  -> Handle.t
  -> metadata:Metadata.t
  -> entry:Session_index.Entry.t
  -> (unit, Store_error.t) result

(** Publish metadata and the supplied full scheduling projection under one
    recoverable intent. Summary must match metadata; existing archive authority
    survives. Without [entry], previously validated scheduling hints are retained. *)
val write_metadata
  :  ?entry:Session_index.Entry.t
  -> t
  -> Handle.t
  -> Metadata.t
  -> (unit, Store_error.t) result

val close_session : t -> Handle.t -> (unit, Store_error.t) result

(** Read the durable identity-bearing archive marker of an opened session,
    independently of the reconstructable index. *)
val is_archived : t -> Handle.t -> (bool, Store_error.t) result

(** [archive_session] hides a closed session from normal recovery while
    retaining its complete durable directory. Persist an identity-bearing
    [ARCHIVED] marker before updating the reconstructable index, so subsequent
    index loss cannot resurrect an archived session. *)
val archive_session : t -> Agent_protocol.Id.Session.t -> (unit, Store_error.t) result

(** [remove_session] atomically moves a closed session out of the active
    namespace, removes its index entry, and then deletes the tombstone using
    Eio filesystem operations. *)
val remove_session : t -> Agent_protocol.Id.Session.t -> (unit, Store_error.t) result

(** [prune_response_artifacts] recursively removes regular response-artifact
    files whose modification time is no newer than [older_than]. It never
    follows or removes symbolic links and leaves directory structure intact. *)
val prune_response_artifacts
  :  t
  -> protected:Agent_protocol.Id.Session.t list
  -> older_than:Agent_protocol.Timestamp.t
  -> (int, Store_error.t) result

(** Last validated projection observation. Authoritative recovery, retention
    and lifecycle consumers use [list_sessions_checked]. *)
val list_sessions : t -> Session_index.Entry.t list

val list_sessions_checked : t -> (Session_index.Entry.t list, Store_error.t) result

module Lifecycle : sig
  module R = Session_archive_record

  module Observation : sig
    (** Admitted carrier/absence bound to retained Handle ownership and exact
        document observation. Equal lifecycle revision alone is not a CAS stamp. *)
    type t

    val value : t -> R.t
  end

  module Prepared : sig
    (** Exact preserved next bytes + full validated index target, derived from
        one actor-fenced canonical summary/complete scheduling projection. *)
    type t

    val outcome : t -> R.Outcome.t
  end

  module Current : sig
    (** Actual checked complete retained projection without a fabricated command
        outcome. Caller retains the per-ID reservation/actor fence; after awaited
        qualification, consume [is_current] without yielding at execution promotion.
        Later lifecycle/canonical mutation, uncertainty or closure invalidates it. *)
    type t

    val entry : t -> Session_index.Entry.t
    val is_current : t -> Handle.t -> bool
  end

  module Retained_owner : sig
    (** Actual lifecycle ownership retained from one successful exact Current.
        Ordinary metadata/projection progress does not invalidate it. Actual
        lifecycle mutation, uncertainty, close or loss of locks does. This is
        not a full-projection CAS, execution grant or scalar revision witness. *)
    type t

    (** Pure domain-owned check: same physical Handle and lifecycle-authority
        epoch, actual daemon/session locks, live store owner, no metadata/
        lifecycle uncertainty and no sticky projection publication failure.
        Pending canonical projection alone is not failure; a concrete canonical
        writer availability check remains separately mandatory for execution. *)
    val is_current : t -> Handle.t -> bool
  end

  module Installed : sig
    (** Acknowledged authority AND checked exact full index projection. Replays
        whose outcome is older than current state do not construct this witness.
        Caller may promote an OCH161 reservation without yielding under the same
        target fence only if current generation/revision still match. *)
    type t

    val outcome : t -> R.Outcome.t
    val current : t -> Current.t
    val entry : t -> Session_index.Entry.t
    val is_current : t -> Handle.t -> bool
  end

  module Removal : sig
    (** Logical absence owns terminal proof while runtime retirement and physical
        cleanup remain pending. This capability is bound to one store/Handle. *)
    type t

    val outcome : t -> R.Outcome.t option
    val handle : t -> Handle.t option
  end
end

(** Pure capability identity, including retired/closed Handles. Does not assert
    availability or grant IO permission; retained cleanup uses it to bind owner. *)
val owns_handle : t -> Handle.t -> bool

(** Pure negative availability only, no permission or witness. Checks actual
    Store/Handle ownership, locks, existing uncertainty and publication health. *)
val retained_lifecycle_available : t -> Handle.t -> bool

(** Serialize the private recovery asset journal for this actual retained
    Handle. Check physical ownership before and after the borrow; [f] must not
    recurse or await its owning actor. Acquire this borrow before Blob Store
    admission. An application error inside [f] may be returned as a value. *)
val with_recovery_assets
  :  t
  -> handle:Handle.t
  -> f:(env:Eio_unix.Stdenv.base -> ('a, Store_error.t) result)
  -> ('a, Store_error.t) result

(** The collector defers instead of waiting behind an in-flight recovery
    asset read or publication. The same physical retained Handle is checked. *)
val try_with_recovery_assets
  :  t
  -> handle:Handle.t
  -> f:(env:Eio_unix.Stdenv.base -> ('a, Store_error.t) result)
  -> ('a option, Store_error.t) result

(** Create a bounded reader beneath an owned live session directory using
    the issuing Store's filesystem. This does not grant transcript access. *)
val retained_reader
  :  t
  -> handle:Handle.t
  -> max_entries:int
  -> max_bytes:int
  -> (Retention_reader.t, Store_error.t) result

(** Pure checked conversion from a still-current exact observation. Never
    reconstruct from metadata, a revision, JSON or an arbitrary availability
    predicate. Caller must separately bind the SAME actual canonical writer. *)
val retain_lifecycle_owner
  :  t
  -> Handle.t
  -> Lifecycle.Current.t
  -> (Lifecycle.Retained_owner.t, Store_error.t) result

val read_lifecycle : t -> Handle.t -> (Lifecycle.Observation.t, Store_error.t) Result.t

(** Re-read and compare a previously issued opaque observation under its exact
    owned Handle and current lifecycle epoch. This can validate recovery-only
    safety retirement while canonical metadata/index repair is pending. It does
    not establish a full current scheduling projection or authorize execution. *)
val check_lifecycle_observation
  :  t
  -> Handle.t
  -> Lifecycle.Observation.t
  -> (unit, Store_error.t) result

(** Read-only current projection issuance from owned authority, exact full index
    and fenced canonical state. Does not publish, acknowledge receipts, repair or
    authorize execution. Rejects foreign/closed/unavailable owners and stale basis. *)
val current_lifecycle
  :  t
  -> Handle.t
  -> current_entry:Session_index.Entry.t
  -> (Lifecycle.Current.t, Store_error.t) Result.t

val prepare_lifecycle
  :  t
  -> Handle.t
  -> Lifecycle.Observation.t
  -> current_entry:Session_index.Entry.t
  -> transition:Session_archive_record.Prepared.t
  -> now:Agent_protocol.Timestamp.t
  -> (Lifecycle.Prepared.t, Store_error.t) Result.t

val publish_lifecycle
  :  t
  -> Handle.t
  -> Lifecycle.Prepared.t
  -> (Lifecycle.Installed.t, Store_error.t) Result.t

(** Reconcile the exact original key/digest outcome into the owner's generic
    durable result store before acknowledging its proof. [complete] runs outside
    projection/index mutexes while the caller retains its Handle and target fence.
    A callback failure leaves proof unacknowledged. Terminal Remove proof remains
    pinned even after acknowledgement, until physical cleanup. *)
val complete_lifecycle_outcome
  :  t
  -> Handle.t
  -> key:Idempotency_store.Key.t
  -> request_digest:string
  -> complete:(Session_archive_record.Outcome.t -> (unit, Store_error.t) Result.t)
  -> (unit, Store_error.t) Result.t

(** Publish terminal lifecycle proof and exact catalog absence. The caller owns
    the target fence and independent retention authorization throughout. *)
val begin_removal
  :  t
  -> Handle.t
  -> Lifecycle.Prepared.t
  -> (Lifecycle.Removal.t, Store_error.t) Result.t

(** Reconcile exact original receipts in the existing retained host result owner,
    retire the owned runtime/Handle, then transfer the one terminal marker to a
    stable tombstone root before payload deletion. Callbacks run outside index/
    projection locks. The caller retains its per-ID reservation throughout.
    Empty startup containers have neither Handle nor lifecycle outcome. *)
val finish_removal
  :  t
  -> Lifecycle.Removal.t
  -> complete:(Session_archive_record.Receipt.t -> (unit, Store_error.t) Result.t)
  -> retire:(Handle.t -> (unit, Store_error.t) Result.t)
  -> (unit, Store_error.t) Result.t

(** Terminal sources and recognized cleanup containers. No runtime activation. *)
val pending_removal_ids : t -> (Agent_protocol.Id.Session.t list, Store_error.t) Result.t

(** Acquire terminal source ownership, or admit a retired cleanup container.
    An exact terminal source may lack its nested workspace. A present workspace
    must be a non-symlink directory.
    Never manufacture a Handle from a partially removed payload. *)
val open_removal
  :  t
  -> sw:Eio.Switch.t
  -> actor_lock_nonce:string
  -> Agent_protocol.Id.Session.t
  -> (Lifecycle.Removal.t, Store_error.t) Result.t
