# Operations and recovery

## Start and supervise

Use the [private tutorial](tutorials/unix-daemon.md) first. For a persistent
deployment, choose an absolute private data root and socket parent owned by the
daemon account. Supply provider credentials and host security policy to the
daemon process environment; a connected TUI's environment does not configure it.

```sh
ochat-agent-server -config /absolute/private/server.sexp -validate-only
ochat-agent-server -config /absolute/private/server.sexp -print-config
ochat-agent-server -config /absolute/private/server.sexp
```

These paths are placeholders. Use a service manager to run the same foreground
command under a dedicated account, with an explicit working directory and
environment, restart policy, private writable data directory and bounded
shutdown grace. The daemon resolves `${tool_dir}` from its actual launch
directory even when `PWD` is unset or stale. Relative paths inside the
configuration resolve from the configuration file's directory. A session's
`${workspace}` comes from its workspace selection.

Do not background the daemon by tying its stdin or lifetime to a stdio client.
Unix sockets are always enabled. Optional HTTP should bind loopback unless
deployment policy explicitly protects a broader listener.

Check initialization/`server.health` or authenticated `/v1/health`; inspect typed
failure and diagnostics, not merely existence of a socket file. Keep stderr/log
collection separate from protocol stdout. Redact credentials and local data
before sharing logs. Health is not proof every agent/tool/provider will succeed.

## Reload, shutdown, and credentials

`SIGHUP` validates and transactionally prepares catalog changes before publication.
Prompts, workspaces, permission profiles and operator grants can reload. Any
change to the `server` record is restart-required, including listeners, auth-file
path, durability, retention and limits. A rejected candidate does not partially
replace the live catalog. Existing sessions retain their pinned revisions.

The daemon also polls the config file every second and reloads when its mtime
increases. Save edits only when ready to publish; use a separate staging file
for preparation. Equal/backdated mtimes are not detected, and editing only a
prompt/import/script does not trigger the watcher. Use `SIGHUP` to force re-read.
Rejected changes retain the old catalog and are retried on subsequent polls;
diagnostic health reports the last error. Per-prompt artifact-construction
failures are different: a successfully installed catalog can mark that prompt
unavailable while preserving previous revisions for existing sessions.

Static token records are immutable in the authenticator after loading; replacing
the contents of the same path is not an automatic token reload. Restart to load
new records. Plan client credential distribution before removing old access.
Do not expose raw token values through command arguments or config-print output.

`SIGINT`/`SIGTERM` request graceful shutdown. The daemon enters draining, stops
schedulers/maintenance, terminates loaded work, checkpoints durable actors,
closes runtime/subscriber resources and releases locks. Initialization during
drain is rejected with `server_shutting_down`. Allow the configured shutdown
window before a supervisor escalates. A kill or machine failure follows recovery,
not the same guarantees as an acknowledged graceful shutdown.

## Reset, rebuild and upgrade initializers

Rebuild and prompt upgrade prepare the selected prompt and run its moderator
startup before committing the new session state. Supported initializers must
not depend on a synchronous durable `Model.call`: preparation has no initialized
session actor, so that service returns an error without claiming a job or
executing the model call. Handle that error explicitly, or move the call to a
later event after the session starts. Initializers may construct moderator state
and enqueue detached schedules or asynchronous jobs; those become authoritative
only if the administration commit succeeds.

This is a session-state transaction, not a general initializer sandbox. Source
helpers, tools and custom ChatML initialization can perform filesystem or other
external effects outside private preparation cache/response storage. Such effects
can occur before the final revision check and cannot be rolled back on failure.
Use initializers without irreversible external effects, and review executable
prompt changes before rebuilding/upgrading. A failed preparation preserves the
previous pinned revision, moderator, shell and history; it does not promise an
unchanged external filesystem or remote service.

See [session administration semantics](sessions-and-workspaces.md#prompt-revision-pinning)
for history and generation behavior. Both operations finish stopped.

## Durable state

The data root contains server/schema/ownership identity, indexes, session state,
checksummed transaction journals and snapshots, pinned prompt/source artifacts,
blobs/exports, idempotency records and security/audit state. One process owns it.
Session writers serialize commits/checkpoints so snapshot state and transaction
identity cannot be paired across a racing mutation.

The developer-run checkpoint foundation has an additive `developer-runs/`
subtree under the same daemon lock. It stores a bounded, versioned run document
and exact epoch checkpoints; an older root without that subtree starts empty.
Recovery rejects malformed or foreign-host documents and does not treat an
interrupted atomic-writer temporary file as an admitted run. The current
foundation does not itself admit execution or publish jobs. See the
[developer runtime design](../design/chatml-developer-runtime.md) for the
remaining actor and service contracts.

`each` synchronizes accepted transactions before acknowledgement. `interval`
groups synchronization by its configured interval. `unsafe_buffered` explicitly
allows loss after process/host failure. Do not apply the strongest mode's durability
claim to every configuration. Filesystem/device durability also matters.

Recovery loads the newest valid snapshot with verified committed transactions;
an incomplete final frame can be truncated. Middle-journal corruption, invalid
hash chains, missing pinned sources, changed physical workspace identity and
unsupported schemas fail closed. A validated fallback snapshot plus retained
journal allows recovery if the current checkpoint is incomplete. These paths do
not promise automatic repair of arbitrary storage damage.

A failed session initializer can still retain its actual runtime, actor, writer
and store handle while cleanup needs a retry. The original initialization failure
remains primary, and fresh same-ID ownership stays excluded until that retained
owner closes. Outer creation, seed and import cleanup does not release its actor
lock or remove its durable data. Shutdown retries the same owner without replaying
initialization or provider work.

Nonterminal foreground operations and non-redeliverable work are classified as
interrupted, not blindly rerun. Durable jobs/schedules include their own delivery
state. External side effects may be uncertain; reconcile before retrying them.
See [orchestration](chatml-orchestration.md).

An ordinary one-shot timer can defer at the initial pure ordinary-preparation
busy guard, before preparation starts, or when the runtime rejects its actual
delivery lease with a transient conflict and admission cleanup finishes without
acquiring the lease. Later preparation failures retain their original error and
cleanup behavior. The scheduler preserves a deferred timer for a later pass, as it
does after an interrupted delivery. A retryable callback error after admission is
not a deferral. The actor still checks the generation and saved delivery state;
a committed, cancelled or terminal timer is never rolled back for retry.

For retained extension invocations, daemon recovery restores missing initial tool
outputs from recorded results and marks unfinished invocations interrupted. It
does not rerun their handlers. Removed calls receive an explicit discarded-output
disposition. Conflicting output evidence fails recovery. See the
[invocation recovery contract](extensibility-foundations.md#invocation-recovery-at-daemon-restart)
for exact history bindings, allocation and worker/reset recovery behavior.

Session-retention recovery runs its fixed snapshot restore, transaction replay,
complete encoded-document comparison and native validation in a separate CPU
domain, with one such computation at a time per Factory. This keeps that pure
compute off the original event loop. Storage and fresh archive reads remain on
the original domain, in their existing order, under the same journal and session
owners. Retention proofs and caches stay with those owners; the CPU adapter grants
no storage or execution authority. Complete carrier checks and error ordering are
unchanged. Loaded retention first captures its actual State and persistence basis
in a brief quiescent Actor request. Preliminary recovery work then runs outside
the Actor mailbox and per-session lifecycle reservation. A second quiescent request
requires the same live owners, available writer, State, restored carrier and
transaction hash before acting on that result. A changed basis defers the attempt;
an unchanged failed check retains its original error. Successful preparation still
runs the complete fresh excluded preflight and original pruning sequence. Entry
closure joins the whole retention attempt before releasing its Actor, writer or
Handle. This does not promise preemption or execution continuity after restart.

Replay retains successful immutable wire-field decodes from its final ordered
prefix encoding for the final full State decode. Reuse requires exact complete
field JSON and unchanged State limits; changed fields are decoded normally.
Created merges refresh this evidence from their last actual encoding. Full raw
admission, native validation, pending custody restoration, capacity and final
publication checks still run. These decoder results carry data, without granting
storage, custody or execution authority.

## Backup and restore

1. Stop accepting new work and gracefully shut down the owning daemon.
2. Confirm the process exited and no other process owns the store.
3. Back up the whole data root as one consistency domain with permissions intact.
   Also inventory external absolute/dynamic prompt dependencies, physical
   workspaces, executable pins, operator config and private credentials separately.
4. Restore into a private isolated location, not over a running store. Adjust
   deployment paths deliberately; canonical workspace identity can affect restore.
5. Inspect schema, start with protected listeners, check recovered sessions and
   artifacts, then allow ordinary clients. Preserve the original backup until done.

A live recursive copy is not a documented consistent backup. A ChatMD export
omits important daemon state. Treat backups as sensitive even if the UI is
redacted; encryption-at-rest is an operator responsibility.

## Inspection, migration, and legacy import

The store-container schema and each session's state schema are separate. The
current store container uses schema 1; the current session state uses schema 20.
Normal session loading upgrades supported older state shapes and rejects fields
that could not exist in the declared version. This does not migrate a workflow's
application-specific moderator state.

For an extensibility upgrade, stop the daemon and back up the complete store,
configuration and external resources before starting the new binary. Keep the
matching old binary and backup together for rollback. Inspect recovered sessions,
interrupted work and pending approvals before resuming them; refresh process-bound
output cursors after restart. Existing prompt revisions remain pinned. Use an
explicit stopped-session prompt upgrade when changing a captured definition, and
review its [workflow migration behavior](../guide/chatml-session-lifecycle.md#source-replacement-is-not-workflow-migration).
Downgrading the binary against a newly written store is not a supported rollback;
restore the matching backup instead of editing schema numbers.

```sh
ochat-agent-server -inspect-store /absolute/private/store
ochat-agent-server -migrate-store /absolute/private/store -dry-run
ochat-agent-server -migrate-store /absolute/private/store
```

Inspection reads schema/session-directory information without acquiring daemon
ownership. Migration planning/application takes the lock. Store-container schema 1 is currently
the only supported container schema; applying unsupported older/newer formats fails without
inventing a conversion. Neither operation is a complete artifact/journal integrity
scan. A dry-run is not a repair tool. Preserve evidence on corruption and avoid
manual journal edits.

Legacy import is separate:

```sh
ochat-agent-server -config /absolute/private/server.sexp \
  -import-legacy LEGACY_ID -prompt hello -workspace project
```

Run with no daemon owning the target root. The old `Session_store` source is read
through its compatibility reader; a new stopped durable session is created with
explicit catalog mapping. Conversation, task/key-value/moderator/shell state are
mapped where compatible and source provenance is archived. The source is not
modified. Do not assume old IDs, executable continuations or external assets are
transferred merely because transcript import succeeds.

## Retention and resource monitoring

Maintenance expires raw response artifacts, temporary blobs and idempotency
records; retained event windows determine whether clients can replay. Journal
pruning occurs behind installed snapshots, retaining a validated fallback.
Stopped inactive actors unload while their sessions remain indexed; running
intent, owner grace, runnable jobs and schedules can keep/load actors.

Managed job-result preparations have separate cleanup. Their temporary expiry is
one day after creation, capped at the greatest representable timestamp; at that
limit expiry can equal creation. Expiry permits an ownership check and does not
release a private preparation or a retained result. Maintenance preserves
referenced artifacts, validates retained session/history/cache/blob consumers, and
removes only private preparations proved unreferenced. It can load an indexed
stopped session for this work. Loaded runtimes and active execution, uploads or
reads defer collection; archived sessions remain preserved. Invalid, incomplete,
linked or oversized roots report an error and retain the affected evidence.
Collection statistics distinguish discarded results, retired preparation markers
and deferred attempts. Library hosts can configure the bounded scan through
`Session_factory.limits.job_result_collection`; this is not a new CLI setting.
See [the implementation contract](extensibility-foundations.md) for lock order,
root coverage and the qualified extensibility host scope.

Monitor persistence errors, recovery failures, loaded actors, descriptors, queue
pressure, permission waits, subscriber disconnects, job/quota saturation, disk
usage and provider latency. Temporary workspace cleanup obeys its policy; physical
workspaces are never removed by that cleanup. Archived sessions/artifacts can still
consume disk. Do not infer unlimited retention or a fixed memory ceiling from a
short load test. See [test evidence](testing.md).

Developer Shell approvals are disabled unless the library host supplies bounded
`Developer_configuration.Shell_approvals` policies. The current pending list is
process-local and redacted; read and response use distinct operator policies.
Only a decision for the current command or claimed-job attempt can resume its
waiting invocation, and that invocation checks its source and actor again before
an effect. Cancellation, timeout, run retirement and daemon shutdown remove
pending requests. After restart, inspect the command or job terminal state; do
not treat a previous pending ID or approval as a reusable grant.

Starting a new library `Developer.Repl.Task` action requires an issued Task
reference and its exact live REPL epoch. Explicit submission creates a durable
Task row; terminal receipts contain a bounded value preview or diagnostic
rather than an unrestricted interpreter value. Repeating the same key reads
that row, including after restart, without recreating the evaluator or
rerunning effects. Task cancellation joins that execution; REPL reset and close
join root-owned work before retiring the epoch. A Task terminal alone leaves
the Root available for already admitted jobs. Ordinary developer Command
methods do not expose Task rows.

Developer trace pages require both bounded `Developer_configuration.with_traces`
and `Portable.with_trace_wire` at startup. A declarative Developer record can
select `(traces Trace_summary)` or `(traces Trace_full)`; an omitted trace field
stays disabled. `(portable false)` retains only private recording, while
`(portable true)` installs the bounded page method. The daemon advertises the read-only
trace feature only when the same Host owns the recorder and historical source
policy. Each Command, REPL statement or Task page authenticates the exact
association and current source-read grant before comparing a cursor; reconnect
does not turn an execution ID into read authority. Pages contain coarse event
kinds, captured locations and terminal/drop metadata, never source text or
effect arguments. Expired or omitted recordings remain unavailable rather
than being reconstructed from current editor content. Native source metadata
outside the portable encoding limit returns a bounded resource error without
changing the underlying execution.

A REPL submission returns bounded statement summaries and an exact count of
retained Task references. A small output limit can shorten the displayed
summary or omit an oversized diagnostic location; `Output_limited` marks that
loss without changing the parse or execution outcome. Task references remain
available through exact-key paging while the epoch is live, even when the
summary is limited. Type inspection renders one root from the statement's
original immutable snapshot under a separate byte and work bound; an expired
detail cannot be reconstructed by retyping or running the statement. Neither
a summary nor a reference grants authority to drive a Task.

The configured portable REPL uses a 4 KiB compact statement receipt and a
separate 32 KiB on-demand type inspection ceiling. It admits requests against
the actual REPL owner, durable Task receipt and Initialize framing limits at
startup, before advertising REPL methods.

An admitted REPL keeps its selected captured source and compiler contract after
the editor context or transport connection closes. Reconnecting with a current
authorized actor can inspect the same instance and drive an issued Task in its
live epoch. Editor edits do not replace the captured program. Current actor,
selected-source policy, physical root and uploaded-source retention are checked
again before new effects. Reset keeps the same captured selection; close and
shutdown release its source owner after joined work. A fresh Create still needs
its own current source selection.

The selected REPL source retains its actual Standard compiler contract: a
`Developer_tool_v1` selection admits the matching Task surface, including
`Model.spawn`, while `One_off_v1` and `Tool_v1` keep their narrower surfaces.
Native tools and model work still require current Root and actor authority,
with a pinned provider for Model work. Shell execution additionally requires
the exact captured manifest grant and a current approval decision.

Reset/rebuild/delete are authorized protocol mutations with revision checks.
Review preservation flags and archive/remove choices in [the protocol](protocol.md).
Never delete locks, broad directories or unknown processes as a generic fix for
contention. [Troubleshooting](troubleshooting.md) lists safer checks.


The [captured development workflow](../guide/chatml-development-workflow.md)
connects these source, reset, Task and trace rules to an offline terminal
session and the joined HTTP/local-stdio qualification.

## Explicit dependency selection

Ordinary configuration reload, prompt/import edits and `SIGHUP` rebuild against
retained dependency selections. They do not authorize a changed Git pin or a
changed selected dependency source. Use `prompt.dependencies.status` to inspect
the last installed generation, then `prompt.dependencies.update` with the exact
actual definition IDs and expected generation to make an explicit update.
Project paths still come from each script declaration and source access still
comes from the daemon's administrative grants. Update does not load a separately
edited configuration file, grant new filesystem/network access or initialize
ChatML hooks. Existing sessions keep their captured revisions.

```ocaml
let open Agent_protocol.Prompt_dependency_selection in
let status = Agent_client.Admin.dependency_selection_status connection in
(* On Tracked generation + Available, choose actual IDs from prompt.list. *)
let request = Update_request.create
  ~definitions:[prompt_definition_id]
  ~expected_generation:generation
  ~idempotency_key:key
in
(* Pass a validated request to Agent_client.Admin.update_dependencies. *)
```

The helper never retries. Retain the original command on transport failure or
cancellation and reconcile its existing command receipt on the same authenticated
host. A Protected Pending receipt blocks duplicate execution even after restart.
Missing/invalid historical metadata requires explicit host recovery, never a
fresh Update or an inferred empty index. If publication is uncertain, the old
installed catalog remains observable and further publication is blocked until
host reconciliation or restart. A displayed generation cannot prove whether an
individual pending command committed; do not replace its key just because status
changed. A cancellation may follow successful durable publication, so it does
not imply rollback. See the [protocol contract](protocol.md#explicit-prompt-dependency-updates).

Publication success can include Unavailable target outcomes. Inspect those
outcomes and the existing prompt summary before assuming a new source was
adopted. Refresh/rebuild future sessions deliberately; an update does not rewrite
running or retained sessions.

## Stopped transcript admission

Use `session.seed` when edited or imported neutral history belongs in a new
conversation. Reuse the existing session identity for ordinary resume. Choose an
exact available Catalog revision or an authorized Retained authored root and
a currently permitted configured workspace. Retained code/role/target remains
immutable, but admission of a new identity still requires current enabled
definition metadata and matching pinned profile/runtime policy. It grants no
new source access, and does not copy a former temporary workspace.

Keep the original complete request/key until its outcome is known. The shared
client retains interrupted seed intents for `Connection.reconcile`; a committed
receipt returns the original session ID. Do not regenerate a key after a lost
reply. Protected Pending prevents creation from running again, including across
restart. The host preserves the actual audited first Created until exact Success,
then permits ordinary activation and retention. Initial recovery admits only
verified seed evidence, not arbitrary later transactions or legacy imports.

Seed reconciliation uses one configurable finite profile at startup and receipt
reads. The default covers 4096 indexed rows/first transactions, 256 MiB of
conservative frame/read-buffer accounting and 2 million cooperative steps.
Execute and On-demand hosts reconcile before request service; Operator-only
still denies new execution. Bound failures or contradictory evidence remain
unavailable/Pending. These limits are separate from transport/journal ceilings
and do not describe exact heap use. A large byte-valid seed can still exceed a
structural or work bound. Inspect the original receipt and host diagnostic rather
than deleting evidence or treating a pending creation as safely absent.

The successful stopped ID can then be attached and explicitly run. Seeding alone
performs no provider request, ChatML initializer or transcript conversion.
See the [complete request contract](protocol.md#seed-a-stopped-conversation).

## Local recovery windows

Request the `recovery.windows` feature at initialization. Use a JSON-RPC request
ID that fits in 256 encoded bytes. On a host that selects the feature,
`session.recovery.enable` starts the window ledger for one
settled session. Supply the host-qualified `session`, the `attachment_id` of
the owner writer on this connection, and the session's `expected_generation`.
The owner needs message-send and transcript access. Repeating enable in the
same generation returns its active window. A stale generation returns a
conflict. Recovery starts only when requested.

On a durable Embedded host, a process-bound session's creator must attach
with `owner_read_write` on an authenticated local connection. The local Store
preserves the session and its windows after exit. A new process reopens that
Store and acquires a fresh attachment. A transient local session cannot enroll.
Window enrollment leaves capacity policy to the host. Local rollover status and
ordinary rollover use the same owner-writer requirements and the host's current
capacity policy. Forced rollover still requires configuration authority.

When an installed prompt retained document originals, enablement attempts to
adopt the originals for exact initial message parts covered by the active
window. The same connection and owner writer must remain current through
publication. Each enablement uses a single time and byte allowance.
Repeating enablement can resume interrupted adoption and skips completed
parts. Missing or revoked installed custody leaves the window and rendered text
available. A committed original follows the session's recovery visibility
and retention.

Use `session.recovery.windows` to list the windows in lineage order. A
reader with session and transcript access can do this without attaching.
Supply the host-qualified `session` and a `limit` from 1 to 50. Omit
`generation` to read the current generation, or pass a specific generation.
The optional `state` takes `open`, `sealed` or `expired`. To continue, pass
the returned `next_cursor` as `cursor` with the same filters and limit.
An ordinary append preserves the page. When the service returns
`Cursor_expired`, start a new list. Each row reports its scope and state.

OCaml clients can use `Agent_client.Recovery_windows.enable` and
`Agent_client.Recovery_windows.list` over an initialized connection. The
default `Session_handle.initialize` requests this feature.

### List and search recovery items

Negotiate `recovery.history_query` to use `session.recovery.query`. Supply
the host-qualified session, the source family (`canonical` or `effective`),
and a limit from 1 to 50. Use `action: "list_items"` with the exact window
scope returned by `session.recovery.windows`. Each row identifies the
citation, role, ordinal and readable text-part numbers. Effective rows also
identify the preparation revision and can include the observed attempt.

To search, use `action: "search"` and a nonempty literal `term`. Omit
`window` to search the current generation, or supply one exact window.
The stock service exposes ordinary user and assistant text. Every hit
includes the part number, half-open UTF-8 byte offsets and a highlighted
snippet. The request can narrow the role, the half-open ordinal range
(`ordinals`), and the total encoded reply budget (`max_reply_bytes`).

Inspect both `next` and `coverage` on every response. When `next` is a
string, pass it as `cursor` with the same query, including when `rows` is
empty. A null `next` with `complete` ends the search. A null `next` with
`source_unavailable` means some source data could not be examined. On
`Cursor_expired`, start again without a cursor. The typed OCaml entry point
is `Agent_client.Recovery_windows.query`.

### Read an exact recovery text range

To read beyond a snippet, negotiate `recovery.text_range` and call
`session.recovery.read_text` with its `citation`, original `part` index,
and half-open UTF-8 byte offsets `start` and `stop`. For an effective
item, also send the returned `preparation_revision`. Both offsets must
land on character boundaries. The default reply budget is 4 KiB. Set
`max_bytes` up to 16 KiB and continue at `next_offset` when present.
An empty range at a valid boundary succeeds. The host checks access again
when writing the reply. If the source changes in the meantime, submit a
fresh read against a currently visible citation. The typed client exposes `Agent_client.Recovery_windows.read_text`.

### Read an exact recovery original

Negotiate `recovery.asset_read` and call `session.recovery.read_asset` with
a currently visible **canonical** citation, the zero-based original
`part` index, and a zero-based byte `offset`. Start at offset zero.
Set `max_bytes` to change the 16 KiB default, up to 64 KiB. This works for
locally retained original documents and supported images in ordinary user
or assistant messages. The host can read an original of at most 8 MiB.
An ordinary rendered-text part may have no retained original. The method
reports `blob_unavailable` if no visible original is available for the
coordinate and `invalid_request` for an unsupported visible part.

The reply repeats the citation and part. It reports `kind` (`document`
or `image`), `media_type`, the full original `byte_length` and its lower-case
`sha256`, plus the actual `offset` and the chunk as canonical
`data_base64`. If `next_offset` is present, send it with the same citation,
part and the returned `sha256` as `expected_sha256`. An omitted next offset
marks the end. For a reassembled original, verify the complete byte count
and SHA-256 before consuming it. The typed OCaml client exposes decoded
chunk bytes through `Agent_client.Recovery_windows.read_asset`.

The original stays private to its owning session Store. A citation does
not grant access, and the host checks the same source revision and current
authority when delivering each reply. If the window expires or visibility
or authority changes, queued replies can fail and readers must not continue
under the previous authorization. This method reads retained bytes through
the session protocol without fetching an external URI.


### Read an exact shared recovery note

Use `recovery.note_shared_read` and `session.recovery.notes.read_shared` from the
current recipient attachment. This returns one explicitly selected live grant.
See [recipient reads](../development/recovery-note-shares.md#read-as-the-selected-recipient)
for the exact request and disclosure checks.
