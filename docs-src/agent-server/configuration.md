# Agent-server configuration

The [source appendix](operator-contracts.md) contains the complete current config
record, scope names and HTTP validation contract. It is checked against source;
the annotations below explain operator-facing behavior and defaults.

Use an absolute `-config` path. Relative paths within the file resolve against
its directory, not the workspace or shell cwd. Unknown fields and duplicate
sections fail closed. Config validation reads referenced sources; it does not
execute tools or start a listener.

Start with the [generated private example](../examples/agent-server/README.md).
The annotated example below uses deployment placeholders and is not runnable
until those paths exist.

## Complete version 1 example

```lisp
(version 1)

(server
 ((data_dir /var/lib/ochat)
  (unix_socket /run/ochat/agent.sock)
  (shutdown_grace_ms 30000)
  (max_attachments_per_session 1024)
  (subscriber_queue_capacity 512)
  (http
   ((enabled true)
    (address 127.0.0.1)
    (port 8787)
    (require_auth true)
    (static_tokens_file /etc/ochat/http-tokens.sexp)
    (max_connections 1024)
    (idle_connection_timeout_ms 300000)))
  (event_retention
   ((completed_stream_ms 3600000)
    (response_artifact_ms 3600000)
    (max_events_per_session 100000)))
  (durability
   ((journal_flush each)
    (journal_flush_ms 50)
    (snapshot_every_events 100)
    (snapshot_every_ms 5000)))
  (job_limits
   ((daemon_total 16)
    (per_principal 8)
    (per_prompt 8)
    (per_workspace 8)
    (per_session 4)
    (per_kind 16)
    (max_nested_depth 8)))
  (unsafe_allow_unauthenticated_remote_http false)))

(workspaces
 (((id project)
   (source (physical /srv/projects/example))
   (access shared_write)
   (conflict_domain example-project)
   (prompt_limits
    (((prompt coding)
      (max_root_agents 4)
      (overflow queue)))))
  ((id disposable)
   (source
    (temporary
     ((location session_dir)
      (cleanup on_session_delete))))
   (access exclusive)
   (prompt_limits
    (((prompt coding)
      (max_root_agents 1)
      (overflow reject)))))))

(prompts
 (((id coding)
   (path /etc/ochat/prompts/coding.chatmd)
   (description "Coding agent")
   (allowed_workspaces (project disposable))
   (permission_profile interactive)
   (enabled true))))

(permission_profiles
 (((id interactive)
   (tool_default ask)
   (approval_timeout none)
   (approval_fallback deny)
   (manifest_authorization require_grant))))

(manifest_grants ())
```

Unknown sections and fields fail validation. Prompt files, imported ChatMD
sources, physical workspace directories, cross-references, authentication
files, and configured identifiers are validated before startup.

## Server configuration

`data_dir` is the daemon-owned durable store. It contains server identity,
session metadata, journals, snapshots, prompt artifacts, blobs, audit data,
exports, and indexes. Only one daemon process may own it. Store and session
lock contention returns a typed error; library code does not terminate the
process to resolve contention.

### Recurrence planning and execution

`recurrence_automation` selects the principal and exact controller sessions that
may plan future occurrences. `recurrence_execution` separately selects the
principal, each controller's allowed existing targets, and whether it may launch
its authorized captured child. A planning grant alone does not dispatch work.
Configure both on a daemon that executes recurring automation. Each principal and
target still needs the runtime's ordinary current permissions.

For a controller that creates only captured workers, these fields can appear in
`server` after you replace the example principal and controller with their actual
IDs:

```lisp
(recurrence_automation
 ((principal_id pri_example_operator)
  (controllers (ses_release_notes))))
(recurrence_execution
 ((principal_id pri_example_operator)
  (controllers
   (((session_id ses_release_notes)
     (existing_targets ())
     (captured_children true))))))
```

Both fields accept an optional UTC `expires_at` value. Calendar planning uses the
optional `zone_directory` under `recurrence_automation` with its explicit source
and finite UTC coverage. Fixed intervals do not need a zone directory. See
[recurring automation](recurring-automation.md) for timing, target capture,
retained outcomes and the behavior of stopped or unavailable hosts.

`authoring_packages` optionally lists version-1 JSON files of custom documentation
packages. Paths resolve relative to this configuration, and validation captures
the complete file contents. See the [authoring package format](../guide/authoring-context-tool.md).
The field defaults to an empty list. Package files do not enable extension tools
or grant execution authority; package visibility still depends on selected tool
metadata. Explicit reload of changed package contents requires a restart, even
when filenames remain the same. The active snapshot stays unchanged on failure.
Daemon and embedded hosts provide authoring services by default for selected tools.

`authoring_project_access` declares explicit read grants for configured
`project_sources.external_roots` and selected Standard Project contracts. Each
`read_grants` row pairs one root with an authenticated `principal_id` and its
`authentication_kind`; each `selections` row maps an exact portable project
member and Entry or Library environment request under that root to one of
`one_off_v1`, `tool_v1`, `developer_tool_v1`, `moderator_v1` or
`delegated_moderator_v1`. Root paths resolve relative to this configuration.
The field is bounded, rejects duplicate or unknown roots/requests, and requires
a restart when changed. The daemon binds it to the exact opened source host and
installs native Project and selected ChatMD semantic methods alongside the
default supplied-document, lexical and assistance methods. A configured root
without an exact read grant for the actor grants no authoring source read; each
request rechecks both original and current actors. Explicitly disabling the
authoring host while configuring this field is a startup conflict. An Entry
selection checks a Project context; a selected script in a host ChatMD document
needs its own Library selection for that project and environment. Standard
targets retain finite contract, source, parser, compiler and result allowances.
This policy opens no additional root and grants no tool or execution permission.
For example, these fields can appear together in `server` after replacing the
root and principal with the deployment's actual values:

```lisp
(project_sources ((external_roots (./projects))))
(authoring_project_access
  ((read_grants
     (((root ./projects)
       (principal_id pri_example_operator)
       (authentication_kind unix.peer))))
   (selections
     (((root ./projects)
       (project chatml.project.json)
       (request (entry ((name main) (environment prod))))
       (target one_off_v1))))))
```

`authoring_upload_access` independently installs durable bundle upload. Its
`mode` is `upload_only` or `augment_core`; the latter keeps the installed core
and native authoring methods on the same service and Store. Each authenticated
principal and authentication kind needs separate `upload_write`, `publish`,
`bundle_read`, and `rebind` grants for those operations. Write alone cannot
seal or publish a bundle, and reading a published bundle does not permit
rebind. A `selections` row maps an exact manifest Entry or Library request and
environment to a Standard target. A manifest cannot grant its own target,
native source read, or access to a parent context. A parent-bearing upload is
unavailable unless the host installs a separate physical parent policy.
Changing this field requires a restart; the active configuration is never
partly replaced. For a fresh, parentless upload-only service:

```lisp
(authoring_upload_access
  ((mode upload_only)
   (grants
     (((principal_id pri_example_operator) (authentication_kind unix.peer)
       (operation upload_write))
      ((principal_id pri_example_operator) (authentication_kind unix.peer)
       (operation publish))
      ((principal_id pri_example_operator) (authentication_kind unix.peer)
       (operation bundle_read))
      ((principal_id pri_example_operator) (authentication_kind unix.peer)
       (operation rebind))))
   (selections
     (((principal_id pri_example_operator) (authentication_kind unix.peer)
       (request (entry ((name main) (environment prod))))
       (selected_environment prod) (target tool_v1))))))
```

Configured Standard contracts are admitted once per distinct target under
finite per-target and aggregate conversion limits. When native authoring and
upload are both configured, they share that immutable contract cache. Upload
budgets remain finite at each request and publication boundary.

`server.developer` is an explicit opt-in for the daemon's Developer command
service. Its source/target/principal rows and capacity are comparison policy;
they reuse the Authoring read or upload grants above, authenticated method
scopes, the native permission profile and the same Standard contract cache.
The [complete `server.developer` field example](../design/chatml-developer-runtime.md)
selects a supplied ChatMD script and a bearer principal. Omitting the field
leaves Developer methods unavailable. See the
[captured development workflow](../guide/chatml-development-workflow.md) for
source selection, Check, Fixture/Live and explicit REPL Task driving.
Local `--local` policy-file setup has
its own integration path and is not implied by this daemon setting.

### Scoped external session helpers

`server.session_helpers` optionally grants a named shell tool access to the same
caller-scoped session services used by the native session tools. It defaults to
`[]`; declaring a shell tool alone grants no management channel. This configuration
path uses the normal daemon runtime and does not require a custom OCaml host.

For example, add the following field to `server`. The paths and digest are
deployment placeholders. Keep the daemon configuration itself, store, socket and
credentials outside the public helper directory and platform support directories.

```lisp
(session_helpers
 (((tool_name session_bridge)
   (executable /srv/ochat-helper-public/ochat-agent-helper)
   (executable_sha256 REPLACE_WITH_EXECUTABLE_SHA256)
   (arguments ())
   (operations (create send read status wait stop reference validate))
   (read_roots (/srv/ochat-helper-public))
   (environment
    ("PATH=/bin:/usr/bin" "PAGER=cat" "GIT_PAGER=cat" "TERM=dumb" "NO_COLOR=1"))
   (private_paths (/srv/ochat-private/provider-credentials))
   (max_request_bytes 16777216)
   (max_response_bytes 1048576)
   (max_requests 128))))
```

The tool must separately declare a fixed shell command, supplied stdin, a required
verified sandbox, no networking or privilege changes, and read-only capabilities
within these roots. The normal manifest, shell policy and approval rules still
apply. This field neither adds the tool to an agent nor expands its inherited
tool/file authority. Native session tool registrations are unnecessary.

The optional `ochat-agent-helper` executable accepts one compact JSON envelope on
stdin: `{"version":1,"operation":"status","arguments":{"session_id":"…"}}`.
Its stdout is the shared JSON invocation outcome; diagnostics go to stderr. It
uses only the private request/response pipes lent to that shell invocation, with
no daemon socket discovery or credential fallback. Persisted children survive
normal helper exit. Ochat does not launch this executable unless the author
chooses this external extension route; native tools use in-process services.

Every helper policy requires the tool name, executable path and SHA-256, nonempty
operation list, nonempty read roots and exact permitted `NAME=value` environment
entries. `arguments` and `private_paths` default to empty lists. The three frame
limits default to the values above; they are positive, and request/response byte
limits must leave room for framing. `reference` and `validate` grant read-only
authoring assistance separately from lifecycle mutation. Operation names,
unknown/duplicate fields and duplicate tool grants are validated at configuration
load. Policy changes require restart and invalidate old authored resource bindings.

The final executable digest and argv, cwd, resolved read roots and every actual
environment entry are checked at dispatch and before disclosure. No write roots
are allowed. Configured directory symlinks are resolved and rechecked. The policy
rejects overlap with the daemon configuration, data directory, control socket,
HTTP token file and additional `private_paths`, including through either supported
sandbox's implicit platform roots. For this extension route, credentials or the
daemon config under `/etc`, `/usr` or another implicit readable platform directory
must move to a private location. The operator remains responsible for keeping
other secrets out of the explicitly shared directories and environment values.
Unavailable confinement or a changed boundary fails closed; no unconfined fallback
is provided. Trusted OCaml hosts may instead supply callback grants, but cannot
combine them with configured grants in the same daemon.

### Local context capacity

The stock daemon defaults to `off` when `server.recovery_capacity` is omitted.
A configured host must also see the session's durable opt-in before it makes
capacity available. An authorized owner can opt in through
`session.recovery.enable` with the current attachment and generation. Restart
preserves that opt-in. Reading retained recovery history remains governed by its
own source and access checks.

Add the following member inside `server` to declare limits for a specific
target. The numbers are example host policy values. Set them to the limits you
have qualified for the selected encoder and deployment.

```scheme
(recovery_capacity
 ((mode manual)
  (host_total 8192)
  (targets
   (((prompt smoke)
     (profile first-party-openai-responses)
     (model gpt-4.1)
     (encoder openai_responses_v1)
     (total 16384)
     (input 6000)
     (output 500)
     (session_total 7000)
     (omitted_output_default 60)
     (checkpoint_reserve 512)
     (warning_lead 256)
     (estimate_margin 100))))))
```

| Field | Effect |
| --- | --- |
| `mode` | `off` disables capacity. `manual` permits an opted-in session to use it. `automatic` lets the stock foreground worker start a fresh local window at the configured limits. The session must have recovery windows enabled and its resolved target must match a qualification. An unmatched target or a worker without rollover support reports effective `manual`. |
| `host_total` | Required positive total-token ceiling in `manual` or `automatic`. Each qualified target's effective total is also bounded by its declared total and optional session ceiling. |
| `targets` | Up to 32 qualifications with distinct prompt names. An omitted or empty list leaves numeric policy unavailable. |
| `prompt`, `profile`, `model`, `encoder` | The named prompt and the expected resolved profile, model and encoder. The stock adapter currently qualifies `openai_responses_v1`. |
| `total`, `input`, `output`, `session_total` | Required positive target total and optional positive caps for input, output and session total, all in tokens. |
| `omitted_output_default` | Optional positive reservation for requests with no output limit. A prepared request's explicit limit takes precedence. |
| `checkpoint_reserve`, `warning_lead`, `estimate_margin` | Required positive tokens for checkpoint planning and the early-warning threshold, plus a required nonnegative margin for estimator uncertainty. Configuration validation checks the reservations against the effective input bound. |

At startup the server captures the target from the named, ready prompt through
the same inference policy used to create sessions. It registers a numerical
policy only when the declared profile, model and encoder match and the target
resolves. The policy applies to the entire captured target, including profile
revision, routing and effective settings. If a target is unavailable, or an
opted-in session later selects a different target, capacity remains manual
without a numeric policy. Startup rejects ambiguous qualifications that resolve
to the same target. An explicit `((mode off))` is also valid.

The OpenAI Responses adapter estimates tokens from the actual prepared input
encoding. The estimate identifies its coverage and reports unknown when an
input component cannot be counted. The host and target limits are local
declarations and the estimate does not describe provider billing or account
entitlement. Capacity reporting requires an admitted preparation in the
current session. The authored capacity tools still require their normal
selection and authority.

Use `-validate-only` to check configuration shape and token bounds. Actual
prompt and target qualification occurs during startup. Changes to
`server.recovery_capacity` take effect on restart.

### Local recovery capacity file

For `ochat chat-completion` or `chat-tui --local`, pass the record inside the
daemon's `recovery_capacity` setting as a standalone S-expression. For example,
this file sets a host ceiling and leaves the target list empty:

```sexp
((mode manual) (host_total 8192))
```

Pass its path with `-recovery-capacity-file FILE`. To qualify automatic
operation, use the same target fields as in the daemon example above, set
`prompt` to `embedded.prompt`, and match the actual selected provider profile
and model. The file applies for the lifetime of the local process. Window
capture belongs to the durable session and is selected with `-enable-recovery`.

### Other server settings

`unix_socket` is always enabled. Its parent directory must already be private,
owned by the effective user, and not writable by other users. Startup probes
an existing socket before removing a stale node. Unix clients authenticate
from same-user peer credentials and receive a stable UID-derived principal.

`shutdown_grace_ms` is the configured bound for graceful process shutdown.
The current daemon stops schedulers, cancels loaded foreground work, writes a
consistent checkpoint for every loaded durable session, closes subscribers,
and releases session and data-root locks. Crash recovery classifies any
committed nonterminal work as interrupted rather than silently rerunning an
uncertain side effect.

`max_attachments_per_session` limits all attachments across all clients.
`subscriber_queue_capacity` bounds each live subscriber. Slow subscribers are
closed without blocking the agent; clients recover through durable replay or
a replacement snapshot.

`max_events_per_session` bounds the in-memory durable replay window and is the
`maximum_events` advertised during initialization. `response_artifact_ms` bounds
raw response-artifact lifetime. The legacy `completed_stream_ms` spelling is
accepted only as the default for an omitted `response_artifact_ms`; it does not
retain or enable replay of live deltas. Session synchronization recovers through
durable events and snapshots, not a completed-stream replay API. The maintenance service removes
expired response files with Eio without following symbolic links. Journals are
pruned only behind an installed snapshot. Snapshot retention keeps the current
checkpoint and one validated fallback. Journal pruning uses the older retained
checkpoint's transaction sequence, so a truncated current snapshot can still
recover through the fallback and subsequent committed transactions. Each
checkpoint seals a nonempty journal segment; repeating this for an empty segment
does not create additional segments. These operations run under the session's
serialized writer and do not race journal appends.

Durability modes are:

- `each`: synchronize every accepted transaction before acknowledgement.
- `interval`: group synchronization according to `journal_flush_ms`.
- `unsafe_buffered`: acknowledge buffered writes without a persistence
  guarantee; use only when loss after process or host failure is acceptable.

Snapshots are considered after either `snapshot_every_events` committed events
or `snapshot_every_ms`. Graceful shutdown also requests an actor-serialized
checkpoint so state and its transaction hash cannot be paired across a racing
commit.

Job limits are enforced hierarchically for daemon, principal, prompt,
workspace, session, kind, and nested job depth. Capacity is acquired before a
job is claimed and released for every terminal or failed-start path.

## Workspaces

A physical workspace uses an existing canonical directory and is never
deleted by session cleanup. A temporary workspace is created by the server for
one session:

- `location system_tmp` creates it under the system temporary area unless a
  `managed_root` is configured.
- `location session_dir` creates it inside the durable session directory.
- `cleanup on_session_stop`, `on_session_delete`, or `retain` controls the
  lifecycle of server-managed temporary data.

Workspace access modes are:

- `read_only`: a runtime-level read-only workspace contract.
- `shared_write`: multiple eligible root sessions may use the same conflict
  domain concurrently.
- `exclusive`: one running root session may hold the conflict-domain lease.

`conflict_domain` lets multiple configured workspace entries share one quota
or exclusivity identity. If omitted, the resolver derives a stable identity
from the canonical workspace.

Each prompt/workspace pair may set `max_root_agents` and choose `reject` or
`queue` overflow behavior. Queued starts are fair across sessions and survive
client disconnect because desired lifecycle is durable.

The workspace only determines `${workspace}`. Other ChatMD variables remain:

| Variable | Meaning |
|---|---|
| `${tool_dir}` | Directory where the daemon or embedded host was launched. |
| `${workspace}` | Resolved configured physical or temporary workspace root. |
| `${prompt_dir}` | Directory containing the pinned root ChatMD prompt. |
| `${source_dir}` | Directory of the declaring ChatMD source, including imports. |
| `${session_dir}` | Current durable session data directory. |
| `${cache_dir}` | Current session cache directory. |
| `${home}` | Effective user's home directory supplied to the runtime. |

## Prompts and pinned revisions

A prompt entry names one root ChatMD file, its allowed workspace IDs, and its
permission profile. Disabled prompts remain visible but cannot create new
sessions. `runtime_policy` is an optional stable host policy identifier.

At catalog preparation, Ochat expands and validates the ChatMD source closure,
including imported ChatMD and external ChatML scripts, and stores a content
addressed prompt artifact. A durable session pins that artifact and its
permission profile revision. Restart uses the pinned artifact, not whatever
currently exists at the live source path. Catalog reload affects future
sessions; explicit prompt upgrade or rebuild changes an existing session.

A prompt administrator can set `(document_originals retain)` in a prompt entry
to retain original bytes for that definition's installed local captured
documents. The default, `(document_originals rendered_only)`, preserves the
rendered text of `<doc local capture>` without storing the original. The
setting applies to the installed root and its imported message declarations.
Originals are stored in a private pool owned by the immutable prompt revision.
They are outside the authored source tree and the public prompt and blob APIs.
Their optional custody failures leave the rendered revision readable. Removing
the setting on catalog reload denies new reads of that revision's originals.
This setting does not enable session recovery windows.

The operator is responsible for exposing only prompt/workspace combinations
whose declarations and permission profiles are safe together. Selecting a
workspace does not grant filesystem, process, network, or tool authority.

## Permission profiles

`tool_default` supports:

- `deny`: reject tool invocations.
- `allow`: trusted automation compatibility mode.
- `ask`: request an authorized client response when one is attached.
- `policy`: use the installed deterministic policy evaluator.

An approval timeout may be disabled with `(approval_timeout none)` or set with
`approval_timeout_ms`. Fallbacks are `deny`, `allow`, `allow_if_policy`,
`(model_reviewer ID)`, or `(external_reviewer ID)`. Missing, throwing,
malformed, or unavailable reviewer implementations fail closed. Reviewer
implementations are host-injected and security-revisioned; the stock daemon
binary does not invent a reviewer from an ID. Every model or external review
is represented by a session-owned, non-redeliverable durable job. The reviewer
receives only a redacted invocation, and its terminal job and permission
resolution are committed before tool execution resumes. The same path handles
unattended decisions and interactive approval timeouts.

Manifest authorization is `deny`, `assume_authorized`, or `require_grant`.
`require_grant` requires an exact persisted session grant or an operator
bootstrap grant matching prompt ID, workspace ID, authenticated principal,
prompt source SHA-256, and canonical shell-manifest SHA-256.

Shell authorization remains enforced by Shell_runtime. The generic permission
gate delegates shell tools so one invocation cannot produce duplicate generic
and shell approval prompts. Permission requests, resolutions, durable grants,
revocations, and redacted security events are actor-owned durable state.

## Operator manifest grants

An optional grant record has this shape:

```lisp
(manifest_grants
 (((id coding-production-v1)
   (prompt coding)
   (workspaces (project))
   (manifest_sha256 HEX_SHA256)
   (source_sha256 HEX_SHA256)
   (principals (pri_EXPLICIT_PRINCIPAL_ID)))))
```

An empty `principals` list matches any authenticated principal that otherwise
has permission to create the session. Grants authorize only the exact compiled
source and manifest hashes. Editing the prompt invalidates the bootstrap match;
it does not silently extend old authority.

## HTTP authentication

HTTP is disabled by default. Authenticated listeners may use one or more of:

- a static hashed bearer-token file;
- an instance-scoped OAuth bearer validator selected by ID; or
- identity asserted by an explicitly trusted reverse proxy.

The stock executable supports static bearer files and trusted reverse-proxy
headers. An `oauth_validator` ID requires an application embedding
`Agent_server.Daemon.start` to supply the matching resolver; startup fails
closed if no implementation is installed.

Unauthenticated loopback mode requires `require_auth false`. Binding an
unauthenticated non-loopback address additionally requires the conspicuous
`unsafe_allow_unauthenticated_remote_http true` override. `server.info` reports
when anonymous HTTP development authentication is active.

### Static token file

The file is one S-expression list. It stores SHA-256 digests, never plaintext
tokens:

```lisp
(((token_sha256 0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef)
  (principal_id pri_example_operator)
  (scopes
   (prompt.list
    workspace.list
    session.create
    session.transcript.read
    session.message.send
    session.own
    permission.respond
    security.read
    grant.manage
    audit.read
    session.stop
    session.delete
    configuration.admin
    diagnostics.read))
  (attributes ((team platform)))
  (expires_at none)))
```

Generate a strong token through an operating-system CSPRNG, deliver the raw
token only to the client, and place its lowercase hexadecimal SHA-256 in this
file. The daemon loads token records through Eio, compares digests in constant
time, and keeps authentication state instance-local.

### Trusted reverse proxy

```lisp
(reverse_proxy
 ((trusted_addresses (127.0.0.1 ::1))
  (principal_header x-ochat-principal-id)
  (scopes_header x-ochat-scopes)))
```

The direct TCP peer must exactly match a configured address before asserted
headers are considered. Identity headers from untrusted peers are ignored.
The principal header contains one protocol principal ID; scopes are separated
by commas or ASCII whitespace. Missing halves, empty values, duplicate headers,
unknown scopes, and duplicate scopes fail authentication.


## Defaults and validation

| Field | Default / constraints |
|---|---|
| `version` | Required; 1 |
| `server.data_dir`, `server.unix_socket` | Required paths; socket parent must be private |
| `http.enabled`, `address`, `port` | false, 127.0.0.1, 8787; valid TCP port |
| `http.require_auth` | true |
| `http.static_tokens_file`, `oauth_validator`, `reverse_proxy` | Absent; authenticated HTTP needs an installed authentication path |
| `http.max_connections`, `idle_connection_timeout_ms` | 1024, 300000; positive |
| `shutdown_grace_ms` | 30000 |
| `max_attachments_per_session`, `subscriber_queue_capacity` | 1024, 512; positive |
| `event_retention.completed_stream_ms`, `response_artifact_ms` | 3600000; artifact default follows completed-stream setting |
| `event_retention.max_events_per_session` | 100000 |
| `durability.journal_flush` | interval |
| `durability.journal_flush_ms` | 50 |
| `durability.snapshot_every_events`, `snapshot_every_ms` | 100, 5000 |
| `unsafe_allow_unauthenticated_remote_http` | false |
| `prompt.enabled` | true |
| `workspace.prompt_limits` | Empty; explicitly configure root-agent limits for bounded admission |
| `prompt_limit.overflow` | reject |
| `temporary.cleanup` | on_session_delete |
| `approval_timeout` | none unless configured; do not also set `approval_timeout_ms` |
| `approval_fallback` | deny |
| `job_limits.daemon_total`, `per_kind` | 16 each; positive |
| `job_limits.per_principal`, `per_prompt`, `per_workspace` | 8 each; positive |
| `job_limits.per_session`, `max_nested_depth` | 4 and 8; depth may be zero |

The [validated configuration types](../../lib/agent_server/config.mli) enumerate
all fields. The [validator](../../lib/agent_server/config_validator.ml) defines
accepted syntax, units, ranges, defaults, and diagnostic remediation; a field
being optional in an internal record does not invent a new public config key.

## Reload and limits

All changes to the `server` record require restart, including auth/listener,
storage, durability, retention, queues and job limits. `SIGHUP` may transactionally
reload catalog workspaces/prompts/profiles/operator grants. Existing sessions
retain their pinned revisions; see [operations](operations.md).

The daemon also polls the config file every second and attempts reload when its
mtime increases. Editing the config is therefore a live change, not staging for
a later signal. Prompt/import-only edits require `SIGHUP` (or an explicit config
reload); the watcher does not monitor their timestamps. See the operations guide
for rejected candidates and timestamp limitations.

The stock HTTP binary additionally supplies fixed limits: 16 MiB RPC bodies,
128 batch envelopes, 16 concurrent batch dispatches, and 1024 outgoing entries.
They are not additional S-expression fields. The embedded host has its own
explicit defaults; do not infer them from this daemon table.

A reviewer, deterministic policy or OAuth resolver ID selects a host-injected
implementation; the stock binary does not download or synthesize one. See
[embedding](embedding.md) and [permissions](permissions-and-security.md).

## Session model and reasoning choices

The optional `server.configuration_choices` field advertises approved model and
reasoning combinations for a captured adapter and logical provider profile.
For example, add this field inside the daemon's existing server record:

```sexp
(configuration_choices
 (((adapter openai.responses)
   (profile first-party-openai-responses)
   (choices (((model gpt-4.1))
             ((model o4-mini) (reasoning_effort low))
             ((model o4-mini) (reasoning_effort high)))))))
```

Use model identifiers approved for the selected deployment. This declaration
does not discover or verify model entitlements. The actual host validates each
candidate against the selected binding, retained inputs and adapter
preparation. Without an effort, the model choice retains the selected settings.
An effort can be `none`, `minimal`, `low`, `medium`, `high` or `xhigh`, subject
to adapter support. The host preserves an existing supported reasoning summary
and omits an effort choice if the existing setting contains unknown members.
Each adapter/profile group may declare up to 16 distinct choices, with up to 32
groups. The policy is read at host startup.

For OChat Desktop's This Mac runtime, the same field goes at the top level of
the trusted file passed with `--local-catalog`. It may appear by itself or with
the catalog's workspace and prompt sections. Embedded callers can provide the
validated declaration to `Embedded.Local_catalog.create` or use the normal
configured host entry point. Without declarations, configuration inspection
and existing configuration updates remain available.

When an operation can still append history, the host only offers and accepts
configuration changes that can retain its future output. The built-in Responses
adapter preserves the captured model and provider binding for that interval, so
compatible reasoning settings can change without affecting the active request.
Once the operation settles, a different model may be selected when the retained
history passes that model's replay policy. Captured provider output can restrict
model changes even after completion.

## Compatible provider configuration choices

The trusted local runtime host can load immutable session profile choices from
an explicit absolute `OCHAT_PROVIDER_PROFILE_CHOICES` filename. The daemon, standalone
CLI and local provider command composition use the same loader. The file is
bounded to 1 MiB, at most 128 total canonical profiles and choices, and bounded
JSON depth/nodes. Invalid or missing configured files fail host composition.

```json
[
  {
    "id": "openai-short",
    "credential_owner": "first-party-openai-responses",
    "revision": "short-v1",
    "defaults": {}
  }
]
```

Each choice has a distinct ID and explicit configuration revision. Defaults use
existing named Responses settings; unknown/duplicate settings or malformed
values reject. Choices inherit the canonical owner's exact provider account,
endpoint, credential binding, capabilities and qualified transport/replay
policies. This file cannot declare credentials, accounts, endpoints, capability
expansions or alternate billing. Changes require host restart; a restored target
whose choice is absent fails unavailable without selecting a default profile.

A choice referencing an approved OAuth template remains unavailable until the
canonical mapping has a verified account. The host does not guess identity from
this declaration. Canonical disable/removal and credential epoch changes apply
to every choice. Credential enrollment, login, logout and environment
configuration remain canonical operations; a choice owns no second credential
lifecycle. Provider operator status and default selection inventory remain the
canonical profiles, while session profile choices are named by this trusted file.
Inference authorization must independently allow both the requested choice and
its canonical owner. Session profile mutation also requires its normal writer
and provider selection authority; declaring a choice grants no client scope.

`session.configuration_update` can select a compatible choice once that method
is installed. A different profile, including a choice that shares the current
credentials, can be selected after the active operation settles if its replay
policy accepts the retained history. `session.configuration_get` inspects
selected intent and the current request capture without selecting a different
profile. An explicit model/settings patch controls request intent. Changing the
profile ID alone does not promise to replace existing captured settings with all
profile defaults. The exact paid account/endpoint/binding guard still applies.

A choice's effective configuration revision binds its declared revision and the
canonical configuration revision. Saved choice targets reject a changed logical
view on resolve or recapture; refresh the selected choice explicitly through the
configuration mutation. This prevents changed inherited capabilities/policies
from silently becoming a different saved choice. Canonical saved revisions retain
their existing captured-default provenance contract: compatible canonical
resolution preserves saved settings while checking current capabilities and
credential authority. A failed multi-view publication disables all shared bridge
views until the bridge is reconstructed; subsequent mapping publication cannot
clear that failed authority.

Named `max_output_tokens` defaults, when authored, must satisfy the Responses
codec's minimum of 16 tokens; for example use `"max_output_tokens": 32` rather
than a smaller positive integer. The configured filename is trusted host input;
remote provider commands do not forward a client-local file into the daemon.
