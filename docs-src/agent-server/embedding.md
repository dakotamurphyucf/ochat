# Embed the agent core in OCaml

Use Core as the standard library and Eio for I/O, switches, fibers and resource
ownership. The installed libraries are `ochat.agent_protocol`, `agent_session`,
`agent_store`, `agent_server`, `agent_client`, `agent_transport_socket`,
`agent_transport_stdio`, `agent_transport_http` and `agent_transport_client`
with the `ochat.` prefix on each public library name.

`Agent_server.Embedded.start` accepts optional `~authoring_package_files` containing
absolute paths to [custom authoring packages](../guide/authoring-context-tool.md).
It validates and captures the complete set before creating a store, using the
same loader and host configuration as a daemon. Package text stays immutable for
the host's lifetime and is visible only through matching selected tool metadata.
This configuration does not grant tools or enable the gated extension rollout.

`~authoring_budget` configures documentation query defaults/ceilings and the total
automatic primer/preload budget. Construct it with
`Chat_response.Authoring_validation.context_budget`; the shared daemon host passes
it to native/helper queries, context insertion and delegated sessions. See the
[budget contract](../guide/authoring-context-tool.md#budgets-and-continuation).

Pass `~recovery_capacity` to `Embedded.with_local_host` or `Embedded.start`
to configure capacity for that host process. `Config_validator.load_recovery_capacity`
reads the same policy grammar as the daemon. An authenticated durable local owner
can then enroll a session with `Agent_client.Recovery_windows.enable` using
its current owner attachment and generation.
[Capacity file](configuration.md#local-recovery-capacity-file) ·
[Window operations](operations.md#local-recovery-windows).

## Client integration

Choose a Dune library for the role your process owns. Each client below
returns or borrows an `Agent_client.Connection.t` and can be linked without
session storage, dispatch, listeners, or the stdio gateway.

| Client role | Dune library | Entry point |
|---|---|---|
| Named Unix or HTTP daemon | `ochat.agent_transport_client` | `Agent_transport_client.Connection_profile.connect_checked` |
| HTTP RPC and SSE | `ochat.agent_transport_http_client` | `Agent_transport_http_client.Client.connect` |
| Unix socket | `ochat.agent_transport_socket_client` | `Agent_transport_socket_client.Client.connect` |
| Owned stdio subprocess | `ochat.agent_transport_stdio_client` | `Agent_transport_stdio_client.Client.with_spawned` |

The original `ochat.agent_transport_http`, `ochat.agent_transport_socket` and
`ochat.agent_transport_stdio` libraries still expose their server modules.
Their `Client` modules alias the same client implementations. The HTTP
library also retains its `Client_lifetime` alias. A program using
`Agent_transport_stdio.Gateway` still needs the combined stdio library.

A [saved profile](../../lib/agent_transport_client/connection_profile.mli)
contains a destination, an optional server pin and an optional HTTP
credential filename. Saving or loading a profile never reads the credential.
`connect_checked` performs Initialize and closes a mismatched connection.
The caller checks the authenticated principal and negotiated features before
using a matching connection.

The complete [compiled client](../examples/agent-server/clients/docs_example.ml)
and its [Dune dependencies](../examples/agent-server/clients/dune) demonstrate:

1. Load a bearer-token file through Eio only for HTTP.
2. Parse a Unix/HTTP endpoint with `Agent_transport_client.Endpoint.create`.
3. Connect inside an Eio switch with a bounded notification capacity.
4. Use `Agent_client.Connection.request` for typed commands and
   `next_notification` for asynchronous events, or the shared stdio gateway.
5. Close the connection in `Fun.protect` before leaving the switch.

Initialize explicitly before dispatch. Request/notification handling must not
assume a synchronous next-line response. The client projection/reconnect modules
maintain snapshots, stable identities and event cursors; rendering clients should
keep local drafts separate from server state. Blob downloads verify cursor,
length and digest before atomic installation.

## Embedded session host

`Agent_server.Embedded.start ~sw ~env options` creates the host and initial
session. Options specify absolute prompt/workspace/tool_dir/home context,
optional durable data root, start intent, permission profile, attachment mode and
event capacity. No data root means a private transient root. `data_root = Some`
does not change process-bound liveness into detached daemon liveness.

Trusted embedding applications can also pass `~daemon_options` to install the
shared daemon's provider adapter, policy, reviewer resolvers and runtime options.
The default remains `Daemon.default_options`. Embedded startup derives its host
identity from `data_root` even if those options specify another host, and applies
the configured attachment limit to each in-memory connection. It starts no network
listener. ChatML extensions are enabled by default, with individual tools selected
by the ChatMD definition and constrained by its execution authority. Durable
embedded hosts advertise the same five extension services as the daemon;
transient hosts omit persisted child delegation. An embedding application can
set `qualify_chatml_extensions = false` as a compatibility override, which also
suppresses extension discovery. This override has no CLI/configuration-file flag.

For new configured ChatML sessions, `Embedded.start`, `open_local_host` and
`with_local_host` accept `~root_invocation:Headless` or `~root_invocation:Ui`.
An explicit argument takes precedence over `daemon_options.root_invocation`;
omitting both uses `Ui`. The selected role supplies the real moderator interface
during project preparation and execution. Daemon catalog reloads retain the
host's selected role.

These convenience functions also accept `~project_sources`, using the existing
`Project_source_configuration.t` operator policy for external roots and Git
repositories. Omission permits local acquisition beneath the prompt's retained
original root. The normal source host validates and admits each configured grant;
project paths and captured artifact locations do not themselves grant access.
See the [project source host contract](../development/project-source-host.md).

Use `open_local_host` and `attach_retained` to attach an existing conversation.
Its saved code, inference target and UI/headless role remain authoritative even
when current host defaults differ or original source files have been removed.
The [embedded project tests](../../test/chatml_composition/embedded_project_tests.ml)
exercise both roles, explicit source grants, cold restoration and catalog reload.

`Embedded.start` initializes the Unix cryptographic RNG before allocating its
transient root or any session IDs. Callers do not need to initialize it first.
Older builds had a [local stdio startup defect](troubleshooting.md#local-stdio-rng-initialization)
when no data root was supplied.

Use `Embedded.session_id`, `attachment`, `connection`, or `connect` as documented
in its interface. Close each extra connection and finally `Embedded.close`;
the switch owns fibers/resources. The [embedded interface](../../lib/agent_server/embedded.mli)
and [offline embedded tests](../../test/agent_server_embedded_test.ml) contain
complete typed lifecycle examples with no real provider calls.

## Headless instruction controls

Use `Agent_client.Session_handle.instructions handle` for explicit selected
instruction inspection, discovery, capture, activation and removal. The returned
[`Instruction_controls`](../../lib/agent_client/instruction_controls.mli) view
borrows that handle's connection and current attachment; it has no mutable mirror
or automatic provider work. Current operator/session/root permissions remain
server checks. The existing public session projection exposes counts only.

The caller chooses a root/portable scope or ordered qualified skill members,
then explicitly discovers and captures them. `activate` takes that comparison
capture, the inspected generation/selection revision and a caller-retained key.
Keep the same request/key across a lost response or a new authenticated
attachment. An exact accepted retry returns the selection's original receipt;
generic command-receipt reconciliation does not apply. `refresh` never replaces
selected bytes. `remove` requires a current writer but can Clear without source
read permission. See the [operator instruction flow](../guide/admitted-instructions.md#explicit-operator-and-headless-client-controls).

## Daemon embedding

`Daemon.start` owns one durable data root and semantic services; it does not
start transport listeners. Supply validated config, launch `tool_dir`, home and
process identity inside the owning switch. Bind selected adapters to its
dispatcher/registry/authenticator/close callbacks. `Daemon.shutdown` drains and
releases locks; transport owners must close their own connections/listeners too.

`Daemon.options` supports named reviewer, deterministic policy and OAuth
resolvers, as well as a model-stream injection seam. Reviewer implementations
receive redacted invocation data and have immutable security revisions.
Unavailable implementations fail closed; an ID string is not a network endpoint
or downloaded program. OAuth validators return a typed principal with scopes.
Never reuse identity-sensitive state globally across daemon instances.

## Ownership and extension rules

- Session actors serialize state changes and durable commits. Do not mutate a
  store or runtime behind an actor's back.
- Workers execute blocking/model/tool work outside the actor and return results;
  cancellation must propagate through owned fibers and subprocesses.
- Schedulers own quota/start/job/timer capacity and release it on terminal/failure
  paths. A client disconnect is not a detached worker cancellation request.
- Snapshot/replay/live/export visibility uses the principal projection. A new
  adapter must not bypass it or cache unscoped results.
- Store operations return typed errors; preserve corruption versus missing/I/O
  distinctions rather than swallowing all failures as retryable absence.
- Fake provider/clock injection is useful for deterministic tests, not a claim
  that production providers or external MCP servers behave identically.

## API reference and source interfaces

The hosted documentation currently provides integration guides and library
architecture notes. Generated OCaml API pages are deferred for this release.
Use the linked public `.mli` interfaces for exact types, signatures, and lifecycle
contracts; the website's search covers the published guides and library notes.

Start with the [library overview](../lib/README.md) for the wider Ochat library
collection, including ChatMD, ChatML, tools, MCP, and retrieval. For agent hosting,
the map below pairs each architecture guide with a useful interface entry point.
The interface links open the repository source at the website's build revision.

## Library map

See the module inventories, ownership notes, and public interfaces:

- [Protocol](../lib/agent_protocol/architecture.doc.md) — [interface](../../lib/agent_protocol/command.mli).
- [Session actors and runtime](../lib/agent_session/architecture.doc.md) — [interface](../../lib/agent_session/session_actor.mli).
- [Store](../lib/agent_store/architecture.doc.md) — [interface](../../lib/agent_store/session_store.mli).
- [Daemon and authorization](../lib/agent_server/architecture.doc.md) — [interface](../../lib/agent_server/daemon.mli).
- [Client](../lib/agent_client/architecture.doc.md) — [interface](../../lib/agent_client/connection.mli).
- [Unix transport](../lib/agent_transport_socket/architecture.doc.md) — [interface](../../lib/agent_transport_socket/client.mli).
- [Stdio transport](../lib/agent_transport_stdio/architecture.doc.md) — [interface](../../lib/agent_transport_stdio/gateway.mli).
- [HTTP transport](../lib/agent_transport_http/architecture.doc.md) — [interface](../../lib/agent_transport_http/client.mli).
- [Endpoint composition](../lib/agent_transport_client/architecture.doc.md) — [interface](../../lib/agent_transport_client/endpoint.mli).

## Generate API documentation locally

With the project dependencies and `odoc` installed in your active OCaml switch,
run this from the repository root:

```sh
dune build @doc
```

Open `_build/default/_doc/_html/index.html` to browse the generated reference.
This step does not require model credentials. Generation can succeed with
unresolved-reference or markup warnings; local output is not a verified hosted
artifact. The checked-in `docs/` snapshot is historical and does not cover all
current agent libraries.

For the separate installed-package and API-search workflows, see
[the development guide](../../DEVELOPMENT.md). Those workflows have their own
dependencies and, for semantic indexing, provider requirements.

## Host ownership and operator-only opening

`Embedded.open_host` owns a host independently of session creation. Its explicit
`Daemon.Operator_only` startup mode opens the selected root and immutable catalog
reader, while constructing stopped scheduler services and admitting no session
creation, attachment, runtime activation or execution. Recovery-required index
markers remain intact until an executable host completes reconciliation.
Capabilities describe this restriction. Provider operator services can consume
this host seam without creating a conversation; account credential-store locking
remains separate from session-root ownership.

Durable trusted-local compositions load a stable private operator identity under
the exclusively owned root before runtime construction. The root and identity
file must belong to the current OS user, have no group/other permissions and pass
native descriptor validation. Identity decoding uses the validated descriptor
and a 4096-byte limit. This is the existing compiled trusted-local scope grant,
not a new network authentication mechanism or a configurable account grant.
Unsupported or unrecognized existing roots are preserved and rejected.

`Embedded.start` remains the convenience composition that opens an executable
host, creates a session and attaches. Durable data does not keep process-bound
work running after the embedding process exits. `connect_host` returns a typed
error after host closure; the older `connect` convenience API requires an open
host.

A subscribed session handle claims the connection's exclusive notification lease
before sending create or attach. A second subscribed handle must use another
connection. Handles attached with `subscribe=false` may share the connection;
they perform requests and renew their own attachment leases without consuming
notifications or updating projections from events. Closing an unsubscribed handle
does not release the subscribed handle's notification ownership. Switch
release, cancellation and close release the lease; an outstanding notification
read is cancelled and joined before replacement ownership is admitted. Notification
ownership has a separate mutex from synchronous request serialization.

The local operator record uses a validated opened host-directory capability for
child lookup and atomic publication. Record ownership, type, permissions and
bounded decoding use the same file descriptor. The configured root anchor and OS
account are trusted; this policy does not promise isolation from an adversary
already controlling the same account. The session-root ownership lock remains
separate from any provider credential-store lock.
