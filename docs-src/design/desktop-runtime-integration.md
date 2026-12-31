# Desktop runtime integration

The first OChat desktop slice exercises one real local session on macOS Apple Silicon.
It uses the qualified GPUIO `v0.1.0-preview.2` source at
`ac6f67de76be298e7e79f4796d1292c0a4b1bb83`. The linked release probe
establishes dependency and runtime compatibility. Product acceptance also exercises
session history, live messages and tool activity, submit, cancel, reconnect, and clean
shutdown. Complete macOS acceptance precedes final Linux x86-64 and ARM64
qualification. [GPUIO preview qualification](../development/gpuio-preview-qualification.md)

The [desktop interface specification](desktop-ui/README.md) defines the approved visual and interaction targets for the native workbench.

## Execution and resource ownership

```text
OS main thread     GPUI owns windows, retained trees and native input/IME
                     | events                   ^ view transactions
Eio UI domain      Bonsai and window bindings   | public GPUIO effects
                     | typed command intents    ^ bounded view state
App service scope  Session controller --> Reconnect --> subscribed Connection
                     ^                        |             |
                     +--- ordered Projection <-+-------------+
                                                           |
OChat runtime host  Session actor, store, tools, provider credentials and jobs

Window close   Retire the view binding, native resources and window work
App shutdown   Fence admission, detach/close clients, release owned host,
               then request GPUIO shutdown and let the runner join its worker
```

Start through `Gpuio_eio.App.run`. GPUIO runs the native application on the
OS main thread and owns the OCaml Eio UI domain, asynchronous event bridge and
native disposal. Construct Bonsai views from values; schedule effects and
yielding service work through the owning Eio domain. A window's scope owns its
subscriptions to view state, input controller and pending UI work. An
application service switch owns session connections and the embedded host.
`Scope.on_cancel` only invalidates or signals. Cleanup that can yield belongs
to an Eio owner. Measure responsiveness under history and event load. Fibers
share their domain's CPU. If host work starves the UI domain, isolate measured
pure work or qualify an owned local host over the existing Unix socket.
[Published runtime layers](https://github.com/dakotamurphyucf/gpuio/blob/ac6f67de76be298e7e79f4796d1292c0a4b1bb83/docs/api-layers.md),
[GPUIO window and app API](https://github.com/dakotamurphyucf/gpuio/blob/ac6f67de76be298e7e79f4796d1292c0a4b1bb83/lib/eio/app.mli),
[GPUIO scope](https://github.com/dakotamurphyucf/gpuio/blob/ac6f67de76be298e7e79f4796d1292c0a4b1bb83/lib/eio/scope.mli)

Start the real local runtime with `Agent_server.Embedded.open_local_host` or
its lexical `with_local_host` bracket. Open a caller-owned physical connection
with `connect_host`, on the host's domain. Reuse OChat workspace admission,
permissions and configuration. Named daemon targets can use the same service
boundary via initialized `Connection_profile.connect` (Unix socket or HTTP).
The Desktop hosts library links `ochat.agent_transport_client`, which selects
the HTTP or Unix client without importing the daemon. For an owned stdio
child, link `ochat.agent_transport_stdio_client` and use the lexical
`Agent_transport_stdio_client.Client.with_spawned` bracket and its bounded
reader and reap rules. A named profile identifies a destination. Initialize
validates physical host identity and capability selection. Authority continues
to derive from the authenticated principal and current attachment on the host.
[Embedded host](../../lib/agent_server/embedded.mli),
[Named profiles](../../lib/agent_transport_client/connection_profile.mli),
[Owned stdio client](../../lib/agent_transport_stdio/client.mli)

For an explicitly configured catalog on This Mac, the local operator supplies
the original source pair and the additional named prompt and workspace entries
to `Embedded.Local_catalog.create`. Preserve the original pair when opening a
single-source store. Its configured names keep the existing definition and
workspace identities, and the host checks each new source against the retained
baseline for its own name. The same store, authenticated local operator and
controller lifecycle are used through `Session_runtime.with_local_catalog`.
An explicit durable storage root supports opening, catalog discovery and
reattaching to stopped sessions without a home directory. Creating or starting
a session that needs native runtime paths still requires a configured runtime
home. Operators can pass their existing validated project-source grants
separately from the catalog entries.

Read the authorized catalog from a verified initialized connection. Use returned
prompt and workspace IDs for `Session_create`. Use the prompt's availability
and allowed workspace IDs to offer eligible choices and explain an unavailable
definition. The host checks configured workspace paths and permissions at
admission. Reopen existing sessions by their exact host-qualified references
and saved source revisions. A borrowed runtime supplies its own catalog and
permissions through its existing connection. [Local catalog contract](../../lib/agent_server/embedded.mli)

## Session controller

A subscription claims the physical connection's exclusive notification lease
before the shared client sends create or attach. Use one `Agent_client.Reconnect`
owner per subscribed connection. Independently live sessions use separate
connections. Local observers of one session share its reduced state. The shared
client applies ordered durable events and bounded recoverable live events before
handing state to the app. A controller retains the latest admitted state and a
coalesced wake per session. A full scheduling lane leaves a dirty state for
the next drain; a transport sequence gap enters recovery. Bound the bytes
and count of retained state and pending requests. Sample state and connection
status together, and retain pending command outcomes explicitly.
[Notification lease](../../lib/agent_client/connection.mli),
[Authoritative projection](../../lib/agent_client/projection.mli),
[GPUIO bounded stream](https://github.com/dakotamurphyucf/gpuio/blob/ac6f67de76be298e7e79f4796d1292c0a4b1bb83/lib/eio/stream.mli)

The proposed boundary uses the existing protocol types, with opaque controller,
view binding and bounded observation. A binding carries an incarnation so a
late reply cannot target a replacement window or selection.

```ocaml
type selection = Create of Session.Spec.t | Attach of Session_ref.t
type t
type binding
type view_state

val observe : t -> view_state
val submit : t -> Session.Message_content.t -> (Method_result.Send_message.t, Error.t) result
val cancel_active : t -> Id.Operation.t -> (Session.t, Error.t) result
val detach : t -> (unit, Error.t) result
```

`Session_ref.t` ties a session ID to the host. The controller retains the
validated principal and current session generation and attachment. Capture
the observed operation ID before cancel, so a later operation cannot inherit
an earlier request. Read exact text from the native submission snapshot. A
delayed acknowledgment can clear input only through the same lease and
revision, if the agreed interaction clears on acceptance. IME, selection and
undo follow native placement lifetime. Session state comes from the shared
service. Provider login/status uses the existing authorized operator calls,
with credentials and persistence on the runtime host.
[Session identity](../../lib/agent_protocol/session_ref.mli),
[GPUIO text input](https://github.com/dakotamurphyucf/gpuio/blob/ac6f67de76be298e7e79f4796d1292c0a4b1bb83/lib/eio/text_input.mli),
[Provider client](../../lib/agent_client/provider_login.mli)

## Recovery and shutdown

`Reconnect` validates both host and principal before adopting the original
pending intent and reattaching by durable sequence. Snapshot recovery replaces
an expired or invalid replay. Mark the previous state stale until recovery.
Budget retry and command waits, and cancel them when their owner retires.
Distinguish host admission, terminal operation results and uncertain replies.
Reconcile a lost mutation reply with the original intent. An absent or expired
receipt preserves uncertainty. Cancelling a local wait and cancelling host
work are separate operations.
[Reconnect contract](../../lib/agent_client/reconnect.mli),
[Pending intent and receipts](../../lib/agent_client/connection.mli)

Retire a window binding promptly. A deliberate detach aims to release the
attachment, and a retryable lifecycle reservation can leave it live. The shared
client must preserve that outcome and ownership until retry or deliberate
transport closure. Keep explicit session stop separate. On normal app exit,
fence new commands, finish bounded detach where possible, close connections and
join app-owned work, then release any app-owned embedded host and request
GPUIO shutdown. A forced exit relies on switch and transport cleanup. Borrowed
daemon hosts remain live. An owned embedded host cannot continue in-process
after app exit; durable discovery and explicit resume use existing host
services. The product decides when a last-window close implies app exit.
When the embedded runtime exits while the workbench is open, release only its
controllers, mounted view and catalog lane. A startup refusal before opening the
runtime releases only that launch. Other verified hosts keep their views, drafts,
catalogs and original command receipts.
[Existing detach and close paths](../../lib/agent_client/reconnect.ml),
[Embedded host cleanup](../../lib/agent_server/embedded_host_cleanup.ml),
[GPUIO shutdown](https://github.com/dakotamurphyucf/gpuio/blob/ac6f67de76be298e7e79f4796d1292c0a4b1bb83/lib/eio/app.ml#L653)

## Required shared history contract

Current fresh attach and replay fallback can return the full actor snapshot.
A client without a previous projection can also fetch `session.get` with
`history = None`. Subsequent history events append or replace that full
projection. Existing history pagination serves explicit reads. A display cap
cannot bound the bytes sent to the client or the retained projection.

Before production acceptance, add an opt-in subscribed history view with
explicit count and byte limits, exact revision/cursor semantics, a typed
oversize outcome and compatible legacy behavior. Apply bounds to attach,
replay fallback, replacement and retained reduction. Preserve canonical history
and existing authorization. This is shared OChat protocol and service work.
[Attach and replay](../../lib/agent_server/command_handler.ml),
[Read paging](../../lib/agent_server/pagination.ml),
[Client history reducer](../../lib/agent_client/projection.ml)

## Private drafts on Quit

Conversation and Studio share a checkpoint store on the Mac running Desktop.
Choosing **Keep drafts and quit** is the point at which the workbench may
persist unsent text and unsaved edits. Opening the Quit sheet can inspect
checkpoint metadata. Canceling the sheet leaves the editors open.

Each editor supplies an identity derived from its freshly admitted destination.
The store can look up a revision without reading its contents. Reopening a
draft requires the same authorized destination and exact stored revision.
A named runtime receives no copy of the private draft from this mechanism.

A single local commit covers both editors. The Quit sheet records the current
store generation before collecting its choices. If another process changes
the store, the user must review the choice again. A confirmed discard advances
the generation even when that destination has no previous checkpoint. This
prevents an older Quit sheet from republishing a draft after discard.

## Scope and verification

Qualify the first slice with production host/client wiring and deterministic
test inference. Exercise exact submit and cancel, lost replies, bounded
recovery, a busy native event stream, and teardown during in-flight work.
Record the build pin, macOS ARM64 runtime results and what was measured.
Use focused checks for desktop-affecting changes. Run the selected scenarios
together in the combined desktop end-to-end gate.

Editor/workspace integration, language assistance, developer tools, catalog
organization and remote administration follow independently from this slice.
Reuse host storage, scheduling, compilation, authorization and provider
services as those features are added. The joint mockups decide layout,
selection and focus, draft retention, close/reopen expectations, background
session policy, and how the product presents reconnect and uncertain outcomes.
Implementation of the desktop interface starts after that agreement.
