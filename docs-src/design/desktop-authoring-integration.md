# Desktop ChatMD and ChatML authoring

OChat owns source access, persistence, analysis, execution and session state. GPUIO owns native document editing, selection, IME, undo and presentation. The desktop joins them through the existing typed OChat clients and GPUIO's public OCaml interfaces. The first session slice can use the qualified GPUIO starter and runtime without depending on the authoring editor.

## Editor dependency

The desktop SDK and its native bridge are pinned together in the [desktop dependency manifest](../../desktop/pins.json). The installed-package receipt identifies the exact revision and bridge. Final milestone qualification uses an independently qualified upstream revision after protected merge. The earlier editor assistance and Quit merge and the developer-preview qualification are recorded separately. [GPUIO editor and Quit merge](https://github.com/dakotamurphyucf/gpuio/pull/19) · [Preview qualification](../development/gpuio-preview-qualification.md)

The retained source editor first appears in GPUIO PR 18. Its reviewed source `7d06cb4f3ec99a329092c7e8aedfddc2ca45b02b` adds document incarnation, retained tabs, guarded save/reload, atomic edits and reveal, a cancellable revision journal, and revision-bound foreground layers. Its local evidence covers independently installed consumption, native AppKit composition callbacks and selection geometry. Adopt a published, independently qualified editor increment and pin both OCaml packages and the matching native bridge. Retained tab changes preserve undo. Detach and remount restore committed source and selection under a fresh placement and history. Diagnostics, completion, hover/signature and cross-document intent depend on GPUIO's separate service-neutral assistance interface. [Retained editor PR](https://github.com/dakotamurphyucf/gpuio/pull/18) · [Native document contract](https://github.com/dakotamurphyucf/gpuio/blob/7d06cb4f3ec99a329092c7e8aedfddc2ca45b02b/docs/design/editor-documents.md) · [Local qualification](https://github.com/dakotamurphyucf/gpuio/blob/7d06cb4f3ec99a329092c7e8aedfddc2ca45b02b/docs/evidence/native-source-editor-qualification.md)

## Authority, save and upload

Negotiate actual capabilities over OChat's local, HTTP or stdio connection. Distinguish a fresh authorized host read from a read of a pinned context source. Bind an edit to its host, principal, authorized root/member or uploaded bundle, and the selected Project, environment and compiler contract when applicable. Project declarations and captured dependencies supply imports, members and paths. A path suggestion can identify a declaration or an observed member. Actual open and execution each use their own grants. Analysis can inspect unsaved overlays without executing scripts or initializers, fetching dependencies or calling models. Keep provider credentials on the runtime host. [Authoring client](../../lib/agent_client/authoring.mli) · [Host authority](../../lib/agent_server/authoring_source_host.mli) · [Project declarations](../../lib/chatml_project/FORMAT.md) · [Authoring services](../guide/chatml-development-services.md)

For the desktop-owned runtime, an operator can launch with `--developer-policy`
and an absolute local policy file, independently of `--local-catalog`. The
embedded daemon binds authoring and Developer grants to its durable local
operator. Studio uses a distinct verified physical connection with its own
negotiated features. An ordinary launch keeps session scopes and leaves
Developer commands unauthorized. [Desktop launch policy](../../desktop/README.md#authorize-studio-on-this-mac)

- **Local save.** Use the editor's explicit writable directory capability. Capture committed bytes with the native incarnation, revision and backing version. At the write boundary verify the expected regular file and exact prior contents, preserve supported existing permissions, and reject symlink traversal, multiply linked targets and unsupported file kinds. Acknowledge the exact capture. A late success can acknowledge an earlier revision while a newer draft stays dirty. Atomically replacing the file protects readers from partial content. Independent writers can still race the comparison, so reobserve the actual saved capture and preserve the draft on conflict or uncertainty. Guard reload and dirty close against the exact incarnation and revision, with a checkpoint or draft available for recovery. [Local source owner](../../lib/chatml_local_source/chatml_local_source.mli) · [Durable replacement primitive](../../lib/agent_store/durable_file.mli) · [Native save contract](https://github.com/dakotamurphyucf/gpuio/blob/7d06cb4f3ec99a329092c7e8aedfddc2ca45b02b/docs/design/editor-documents.md#save-and-reload)
- **Remote authoring.** Read an allowed host closure into an explicit local working copy. Save there and publish a complete immutable bundle through the shared client. Treat upload authorization, commit admission, publication and rebind as distinct stages. Reconcile an uncertain write with the same request/key and Status. Verify the published receipt and rebind under fresh authorization before Check or execution. A denied or interrupted upload preserves the local draft. Host paths stay host-owned and bundles leave the daemon checkout intact. [Bundle client](../../lib/agent_client/authoring_bundle.mli) · [Save and upload workflow](../guide/chatml-development-services.md#5-save-locally-or-publish-an-immutable-bundle-revision)
- **Runtime selection.** An analysis overlay, a saved working copy, a published bundle and the capture selected by a running agent have separate identities. Select a saved/reobserved or published/rebound capture explicitly for execution. A running agent changes source through its authorized lifecycle, such as `session.upgrade_prompt`. [Session command](../../lib/agent_protocol/command.ml) · [Selection policy](chatml-authoring-services.md#local-save-and-remote-upload)

The remote working-copy installer derives portable local members from the
selected Project's immutable source inventory and verified build receipt. It
excludes the generated receipt, which is build evidence. The bounded reader
requires the original connection-local context and checks the selected runtime
again just before admitting installation. The user selects an open local parent
directory and a fresh child folder. Studio stages and verifies every member
under that parent, then installs the directory with an atomic no-replace rename.
An existing file, directory or link stays intact. If verification after rename
fails, the result identifies the exact created folder for review. The installed
directory uses the ordinary Studio observe and Save path. The original Project,
its published history and any conversation source pin remain independent.

The installer follows the exact dependency associations in the verified receipt
and reads each declaring member. It resolves portable relative folders from the
directory of the declaring manifest within the one authorized source root.
Absolute locators, separate mounts, Git dependencies, colliding local routes,
and any relative step above that root are ineligible. Package-qualified source IDs remain distinct from local filenames.

Studio captures the saved entry through the retained local working-copy folder.
It captures and verifies all selected relative dependencies before composing an
upload manifest. The manifest carries the actual source IDs, digests, entry,
environment and owner-local associations. Publication still needs the selected
runtime's current grant. See the [working-copy service contract](../../desktop/studio/remote_working_copy.mli)
and the [saved Project upload contract](../../desktop/studio/studio_portable_project.mli).

### Publish and reopen a verified Project

In Agent Studio, open a named runtime's authorized Project and select its entry.
Use **File actions → Open working copy**, choose **Remote Project capture**, choose
the first member to open, and choose the parent of a new local folder. The
folder is owned by the local Studio workspace. Saving its members updates only
that folder.

After Save, use **Capture saved sources**, then **Publish…** in the Studio title bar. The
review shows the saved revision, complete member count and original authorized
runtime. Studio reobserves the saved Project before beginning the upload. The
publication retains the same manifest, parent and idempotency key until the
outcome is known. Unsaved edits remain in their local tabs.

If the response is interrupted or authorization changes before the receipt is
released, use **Check status** after restoring access to the approved runtime.
This reads the original Begin receipt or the already-known upload token and
sends no source bytes. **Resume
publication** can continue only the same reviewed bytes while the original
parent is still authorized. A newly reviewed standalone publication requires an
explicit decision and a fresh admission. It never replaces or disguises a
possibly committed request.

A verified receipt exposes **Open published bundle**. Studio rechecks the exact
receipt and opens the immutable bundle under fresh runtime authorization. The
Agent definition inspector then offers **Check published bundle** when the host
grants Check. Opening a bundle leaves the local editor, its newer drafts and
existing conversation or execution captures unchanged.

### Configuration and instruction sources

| Authored file | What to look for |
| --- | --- |
| Markdown instructions such as `AGENTS.md` and `SKILL.md` | Headings, list markers, inline code, links and fenced blocks have distinct colors. Skill metadata distinguishes a key such as `description` from its value. See the [release-review skill](../examples/learning/goal-recurrence/guidance/release-review/SKILL.md). |
| Agent-server, developer or recovery policy (`.sexp`) | Field names are blue, ordinary atoms teal, quoted paths green, numbers peach and booleans pink. Parentheses show structure. Line comments, nested block comments and expressions disabled with `#;` use the comment color. See the [documentation lab configuration](../examples/applications/documentation-lab/server.sexp). |
| Project manifests, JSON and JSON-line streams | Keys and string values use different colors. Numbers, booleans, null and delimiters have distinct roles. OChat’s generated `authoring.lock` contains JSON. See a [project manifest](../examples/learning/context-recovery/chatml.project.json) and the [protocol stream example](../examples/agent-server/clients/discover.ndjson). |

Studio also colors OCaml, Python, JavaScript, TypeScript, JSX, TSX and Rust files using bundled grammars. Open a file such as `scripts/check.py` from Explorer to read its source immediately. Studio loads the selected language in the background and applies colors to the matching editor revision. For dense or unusually long input, it can color a leading portion and leave the rest readable. Other authorized text files open as plain text.

## Text, ranges and asynchronous assistance

Explorer uses the observed entry kind of the local working copy. A directory can share a filename suffix with a source and still has a Browse action. A named host that lists only member names offers separate Open and Browse actions, each checked by the host under the selected root. Project JSON offers **Edit** and **Select Project** independently. Captured source remains read-only. [Local source discovery](../../lib/chatml_local_source/chatml_local_source.mli) · [Host source reads](../../lib/agent_protocol/authoring_source_read.mli)

Studio recognizes ChatMD (`.chatmd`), ChatML and interfaces (`.chatml`, `.chatmli`), project and ordinary JSON (`.project.json`, `.json`, `authoring.lock`), JSON Lines (`.jsonl`, `.ndjson`), S-expression (`.sexp`) and Markdown (`.md`, `.markdown`). An authorized text file with a leading `ochat.document` format marker can use JSON syntax under a legacy name such as `schema.sexp`. Markdown includes `AGENTS.md`, `SKILL.md` and standalone `.chat.md` files. An explicit ChatMD prompt selected by the CLI or host declaration has its separately declared authoring role. Classifying text for display grants no additional access. [Studio format selection](../../desktop/studio/studio_source_kind.mli) · [Project lock format](../../lib/chatml_project/chatml_project_lock_codec.mli) · [Document envelopes](../neutral-history-persistence.md#m3-store-metadata-and-catalog-projections)

Bind each request and response to the source ID/digest, native document incarnation and committed revision, and current host, connection, context generation and environment. An Eio-owned document scope tracks one native revision cursor, resnapshots on overflow and submits bounded latest-only work. Debounce and coalesce unsent requests. Reject stale results after typing, tab close, environment change or reconnect, then repeat the native revision and placement guard when applying an accepted edit. A cancelled admitted HTTP request retires the connection and the authoring client clears its contexts. Keep the shared session connection usable during typing by discarding stale in-flight results, and reopen authorized contexts and reapply the latest overlay set on reconnect. [Native revision journal](https://github.com/dakotamurphyucf/gpuio/blob/7d06cb4f3ec99a329092c7e8aedfddc2ca45b02b/docs/design/editor-documents.md#asynchronous-source-revision-notifications) · [HTTP cancellation](../../lib/agent_transport_http/client.mli) · [Authoring client state](../../lib/agent_client/authoring.ml)

The retained Studio document owner shares one native journal observer per tab between draft status and analysis. The observer retains the latest native guard and resnapshots when the journal falls behind. Checked analysis waits 180 ms for edits to settle, keeps one newest unsent observation and admits at most two jobs. A job reads the actual editor snapshots on admission, sends at most six overlays totaling 1 MiB, and rechecks each document's revision and native attachment before publishing. Marked composition pauses analysis. Replacing an observation leaves an admitted request running and prevents its reply from updating the current view.

When you open a ChatML implementation or interface, a ChatMD definition, or a JSON file such as `chatml.project.json`, Studio sends the editor its first lexical colors with the source bytes. The same source observer refreshes colors after committed edits, including Undo. This local pass checks a bounded prefix of tokens against the actual file or draft. For dense files this first pass colors the leading tokens. JSON keys, strings, numbers and literals use the same token rules as structured arguments in the chat TUI. Checked analysis can enrich ChatML and ChatMD sources when the host responds. Hover and diagnostics use separate evidence. A host timeout or oversized reply can leave local syntax colors visible while Problems reports that current host diagnostics are unavailable. [Local lexical paint](../../desktop/studio/native/source_preview.mli)

For a folder selected through the macOS picker, only the desktop-owned Embedded runtime receives draft bytes. Project analysis requires an explicitly selected This Mac source root and declared entry. Each job opens a fresh verified authoring connection, compares the selected environment, compiler-lock receipt and complete saved members against a new observation of the local folder, then applies the matching draft overlays. A standalone local document uses only the Embedded runtime's authorized lexical service and reports lexical evidence separately. When Studio opens a named runtime's own granted source, analysis uses that Studio client's existing connection-local root. If that root is lost, the user selects a newly authorized root. The conversation connection remains independent in both cases. [Studio analysis controller](../../desktop/app/studio_analysis.mli) · [Bounded dispatch](../../desktop/studio/analysis_queue.mli) · [Source admission](../../desktop/app/studio_analysis_scope.mli)

Use half-open UTF-8 byte ranges against exact captured bytes. Reuse `Chatml_editor_position` when converting zero-based byte or UTF-16 coordinates. Preserve CR, LF and CRLF. Reject scalar, surrogate and CRLF midpoints, and let native geometry handle combining sequences. A ChatMD embedded diagnostic keeps its native ChatML site. Project it into the authored document only when its parser extraction map proves an exact range for that input and digest. Resolve an external body through its own admitted source. An approximate declaration can supply related context. The semantic AST does not position every node, and transformed or discontinuous text can lack an exact projection. [Position conversion](../../lib/chatml_sources/chatml_editor_position.mli) · [ChatMD extraction map](../../lib/chatmd/chatmd_extraction_map.mli) · [Diagnostic sites](../../lib/agent_protocol/authoring_analysis.mli#L45)

Adapt advertised diagnostics, type/symbol displays, definitions/references, completion candidates, checked templates and project-aware paths. Keep certified, provisional, syntax-only and unavailable evidence distinct. Use declared replacement ranges where supplied and validate every edit against its committed snapshot. Type and symbol signatures are available. Active-argument-aware signature help would need its own evidence if selected. [Analysis/query interface](../../lib/agent_protocol/authoring_analysis.mli) · [Assistance interface](../../lib/agent_protocol/authoring_assistance.mli)

Check actual file and span bounds before admitting a native document. The reviewed editor limits source to 262,144 valid UTF-8 bytes without NUL, allows up to 32 retained documents under additional memory ceilings, and accepts 4,096 disjoint spans in each replacement layer. M5 can return up to 8,192 lexical spans. Preserve original bytes for unsupported input and choose a bounded fallback for dense sources. The sample's selected pages do not supply revision-bound scroll observation, and one logical line can exceed a layer's capacity. Measure real project needs before selecting continuous oversized-file highlighting. [Service limits](../../lib/agent_protocol/authoring_assistance_base.ml) · [Editor bounds](https://github.com/dakotamurphyucf/gpuio/blob/7d06cb4f3ec99a329092c7e8aedfddc2ca45b02b/docs/design/editor-documents.md#bounds) · [Sample highlighting](https://github.com/dakotamurphyucf/gpuio/blob/7d06cb4f3ec99a329092c7e8aedfddc2ca45b02b/examples/multi_file_editor/support.md)

Completion offers only observed regular files and directories from the selected root. Opening a result rechecks access to the actual member. The installed authoring journey checks that a visible offer retires after editing and Undo, keeping and reopening a draft, changing the Project environment, and switching runtime. The explicit signed-in IME check uses a separate disposable app with capture and process logs disabled. [Path candidate scope](../../lib/agent_server/authoring_source_host.mli) · [Installed completion checks](../../desktop/acceptance/studio_completion_lease.py)

## Execution and acceptance

Each saved or published execution binding owns one physical Studio connection and one notification reader. The binding admits Testing and REPL independently and shares its checked authoring client with the exact capture it opens. Notifications wake each service's own receipt reads. Retirement joins both observers before releasing the reader. Reconnect rechecks the host, principal and grants, and each service retains its original pending receipt custody. Before REPL Create, the app checks the selected capture again and the service requires its original, current authoring context. [Studio host services](../../desktop/app/studio_host_services.mli) · [Execution capture](../../desktop/studio/run_capture.mli)

Use the existing Check, Fixture and Live modes. Check evaluates no initializers. Fixture runs admitted deterministic work. Live follows host scheduler, tool and provider policy. Observe exact command receipts, reconcile the original key after an uncertain reply, and use targeted cancellation for admitted work. Create a REPL on an explicit capture. Reset advances its epoch and keeps that capture. New source or environment requires a new Create, and a Task requires its own submission. Page optional traces by execution and capture identity. Expose lookup, truncation and expiry results. Breakpoints, stepping and variable inspection remain research scope. [Developer client](../../lib/agent_client/developer_connection.mli) · [REPL client](../../lib/agent_client/developer_repl_connection.mli) · [Trace client](../../lib/agent_client/developer_trace_connection.mli) · [Debugger assessment](chatml-execution-tracing.md)

Use focused deterministic checks for workspace, assistance and execution adapters. Reuse `@test/agent_server_e2e/agent-e2e-developer-workflow` for the offline real-service baseline. Consolidate physical keyboard/IME, native editing and the cross-feature workflow into the macOS Apple Silicon milestone acceptance. Ordinary changes outside the desktop dependency set use the existing check tier. Open a local and an authenticated remote multi-file Project with ChatMD embedded and external scripts and ChatML imports. Check, edit and revisit the correct file/range with supplementary and combining scalars and CRLF. Verify an out-of-order diagnostic, failed or late save, real external overwrite, upload denial, dirty close and reconnect without losing newer drafts. Save/reobserve or upload/rebind, then run a Fixture, REPL submission and Task against the identified capture. Observe or cancel the actual work and reconcile a lost reply while preserving the running agent's original capture. Record editor/native pins, platform and bounded load/close results. Linux desktop qualification follows macOS product acceptance. [Existing offline scenario](../../test/agent_server_e2e/scenarios/developer_workflow_scenario.ml) · [Position tests](../../test/chatml_sources/editor_position_tests.ml)

The product mockup determines how people choose local and remote sources, recognize draft/saved/uploaded/running revisions, resolve conflicts, and reach assistance, execution and traces. Those choices can use the same authority and revision contracts.

If an old REPL waiter is still awaiting a reply when its binding retires, the binding cancels the local wait and preserves the exact admitted request for explicit recovery. A role that could not complete re-admission can be rechecked on the live replacement connection while the other role keeps working. On the same authorized publication connection, Studio can open a newly verified capture without moving the original console. Reset and Close still address the original instance. Creating another console requires closing the original one.
