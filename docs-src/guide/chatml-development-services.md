# Authoring and execution services

Ochat exposes reusable services for editors and developer clients: capture a
Project or ChatMD document, inspect it without running code, explicitly save or
upload it, then Check or execute that exact revision. This reference explains
how to compose those services. For a terminal you can use immediately, start
with the [ChatML REPL walkthrough](chatml-development-workflow.md).

[Agent Studio on Desktop](desktop-studio.md) uses these services for checked
source assistance, Testing and the ChatML REPL on a provisioned Apple Silicon
build. The standalone `chatml-repl` frontend provides multiline input,
highlighting, type inspection and explicit Task execution.

## Choose the operation you need

| Goal | Service | Runs authored code? |
| --- | --- | --- |
| Read captured sources or keep an unsaved document | Authoring context/source/document methods | No. |
| Find diagnostics, types, visible names or definitions | Analyze, Prefix and Query | No initializers, tools or model calls. |
| Highlight text or suggest markup, references and paths | Lexical and Assistance | No authored execution or implicit dependency acquisition. |
| Check a selected executable revision | Developer Check | Compiles/checks without evaluating initializers. |
| Exercise deterministic configured test steps | Developer Fixture | Uses the admitted fixture runner; not a Live run. |
| Run with the selected host tools, prompt and workspace | Developer Live | Yes, after current execution permission checks. |
| Explore persistent interactive bindings | Developer REPL | Successful submitted statements evaluate; returned Tasks stay inert until explicitly driven. |
| Inspect bounded execution observations | Developer Trace | Read-only; never replays execution. |

Analysis and Developer Check answer different questions. Analyze produces facts
for an editor's exact context and static environment. Check validates a selected
Developer execution capture and target. Passing either one grants no execution
or source-disclosure permission. Fixture success is not evidence that a provider
or native tool ran. Use the returned receipt's mode, outcome and
`execution_started` information to distinguish preparation from real execution.

## 1. Negotiate the installed services

Initialize the connection before other methods, requesting only the features
your client uses. Discover actual methods and finite bounds with
`authoring.capabilities`, `developer.capabilities`,
`developer.repl.capabilities` or `developer.trace.capabilities` as appropriate.
The [protocol reference](../agent-server/protocol.md#method-reference) lists
method names; the [type and codec reference](../agent-server/protocol-types.md)
defines exact request/result shapes. A type name in the table is not a JSON
object you can send verbatim: use its linked encoder or the typed client.

Authoring features are independent negotiated capabilities:

- `authoring.core.v1` owns contexts, captured sources and document overlays.
- `authoring.semantic.v1` adds compiler-backed analysis and queries; it needs core.
- `authoring.lexical.v1` adds bounded source highlighting; it needs core.
- `authoring.assistance.v1` adds markup and source-backed suggestions; it needs core.
- `authoring.diagnostic_repairs.v1` allows Analyze to include an exact member
  spelling repair; it needs semantic analysis.
- `authoring.authored_type_at.v1` enables checked type information at exact
  authored points of selected ChatMD scripts. It requires core and semantic
  analysis.
- `authoring.configured_exports.v1` enables first-use queries for public
  members of an admitted configured module. It requires core and semantic
  analysis.
- `authoring.bundle.v1` supports immutable uploads and can be installed alone.

The default document service can provide local markup help without an installed
semantic handler. `method_not_found` means the method was not installed or
selected. A semantic result of `Unavailable` instead means that the installed
service cannot provide the requested semantic evidence, for example because no
authentic selected script Build exists. Do not display either as an empty set
of diagnostics or a successful check.

Native source reads need configured roots and explicit read/selection grants.
Developer methods additionally need exact source/target/principal policy and
method scopes: `developer.check`, `developer.fixture.run`,
`developer.live.run` and `developer.repl` as applicable. Provider, native-tool,
Shell approval, prompt/workspace and result-read permission remain separate.
See [host configuration](../agent-server/configuration.md) for installation.

## 2. Open the revision you intend to inspect

For a host Project, enumerate authorized roots and members, then open the exact
Project/entry/environment selection. For caller-supplied ChatMD, open the
provided document and select a real parser-assigned script ID before requesting
script semantics. Source-only and Project-backed scripts retain their actual
selected compiler contract; a document name alone does not select a target.

Keep the returned context identity, `Expected` generation, source IDs and
digests. A context is an immutable captured view, not a live filesystem window.
`authoring.source.list` and `authoring.source.read` refer to that view;
`authoring.host.list` and `authoring.host.read` perform fresh authorized host
reads. Do not substitute a fresh host read for the bytes behind an old result.

Replace an editor document with `authoring.document.replace` using its exact
version and validated full UTF-8 text. Closing an overlay reverts it under the
same version rules. Neither action writes a file. A stale generation/version
must conflict: refresh the context and reconcile the user's edits before
issuing a new mutation. Never silently apply an older diagnostic or edit to a
newer document.

## 3. Analyze, then ask source-bound questions

Call `authoring.analysis` for the current Project or selected ChatMD script.
Retain its snapshot/evidence identity with every query. The real compiler,
selected environment, module exports and host signatures determine facts.
Queries do not rerun a different checker or silently recapture imports.

| Evidence | What a reader can rely on |
| --- | --- |
| Complete / certified | A complete successful check of the selected captured graph; semantic hover, types, signatures, visible declarations/modules/imports and definition navigation may be available. |
| Failed / syntax-only | Diagnostics and parsed syntax from that failed attempt. It does not certify semantic facts for a successfully parsed part of a failed graph. |
| Provisional prefix | A separately identified, parser-confirmed complete top-level prefix checked by the real compiler under the captured environment. It does not make the rest of the file valid. |
| Unavailable | No supported evidence for that request; show the reason. |

For incomplete implementation input, request `authoring.prefix` and use
`authoring.query` with that exact returned evidence. Companion `.chatmli`
interfaces are checked as part of the captured graph and constrain public
signatures, but provisional prefix analysis of an interface source is
unsupported; it returns `Unsupported_source_phase` rather than inferred facts. A prefix is not created by inserting imaginary
closing tokens. An unfinished local function scope can have syntax suggestions
while its inferred local types, hover or navigation remain unavailable. The
full-document result still owns diagnostics. Editing does not implicitly fetch
new imports; explicitly Analyze or refresh when the captured dependency view
needs to change.

For a first use such as `Review_policy.`, request `check_configured_exports`
with the [current provisional source and caret](../agent-server/protocol.md#first-use-configured-module-members).
With the feature selected, an initial `Review_policy.` or `let answer = Review_policy.`
in the selected entry or script can use its checked empty scope. A fragment
such as `Review_policy.ap` can also use the preceding checked top-level boundary
when the compiler rejects that exact member. Prefix retains the draft's source
and caret for the query.
This checks the configured module and only its required dependencies under
the captured environment. A companion interface controls its public members.
The result supplies checked signatures without running initializers or tools.
Use an unavailable state if the current tail leaves scope uncertain or the
module cannot be checked. A shadowed qualifier belongs to ordinary lexical
completion.

Navigation follows source ownership and public signatures. A definition can be
in a captured dependency or older source; preserve its ID/digest rather than
opening current disk text at a guessed offset. Completion results from a
lexical fallback must stay labeled syntax/provisional rather than appearing as
compiler-certified names.

### Display diagnostics at the correct position

Native sites use the source ID, digest and a half-open byte range in the exact
captured bytes. A Unicode character can occupy several UTF-8 bytes; byte offsets
are not UTF-16 editor columns. Use the source-bound conversion/projection data
and the negotiated position encoding instead of adding offsets to the current
buffer.

For embedded ChatMD scripts, retain both the native ChatML site and its authored
projection when one exists. An external `src` body keeps that external source's
owner. Generated, imported or discontinuous text may have no exact authored
projection; show the native site and qualified related context. An approximate
projection must remain visibly approximate. Diagnostic clipping and omitted
related sites are explicit output limits, not proof that there are no other
errors.

An unknown member of a directly configured module can carry one
`member_replacement` when a single checked export differs by one character and
the checker has an exact token site. The wire field is present only when
diagnostic repairs were selected during Initialize. Its range is the exact
authored projection for an embedded ChatMD body or the primary range for
standalone ChatML. Unresolved external, approximate and missing sites carry
only the diagnostic. Consumers can offer a draft edit when that same source,
digest and editor revision remain current, and recheck after the edit.

In Studio, **Problems** follows the current draft and its selected host and
environment. Activate a diagnostic to reveal its exact source range when the
matching document is open. **Quick fix** applies the offered replacement to
the current draft, selects the replacement and can be undone in one step.
Saving remains a separate action. Problems reports when full-file highlighting
is unavailable or limited. The source stays editable, and its independently
available syntax colors can remain visible.


## 4. Offer local assistance without executing the document

`authoring.lexical` returns shared source-bound language roles, open constructs
and scanned-prefix status for ChatML or authored/effective ChatMD. Its byte
ranges describe highlighting, not a successful compile. The terminal and other
frontends can render the same language roles with their own theme and layout.
Malformed or incomplete input can still have useful lexical spans.

`authoring.assistance` adds parser-backed tags, attributes and scope-sensitive
values. It can suggest actual captured references, configured paths, tools,
Projects and environments when the corresponding source/host evidence exists.
An unknown catalog, inaccessible path or ambiguous origin is different from an
empty result. Helpful names for permissive declarations are suggestions, not
an exhaustive validator.

Checked ChatML templates use the real compiler and selected target/environment.
Apply only their returned replacement range against the original version.
Some incomplete or external-source positions lack the exact reverse mapping
needed for a checked replacement and therefore cannot offer one. These queries
do not preprocess prompts, invoke scripts/tools/models, run initializers,
fetch Git/HTTP dependencies, or install packages.

## 5. Save locally or publish an immutable bundle revision

Local save belongs to the editor's filesystem owner:

1. Save the intended editor bytes explicitly.
2. Refresh the Authoring context against its current generation.
3. Analyze the returned revision and use that new identity for later requests.

In desktop Studio, choose **Local working copy → Choose local folder** to admit
one folder for file operations. **File actions** creates a ChatMD file without
replacing an existing member and supports renaming eligible standalone ChatMD
files. Host source and captured revision tabs are read-only. An exported copy
must be selected as a local folder before Studio can edit it.

**Save** (⌘S) captures the current native editor revision, checks the original
regular file's identity, bytes and metadata, and exchanges it for the new
contents using the filesystem's atomic exchange. Studio preserves supported
ownership and permissions. It refuses symbolic links, multiply linked files,
unsupported metadata and filesystems without the required exchange support. If
you keep typing during Save, the acknowledged revision becomes the disk
checkpoint and the later edits remain dirty.

Review a disk conflict before replacing your editor contents. **Back up and
reload** retains the exact draft for **Restore backed-up draft**. **Keep draft
and close** retains the draft in the current app lifetime. These draft backups
are bounded in memory. Discard requires an explicit confirmation for the current
editor revision.

If the exchange displaced an unexpected file or Studio cannot verify the
commit, keep the recovery copy shown in the diagnostic. The exchanged-out
object stays in `.ochat-save-…/previous` alongside the destination, under the
member's directory. Inspect both versions before doing further file operations.
A separate process that already has the displaced file open can continue
writing that inode. Studio cannot recover later writes to it once the verified
displaced object is removed.

**Capture saved sources** reobserves the complete bounded saved member set,
including the selected Project declaration, target and environment. To prepare
one saved Project entry for Developer work, choose an authorized **Studio
runtime** and **Source root**, then select **Verify saved Project** in Agent
definition. Studio checks that the runtime has captured the same manifest and
every saved source, along with the selected entry and environment. A mismatch
requires fresh review. Editor drafts are separate from the saved capture.
Developer commands still require the runtime's authorization for that operation.

Use the bundle methods to publish a remote source closure.

1. Begin an upload with its bounded manifest and, when required, exact parent.
2. Send exact member chunks at their expected offsets.
3. Commit with the explicit idempotency identity, then read Status until its
   validation/publication outcome is known.
4. Open or rebind to the published immutable revision under the installed policy.

If the Begin reply is lost, use Read Begin with the original manifest, key and
parent to recover the upload ID. The runtime checks the current grant before
disclosing the original receipt. Read Begin does not open another upload or
restore an expired parent. Once the upload ID is known, use Status to check the
outcome.

In Studio, **Check status** observes the original request. If Studio can establish
that it never sent Commit, a fresh check on the same approved runtime may offer
**Review new publication…**. The review identifies the saved revision,
destination and earlier request. **Publish standalone revision** confirms a
separate request with no original session context. An unavailable lookup leaves
the earlier outcome unknown. **Check original status** remains available for that
request and never resumes its upload. An unresolved Commit or validation
continues to block a new publication.

Upload write, publication, bundle read and rebind are independent grants.
Acceptance of a commit can precede publication; do not execute it merely because
a commit request returned. Retrying an uncertain chunk/commit uses its original
identity and bytes. Changed bytes publish a new revision; they do not rewrite an
old bundle or an already admitted REPL capture. A bundle ID or digest is an
identity, not a permission token. See [host upload configuration](../agent-server/configuration.md)
and the [bundle method contracts](../agent-server/protocol.md#method-reference).

## 6. Check, choose Fixture or Live, then observe

Select the exact source, Project/environment, target and bounded input from the
revision you reviewed. Submit a Developer command with a fresh idempotency key.
Check evaluates no initializers. Fixture uses admitted deterministic steps;
Live may invoke real native/managed tools, child Agents and model work only
under the installed runtime policies. Neither a successful Check nor an imported
module grants these effects. `Model.spawn` additionally needs its selected
Developer compiler/tool contract and provider authority; the standalone
`One_off_v1` REPL does not become a model-enabled host by naming it. The
[host orchestration guide](../agent-server/chatml-orchestration.md) explains
managed tools, child Agents, retained jobs and provider-backed work.

Read the original command's immutable receipt through Observe. Keep its mode,
exact capture/selection, admission outcome, execution-started flag, diagnostics
and terminal disposition. Shared finite scheduler/capacity limits can deny or
delay work; multiple clients do not create independent execution capacity.
Root/native/child work stays owned by its admitted run and current permissions.
Nested jobs inherit the relevant selected source/runtime limits, including their
original runtime deadline; polling does not restart an execution budget.

Results and Blob reads have their own disclosure and retention rules. An expired
or undisclosable result is not an empty successful result. Durable command
recovery reconciles the original record; it does not replay external effects.
Cancellation signals the owned work and joins cleanup. A cancelled or failed
receipt cannot promise that earlier external effects were undone.

### Recover after a disconnect or notification gap

Retain the original key and exact request before transport handoff. If a reply
is lost, Observe that key; an absent observation does not prove it never ran.
An explicit retry repeats the original key and payload. A new intentional run
uses a new key. Changed payload under an existing key must conflict.

Register Watch, then Observe immediately after its acknowledgement for the
baseline. Lifecycle hints and `Resync_required` are bounded process-local
invalidations: Observe the exact watched key after either one. Re-registering
Watch is unnecessary for a hint; if you refresh the registration, always Observe
after that acknowledgement too. Registration itself does not manufacture a
resync event. Reconnect establishes a new authorized watch and baseline;
notifications are not a durable event log. Refresh approval lists separately
under their own permission.

A long `Await_terminal` occupies an ordinary request lane. Use Watch/Observe
or the client's supported control lane/connection when cancellation must remain
responsive. Do not treat a cancelled read as cancellation of the command.
REPL instance/epoch/submission keys and Task run/keys remain separate from
ordinary Developer command identities.

## 7. Use the REPL and inspect an optional trace

Create a REPL on that same admitted capture, submit a value or Task, and drive
the Task explicitly. Reset joins work and changes the epoch while retaining
the original source capture; create a new instance for different bytes or an
environment change. See the [walkthrough](chatml-development-workflow.md) and
[submission reference](../development/chatml-repl-submission.md) for partial
commit, old closures, key replay and process-local lifetime rules.

If recording is installed and enabled, page the exact Command, REPL statement
or Task locator through `developer.trace.page`. Match its execution ID and
capture fingerprints to the receipt before interpreting source sites. Traces
can be unavailable, incomplete, expired or truncated; they contain no source
text or runtime values. Read [bounded execution tracing](../design/chatml-execution-tracing.md)
for enablement, paging, source permission, redaction and terminal truth.

The repository's offline joined workflow exercises one authored edit/save or
upload through Analyze/Check, Fixture/Live, REPL/Task and trace correlation over
configured HTTP and local stdio. From a configured development checkout:

```sh
env -u OPENAI_API_KEY -u OPENAI_KEY -u ANTHROPIC_API_KEY \
  -u GEMINI_API_KEY -u GOOGLE_API_KEY dune build \
  @test/agent_server_e2e/agent-e2e-developer-workflow
```

This is an integration qualification command, not a CLI for submitting your
own program. Its provider-free results do not claim a live provider request,
a desktop UI or a full matrix of every operation over every transport.
