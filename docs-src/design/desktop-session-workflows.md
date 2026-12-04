# Desktop session workflows and parity

The first Apple Silicon desktop slice connects to one local OChat host, creates
or reattaches to a session in an explicit workspace, and supports a complete
conversation turn and clean exit. The full command center also finds,
organizes, configures and controls sessions. Both use the shared OChat services
for state, workspace and source resolution, tool execution, permission,
scheduling and recovery. Provider credentials stay on the runtime host.

This design was checked against OChat source at
`71f569d575da16cf318053f0e0ec915448cd9c08` and the [qualified GPUIO developer preview](../development/gpuio-preview-qualification.md),
`v0.1.0-preview.2` at `ac6f67de76be298e7e79f4796d1292c0a4b1bb83`.
The preview qualification establishes an integration baseline. Desktop
product qualification covers the selected macOS features first, then Linux
x86-64 and ARM64.

## First session slice

From Sessions, **New session** selects a workspace and a ChatMD definition for
**This Mac**. The first message can start the turn. **Connect This Mac** opens
the durable session catalog so the user can return to an existing conversation.
A retained session keeps its captured prompt revision. Selecting a different
file in the connection sheet does not change the definition that session runs.

The sidebar lists up to five recent sessions from the selected runtime. Choose
one to switch conversations and restore its draft. From a conversation, choose
a collection to see its sessions in the Library, or choose the runtime name in
the sidebar footer to open its connection settings. On a narrow window, open
the sidebar with the navigation toggle. These shortcuts use the permissions of
the current runtime connection.

In the composer, Return inserts a newline and ⌘Return submits the text.
**Cancel operation** targets the displayed operation. If the provider stream
fails, the status shelf reports the failure and keeps any newer unsent draft.
Switching conversations and closing the last window retire the current view.
App-owned turns and unresolved receipts remain with their original sessions.
Returning to a conversation restores its authorized history and draft. The
app keeps a bounded set of controllers and reclaims idle ones to open other
sessions. If all retained controllers still have work to settle, an existing
conversation remains available. Loss of access hides the transcript and
receipt details while preserving the app's responsibility for unresolved
work. Reconnect verifies the original host, principal and session before
showing the conversation again.

The Dock reopens the app. Quit asks for confirmation when local work or unsent
text remains, including in background sessions. Confirmed Quit releases the
embedded runtime. An independent host stays under its original owner. Connect
to the same local store after Quit to read committed history.

The shared client owns one notification stream per physical connection. It
reads a bounded transcript and reconciles uncertain submissions with the
original receipt on an authorized reconnect. The packaged session fixture
exercises native input, tool activity, failed streams, cancellation, draft
limits, shutdown and reopening against a real local store. Qualify both the
repository fixture and an explicitly selected custom workspace. Editor,
language tooling, remote host selection and full session management can ship
independently.
[Run the packaged session fixture](../../desktop/README.md#native-qualification) ·
[Desktop runtime integration](desktop-runtime-integration.md) ·
[Embedded host](../../lib/agent_server/embedded.mli) ·
[Session handle](../../lib/agent_client/session_handle.mli) ·
[Reconnect](../../lib/agent_client/reconnect.mli)

## Change the model or reasoning effort

Open the conversation and select the model name beside the composer. Its
accessibility label is **Open model configuration**. In a narrow window,
open **Session inspector** and look for
**Model configuration**. **Effective** shows the settings for the current
request. Choose an available model and reasoning combination from **Next
request model** and wait for **Saved for the next request**.

For example, while a request is running with low reasoning, you can select
high reasoning for the next request. The running request finishes with low
reasoning. Your unsent text stays in the composer. When you send it, the new
request uses high reasoning and **Effective** reflects that choice.

The embedded runtime or named daemon serving the conversation determines
which combinations are available. See the
[host configuration guide](../agent-server/configuration.md#session-model-and-reasoning-choices).

## Queue a follow-up or answer an approval

While a turn is running, choose **After current** to wait until it finishes.
Choose **At safe boundary** to let the host adopt the message at an eligible
point in the operation. Then choose **Queue**. The pending card confirms that
the host has queued the message. Its later appearance in conversation history
shows that the host adopted it.

Use the pencil on a pending message to change its text. Its timing stays the
same. The remove action shows the selected message and focuses **Cancel**.
If another client changed the item, review the host's current queue before
submitting the retained edit again.

A waiting tool displays the choices its runtime offered. Open **Scope and
request details** before choosing a broader grant. If someone else answers
or the deadline passes, the card shows the decision the host recorded.

## Save a conversation transcript

In **Sessions**, open the session’s management menu and select **Export text**
on the **Transcript** card. Choose a destination in the native Save dialog.
The ChatMD file contains committed messages visible to your account. Your
unsent draft stays in the composer. You can also export an authorized archived
conversation while its runtime is stopped. If access changes before the file
is published, an existing file at the destination keeps its previous contents.

## Upgrade a conversation's pinned prompt

Open **Details** in a catalog-backed conversation. **Pinned source** shows
the installed revision and an available target verified by the current runtime.
Stop the session before opening **Review prompt upgrade**. Review both pins
and upgrade only when you intend to adopt the target. When the host identifies
a moderator replacement, confirm it explicitly in the same review.

The host preserves the conversation history, session identity and generation.
Your draft stays in the composer, and the session stays stopped. If the result
is interrupted, check the original upgrade receipt. A newer catalog revision
requires a fresh review.

## Workflow parity

| Workflow | Current terminal or shared service | Desktop contract |
| --- | --- | --- |
| Connect, identify a host and choose a session | `chat_tui` can attach locally or via Unix/HTTP. Named nonsecret profiles can pin server identity. The embedded host can use a durable workspace store and has an isolated transient mode. [CLI](../../bin/chat_tui.ml) · [Profiles](../../lib/agent_transport_client/connection_profile.mli) | Start with the local fixture flow. Later connect to named hosts, scope selections to the `(server, session)` pair, and verify the authenticated principal at reconnect. Transport access and host provider login are separate. |
| Find, switch and organize | TUI history find searches materialized messages. Shared admin/catalog clients support paging, projects, workspaces, names/labels and cross-project collections. Conversation search returns bounded results and revision-aware history locations. [Admin](../../lib/agent_client/admin.mli) · [Search](../../lib/agent_client/conversation_search.mli) | Browse without activation. Bind search and switching to current authority, bound history around a hit, and refresh stale hits or metadata edits. Collection membership leaves the session's runtime, prompt and physical workspace intact. |
| Inspect and manage | `chat_tui` admin and shared clients provide typed lifecycle/read operations. A retained session may be restored and resumed explicitly. Start, stop, detach, export and destructive operations have distinct effects. [Sessions and workspaces](../agent-server/sessions-and-workspaces.md) | Expose eligible lifecycle actions and clear failure or confirmation states. Opening a retained session and starting a new operation are separate user actions. |
| Live turn, tool activity, approvals and pending input | TUI already sends, streams, cancels and answers current permissions. Shared controls add catalogued pending input, safe-boundary/deferred admission and revisioned replacement/cancellation. A permission response uses its offered choice, identifier and generation. [TUI loop](../../lib/chat_tui/app.ml) · [Shared controls](../../lib/agent_client/session_handle.mli) | Show acknowledgement, progress and terminal outcome distinctly. Adopt shared approval and pending controls with fresh attachment state. Use exact revision checks, and read current state if permission or pending-input ownership races another actor. |
| Edit, continue and upgrade a pinned prompt | The TUI's edit command copies into a fresh draft. A canonical history edit and explicit continuation are already typed. The daemon also handles `Session_upgrade_prompt`, with stopped revision, verified target and migration approval checks. [TUI commands](../../lib/chat_tui/controller_cmdline.ml) · [Session handle](../../lib/agent_client/session_handle.mli) · [Daemon handler](../../lib/agent_server/command_handler.ml) | Canonical edits require an explicit continuation. Prompt upgrade uses a fresh catalog review and preserves history. Rebuild and draft copy remain distinct actions. |
| Effective model, configuration and provider login | The installed provider CLI uses selected host login/status/challenge/cancel/logout operations. Session configuration reports effective values and accepts a validated patch. [Provider CLI](../../bin/provider_commands.ml) · [Configuration](../../lib/agent_protocol/session_configuration.mli) | Surface effective settings and next-request changes separately. Initiate the host's login flow and present only shared nonsecret status and authorized challenge data. TUI private client-side typeahead execution is outside the selected desktop scope. |
| Goals, Runs and automation | Managed completion uses shared Run admission/status. Goal and recurrence clients expose existing sessions and authored fresh runs; the service owns due times, occurrence history and late/missed policy. [Run views](../../lib/agent_client/run_views.mli) · [Goals](../../lib/agent_client/goal_controls.mli) · [Recurrence](../agent-server/recurring-automation.md) | Reuse exact plan/source admission and typed results. Expose selected goal and interval/calendar controls and host availability policy through the shared scheduler. IDE run/test tools retain their developer-specific source and execution views. |
| Skills, instruction packages and context | Existing instruction APIs expose selection, availability and control. Recovery APIs expose scoped bounded reads, transition/rollover status and explicit note shares. [Instruction controls](../../lib/agent_client/instruction_controls.mli) · [Recovery windows](../../lib/agent_client/recovery_windows.mli) | Reflect effective capability state under current host scope. A per-session note share is an explicit owner operation with a selected note basis, recipient, expiry and revocation. Package selection confers no tool permissions. |
| Discover commands | The TUI has a small modal command set and individual CLI entry points. Its legacy parser lowercases whole command lines. [Terminal command dispatch](../../lib/chat_tui/controller_cmdline.ml) | Share stable command IDs, typed arguments, context availability, help and guarded dispatch. [Session command contract](../../lib/agent_client/session_commands.mli) |

## Shared commands

`Agent_client.Session_commands` is the shared contract for the
[Workbench launcher](desktop-ui/shell.md) and
[Conversation composer](desktop-ui/conversation.md#commands-in-session-context).
Press **⌘K** in Conversation or Studio to open the launcher. Leave the field
empty to browse commands, or enter a phrase from a saved message. For example,
a search for `release notes` can bring up a conversation whose title is
unrelated to those words. The excerpt shows where the phrase occurred. Use the
arrow keys and **Return** to open that passage, or **Escape** to return to
your editor or unsent draft.

Search uses the current runtime and its workspace selection. In Library it
also uses the current project or collection. Results are bounded. **See all
results in Library** carries the phrase into the paginated search. When a
saved passage has changed, OChat checks the original hit again and opens a
refreshed search on its runtime if that runtime is still available.

In a conversation, type `/` in the composer to see the ten session commands and
their availability. For the commands available in the TUI today, see the
[terminal command dispatcher](../../lib/chat_tui/controller_cmdline.ml).

| Surface | Registered commands |
| --- | --- |
| Session | `find`, `details`, `runs`, `goals`, `schedules`, `skills`, `recovery`, `source`, `continue`, `cancel` |
| Launcher destinations | `sessions`, `attention`, `new`, `hosts`, `organize`, `studio`, `testing`, `repl` |
| Terminal additions | `compact` (`c`, `cmp`) and `work` (`jobs`) |

A selected surface chooses literal input or explicit command mode. Explicit
commands accept a leading slash and the terminal also accepts colon aliases.
Only command names and aliases match case-insensitively. `find` optionally
seeds the existing Find query with the original bytes. `source` takes its exact path and revision
from the currently authorized source pin. Completion lists command metadata and
availability from the current observation. It performs no reads, mutations or
inference. The registry rejects unknown commands, arguments on other commands,
and multiline or malformed command input. Terminal editor commands, submit,
quit, shell-security controls and destructive history edits retain their existing
entry points. Account and model changes use the existing provider and session
configuration services.

The activation captures the observed Initialize, frontend route epoch and exact
host-qualified session, generation and attachment when selected. The next
observation must still authorize the same target. Selected continuation,
cancellation and compaction enter the existing authorized client operation with
the shown revision or operation ID and verify the selection at serialized request
admission. Source and inspector navigation enter their destination's ordinary
authorized read path. A command outcome that arrives after the route changes
stays with the original invocation and its receipt.

## State and recovery

- **Connection and capability.** A missing profile, wrong host or principal,
  stale attachment and unavailable feature are distinct causes. Reauthorize on
  reconnect before issuing controls. `Reconnect` already binds basic turn
  controls, including approval responses. The desktop controller's
  `Selected` capability binds pending input, canonical edit and continuation,
  configuration, organization, permission responses and child controls to
  one verified Initialize, attachment generation and mounted view binding.
  Reacquire on an authorized reattach. A view can check the current scope and
  mode before offering an action. The serialized request lane repeats those
  checks against the bound connection before it sends the command. Goal,
  recurrence and recovery operations check their own negotiated features. Schedule
  writes also require explicit acknowledgement uncertainty, so a withheld receipt
  can retain its exact original intent for an operator-requested check. A
  retired child declines new work and suppresses replies to in-flight reads.
- **Session and operation.** Desired `Running`/`Stopped`, observed activity
  such as `Idle`, `Waiting_for_permission` or `Failed`, and the client connection
  each have independent status. Disconnect is different from confirmed server
  detach or stop. A cancellation request needs terminal readback. Explicit
  detach must surface server failure, including a retryable lifecycle conflict.
- **Projection and replay.** Preserve the last authoritative view as stale
  during disconnect. Use cursor recovery or a fresh snapshot when recovery
  cannot continue from the cursor. Replace retired transient draft output.
  Durable events, ephemeral updates and authorized redaction have different
  replay behavior.
- **Uncertain work.** Associate an ambiguous submission with its original
  identity/key and query its typed receipt from the same authenticated host.
  `Missing`, `Unavailable`, `Pending`, `Failed` and `Committed` have different
  meanings. A transport failure alone cannot authorize resubmission. Durable
  host Run evidence survives beyond the client's in-memory command originals.
  Reconciliation may confirm a pending input or metadata mutation at a
  session revision. Read the current typed disposition to learn whether an
  item is queued, adopted, cancelled or unavailable. Goal, recurrence,
  instruction and recovery actions keep their own intent and key contracts.
- **Restart and mutation.** Read stored state before choosing explicit resume or
  another operation. Surface interrupted work and uncertain tool effects.
  Refresh after revision conflicts, expired approval or stale search
  navigation. Source preparation rollback is distinct from rolling back
  external effects.

[Session lifecycle](../../lib/agent_protocol/session.mli) ·
[Reconnect implementation](../../lib/agent_client/reconnect.ml) ·
[Command receipts](../../lib/agent_protocol/command_receipt.mli) ·
[Permissions and security](../agent-server/permissions-and-security.md)

## Session Goals in Conversation

Open **Goals** in a verified conversation’s inspector. The host supplies each
visible objective, progress, admission state, revision, turn budget and
accounting. **Create goal** saves the written objective and success criteria as
the Goal’s full objective. A newly created Goal is Held. A zero turn budget
admits no work. An available **Start goal work** opens a native input form
prefilled with that objective and admits one Workflow on the reviewed source,
session, Goal and catalog revisions.

**Hold goal** stops future Goal admission. The current Run owns its own active,
waiting or settled state. **Resume goal** re-enables a held Goal on its exact
existing Run. An automatic authored wake can proceed when ready. When an
enabled Goal has an authorized operator input checkpoint, **Resume goal work**
shows the actual waiting reason and submits typed input to that same Run.
The host checks the original checkpoint, configuration and source before
admission. **View goal run** links to the actual receipt, including results
outside the first page of Runs.

A borrowed session uses the same verified named host, account and writer
attachment. The inspector suppresses departed observations and commands whose
source or selection changed. If the input response is lost, **Check original
Goal input receipt** reads the original result after verified reconnection
without sending the text again. Creation, Start, Hold and ordinary Resume use
an explicit retry with the original immutable decision and key.

## Recovery notes in Conversation

Open **Recovery** in the selected session inspector to see owned note revisions,
issued shares and notes explicitly delivered to this session. The lists contain
metadata. **Read note** and **Read shared note** retrieve the exact selected
revision. Closing the inspector, changing sessions or losing the verified
connection removes the open text. An open note is checked against current
metadata so expiry or revocation removes it without another click.

A session owner with the host’s grant-management permission can use
**Share a note** to review the exact note revision, choose a host-verified
recipient and set an expiry. **Share exact revision** delivers a private
reference to that recipient. **Revoke share** withdraws future access.
If the outcome is uncertain, **Check note receipt** uses the original
request against the same verified session. On durable Embedded, the original
authenticated local session creator can share or revoke through a live owner
attachment. An ordinary borrowed writer or reader can use the read controls
their host permits.

## Codex comparison and open decisions

Published Codex desktop docs describe chats grouped by project, cross-chat
search and in-chat find, discoverable commands, and SSH-backed remote
connections with remote files, tools and credentials. They also document
scheduled work, integrated terminal and worktree handoff. These are documented
workflows. They establish the visible behavior used in this comparison.
[Commands](https://learn.chatgpt.com/docs/reference/commands#search-past-chats-and-find-in-a-chat) ·
[Remote connections](https://learn.chatgpt.com/docs/remote-connections) ·
[Schedules](https://learn.chatgpt.com/docs/automations?surface=app) ·
[Worktrees](https://learn.chatgpt.com/docs/environments/git-worktrees)

Codex CLI `main` at `ba4148faafaa9868d6b0fa74b570ec97ad0869c4`, inspected
2026-12-02, provides a slash-command list, resume/fork entry points and explicit
queue controls. These are source observations at that revision. Functional
parity can come from an existing OChat tool or authored workflow. The selected
scope includes canonical edit/continue and deferred pending input. Durable
branching, queue reordering and native managed worktrees remain unselected.
[Slash commands](https://github.com/openai/codex/blob/ba4148faafaa9868d6b0fa74b570ec97ad0869c4/codex-rs/tui/src/slash_command.rs#L100-L151) ·
[Resume/fork](https://github.com/openai/codex/blob/ba4148faafaa9868d6b0fa74b570ec97ad0869c4/codex-rs/tui/src/app/session_lifecycle.rs#L2038) ·
[Queue controls](https://github.com/openai/codex/blob/ba4148faafaa9868d6b0fa74b570ec97ad0869c4/codex-rs/tui/src/session_queue_commands.rs#L146)

Review local host lifetime, the number of simultaneously viewed hosts and
sessions, background subscription, remote pairing and command discovery before
desktop implementation. Diff review, terminal integration and workspace
handoff remain optional until selected in the joint mockup review.

## Acceptance

Qualify one representative command-center session flow through normal built
app entry points, reusing the first slice's host fixture and lifecycle proof.
Use an authorized profile to find and switch sessions, navigate bounded
history, run and cancel real fixture work, and recover after a controlled
connection loss. Include a selected authority-sensitive operator action and
verify terminal host state and shutdown. Record where existing service and
client checks prove the remaining state transitions, conflicts and failure
paths. Keep focused workflow checks with their features and reuse their
results instead of rerunning each check in the integrated flow. [Authoring
acceptance](desktop-authoring-integration.md) covers the separate edit/build/run
workflow. Packaging reuses the
representative flow at the installed boundary where appropriate. Unrelated
changes add no UI jobs. See the [agent-server scenarios](../../test/agent_server_e2e/scenarios/)
and [catalog contracts](../../test/session_catalog/).

## Copy a saved user message to a draft

For a complete, authorized saved **You** message, hover the row or use Tab to
reach **Copy message to draft**. On touch input the action stays visible. OChat
adds the full message after a blank line in an existing draft, then puts the
composer caret at the end. One Undo restores the previous text and selection.
The saved message stays in history, the clipboard is untouched, and no message
is sent.

## Edit a saved user message

In an idle conversation, reveal the message actions and choose **Edit saved
message** (the pencil beside **You**).
The sheet starts with the complete original text and explains which later
entries will leave the active history. **Cancel** preserves the conversation.
**Save edit** keeps the earlier entries and replaces the selected message. The
host retains the previous revision and the composer keeps its unsent draft.

Choose **Continue saved history** to start a turn from the revised conversation.
Saving alone makes no provider request. A history conflict keeps the proposal
in the sheet for review. If the save reply is lost, **Check receipt** checks
the original request. Editing requires write access and a complete plain-text
user message that fits the native editor.

### Stop, cancel, start and resume

In the Conversation inspector, open **Details** and choose **Stop session** to
review the consequences. Confirming closes admission to new work and pauses
enabled schedules. An active turn can still finish. Choose **Cancel current
operation** to interrupt that particular turn. The composer keeps its draft.

Once the runtime is stopped, **Start stopped session** makes it available again.
Starting alone sends no message. After restoring an archived session, use the
Library’s **Review resume eligibility** action and choose **Allow resume** to
permit attachment again. A paused schedule has its own resume control.
