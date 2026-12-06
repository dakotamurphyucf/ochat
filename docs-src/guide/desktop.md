# OChat Desktop

OChat Desktop is a development beta for Apple Silicon Macs. If you have an
`OChat.app.zip` package, extract it and open `OChat.app` in Finder on the Mac
where its native libraries are installed. The `package.json` alongside the ZIP
records the build's minimum macOS version. To build and provision your own copy,
follow [Build and open](https://github.com/dakotamurphyucf/ochat/blob/main/desktop/README.md#build-and-open).

On first launch, OChat opens **Sessions**. If the sidebar is hidden, use
**Toggle sidebar** in the title bar. Choose **Sessions** for conversations,
**Runtime hosts** to manage connections, or [**Agent Studio**](desktop-studio.md)
to edit and test source.
You can run a conversation on **This Mac** or use an account on a named runtime.
The runtime you choose owns the session, its provider settings and its tool
permissions.

On macOS, open **System Settings → Accessibility → Display** to change Library
appearance. **Increase contrast** strengthens outlines and **Reduce transparency**
makes sheet backdrops opaque. Both settings simplify Library artwork.

## Start a conversation on This Mac

1. Open **Runtime hosts**, select **This Mac**, and choose **Manage provider**
   if you need to sign in. Review the provider and account before completing
   authorization. The local runtime uses the same provider configuration as
   the terminal client.
2. Open **Sessions** and choose **New session**. Give the session a name,
   choose **This Mac**, select a workspace folder you intend the agent to work
   in, and choose its **Agent definition**. For example, select a small project
   and a trusted ChatMD definition that can read its files.
3. Enter a request such as “Summarize this project’s README.” Use **Send** or
   **⌘Return**. Return alone adds a line. Review any tool approval in context
   before granting it. Choose **Allow once** only if the specific action matches
   what you want to authorize. If two tool requests are waiting, the one you
   approve can continue while the other still waits for your decision.

See [provider setup](../agent-server/quickstart.md#provider-environment),
[writing an agent definition](../chatmd/README.md), and
[tool permissions](../agent-server/permissions-and-security.md).

## Work on a named runtime

If an operator has granted you a daemon account, open **Runtime hosts** →
**Pair runtime**. For example, enter the address your operator supplied, such as
`https://runtime.example.com/`, and select the local daemon credential file they
issued. Review the server identity and authenticated account before confirming.
Plain HTTP is for literal loopback addresses such as `127.0.0.1` or `[::1]`.
A local Unix socket is also supported.

Choose **Browse sessions** on the selected runtime to open its catalog, or
open the picker showing the current runtime in **Sessions** and choose the
paired runtime.
Create a session using a workspace and definition from that runtime's catalog.
A read-only attachment lets you inspect authorized history. Sending uses a
writable attachment with the host's current grant. If disconnected, use
**Reconnect** and review any change in host identity or account before pairing
again. Quitting the desktop app releases its connection to a named runtime.
Work that runtime owns can continue.

If the connection drops before you see the result of **Create session**, the
runtime may already have created it. If Quit asks about the unresolved request,
choose **Keep OChat open** so you can check it in the running app. If needed,
choose **Reconnect** in **Runtime hosts** for the original pairing. In **New
session**, select that runtime and choose **Check creation receipt**. OChat
checks whether the runtime created the session, then tries to open that same
session. If either result is still unknown, reconnect to the original runtime
as needed and check the receipt again. This continues the original request
without creating a second session.

If OChat confirms the creation but the session changed before opening, close
**New session** and select the current session in **Sessions** under the same
runtime. The original creation has already finished.

See [sessions and workspaces](../agent-server/sessions-and-workspaces.md) and
[HTTP transport](../agent-server/transports/http.md).

## Find and return to a session

To continue a conversation, open its row in **Sessions** under the same
runtime and account. Use **Start** for a stopped session when the app offers it.

To find an earlier message on one runtime, open the picker showing the current
selection, such as **This Mac**. Its accessibility label is **Runtime host**.
Choose the runtime, enter a phrase in **Find a session…** (labeled **Search this
runtime** for assistive technology), and press Return. Under **Conversation
matches**, select a passage to review its **Conversation context**. Choose
**Open in conversation** when offered to go to that passage.

<div>
<img src="../../assets/desktop-session-search.png" alt="Sessions showing a message match and its surrounding conversation in the selected runtime" width="1440" height="901" loading="lazy" decoding="async"/>
</div>

The preview shows the messages around the match. Use **Open in conversation**
to jump to the matching message.

When available, choose **All hosts** from the same picker and use **Find a
session…** (labeled **Search all hosts** for assistive technology) to find
sessions or saved messages across catalogs you can access. Use the host shown
with a match to tell conversations with the same name apart.
Press **⌘K** for commands, or type a session name or words from an earlier
message. Use the arrow keys and Return to open a result. A message result opens
at the matching passage. Use **Find** to search just the current conversation.
Escape closes the launcher and returns to your draft and its selection when
you opened it from a conversation.
Use **Back** to return to your previous Library scope, search and page.
**Organize** groups sessions into projects and collections
without changing their execution workspace. The row's **Manage session** panel
offers **Export text** and archive or restore actions where permitted.

Reopening a window while OChat is still running returns to the last view.
When you quit with an unsent message or unsaved Studio edits, choose what
should happen to your drafts:

- **Keep drafts and quit** saves eligible drafts privately on this Mac. Use
  this when you want to finish a message or file edit after restarting OChat.
- **Discard drafts and quit** drops the unsent messages and file edits in the
  review. It also removes matching saved drafts you previously restored.
  Saved drafts you could not reopen, or that were replaced since you restored
  them, remain available when you have access to the original work.
- **Keep OChat open** returns to your work. In Studio, choose **Save** when
  you want to write your edits to the working copy itself.

To recover a kept message, reopen the original conversation. For a named
runtime, reconnect with access to the same account and session. The draft
returns to the composer with **Draft restored from this Mac**. Review it
before sending. If you clear the restored message, **Keep drafts and quit**
remembers that you cleared it. The composer will be empty next time.

After Quit, OChat can reopen **Sessions**, **Runtime hosts** or the **Agent Studio**
shell. An eligible last conversation on **This Mac** opens recent saved
history in read-only mode. Choose **Connect This Mac** to return to the live
conversation. For a named runtime, use **Reconnect** in **Previous conversation**
to verify the original pairing and reopen that session. If OChat cannot
verify access, choose a destination from **Sessions**. Opening saved history
starts no turn.

## Adopt source edits in an existing session

An existing conversation keeps its pinned agent revision while you edit or
publish source in Studio. To adopt an updated revision that the runtime has
made available, use **Review prompt upgrade** in the session inspector on a
stopped writable session. Review the verified revision before confirming
**Upgrade prompt**. Review moderator replacement separately if it requires your
approval. The upgrade preserves conversation history and leaves the session
stopped until you start it. To change source independently of that conversation,
open [Agent Studio](desktop-studio.md).

## Inspect session settings, history and instructions

Open **Session inspector** in the conversation. Under **Details**, **Next
request model** shows the model and reasoning choices your runtime offers.
Selecting an available option saves it for the next request. **Effective**
shows what the current or most recent request actually used.

To correct eligible saved input, open **Edit saved message** on that message
in the timeline. Review which later entries will be removed before choosing
**Save edit**. Saving changes the history. When offered, **Continue saved
history** explicitly starts a new turn. See [history and synchronization](../agent-server/sessions-and-workspaces.md#history-and-synchronization).

Under **Skills**, **Instruction packages** distinguishes host discoveries from
packages **Selected by this session**. Use **Inspect source instructions** to
read authorized source. **Capture snapshot** and **Read captured snapshot** let
you review the exact bytes. Where you can change the selection, choose
**Activate capture** or **Replace with capture** to use that reviewed revision.
[Instruction sources and permissions](admitted-instructions.md)

## Check delivery or recover context

If a Send reply is interrupted, open **Session inspector** → **Recovery** and
use **Check receipt** for the original message. **Message accepted** confirms
the host recorded that send. Expand **Original message** to review its text.
When its saved entry is in the loaded history, **Show message** takes you to
that entry. A missing receipt leaves the Send outcome uncertain.

If the runtime offers recovery windows, expand a
**Previous window** and choose **Show checkpoint in history** when available.
Use **Return to current conversation** to resume reading live history.
[Context recovery and rollover](../development/operator-recovery-rollover.md)

**Recovery notes** in the same pane are private saved text. Choose **Read note**
to open an authorized note. An authorized source owner can choose **Share a
note** on its row, verify the displayed revision, select an eligible **Recipient**
session on the same runtime and set **Expires after**. Confirm **Share exact
revision**. The recipient uses **Read shared note** in its own Recovery pane
with current transcript-read access. An authorized read-only attachment is
sufficient. The share grants access only to that exact revision. **Revoke share**
and expiry stop future reads.
[Recovery note sharing and access](../development/recovery-note-shares.md)

## Inspect a Run, set a Goal, or schedule work

- **Runs** shows the host's admission receipts and terminal outcomes. Where the
  runtime offers an authored worker, **New run** → **Fresh session** lets you
  review the worker and its captured revision before starting. Use **Open child
  Run** after admission to inspect the child separately.
  If a managed Run's admission reply is interrupted, reconnect the original
  runtime. Use **Check receipt** in **Runs**, or on the selected host in
  **Runtime hosts** when offered. It checks the original request without
  starting another Run. A committed receipt confirms admission. Open the Run
  itself to inspect its current state.
- **Goals** → **Create goal** records an objective, success criteria and a turn
  budget. **Save goal** leaves it held. Use **Start goal work** to begin, then
  **View goal run** to see its exact receipt. [Goal lifecycle](chatml-authoring-goals.md)
- **Schedules** → **Create schedule** can send input to an existing session or
  start an authored worker. Choose an interval or a calendar rule. For a calendar,
  review the time zone, daylight-saving behavior and missed-occurrence policy.
  Fixed intervals use minutes by default. Enter `45000 ms` for 45 seconds.
  Choose **Save paused**, review the definition and use **Resume** when ready.
  **Occurrence details** shows retained attempts, including missed and failed
  occurrences. Stopping the controller pauses future occurrences. If an owned
  child prevents deletion, use **Manage session** → **Archive session** to
  remove the stopped controller from the active list and keep its history.
  [Recurring automation](../agent-server/recurring-automation.md)
