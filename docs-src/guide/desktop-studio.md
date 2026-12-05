# Agent Studio on Desktop

Open **Agent Studio** from the sidebar, or open a conversation's **Session
inspector** → **Details** → **Open Agent Studio** to work on its source.
When you enter Studio from a conversation, **Back to [session name]** returns
to that conversation. If its named runtime disconnects, the link reads
**Return to session**. Follow it and choose **Reconnect** to resume access
through the original runtime pairing.

Studio initially selects the originating conversation’s runtime. Check
**Studio runtime**, then choose a source root and a Project entry or ChatMD
file authorized on that runtime. A local Developer policy or a named runtime’s
account grants determine which source and execution actions are available.

## Open a working copy

To edit an existing folder on your Mac, click **Choose local folder…** in
**Explorer**. If Explorer is hidden, use **Toggle Explorer**. Select the folder
in the picker and confirm with **Choose folder**.

To edit a Project from a named runtime, open its authorized capture and copy
it to your Mac.

1. Select the named runtime in the header’s runtime picker, labeled **Studio
   runtime**. In **Explorer**, choose its source root and use **Select** beside
   the Project JSON file. In **Agent definition**, choose the Project entry and
   environment, then choose **Open Project**. Use **Toggle agent definition** if
   the pane is hidden.
2. In the Studio header, choose **File actions** → **Open working copy…**. On
   wider windows, you can also use the separate **Open working copy…** button
   beside the header actions. Under **Source**, choose **Remote Project
   capture** when offered.
3. Pick the first file under **Open member** and enter a **Local folder name**.
   Choose **Create local copy and open**, then select its parent folder and
   confirm with **Choose folder**.

**Save** writes to the new local folder. To make your edits available to the
runtime, publish a revision as described below.

To return to a working copy you already opened in this app session, choose
**File actions** → **Open working copy…**, select its name under **Source**,
and choose **Open**. Its existing tabs reopen. You can also select it from
**Local working copy** in Explorer.

## Read and edit source files

Open authorized files in **Explorer**. The source editor accepts UTF-8 text
without NUL bytes, up to 256 KiB per file. To work in a ChatML Project, choose
**Select** beside its Project JSON file. Choose the file name to edit its JSON.
Studio highlights these formats:

- ChatML implementations (`.chatml`), interfaces (`.chatmli`), and ChatMD
  definitions (`.chatmd`), including their embedded scripts.
- S-expressions such as `server.sexp`, JSON such as `chatml.project.json`
  and `authoring.lock`, and JSON Lines (`.jsonl`, `.ndjson`).
- Markdown (`.md` and `.markdown`), including project readmes, `AGENTS.md`,
  `SKILL.md`, and standalone `.chat.md` files. In the editable source, colors
  distinguish headings, list markers, links, inline code, fenced blocks, and
  front matter.
- OCaml, Python, JavaScript, TypeScript, JSX, TSX, and Rust.

Authorized files in unrecognized text formats remain editable as plain text.
Studio can show syntax colors as ChatML, ChatMD, JSON, JSON Lines, S-expression,
and Markdown files open. The common-language grammars color source in the
background. Large or dense files can have colors only at the beginning.
Checked diagnostics, types, and navigation are separate from syntax colors.
They require a selected ChatMD script or ChatML Project and current authoring
access.

Studio retains up to six source tabs across working copies. To free a slot,
close an unused tab after saving any edits you want to keep. **Keep draft and
close** still uses a slot. You can reopen that draft from **Explorer** to save
and close it.

To complete a module member in a ChatML working copy, place the caret after
the dot (for example, `Helpers.`) and press **Control-Space** or choose
**Assistance** → **Show completions**. The suggestions come from the selected
Project and environment. Use the arrow keys and **Tab** to insert a suggestion,
or click its row. **Escape** returns to the editor without changing the draft.
An accepted completion is one edit you can undo with **⌘Z**. In an incomplete
draft, suggestions may be marked **Provisional** or **Syntax only**.
After editing the draft or switching Project, environment or runtime, open
completions again for the new context.

<div>
<img src="../../assets/desktop-studio-completion.png" alt="Agent Studio editor with a menu of provisional ChatML member suggestions beside the caret" width="1280" height="801" loading="lazy" decoding="async"/>
</div>

Agent Studio shows **Provisional** suggestions while you edit an unsaved
ChatML draft.

If you scroll the caret offscreen while the editor stays focused, use the same
shortcut or Assistance menu. The list opens along the top edge of the editor
when the visible editor has room for a complete suggestion.

Pause the pointer over a checked ChatML symbol to see its type. The hover
card wraps long signatures, colors the parts of the type, and names the
environment used to check it. For the keyboard equivalent, place the caret
on the symbol and choose **Assistance** → **Show symbol info**. Press
**Escape** to dismiss the card and continue editing. **Display shortened**
means the card shows part of the type. Call hints that track the active
argument are unavailable.

## Inspect a ChatMD script

Open the editable ChatMD working copy. Use **Assistance** → **Select ChatMD
script** to find a script by ID. In embedded code, place the caret on a symbol
and choose **Assistance** → **Show symbol info**. For example, the checked
string decoder in `decode(Embedded.value)` shows `fun(string) -> string` with
the selected script and environment. **F12** or **Assistance** → **Go to
definition** goes to the checked definition when Studio can map the location
exactly. A position in a RAW block's code can have an exact mapping. On a RAW
delimiter, Studio leaves the caret in place and reports **This position has
no exact authored script mapping.** Move the caret onto the code to try again.
Markup and ambiguous source positions have no checked type at the caret.

While editing a `src` value, use **Show completions** to suggest files and
folders from the selected root. Eligible suggestions are labeled **Authorized
path**. Access is checked again when you open the file.

To try a compiler-checked example, choose **Assistance** → **Show checked
script example** in a script body or selected ChatML Project entry. When
available, the row tells you what accepting it replaces. Accepting replaces the
whole body or entry in your draft. Use **Escape** to cancel or **⌘Z** to undo
the replacement.

For an external script, put the caret in its `src` attribute and choose
**Assistance** → **Open external script**. The read-only tab identifies the
verified script and environment. Use **F12** on a call in that tab to select
the checked declaration, or **Shift+F12** for references. Reopen the script
from the ChatMD declaration if the source selection changes.

## Review Problems and manage drafts

Choose **Open developer panel** if the dock is hidden, then **Problems**.
Select a diagnostic to reveal its location in the current source. A **Quick
fix** appears when the checker offers an applicable repair. It changes the
editor draft. Use **Undo** to reverse it or **Save** to write it to disk.
**Approximate declaration** identifies related ChatMD source when Studio
cannot select an exact range.
[Checked analysis and diagnostics](chatml-development-services.md#display-diagnostics-at-the-correct-position)

If a file changes on disk while you edit, saving opens **File changed on disk**
with **Your draft** and **On disk**. Choose **Keep editing** to retain the draft,
or **Back up and reload** to open the disk version and keep a backup. Use
**Restore backed-up draft** to return that text to the editor. When closing an
unsaved tab, **Keep draft and close** lets you reopen the draft from Explorer
while OChat is running. **Discard draft…** asks for confirmation before
dropping the unsaved changes.

To carry an unsaved edit across an app restart, choose **Keep drafts and
quit** when quitting OChat. Reopen the original working copy. For a named
runtime, reconnect under the same account so Studio can check current access
to that working copy. Kept edits stay on this Mac. Choose **Save** in Studio
when you want to write the file. If Studio cannot verify a named working
copy, choose **Keep OChat open**. Reconnect to the original runtime, or use
**Save** to keep the edit in your local file before quitting.

If the file changed while OChat was closed, **Review retained Studio draft**
shows the retained text alongside the file on disk. **Restore unsaved draft**
places the edit in the editor. **Keep for later** dismisses the review and
keeps the draft available. Choose **Discard retained draft** to remove that
copy. The disk file changes only when you choose **Save**.

If you restore a draft and then undo its edits back to the saved file,
**Keep drafts and quit** removes the old recovery copy. The file will reopen
with its saved text.

## Choose the revision to test

Studio's editor analyzes your current draft. Execution uses a saved or published
capture on the selected runtime. Saving updates your working copy. It leaves a
conversation's pinned definition and any existing execution receipt on their
original revisions.

- **Saved Project**. Choose the entry and environment, then **Capture saved
  sources**. In Testing, select the authorized **Testing source root** and
  choose **Verify saved capture**. The runtime's Project must match the saved
  working copy. Verify the capture again after changing the saved files.
- **Published bundle**. In a working copy eligible for publication, choose
  **Capture saved sources** and **Publish…**. Review the exact saved files and
  destination before confirming **Publish revision**. Once the runtime verifies
  it, choose **Open published bundle**. When both sources
  are available, **Use saved capture** and **Use published capture** switch
  the capture used for the next admission. The selected revision is shown
  alongside the runtime and environment.

If Studio shows **Publish outcome unknown**, choose **Check status** to ask the
same runtime about the original request. If disconnected, use **Reconnect** in
**Runtime hosts** with the original pairing, then return to the same working
copy. An **Upload staged** result can offer **Resume publication**. When Studio
can establish that it sent no Commit, it can offer **Review new publication…**,
including after the original session context expires. Check the saved Project
and destination in the sheet. Choose **Publish standalone revision** only if
you want a bundle independent of the original session. **Check original status**
remains available for the earlier request.

Open **Testing**, choose **Run & test** in the header, or choose **Open Testing**
from **⌘K**. **Run check** compiles the capture without executing initializers.
For **Fixture**, use **Configure fixture…** to supply the input expected by the
entry. **Run fixture** uses the admitted deterministic environment. You can
configure Fixture with all six source tabs open. If you switched from the REPL
to Testing, choose **Apply input** or **Cancel** to close the form, then select
the **REPL** dock tab to resume the same unsent expression and selection.

**Review Live run** shows the exact capture and target before **Run Live**. Run
Live only when you intend to use that runtime's real provider and tool policy.

See [Authoring and Developer services](chatml-development-services.md) for
the capture, Check, Fixture and Live contracts.

## Try a statement and a Task in the REPL

1. Open the **REPL** dock tab or choose **Open ChatML REPL** from **⌘K**. Verify
   the saved capture or open the verified published bundle, then select the
   capture. If saving locally and **REPL source root** is offered, select the
   authorized root and choose **Verify saved capture**.
2. Open **Choose REPL target…** and select the **REPL prompt** and **REPL
   workspace**. Choose **Use target**, then **Create REPL**. This console keeps
   its original capture as you edit the source or select another revision.
3. Enter `21 + 21` and choose **Submit** to see `int = 42`. Submit
   `Task.pure(8)` to obtain a Task value. Choose **Run Task 1** for the first
   Task in a new console and wait for `Task succeeded 8`.
4. Use **Open REPL as tab**, **Expand REPL**, and **Return to tab** or
   **Return to dock** to move the same console. **Dock REPL** returns the tab to
   the dock. The transcript, unsent expression and text selection carry across
   the move. Studio also keeps the original source tab and its selection.

## Inspect the execution that produced a result

Choose **View statement trace**, **View Task trace**, or a Fixture's **View trace**
when offered. **Traces** opens that execution's exact receipt. A compiler-only
Check has **View receipt** instead. A trace source link such as
`main.chatml:1:1` identifies the position in the captured source. When the
working draft differs, current read permission can allow **Captured source**
to show the original bytes in a read-only excerpt. The trace's selected revision
and the editor's draft remain distinct.

See [bounded execution tracing](../design/chatml-execution-tracing.md),
[the terminal REPL walkthrough](chatml-development-workflow.md), or
[return to the Desktop guide](desktop.md).
