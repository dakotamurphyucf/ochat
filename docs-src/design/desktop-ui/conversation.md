# Conversation and session inspector

The conversation is a reading surface with a persistent message composer and a
session inspector. The title names the selected session. The subtitle names its
pinned agent, source revision and workspace. Host and activity are visible
without opening the inspector. The [workbench shell](shell.md) owns global
navigation, the launcher and host status. See [the design index](README.md)
for the approved visual reference, including the conversation in
`beauty-review/conversation.png` and the interactive workbench. The screenshot
shows the wide layout with Details open. The secondary forms below use the
approved New Session sheet treatment.

## Identity, attachment and view state

Open against the authorized host and exact session reference. Join the host's
observed principal, attachment and session generation with that reference.
Keep lifecycle, observed activity, and connection/access as independent
facts. A running lifecycle with idle activity is **Ready**. A stopped session
can be attached for reading. An attached observer may be read-only. Navigation,
scrolling, opening a sheet, and showing an existing session are read/navigation actions.
A view or window may close while a host operation proceeds. Late delivery
updates the appropriate session's projection independently of window focus and
selection.

The view owns the draft, caret/selection, reading anchor, open inspector
section, and opened tool disclosures. Restore them when returning from another
conversation, the library or Agent Studio. Scope durable view state to the
verified host, authorized account and session, and apply asynchronous results
only to a matching live binding. Preserve the reading anchor within the live
timeline using entry identity and an offset. Bound saved draft and view state.
A stale snapshot is marked explicitly and may remain visible only while
authorized. If verification fails after an account or host identity change,
withhold messages, tool payloads, approval scopes, receipt text and inspector
details from the failed context. Keep the original draft scoped to its owner.

Use the shared controller, one notification owner per physical subscription
and current session/capability handles. Apply ordered durable events before
supplementary live deltas. Retire ephemeral output on authoritative replacement.
Bound queued commands, retained state, projection events, transcript requests
and active native rows. Snapshot fallback uses the same bounds as normal
attachment. The desktop window's lifecycle and reconnect rules are specified
in [runtime integration](../desktop-runtime-integration.md), with commands and
parity in [session workflows](../desktop-session-workflows.md).

## Native layout and visual values

All sizes are logical points at the default scale. Measure the **conversation
content width** after shell/sidebar layout. Use platform system sans for the
interface and prose, and IBM Plex Mono for code, payloads and compact IDs
with Menlo or the platform monospaced face as fallback. Use tabular numerals
for timestamps, counters and durations when the font exposes them. Use one
stroke icon family with the labels and purposes below, ordinarily 13–17 pt.
Decorative icons share their container's semantics. The [foundation](foundation.md)
covers shared type, artwork and system preferences.

| Width and region | Layout |
| --- | --- |
| Header | A 73 pt header with a 1 pt bottom rule. One row at regular width, 23 pt horizontal padding, 13 pt gaps. The agent emblem is 40 pt square with 11 pt corners and a 21 pt icon. Title 18 pt/1.18, weight 680, slight negative tracking where available. The title truncates visually with its full AX name intact. Metadata is 12 pt muted with a 5 pt top margin, 8 pt gaps, and 11 pt mono for the pin. At the right, host/activity capsule then Find and Session inspector icon buttons. |
| Host/activity capsule | 6 pt colored dot, 7 pt spacing, 5 × 9 pt inset, 1 pt outline, 7 pt corners, at most 200 pt. Host 11.5 pt/500 muted, status 11.5 pt/610. Label the state in text. **Disconnected** and **Needs approval** are amber, **Stopped** neutral, and **Ready**, **Running**, **Complete** teal. Lifecycle and observed activity remain inspectable in Details. |
| Reading track | Center the timeline and composer on the same column. Column width `min(available − 52, 725)`. Timeline scrolls independently below the header and Find bar. Keep composer at the bottom of the track. Open transcript and payload fields with a stable vertical scroll owner and a visible native scrollbar when appropriate. |
| Inspector above 760 pt | Dock right at 302 pt, with a 1 pt leading rule and independent content scrolling. A fresh wide route may show Details by default at 1020 pt of conversation width or more. Restore the user's previous open or closed state on return. |
| Inspector at 541–760 pt | Overlay the rightmost 302 pt below the header. Keep the reading track in place. Use 15 pt header padding, 9 pt header gap and 18 pt reading inset on each side. Drawer shadow offset −8 × 0, blur 24, black 40%. Actions that navigate into history or to an approval close the overlay. |
| Inspector at 540 pt and below | Inspector takes the entire track below the header. Keep underlying text, selection and reading state, while withholding underlying focus, pointer input and AX traversal. Remove the drawer shadow and leading rule. Header padding 10 pt, reading inset 12 pt. Move the full host name from the capsule to header/system status and Details. Banner actions wrap onto a second line aligned with the message. |
| Conversation at 440 pt and below | Header uses two rows with a 24 pt leading Overview slot, 7 pt horizontal gaps and 9/7 pt top/bottom padding. Title 15 pt on the first row. Pin, 10.5 pt activity capsule and 28 pt Find/Inspector buttons on the second row. Hide the header emblem and workspace metadata before hiding the title or controls. Details retains workspace and model, including when the composer model shortcut is omitted. Capsule max 120 pt, inset 2 × 6 pt. Hide the visible keyboard hint, retain the binding and its accessible description. |
| Very short windows and input scaling | History retains a usable scroll region. Composer shelf initially caps at 58% of track height and its pending list at 22% of window height. Let the shelf and individual payloads scroll as necessary. Preserve wrapping and useful hit regions as type grows. For coarse pointing target 44 pt hit areas by enlarging rows or using spare space. Avoid overlapping targets. Keep exact UI text legible with platform font substitution and window scaling. |

The dark design uses these opaque sRGB values. “Pane” means the muted
inspector, disclosure and form-footer background. “Tint” means the quiet
violet used behind selected controls and inline code. “Outline” is the
conversation border for the composer, controls and user turn. Preserve the
mixes at full precision when resolving runtime themes and round once for
8-bit paint.

| Role | Default sRGB | Mix or placement |
| --- | --- | --- |
| Base, canvas, panel, raised surface | `#14151e`, `#161721`, `#1d1f2b`, `#242736` | Outer background, reading canvas, composer/sheet material, raised controls |
| Ink, muted, body | `#f5f3fb`, `#bbc0d1`, `#f2f0f9` | Body is 95% ink over muted |
| Rule, focus, hover | `#363849`, `#c5baff`, `#2d3040` | Divider, visible focus ring and interactive hover |
| Violet, teal, amber, error red | `#bbadff`, `#86ddc8`, `#f3bd88`, `#f29ba3` | Selection, successful/attached, waiting/attention, failure |
| Pane, outline, tint, code ground | `#1c1e2a`, `#4b4b66`, `#36374e`, `#161721` | 91% panel over base, 84% rule over violet, 12% violet over raised surface, 80% base over panel |
| Blue, rose, Recovery | `#9fc6e2`, `#d8a3ce`, `#d4b4c9` | 53% teal over violet, 53% red over violet, 55% violet over amber |
| Header | `#232533` to `#1c1e2a` | 106° sRGB linear gradient, 0% to 48%, holding pane after that |
| Header/agent emblem | `#565475` outline, `#36374e` tint | Outline is 24% violet over rule. Header inset top highlight is violet at 15% alpha. Assistant avatar uses 145° `#464462` to tint with an 18% alpha inset top highlight. |
| Pin and separator | `#bbbdd9` | 82% muted over violet |
| User avatar and message | Blue glyph, `#4d576b` avatar outline, `#2a303d` avatar fill, `#222432` message | 22% blue over rule, 10% blue over panel, 67% raised surface over panel |
| Inline code and tool caption | `#52516f` inline outline, tint fill, violet ink. Tool caption `#222433`. | 21% violet over rule, 4% violet over pane |
| Search mark | `#6c5c53` behind ink | 35% amber over raised surface |
| Attention banner | `#72635d` outline, `#2c2a32` fill | 32% amber over rule, 7% amber over panel |
| Approval | `#302d33` to `#23242e`, `#393437` emblem | 112° gradient with 9% and 3% amber over panel. Emblem 13% amber over panel. Both use attention outline. |

Activity capsule outline is 23% status tone over rule and fill is 5% status
tone over panel. Teal resolves to `#485e66` and `#222933`. Amber resolves to
`#615757` and `#282730`. Neutral muted resolves to `#555768` and `#252733`.
Event icon outline is 25% tone over rule, and fill is 8% tone over pane.
For teal use `#4a6169` / `#242d37`, for violet `#575577` /
`#29293b`, and for amber `#655959` / `#2d2b32`. Color participates
in hierarchy alongside text, icon and placement.

### Control states and motion

- Secondary controls are 30 pt high minimum, with 5 × 8 pt padding, a 6 pt
  radius, 1 pt outline and raised surface fill. Text is 12 pt/590 with a 6 pt
  icon gap. Small controls have a 26 pt minimum and 3 × 5 pt padding. Header
  action slots are 33 pt square, with 5 pt between them. Keep 7 pt between
  wrapping actions. Transparent actions start muted and become ink on hover.
  Hover fill is `#2d3040`.
- Send, Queue and Allow once use violet fill and base ink at weight 670. Primary hover is `#c1b4ff` (90% violet over ink). Idle disabled Send/Queue
  uses tint fill, rule border and muted ink at full opacity to keep its label
  legible. Default disabled controls use 45% opacity and are inert. Give a
  stable visible reason in the nearby view wherever the state calls for a
  decision or recovery. A submitted cancellation has an explicit pending label.
- Active toggles use tint fill, violet ink and `#595678` outline (26% violet
  over rule). Hover, transient pointer press, toggle selection, focus and
  unavailable state are distinct. The approved conversation reference switches
  fills, outlines and chevron orientation immediately. Use immediate native press feedback at fixed geometry and full opacity.
- Keyboard focus has a 2 pt focus outline 2 pt outside the control, inset
  where a scroll container would clip it. The composer uses a violet field
  border and 2 pt 14%-alpha violet outer ring. Use a 3 pt visible focus
  outline in Increase Contrast and a higher-contrast contour on selected tabs
  and important boundaries. In reduced transparency use opaque solid surfaces
  and backdrop. Respect Reduce Motion for focus/reveal, disclosure and overlays,
  use immediate motion, and keep spinners replaceable by a static glyph and
  status text. Keyboard and assistive focus reveal their targets without
  moving the transcript gratuitously.

## Transcript

At the start of the timeline a muted **Conversation history** divider uses
11.5 pt/590 text, flexible 1 pt rules, 12 pt rule gaps and 23 pt below. Use
25 pt top and 24 pt bottom padding on the default timeline. Existing history
and outstanding permission requests can be opened without admitting a turn.
An empty authorized session shows the 42 pt agent/message badge, **Start the
conversation**, and which agent and workspace will receive a message. A session
whose access requires verification shows a lock and the path to the original
host instead of its contents. Empty screens center in the reading column
with 8 pt gaps, 50/35 pt top/bottom padding, and a 16 pt/650 heading.

Each turn starts with a 32 pt leading avatar and 12 pt gap. Agent avatars
use a 9 pt radius and a bot glyph. The user's avatar is circular with a person
glyph. The identity row has a 25 pt minimum height and 4 pt bottom margin.
Use 13 pt/660 for **You** or the actual agent, 11.5 pt muted for time and
an **Edited** annotation where applicable. Leave 25 pt between turns.
The user's message sits in a 1 pt outline with top-leading radius 4
and the remaining corners 12, padded 10 pt vertically and 13 pt horizontally.
Assistant prose sits directly on the reading canvas under its author.
Type is 14.5 pt/1.6, with ink for emphasis and 10 pt block spacing. At
440 pt and below use a 26 pt avatar, an 8 pt gap, a 7 pt avatar radius,
14 pt prose, 16 pt top inset and divider spacing, and 19 pt between turns.

### Text and Markdown

- User text is selectable verbatim with intentional line breaks. Assistant
  text is selectable and renders the reviewed bounded subset of paragraphs,
  headings, unordered lists, strong emphasis, inline code and fenced code.
  Use 17 pt for the first assistant heading level and 15 pt for the following
  two levels, 1.3 line height, with hierarchy below the conversation title.
  List markers are violet, inset 20 pt, with 4 pt between bullets. Strong
  weight is approximately 670. Preserve text access and selection across
  streaming changes and line reflow where the native owner can remain mounted.
- Inline code uses the mono face at 87% of body size, 2 × 4 pt padding,
  4 pt radius, 1 pt outline and violet ink. Fenced blocks use a 1 pt rule,
  7 pt radius, code ground, and a language label at 11 pt/1.4 mono on pane
  with 5 × 10 pt inset. Code installs in a selectable, independently scrollable
  viewport capped at 220 pt height, with 8 × 10 pt inset and 12 pt/1.65 mono.
  Preserve indentation and breaks. Highlight recognized OCaml and JSON keys
  and keywords in violet, strings in teal, and constructors and numeric
  literals in amber. Unrecognized languages use labelled plain text.
- Unknown markup, unclosed fences and unsupported constructs have a text
  fallback. Display literal HTML, links/URLs and image syntax without
  executing markup, loading resources or attaching navigation to received
  text. Preserve authorized plain text for selection/copy. A streamed prefix
  may render as plain text until a complete structural unit is known. Cap
  parse depth and bytes, honor Unicode boundaries and handle oversized source
  with an explicit bounded read state. Use authorized content returned by
  the host and preserve redaction.
- A structured message may contain findings, as in the reviewed agent reply.
  Present them as compact glyph/title/detail rows with a 16 pt glyph column,
  9 pt gaps and a 10 pt top break. Use teal 15 pt glyphs, 13.5 pt/640 titles
  and 13 pt/1.5 muted details. Render the findings supplied by the result. Ordinary Markdown lists retain their regular list treatment.

### Tool activity and operation events

Group related calls under the owning assistant activity, below its prose
with a 12 pt gap. Container is pane with a 1 pt rule and 10 pt radius.
**Tool activity** sits beside a 14 pt terminal glyph, with a trailing call
count. Caption type is 12.5 pt, title weight 610, gaps 7 pt and inset
7 × 11 pt. Each 34 pt minimum disclosure row uses a 12 pt chevron column,
15 pt glyph column, mono operation name, a flexible target and a trailing
status/duration. Spacing is 8 pt and inset 5 × 11 pt. Use teal for search
and violet for file/read or the default tool glyph. Filename is ink and the
directory portion is muted. Ellipsize the target and expose the authorized
full string to the expanded row and AX. At narrow widths lower gaps to 5 pt,
horizontal inset to 6 pt, and name/duration to 10.5 pt. Wrap or place the
target on a second line when length requires it. Retain text for the typed
call outcome. The green check and duration in the reference mean host-reported
completion. Active, failed, cancelled, interrupted, pending and redacted
states show their own text and distinct icons.

Press the row or activate its labelled disclosure to expand arguments,
result, and any authorized excerpt. Rotate the chevron 90° immediately.
Hovered and expanded headers use raised surface. Expanded content has 11/12/13
pt top/horizontal/bottom insets, a separating rule, 7 pt gaps and 12.5 pt
labels and body. Use the fenced code presentation for JSON arguments and
source excerpts. Read or page only bounded authorized detail. Missing,
loading, truncated and withheld are meaningful states. Opening a tool row
never invokes the tool. Use call identity to retain disclosure state while
changing pages. The tool block title, row, payload and result are read in
that order.

Operation events use a quiet 12 pt line with 8 pt gaps, a 23 pt circular
marker and 13 pt glyph. Indent 44 pt (34 compact) to the message body
and leave 17 pt below. Teal check accompanies confirmed completion or
permission approval, violet denotes working or waiting, amber accompanies
cancellation, denial or expiry, and red accompanies a failed operation.
Announce operation changes with a coalesced Status region. Distinguish
**Working…**, **Cancellation requested…**, **Turn cancelled**, **Turn completed**,
and a typed failure or interruption. Keep a cancel affordance only while
an operation is cancellable. The host's terminal event settles it. An
approval or a scheduler/run notice cannot be mistaken for a user message.
Only an actual host event can declare a terminal outcome.

### History controls and Find

Load the latest bounded view on entry unless a valid reading anchor is
available. The mockup reads in pages of 24 timeline entries. Use 24 as the
reference display count and apply the negotiated count and byte limits to
the protocol, mounted rows and retained state. At a hard byte limit show
typed oversized content with an authorized bounded range/details affordance
where available. Compose the timeline from bounded history plus current
live activity. A host message ID, content revision and generation locate
a row. A stale anchor either refreshes to the nearest authorized surviving
location or offers **Jump to latest** with a concise explanation.

The shared client requests `sessions.bounded_history.v1` during initialization
and supplies a history budget on subscribed attach. The host accepts up to 256
entries and 8 MiB per history window, with a minimum budget of one entry and
512 bytes. It may lower the byte budget so the attach fits the negotiated
JSON-RPC frame. A bounded subscription uses a dedicated physical connection.
Reattach over a new connection so queued notifications belong to one attachment. Canonical history, effective history and pending entries each
use the accepted budget. The frame cap applies to each bounded RPC response
and each session notification's compact JSON envelope. An oversized row
retains its identity and content revision and reports its projected encoded
size. The stored transcript remains intact.

The subscribed projection follows the live tail. Read an independent window
through `Session_handle.history_page` or `Reconnect.history_page`. The reply
carries the exact generation, revision and event sequence of the observation.
Cursors are bound to the authenticated principal, attachment, accepted budget
and observed generation and revision. After a `Cursor_expired` response, use
the reading anchor's message identity, content revision and generation to
request a fresh window. Reattach after a notification gap to install a fresh
bounded tail, then resolve the saved reading anchor separately.

- **Load older history** moves to the preceding bounded view. **Newer
  history** advances one window. **Jump to latest** clears the older location
  and reveals the current end. Preserve deliberate away-from-tail reading
  when new work arrives. While already following the live end, advance at
  new terminal activity. The mockup uses within 64 pt of end for settling a
  turn, with a stricter 24 pt threshold when adopting a recovered message.
  Maintain focus on the scroll surface or corresponding page control and
  preserve a usable visual anchor across layout/replacement.
- **Go to approval** is available on an older page when the host has a
  pending offer. It jumps to latest, closes any covering inspector and
  reveals/focuses the named approval. On wide layouts a docked inspector can
  remain open. The same navigation applies from an owning Run.
- **Find in conversation** opens and focuses a local find bar between header
  and timeline. Its pane strip has a 1 pt lower rule, 6 × 15 pt padding,
  8 pt gaps, search glyph, labelled query field (up to 360 pt, 5 pt radius,
  raised fill), muted 11.5 pt result text, **Next match** and **Close find**.
  Find from a drawer closes that drawer. Show literal, case-insensitive
  highlights using the amber-backed mark, and show zero results when
  applicable. When submitting or editing a query, land on the first current
  match. Next or Return moves through hits and wraps after the last verified
  hit. Close clears highlighting and returns focus to the Find trigger.
- Use the authorized conversation search and exact hit navigation, including
  its revision check and continuation cursor. Materialize the bounded page
  around the hit, then reveal the hit entry near center, even when adjacent
  items have variable height. An exact hit includes the matching range
  available from the host. While results are partial, use loaded counts or
  page continuation from the service, and show a global count only when
  known. Refresh a stale result or report access change. Preserve draft and
  composer focus ownership when results update. History, checkpoint and
  recovered-message navigation share this exact location pathway.
- On a user turn, **Copy message to draft** appends the full message after a
  blank line when text already exists. Focus the editor at the end using an
  explicit, undoable native edit. It sends nothing. **Edit saved message**
  opens a revisioned sheet when the current writer can edit in the observed operation and approval state. Reveal these actions on pointer hover or
  keyboard focus within the row. Keep them visible for coarse pointing. Give
  each icon a concise name and context. The edit sheet and its consequences
  are specified below.

## Composer, pending input and approvals

The composer shelf starts with a 1 pt upper rule and 12/10 pt vertical
padding. Place recovery, offline, read-only and provider notices, then the
pending input queue, above the composer. The box has panel fill, outline,
13 pt corners, top/sides 9 pt and bottom 8 pt padding, and a black 13.3%
shadow at 0 × 5, blur 13. Use 7 pt uniform padding at compact width.
Disconnected state uses a dashed outline and an explicit notice. Keep the
editable native multiline field between 46 and 135 pt initially, with
4 × 5 pt inset, 14 pt/1.45 type and muted **Message [agent]…** placeholder.
Maintain native wrapping, selection, copy, paste, undo and redo. The action
row has 5 pt gaps and the help row has a 7 pt upper margin, 2 pt horizontal
inset, 8 pt gaps and 11.5 pt muted text. The keyboard keycap uses a 1 pt
rule and 4 pt radius with 1 × 4 pt inset.

| Control or state | Presentation and consequence |
| --- | --- |
| Session commands | 29 × 30 pt transparent command glyph in violet. Opens the anchored session command list and leaves editing focus in the draft. Its expanded state is visible and exposed to AX. |
| Context and recovery | Same 29 × 30 pt slot with blue layers glyph. Selects Recovery in the inspector and focuses the selected section. |
| Pending input timing | Present for active work or a pending approval if the user can write. Label **After current** / **At safe boundary**. Use 29 pt minimum height, at most 127 pt width, pane fill, rule and 6 pt corners in the default layout. Store the timing selection with the draft view. Queue using the precise host timing policy. Use the full spoken label even when the visible value is abbreviated. |
| Model | Compact secondary affordance with CPU, actual selected/effective summary and down chevron. Up to 142 pt, 30 pt minimum height, 6 pt horizontal content padding and 11.5 pt/590 label. Opens Details, where the next-request picker is visible. At 440 pt and below use Details through inspector or a session command. |
| Cancel current operation | Small square glyph while active. Activates cancellation of the captured operation on the current attachment. Pending requests disable repeat and show **Cancellation requested…**. Continue to consume host events until terminal confirmation. |
| Send / Queue | Trailing primary button, minimum 32 pt high with 10 pt horizontal inset. **Send** has an up arrow, **Queue** a list glyph. It is enabled for nonblank input when that operation is admissible. Submit on click or Command–Return on macOS, Control–Return where Primary is Control. Return inserts a newline during ordinary editing. Provider sign-in, stale authority, stop and unresolved submission may block admission. |
| Draft help | Show **Draft saved on this device** only after local retention succeeds. With an empty draft and active operation, explain that new messages wait. While stopped, explain how to start the runtime. Show the binding while admission is available and the layout has space. |

Capture the submission from the native editor at action time and retain exact
bytes, attachment, operation context and a fresh request identity. Take the payload from that exact submission snapshot, including significant
whitespace. Suppress submit and slash
selection during IME composition. Close, change context, model updates
and host-driven re-renders preserve committed text, caret and selection.
Keep the native placement mounted through ordinary state updates and window
reflow. A native remount can restore committed draft and selection from the
application model. Active composition and native undo history belong to
the original placement and require keeping that placement or ordinary
native composition resolution.

Issue and host admission are separate. Clear the submitted revision on
admission only if the native lease and revision still match. If a reply
is ambiguous, retain the exact submitted text with its recovery operation
and never overwrite newer typing. Keep or expose the matching text for
recovery under its original account. An editor that changed while a request
was pending retains its new text even if it now equals the submitted text.
Disable duplicate activation across the button, shortcut and accessible
action while the particular intent is issuing. Use typed failures to drive
its later actions.

Pending items are neutral pane cards with a violet list icon, explicit timing,
and a one-line or wrapped short excerpt (reference preview truncates at
115 characters). Show occurrence position where there is more than one.
Trailing pencil and X open **Edit queued message** and **Remove queued
message?**. The list scrolls within the composer shelf. Preserve exact
occurrence ID and queue/item revisions. Once the host adopts an item,
replace its card with its canonical history occurrence using the same
identity. Read back a changed queue before making another edit. A race
with adoption offers the actual canonical entry, and a removal request
never treats adopted history as disposable queue state. See the
[shared pending-input contract](../../../lib/agent_protocol/pending_input.mli).

### Commands in session context

Typing a leading slash on one line, or invoking the command glyph, opens
a list immediately above the composer with 8 pt clearance. The list takes up
to 410 pt width, with bounded scrolling (`min(55% of window height, 400 pt)`),
5 pt panel padding, 1 pt outline, 10 pt corners and a shadow offset 0 × 12,
blur 35, black 53.3%. “Session commands” is 12 pt/620 muted. Rows have 17 pt
icon slots, 8 pt gaps, 7 × 8 pt inset, 6 pt radius, names at 13 pt and slash
aliases at 11 pt mono. Hover and selected rows use tint and outline. An
unavailable result retains its 11.5 pt explanatory line and about 63%
opacity. An empty list explains how to exit to keep typing.

Arrow keys move through visible results. Return invokes the highlighted
available action. Escape dismisses the list and keeps the typed draft. A
successful command consumes its one-line slash input. Opening via the
button preserves ordinary draft text and caret. On choosing a navigation
command transfer focus to its destination and restore the editor caret on
return. Forward the existing action and context to the [shared command
registry](../../../lib/agent_client/session_commands.mli). The workbench launcher can expose the same available capability
destinations in the selected session and still verifies the host/session
context at invocation. [Workbench launcher](shell.md)

| Command | Destination or effect |
| --- | --- |
| `/find` | Open the Find bar and focus the query. |
| `/details` | Details with identity, model and lifecycle. |
| `/runs`, `/goals`, `/schedules`, `/skills`, `/recovery` | Open and focus exactly that section. |
| `/continue` | Admit continuation from current saved history when idle, attached, resumed, authorized and provider-ready. Requires saved user history and resolved admission uncertainty. |
| `/cancel` | Request cancellation of the active known operation, only while that operation remains cancellable. |
| `/source` | Open the exact browsable source context in Agent Studio with a return route. Show source unavailable when the pin cannot be resolved. |

Use a native Edit menu command for Find, normally Command–F on macOS.
Bind it to the focused conversation surface. Within a sheet or an editor
that owns its own Find action, keep that context's native command precedence.

### Permission notice in the timeline

A pending request sits under its transcript context at latest, above the
composer shelf. Indent by 44 pt (34 compact), leave 20 pt below and use 13 pt
padding, 9 pt gaps, 10 pt corners, and the attention gradient and outline.
The shield badge is 28 pt square with 7 pt corners and a 17 pt glyph.
**Tool permission requested** uses 14 pt/660. A 12.5 pt/1.5 text line names the
agent, operation and verified runtime host. Present the exact authorized tool
and target in a wrapping mono token block with 7 × 9 pt padding, 1 pt rule,
6 pt corners and code background. Use amber for the tool name and muted for
the separator. **Scope and request details** discloses the offered scope,
request identity and generation, any host-reported rationale, effects and
expiry, and whether the decision applies to this invocation. Keep controls
trailing, wrapping safely in compact widths. Visually emphasize **Allow
once** as in the reference, with **Deny** adjacent. Require deliberate choice activation.

Build choices from the current host offer. The example only offers Deny and
Allow once. A wider offer needs its actual scope labelled explicitly and uses deliberate selection for its actual scope. Capture the permission request ID, generation,
owning operation or invocation and exact offered choice. Recheck current
writer attachment, ownership and freshness before issuing. A matching
readback settles the row. On expiry, denial, cancellation, supersession or
revision conflict, refresh and show what happened. Duplicate attempts never
apply to a replacement offer. On approval the host may resume that invocation. Read its subsequent run and queue disposition
on denial or expiry.
An already open disclosure may show terminal decision detail only when
authorized. **Simulate expiration** was a presentation fixture. Expiry in the
native app arrives from the host. [Permission contract](../../../lib/agent_protocol/permission.mli)

## Session inspector

The inspector is secondary to the transcript. Headline **Session inspector**
is 15 pt/690 with a Close button. Header inset is 12 top, 12 trailing,
6 bottom, 16 leading. Under it place six sections in two rows of three,
Details / Runs / Goals followed by Schedules / Skills / Recovery. Use
4 pt gaps, 11 pt side inset, 10 pt bottom and a lower rule. The active
section scrolls independently with 15 pt inset and 15 pt section separation.
Within a section use 9 pt gaps, 13.5 pt/660 headings and a 13 pt top inset
on later sections separated by a rule.

Tabs are 31 pt minimum with 4 × 6 pt padding, 6 pt radius, 14 pt glyph,
5 pt gap and 12 pt/610 labels. A neutral unselected label has its
section-colored glyph. Hover uses hover fill and ink. Selection uses the
section tone for ink, 33% tone over rule for border, 11% tone over raised
surface for fill, and a bottom inset 1 pt line of 32% tone alpha.
Select/hover changes are immediate. Wrap arrows left/right by one and
up/down by three, Home/End select first/last, and Tab enters panel content.
The selected section is the keyboard entry point. On close or Escape return
focus to Session inspector. On reopening restore selection and prefer its
previous scroll location. If a covering drawer closes to reveal a
destination, focus the destination. In docked layout the transcript and
inspector both remain reachable.

| Section | Glyph | Tone | Selected outline / fill |
| --- | --- | --- | --- |
| Details | Sliders | `#bbadff` | `#625f85` / `#35364c` |
| Runs | Activity waveform | `#86ddc8` | `#506e73` / `#2f3b46` |
| Goals | Target | `#f3bd88` | `#74645e` / `#3b383f` |
| Schedules | Calendar clock | `#9fc6e2` | `#59677b` / `#323849` |
| Skills | Layers | `#d8a3ce` | `#6b5b75` / `#383547` |
| Recovery | Clock history | `#d4b4c9` | `#6a6173` / `#373746` |

Capability cards use canvas fill, 1 pt rule, 8 pt radius, 10 pt inset,
and 8 pt row gaps. Card titles 13 pt/650 with wrapping. Note text is
12 pt/1.5 muted. Key/value grids have 6 pt row and 8 pt column gaps,
at least 56 pt for keys, 12 pt/1.4 with values aligned trailing and
long identifiers in 11.5 pt mono. Status capsules use 1 pt rule, raised
fill, 5 pt radius, 2 × 5 pt inset and 10.5 pt/1.35 labels. Teal stands
for a confirmed good outcome. Amber denotes waiting or interruption, red
denotes failure, and uncategorized activity remains muted. Preserve the
typed status label. An unavailable section reveals an authorized explanation
and, when useful, a way to reconnect or revisit access. Current authority
comes from a fresh host observation.

### Native inspector ownership

The Conversation mounts one inspector beneath its stable header. The existing
bounded draft placement keeps the open choice, selected section and panel
scroll anchors for the exact verified principal and host-qualified session.
The transcript and composer stay mounted during narrow coverage. Their track
is inert while the inspector covers it. The middle placement covers only the
right side of that track and leaves its layout intact.

Details uses the current synchronized snapshot for the selected attachment.
The attachment mode supplies the Owner, Read/write or Read-only value. The
runtime name belongs to the verified server, with its server ID as a fallback.
The pinned revision chip exposes the full revision through accessibility.
Friendly agent and workspace names apply only to the observed revision and
workspace instance that supplied them. Recovery can identify the disconnected
runtime while withholding the pin, workspace and session facts until a fresh
observation. The frame accepts authorized section rows from the active
Conversation.

### Details

**Runtime host** then **Pinned agent** are the first items. The host card
has teal tone when attached or amber when disconnected. Give read-only
its explicit label. The source card always uses violet. Cards use 10 pt
inset, 9 pt radius, border at 22% tone over rule and 118° gradient from 7%
tone over canvas to canvas. Host attached border/start are `#485c65` /
`#1e252d`. Disconnected values are `#605557` / `#252328` and source is
`#535271` / `#222231`. Identity icons are 33 pt square with 7 pt corners, a 17 pt
glyph, border at 26% tone over rule and fill at 12% tone over pane.
Attached values are `#4b636a` / `#29353d`, disconnected `#675b59` /
`#363135`, pinned source `#595678` / `#2f2f44`. Use 11 pt muted
labels, 14 pt/670 names, and 11.5 pt status/590. The source revision is an
11 pt mono chip. Below it a labelled workspace row uses 12 pt text with
6 pt gaps. A source-specific action uses tint fill, violet ink and
`#636087` outline. Show **Open Agent Studio** when the authorized source
has a resolvable workbench route, otherwise **Browse Agent Studio** for
standalone entry. A connection-management action always targets this host.

| Surface | Behavior |
| --- | --- |
| Open Agent Studio | Open a working copy and record the exact conversation return location, including host, session and reading/draft state. Saving a file or publishing an immutable bundle leaves this conversation on its captured ChatMD and supported ChatML dependency closure. Catalog publication/registration and new-session admission have their own authority. A direct Browse visit can open the authoring workspace without a conversation return link. [Studio and source lifecycle](studio.md) |
| Review prompt upgrade | Conditional row below a divider and 8 pt top inset. State the verified catalog target revision when one is available. A stopped writer can open the **Upgrade pinned prompt** sheet. While active, explain the stop prerequisite. After committed readback show the updated pin and a stopped session with history preserved. A typed host command establishes the new pin. |
| Model configuration | Below identity, blue CPU glyph, heading and **Effective** value from the current or retained host configuration. Show host sign-in requirement as a separate amber value. **Next request** lists host-supported, authorized options in a 32 pt minimum field with 5 × 7 pt inset, outline, canvas fill, 6 pt corners and 13 pt text. Send a validated revisioned patch with current configuration authority. Show “Saved for the next request” only after accepted readback. The next admission captures the pending selection and active work retains its own effective model. Versioned configuration replaces stale guesses. |
| Session controls | Muted power glyph, heading, **Lifecycle** and **Activity** with right-aligned muted values. Buttons are transparent with a rule outline. **Stop session** is explicit and requires current writer and safe state. A confirmed graceful stop pauses enabled schedules and closes admission. An already running operation can finish, or the writer can separately cancel that exact operation. **Start stopped session** starts the stopped runtime. In the Library, **Allow resume** clears a restored session’s explicit-resume requirement. **Continue saved history**, **Send** and schedule **Resume** remain separate actions. |
| Continue saved history | Explicitly admits a new turn from the current authoritative saved revision. Current writer, resumed idle session, saved user history, provider readiness and resolved conflicts are prerequisites. Draft content is independent. |
| Active operation | Conditional card with the operation ID in mono and **Cancel operation**. Request cancellation against that operation, then show **Cancellation requested** while obtaining the terminal outcome. Cancelling work, stopping a session and closing or detaching the view are separate actions. |

A managed rebuild, where exposed via session management, chooses the pinned
or current verified catalog source. It advances generation and replaces
active history with the selected prompt's initial messages under the rebuild
contract, archives the previous state, and leaves the session stopped.
The conversation inspector action is the generation-preserving prompt
upgrade. [History and prompt authority](../desktop-session-workflows.md)

### Runs

**Managed runs** lists host-owned admission receipts. **New run** opens
the start sheet. An empty panel invites a run in this session or from an
authored worker capture. Each card names Single turn or Workflow, target
kind/name, origin (manual, Goal episode or schedule occurrence), observed
admission and end time, and status. An expanded **Run receipt** shows
Run ID, originating host, target session, pinned source and its revision,
exact capture or retained-session source, current Run revision, committed
admission and terminal result if present. A successful admission hands off
a durable Run even when work is waiting. Keep it inspectable while other
views are selected.

**Fresh session** appears when the connected runtime offers a declared
worker to the selected parent’s writer. Review the worker, its supported
mode, exact capture revision and SHA-256 before starting. The worker uses
its authored input. The parent keeps its own draft and pending work.
If the runtime response is lost, **Check fresh Run receipt** looks up the
original command. Once the child Run is admitted, **Open child Run** verifies
its exact session and Run on the same runtime and opens the Run receipt.

Use the typed state and wake/result records for Admitted, Active, Waiting
for permission, Waiting for input and terminal Completed, Failed, Cancelled,
Limited or Interrupted. Show an authorized typed detail for a waiting
reason. **Go to approval** appears only for the current permission owned by
that Run. **Cancel work** scopes its command to the referenced Run/work
on its host. For a fresh run use the child's owned operation, never the
current conversation's unrelated work. After issue show Cancelling until
readback. Read the original handle/receipt after lost replies, including
terminal outcomes that arrive after leaving this view. A Run opened from a
Goal or occurrence focuses the exact card and opens its receipt. Busy
or invalid target conditions refresh the known target state and preserve
entered fields for review. [Run view contract](../../../lib/agent_client/run_views.mli)

### Goals

**Session goals** shows authoritatively visible objectives with status,
budget used and total admitted turns, revision, hold reason and associated
Run. **Create goal** opens the form for a new objective and budget. A
committed create is **Held** until explicit action. **Hold goal** applies
a revisioned change to future Goal work. In-flight work reports its own
state, and its dedicated cancel action governs interruption.

**Start goal work** opens the first input sheet for an eligible held Goal
with remaining budget. Admit a Workflow Run with the exact Goal revision,
current pinned source and session basis. When a Goal episode yields a typed
input wait, show **Resume goal work**, which supplies input to the same
waiting Run and current wake requirement. Revalidate the budget and the
Goal, Run, target and history/config basis before start/resume. **View goal
run** opens Runs and reveals the matching receipt. A depleted budget or
held/blocked state has a concrete reason. The supported controls create,
hold, start and resume. [Goal control](../../../lib/agent_client/goal_controls.mli)

### Schedules

**Automation** shows rule, target kind/name and pinned revision, interval or
calendar timing, zone, real late/missed policy and grace, schedule revision
and state. Explain which host can admit work. Local execution follows
the embedded host lifetime. A borrowed daemon can continue while the app
or its windows are closed. The host scheduler supplies due times and
authoritative occurrence records. A missing execution host cannot admit
an occurrence.

**Create schedule** opens the new form. **Edit** opens the paused definition
with its disclosed timing and policy populated. The old selector, message and
private target pins remain on the host. Select the replacement target and supply
its input explicitly. Enabled definitions require Pause before editing.
**Save paused** stores the definition only. A separate **Resume** enables
admission and **Pause** suspends future admissions. Both use current
authority and exact definition revision. Respect host eligibility, including
a stopped or busy existing target. A changed basis refreshes the schedule
and provides a path back to editing while preserving typed fields. Existing work
has its own lifecycle. After an unconfirmed change, **Check original request**
uses the same controller and exact original key under a verified writer. The
host confirms a metadata receipt independently of occurrence admission.

**Occurrences** lists bounded host records. Each row shows nominal slot,
time with zone, target and result. Its disclosure adds definition, eligibility,
attempt/disposition and eventual result. Use explicit statuses for due,
waiting on earlier work, missed, rejected, admitted and terminal. **View
run receipt** is available for an admitted occurrence with a resolved Run
reference. Occurrence rendering never drives execution. The browser's preview
clock and sample due/missed/rejected buttons are fixture inputs. Exercise
those states through the real scheduler's observable contract. [Recurring
automation](../../agent-server/recurring-automation.md)

### Skills

**Instruction packages** shows available package identity and its selection
state, effective revision and pinned digest when applicable, plus the
authorized source/discovery location. **Inspect source instructions**
discloses selectable bounded text. **Refresh discovery** reads current
availability. **Capture snapshot** asks the host to capture selected
source bytes and records the digest and current selection basis. It adds a
**Read captured snapshot** disclosure. **Activate capture** or **Replace
with capture** applies that exact capture using current write authority,
selection revision and safe operation state. **Remove selection** retires
the current selection by its exact revision. Effective state comes from
host readback. A stale selection requires refreshing and capturing again.
Show disabled reason when write privilege, connectivity or activity blocks a
change. Render source and captured text in the scoped note style below.
Instruction selection changes guidance for applicable work. Tool authority
continues to follow host policy. [Instruction controls](../../../lib/agent_client/instruction_controls.mli)

### Recovery

The Recovery section has three groups, **Recovery**, **Context**, and
**Recovery notes**. A quiet work-details card uses canvas fill, 1 pt
rule, 7 pt radius, 8 × 9 pt inset and 12 pt muted text with 8 pt gaps.
Use an inset block with 8 pt padding, a 2 pt accent rule, panel fill and
12 pt/1.5 text for notes, instruction contents and share previews.

- **Recovery** leads with latest connection/replay information and
  outstanding submission status. When settled, present up-to-date history
  or the last authorized snapshot and any known active work. During an
  uncertain submission, repeat the composer notice's actions, with host,
  request identity and an **Original message** disclosure. If access fails,
  withhold those details. See the receipt matrix below.
- **Context** shows current recovery window, authorized message count
  and revision, previous windows, last committed cut/checkpoint and any
  retired segment count. When disabled, **Enable recovery windows** requests
  explicit opt-in on a current, idle writer. **Find in conversation**
  uses the authorized history search. **Start a new window** opens the
  checkpoint sheet. Existing window disclosures show checkpoint cut and
  count. **Show checkpoint in history** navigates to its exact authorized
  anchor, closing an overlay. A stale or removed anchor gets refresh
  feedback. A rollover commits a retained checkpoint and opens the next
  active context window on the host, independently of the read viewport.
- **Recovery notes** shows authorized note identity, revision, catalog
  revision and **Read note**. **Share a note** is available to an eligible
  owner-writer with recovery enabled and an authorized same-host recipient.
  Issued cards name the recipient, expiry with zone and Shared, Expired or
  Revoked status. **Revoke share** is available for current active grants.
  A recipient sees **Shared with this session**, originating session, expiry
  and **Read shared note** while the host currently authorizes reading.
  Revoke and expiry remove future access, including future reveals from a
  cached view. Keep expired/revoked metadata only as authorized.

The **Preview connection fault** disclosure and its simulated first
receipt outcomes belong to the review fixture. The built app presents
the underlying observable states through its actual client, replay and
receipt contracts. [Recovery windows and note shares](../../../lib/agent_client/recovery_windows.mli)

## Recovery and errors

Present uncertainty above the composer as well as in Recovery while the
view remains authorized. A notice has 10 pt corners, 1 pt attention
outline, 9 × 10 pt padding, 17 pt icon slot, 9 pt gaps, a 13 pt heading
and 12 pt muted detail. Use text plus glyph. Queue and committed notices
use panel fill and outline. A committed notice uses a teal check.
History-review notices give actions a separate line, and compact banners
move actions below the text. Preserve an authorized receipt card after a
settled notice is dismissed.

| Observation | Show and allow |
| --- | --- |
| Transport unavailable | Name the original host and mark its last authorized snapshot stale. Preserve the draft. **Manage connection** opens that host's management route. Suppress duplicate disconnected banners when the receipt notice already covers it. |
| Wrong/unverified host or principal | **Session access requires verification** with **Review connection** or **Manage connection** for the original profile. Withhold cached protected data until authorization. |
| Read-only or archived | Show **Read-only session** with why editing and sending are unavailable, or **Archived conversation** with restoration through the library. Preserve local draft state. Explicit restore and resume follow the library workflow. |
| Host provider sign-in required | Name the runtime, explain that the local draft is retained, and **Manage provider** on that host. Provider authorization and transport attachment are separate. |
| Reply lost, outcome unknown | **Send outcome unknown**. Identify the original request, exact attempted text and host in Recovery. If disconnected, **Reconnect** re-verifies identity/authority and rejoins the original conversation with cursor replay or a bounded snapshot. **Reconnecting…** is busy and cannot be triggered again. On attached state, **Check receipt** queries the original identity. |
| Pending | **Host is processing the message**. Retain the original request and draft context. **Check receipt** again to observe host disposition. |
| Committed | **Message accepted**. Reconcile the canonical occurrence exactly once. **Show message** opens the matching history location and focuses the row. Dismiss the banner without removing the receipt. Preserve deliberate older reading position until explicit navigation. |
| Failed | **Message rejected** with the safe host reason and outcome established. Preserve or recover attempted text without replacing newer edits. Clear the uncertain fence for a fresh action and offer dismissal. |
| Missing / Unavailable | **No receipt found** / **Receipt currently unavailable**. A missing or expired record leaves outcome uncertain. **Review latest history** reads a fresh authorized view and jumps to latest. **Check receipt** remains available. **New session…** opens creation with the original authorized host/workspace preselected and requires normal admission. Keep the old request at its original identity. **Set original aside…** is available after review of the current exact revision by a writer. |
| Original set aside | Record the user's decision against the exact original intent and retain its uncertainty and receipt actions. A deliberate new message uses a fresh ID. An equivalent draft to the original opens **Send a separate message?** before starting independent work. |
| Revision/attachment conflict | Read back current state. Identify what changed and offer the appropriate refresh/review action. Keep editable sheet text where safe. Approval expires, a queue item may have been admitted, a search result may have moved, or the source/target can require re-selection. Reopening against a newer basis is explicit. |
| Cancel requested / failed / interrupted | Show request pending and then the observed outcome with its exact failure, stopped or completed state. Read uncertain run or tool effects through available receipt/status. Offer retry only on a current actionable basis. |

Show durable/actionable notices in the scoped surface. Announce
nonblocking notices politely and announce a newly offered approval once.
Bring focus to the relevant status after an explicit receipt action. If
the full-width Recovery overlay hides the composer notice, focus its
visible equivalent in the inspector. Review latest, checkpoint reveal
and Show message may close the overlay and focus the destination. Ordinary
background progress, reconnection and status refresh preserve focus and
the open sheet. Avoid announcing each streamed token. Distinguish an
operation-specific failure from host disconnect and from a rejected
mutation. Use a plain safe reason with optional authorized technical
detail and never display provider credentials. [Command receipts](../../../lib/agent_protocol/command_receipt.mli)
· [Runtime host views](hosts.md)

## Secondary sheets

Use the approved **New Session** sheet family for all forms and confirmations
from the conversation and inspector. This includes Create session goal,
Start/Resume goal work, Start managed run, and Create/Edit schedule, which
use the older treatment in the interactive reference. The final shared
look and interaction follow the sheet below. It also applies to message
edits, upgrade, rollover, note sharing and original-send decisions.

### Shared sheet treatment

Use a window-local modal panel with an opaque dark material, a discreet
tinted header and the same form, selected source block and action hierarchy
as New Session. Use closed/open state at the owning conversation binding.
Set the initial focus on the first editable input for a form, or **Cancel**
for a consequential confirmation without text input. Scope keyboard and
assistive focus to the sheet while open. Escape and Cancel dismiss except
where a native text editor must first resolve composition. Restore the
originating control on cancel. On successful navigation focus the exact new
destination. On successful in-place updates, return to the originating row
or stable section when the trigger disappears. Backdrop activation leaves a
confirmation open. Return edits multiline input. Give operation and destructive actions deliberate activation.

| Part | Native parameters |
| --- | --- |
| Panel | Max 468 pt for ordinary forms, window clearance at least 14 pt on each side. Retain the 510 pt content allowance for wide schedule/source forms where a two-field row needs it. Cap height at 85% of usable window space, or 95% in short windows, with a separately scrollable content region. 18 pt corners, 1 pt `#515064` border. Dark material `#292a3a` to `#222432` to `#20212e`, along 145° with middle at 45%. Use a two-stop approximation if necessary. Shadows at 0 × 26 blur 75 with `#060610` 58.8% alpha and 0 × 5 blur 20 with `#11101b` 32.2%, plus a 1 pt top highlight in white at 4.7%. |
| Backdrop | `#0b0c16` at 58.8% alpha, subtle 5 pt background blur where supported. In reduced transparency use an opaque backdrop and solid panel fill. Backdrop always fences background activation. |
| Header | 23/25/19 pt top/sides/bottom, 13 pt glyph-to-title gap, 1 pt white 5.5%-alpha divider. A restrained upper-leading wash of `#44334f` at 58.8% alpha decays toward 74% of the header. 42 pt emblem with 13 pt corners. Default ink `#e1c9ff`, border `#776088`, 146° `#53425f` to `#42384f` fill and 1 pt top highlight at white 8.6% alpha. Reuse section glyphs and reserve amber for consequences. Title 25 pt/1.12 at weight 680. Secondary text is readable 13 pt/1.5 muted. |
| Fields | 19/25/16 pt top/sides/bottom and 17 pt gaps. 13 pt/600 labels in `#e2e1ed` separated 7 pt from fields. Controls at least 39 pt tall with 8 pt corners and `#1b1d29` fill, `#4a4c61` outline, 14 pt/1.3 input, `#a9abbf` placeholder. Use source/passive blocks separated by a low-alpha rule and a 12 pt/1.4 mono capture ID in `#c1c4d4`. Source summaries remain selectable and wrap. Use a multiline input with at least 91 pt and native undo. Place real field validation near the field and whole-form authority or conflict feedback above the footer. Use a warm inline treatment (`#3a2f31`, `#e7aa77` 2 pt leading rule, `#ffdcbd` text) for decision-impacting warnings. |
| Footer | Persistent low-emphasis footer, 13/25/17 pt top/sides/bottom with 1 pt white 7.1%-alpha divider. Trailing Cancel then one named primary action. Minimum 36 pt high with 6 × 14 pt inset, 13 pt labels, 8 pt gaps. Neutral uses the shared secondary style. Primary uses `#c9b9ff` to `#b5a4fb`, `#c5b4ff` outline, `#231a3c` text at weight 650 and `#d5c6ff` hover. Use the shared instant press, focus and disabled states. Confirmation colors never substitute for the action verb and the stated consequence. |
| Compact sizing | At 660 pt window width and below use 19/17/15 pt header padding, 16 × 17 pt fields with 14 pt gaps, and 12 × 17 pt footer. Controls reach at least 44 pt. At 440 pt or when a row cannot fit labels and values, stack paired inputs in field order. Keep action labels visible, wrapping the footer as needed. At 560 pt window height or below reduce header and form vertical padding to about 12 pt and gaps to 10 pt before constraining the scroll viewport. |

Reserve loading state for a real outstanding action. Keep the decision's
fields and relevant visible scope until validation succeeds. Use the
same named button for pointer, keyboard and AX activation. Disable
duplicate submission during issue and retain the original command for
typed reconciliation after ambiguous transport. Client input validation
leaves the sheet and entered values available. If an operation basis
changes, show what needs refresh before accepting new values. A failed
authority check may close an invalid sheet, but never changes a
replacement session or submits to another host.

### Sheet field and action inventory

| Entry and title | Fields and conditional information | Primary action and result |
| --- | --- | --- |
| User turn → **Edit saved message** | Prefill **Message** with exact saved text. Show how many later messages leave the active conversation, or that the selected message is replaced. Identify the session and target as needed. Explain that Continue saved history separately admits a turn. | **Save edit** sends the exact history identity, content revision and session/history basis in save-only mode. Retire the suffix under the host contract and mark the retained entry **Edited** only after readback. No inference request is admitted by save. A changed history or now-active work requires a fresh edit basis. |
| Pending item → **Edit queued message** | Prefill **Message**, keep existing timing and identify the pending occurrence. | **Save queued message** uses queue and item revisions and retains timing and occurrence identity. If the operation already adopted it, show the saved occurrence. |
| Pending item → **Remove queued message?** | Name the queued item/scope and explain withdrawal before admission. | **Remove message** withdraws that pending occurrence only after host acceptance. For an adopted occurrence, show the saved message instead. |
| Details → **Upgrade pinned prompt** | State source name, old and verified target revision, and exact catalog reference/capture. Explain that the host preserves session identity, generation and canonical history and leaves it stopped. If required, include unchecked **Approve replacing and initializing this session’s moderator** and explain its consequence. | **Upgrade prompt** revalidates stopped writer, current installed-source/history revisions, exact verified target and migration choice. Update the visible pin only after host confirmation. Resume remains explicit. |
| Goals → **Create session goal** | Required multiline **Objective**, **Maximum admitted turns** integer, reference default 3 and minimum 0 where accepted by the service. Show a zero-budget goal as held with an explicit admission limitation. | **Save goal** creates a held objective. Existing Goal content and budget are read from the host. The existing Goal card offers Hold, Start or Resume as eligible. |
| Held eligible goal → **Start goal work** | Required **Input** prefilled with the objective. Show the applicable budget, pinned source and target session for the Workflow Run. | **Start workflow** admits new Goal work on the exact current basis. |
| Goal waiting on input → **Resume goal work** | Required **Input**, initially empty, with the actual waiting reason, remaining budget and reference to the same Run. | **Resume run** supplies input to that waiting Run, with its wake and revision validation. |
| Runs → **Start managed run** | **Run target** picker, exact source/capture summary, **Mode** Single turn / Workflow as supported, and **Message for the existing session** for the existing target. Show existing session with its pinned source and fresh target with the host's authored capture identity. A stopped conversation may have only eligible fresh targets. An existing busy, stopped or superseded target explains its block. Display applicable typed input requirements for each admitted plan. | **Start run** submits one exact intent. On authoritative admission open the corresponding receipt in Runs. Existing Run cards offer receipt, approval or cancellation when available. The preview-only approval checkbox is a fixture and the real wait comes from the host. |
| Schedules → **Create schedule** | Start with an eligible existing or fresh target, show its corresponding source basis and then Rule fields below. Use the workspace and host's available choices. Default reference rule is Fixed rate and interval 60 minutes. | **Save paused** commits a paused definition for later explicit enablement. |
| Paused schedule → **Edit paused schedule** | Same definition form with authoritative current values. Include schedule identity and make the paused state explicit. Choose a fresh replacement target and supply its required input. Changing the rule reveals relevant fields while preserving the entered values while editing. | **Save paused** replaces by definition ID/revision and exact source basis with the resulting schedule paused. Disallow while enabled. |
| Recovery → **Start a new recovery window** | Identify current window and checkpoint revision, with the expected retained cut and new active window. | **Checkpoint and roll over** requests the exact cut from the current writer. Inspect committed receipt before changing context and use the original key for recovery. |
| Recovery → **Share recovery note** | Show note title, exact note and catalog revisions, precondition/source and host. **Recipient** requires an authorized eligible session on that host. **Expires after** presents supported durations (reference 1 hour and 24 hours). | **Share exact revision** grants access and delivers the private reference to **Shared with this session** for that exact recipient. Recheck source, note, catalog and recipient before submitting. **Read shared note** rechecks current access, expiry and revocation when opened. |
| Issued grant → **Revoke recovery note share** | Name the exact recipient and explain removal of future access. | **Revoke share** uses the existing share identity and revision, then updates source and authorized recipient views on readback. |
| Missing/unavailable receipt → **Set the original message aside?** | Explain that the host may already have processed the original, its outcome stays unknown, its receipt remains checkable, and new drafting is independent. | **Set original aside** requires revalidated reviewed history and original receipt identity. Focus the draft. |
| Equivalent draft after set-aside → **Send a separate message?** | Explain that new independent work will send the same text and the earlier operation may already have committed. | **Send new message** uses a new request only after checking exact draft revision and original set-aside basis. |

Schedule fields follow the target/source summary. For Fixed rate and
Fixed delay present the positive interval, in minutes in the reference, and the
explicit UTC first due time.
For Daily calendar, Weekday calendar or Day of month calendar show
**DST gap** Skip / End of gap and **DST repeat** Earlier / Later / Both.
The Weekday reference is Monday to Friday. Day of month exposes a 1–31
control with host validation. Complete the calendar fields with **First date**,
**Local time** and IANA **Time zone**. Use the host's supported policy
names and values.
For all rules show **Missed occurrences** with Coalesce missed, Skip
missed or Catch up, and **Maximum catch-up slots** only for Catch up
(reference 1–32, enforce protocol limits). Enter required existing-session
message text for that target. Fresh capture shows its exact source and
plan and any actually required input. Use the host's true grace and
interval/calendar semantics. The reference shows a one-minute grace.
A schedule editor never infers due times from the client's clock.

## GPUIO implementation boundary

The mappings below were checked against public interfaces on the qualified
GPUIO developer preview `v0.1.0-preview.2` (`ac6f67de76be298e7e79f4796d1292c0a4b1bb83`).
Keep content, domain policy, bounded data, theme tokens and controller state
in OChat. Use public GPUIO views and effects for native presentation and
input. Use the installed API pin when qualifying each native flow.
[GPUIO API layers](https://github.com/dakotamurphyucf/gpuio/blob/ac6f67de76be298e7e79f4796d1292c0a4b1bb83/docs/api-layers.md)
· [Qualified preview](../../development/gpuio-preview-qualification.md)

| Need | Public primitive and fallback |
| --- | --- |
| Native layout and styles | Use `Gpuio.View.row/column/grid`, `Style` (per-side inset, corners, text, clipping and Base/Focused/Hovered/Pressed/Disabled/Selected state), `Background.linear_gradient`, `Shadow.create` and `Theme`. Register control artwork through `Gpuio.Icon` and asset handles, using dedicated `View.icon_button` names. Exact multi-stop/radial CSS washes, letter tracking, tabular numerals, and backdrop blur lack a direct equivalent in these public style/overlay interfaces. Use the approved family/color hierarchy, two-stop or solid paint and system font metrics. The resulting approximation needs visual review. |
| Responsive layout and editor placement | Use size-aware layout and `View.container_query` where branches can retain their own parts without duplicating the input controller. A controller may appear once in a window tree. Keep a stable single composer across layout changes, or restore committed draft and validated UTF-8 selection on an intentional remount. Keep the same typed view description and identity across routine host changes. Cover the inactive full-width transcript with native modal/inert behavior. Use an edge `View.sheet` only where background modality is intended and reserved insets fit shell/header. Compose the intermediate nonmodal right overlay with ordinary views/native focus handling to preserve the approved navigation. |
| Bounded transcript and reveal | Use native `View.virtual_list` over the already bounded timeline. If needed, use `Gpuio_bonsai.Virtual_list.component` for bounded active row graphs, with stable injective history keys, generation-aware observers, bounded pins and estimated heights for text. Use `Virtual_list.Scroll_request.to_row/reveal/to_end` (or managed controller) with fresh serials. Show the nearest valid position and report focus if the precise row becomes stale. The built-in row-focus request is limited to tree items. For an exact recovered-message focus, qualify a stable mounted row/labelled focus target and, if unavailable, place focus on the labelled history region with an announcement and exact reveal. Add `View.with_scrollbar` to the actual viewport and honor supported platform scrollbar preference. |
| Plain text, markup, syntax and selection | Use selectable `View.text` and `View.styled_text` plus checked `Text_content.Span` foreground spans over bounded UTF-8. `View.document`, `Document.Config` and scoped `Gpuio_eio.Document` give native select/copy in Markdown/Code and stream/resource lifetimes. Document Markdown is broader than the reviewed subset. Feed it only the safe interpretation if exact behavior is verified. Otherwise compose checked blocks and fall back to selectable literal text where richer runs or per-span decoration are unavailable. Keep the code block language label outside its viewport and native syntax/subset fallback inside. Avoid default document profiles or action hooks that interpret received content as activatable links or app actions. |
| Find and highlighted ranges | `View.highlight_scope` and `Highlight.Config` paint native literal/range matches, and support active indices. Use validated UTF-8 offsets and exact matching sources. GPUIO ranges describe ordinary text. Document matching has its own grouping. OChat resolves host search navigation. If a native document cannot highlight the exact range, use a safe compatible plain-text rendering of the matching block or visibly mark/focus the exact match row. Search snapshots, page references, ranges and authority come from the OChat controller. |
| Draft and safety | Use `Gpuio_eio.Text_input.create/view` with multiline config and text area layout. Use exact `submit`/submission handler, read/selection commands and `clear_if_unchanged` or `replace_if_unchanged` on matching native lease and revision. The controller exposes native IME composition, change, selection and undo. Use native single-line text inputs, `View.select` or `choice_picker`, `View.number_input`, `View.checkbox_with_label` and the date picker where appropriate. Use validated entered local time and typed zone choices when a suitable time control is unavailable. Validate authority and domain effects in OChat. |
| Commands, tabs and disclosure | Use `Command.Registry`, `View.command_scope`, native menu integration and `Shortcut` with composition suppression. The native command palette has its own query editor, so it fits the shell launcher but cannot stand in for the existing-draft slash menu. Compose a bounded anchored list with buttons or option roles and scoped input handling if necessary. Use `View.disclosure` or `disclosure_with_header` for tools, receipts and note scopes. Preserve keyboard selection semantics for the two-row inspector. Native `View.tab_bar_with_labels` and `tab_panel` support accessible names, selection, matched panel and keyed passive decoration. A qualified composed choice grid is needed if a native tab bar cannot reproduce the two-row geometry and arrow routing. If that is not ready, preserve all actions in a native accessible choice presentation while the layout is qualified. |
| Sheets, confirmation and scope | Use `View.dialog` with `Overlay.Config` for centered forms and `View.alert_dialog` for short consequential alerts. Dialog `backdrop` is a paint color, and the overlay fences focus and requests dismissal. Keep exact backdrop color with a solid/no-blur fallback. Use `View.focus_scope` for scoped composites and stable keys for focus return. Use `Accessibility.field` for field label/help/error and `View.with_accessibility` for headings, groups, Log and Status. A structured region supplies roles. The controller owns live announcements, stable action names and effective disabled behavior. |
| System preferences | Use native reduced-motion-aware primitives with the immediate variant for this design. Apply current system appearance, accent/contrast and reduced-transparency inputs through the app appearance adapter and `App.Window.set_theme`. The public theme sets colors and the desktop scrollbar query returns scrollbar preference. Other preferences require the appearance adapter. Qualify the needed adapter or provide an accessible high-contrast/opaque presentation fallback. |

## Native acceptance

- Check the packaged Mac layout at the wide reference (1440 × 900), the
  regular narrower shell, and around conversation widths 760, 540 and
  440. Visually compare transcript, authorization, expanded tools, all
  inspector tabs and every secondary sheet with the reference and shared
  New Session component. Cover variable row height, long host/revision
  strings, short windows, paused/empty/error states, large text, dark palette,
  Increase Contrast, Reduce Motion, Reduce Transparency and display scale.
- Verify keyboard, pointer and VoiceOver order from header through history,
  composer and inspector. Check live status announcement without streamed
  repetition, disclosure expanded state, named icon-only controls, focus
  after dialogs, approval jumps, tab arrows, screen-reader reading of
  code/text details and first validation failure. Exercise paste, selection,
  undo, Return, command selection, Command–Return and IME composition.
  Confirm that updating an unrelated host feature preserves the native
  editor and focused draft.
- Qualify real host/controller behavior through the normal app entry point.
  Attach, page and find using negotiated limits, run deterministic fixture
  inference, show tools and settle one real permission or cancellation.
  Force a lost reply, recover the original on the verified host, and prove
  the canonical turn appears once. Deny access to stale host/principal
  payloads. Verify scoped draft and viewport restoration through a
  background completion, close/reopen and shutdown. Run separate installer
  and platform qualification at the boundaries in the foundation.
- Reuse targeted OChat service/client tests for queue revision races, stale
  permission response, saved history retirement, upgrade, Goal/Run
  identity, scheduler eligibility, effective instruction selection, rollover
  and recipient-specific shares. Add narrowly scoped view/runtime cases for
  remaining response, focus and resource gaps. Keep fixture fault injection
  at a test seam. The browser review verifies interaction and visual intent. Native rendering, AX, exact service effects and bounded transport require
  their own readback. [Desktop runtime acceptance](../desktop-runtime-integration.md#scope-and-verification)
  · [Session workflow acceptance](../desktop-session-workflows.md#acceptance)
