# Workbench shell and first launch

See [Foundation](foundation.md) for native color, typography, layering, focus and the shared sheet treatment. These controls remain available across the session library, conversation, Agent Studio and Runtime hosts. All geometry uses the drawable window content size.

## Frame and navigation

| Component | Geometry and paint | Behavior |
| --- | --- | --- |
| Title bar | Height 54, 1-point divider. 100° gradient from `#20212D` through `#1A1B26` at 55% to `#1C1E29`. The regular brand group has a rail-aligned minimum width and expands to fit both labels. Use 16 horizontal inset, 26 mark, 8 gap, 19/730 wordmark, 12/550 “Desktop.” | Leave the native macOS window controls and draggable area functional. Back, Forward and the sidebar toggle are controls, with accessible names. Use real menu/shortcut dispatch when implementing the native shell. |
| Location | A flexible horizontal row, 4 gap. Back/Forward targets 32×34; 13/600 breadcrumb, one line with tail ellipsis. Disabled arrows `#737583`. | Back and Forward restore route, original host, workspace, scope, filter, page and search. Cmd-[ and Cmd-] respect text editing and open modal scopes. Unavailable destinations follow recovery. |
| Sidebar | 232 wide above 1080, 204 through 1080, 178 through 800. Vertical 160° fill `#22232F` → `#1B1D28` at 40% → `#191B25`; 1-point trailing separator. Scrollable, 14/11/10 outer inset, groups 12 apart. | Workspace selector, Workbench, Collections, Recent sessions and local-runtime footer. Selecting a collection highlights only that destination. Store per-section disclosure, route and selection independently of session execution. |
| Workspace selector | Rounded 9, 8 inset, border `#444251`, 115° `#302D40` → `#252633`. Layers tile 29×29, 146° `#584569` → `#3E3450`, glyph `#DECBFF`. Name 13 bold, role 11 secondary. | Opens named workspaces with session counts. Check marks current choice. Selecting a workspace clears the former group/search/filter and shows its library. Cancel/Escape returns to the selector. |
| Sidebar destinations | Rows at least 35; gap 10; 7×8 inner inset. Labels 13.5/520. Active 680 with 2-point leading `#C6ABFF` and 100° `#403951` → `#353045`. Studio glyph `#9BD8D5`, Runtime hosts `#A6BFF6`. Collection accents follow [Library](library.md). | Sessions opens overview (Cmd-1); Studio direct entry has no originating conversation; Runtime hosts opens host profiles. Recents route by host and session ID together. Four recent fixture rows may wrap to two lines, three at intermediate width. Pending input has a labeled amber indicator. Footer opens runtime management. |
| Needs input | Toolbar pill with shield, text and count; min height 34, 7 radius, fill `#302631`, border `#6E5547`, label `#F4CA9D` at 12/700. Hover `#453440`. | Show known unresolved permissions on authorized sessions when the current view does not already present the same requests. Opens the attention library. Preserve position when returning. |
| Search trigger | Trailing control, 34 high, radius 8, inset 5/7/5/10, `#24262E` and `#41434F`, magnifier and shortcut keycap. | Cmd-K opens the searchable command palette. Escape dismisses. The shortcut is scoped so text composition and an existing modal retain input. |
| Status bar | 28 high (26 compact), 1-point top divider, 14 horizontal inset, 11 system text, numeric counts use tabular figures. Small 6-point mint connection light plus host names; activity at trailing edge. | Current host summary and work count reflect authorized data. “Interactive preview” identifies the reference only. Do not publish it as a native product status. |

The Workspaces sheet names the runtime that supplied its choices. A named
runtime uses its current authorized catalog connection. Opening the sheet does
not reconnect a host. When the current view lacks a runtime that can list
workspaces, the sheet directs the operator to choose a connected runtime in
Sessions. Session counts cover active, non-archived catalog entries
in each workspace. The sheet shows an exact count when the bounded read covers
the catalog, a lower bound when more entries remain, or an unavailable count
when it cannot establish a number. A retired runtime withdraws its choices
and counts. Selecting a workspace opens that runtime’s Library with the group,
status filter and search reset. Back and Forward keep the previous Library view.
The checkmark applies only to the runtime and account that supplied the
selected workspace, even when other runtimes use the same workspace ID.

The toolbar action has the accessible name **Needs input across hosts**. The **Needs input** filter in the Library applies to the selected scope. When the host list is only partly observed, the toolbar announces a known lower bound or leaves the count unspoken.

At 660 or less, collapse navigation into a leading drawer up to min(260, 84% of width), use 44-point targets, 23-point brand mark, 16-point wordmark and icon-only search. Hide the edition below 801. Compact toolbar shortens the attention label, retaining icon and count. Escape or navigation closes the drawer. In expanded REPL, the sidebar/toggle yield their width; returning restores their previous state. The title bar and usable Studio tab strip remain.

## Launcher, navigation and restoration

Use a centered dialog with the shared surface. Search row insets 13×16, search glyph, 16/520 field and close button. Results use 14/630 primary label, supporting detail, 13 gap, 7-radius hover `#363345`; leading glyph `#C5B3F8`, trailing return glyph `#A6ACC4`. Results scroll independently (up to 55% window height in the reference). Use native `View.command_palette` when its policy matches the required activation and result identity; otherwise compose controlled, keyed rows inside `View.dialog`.

- A blank search exposes navigation and commands. Typing searches available command descriptions and the authorized library, including matching conversation text. Show a short excerpt and retain the source hit. Enter from the field opens the first match; arrows move through the field/results and Return activates the focused result.
- Scope search by host and workspace policy. Keep the specific host and original message locator through display and activation; revalidate when results change. More than 12 session hits offers a route to the full paginated library. A stale result refreshes instead of opening another session.
- The launcher takes command labels, help and availability from the [shared command registry](../../../lib/agent_client/session_commands.mli). Inspector commands operate on the visible conversation after rechecking host/session identity. Studio REPL and Testing commands open the corresponding panel. Navigation itself never issues a model turn.
- The first launch opens Sessions. Restore the last available route and retained drafts thereafter. An offline, changed-identity, missing, archived or explicitly stopped destination presents the recovery path for that original session. Window restoration, reconnect and retry are separate actions. Opening a source from a conversation gives Studio an origin-aware return link and keeps that conversation’s source pinned.

## New Session

Match the shared form geometry in [Foundation](foundation.md#secondary-create-edit-and-confirmation-sheets). A leading messages glyph and “New session” title anchor the header, with a trailing close. Field order is **Session name**, **Runtime host + Workspace**, **Agent definition**. Name receives initial focus. The origin conversation supplies the original host and workspace when available; the default all-hosts library starts on This Mac. Name placeholder “e.g. Review the editor changes” uses `#A9ABBF` at weight 450. The mockup name field caps at 100 characters. Trim a submitted name and keep invalid input focused.

The runtime/workspace pair has 13-point gap. Changing host rechecks its configured workspaces; if the former workspace is unavailable, require an explicit choice. The agent list shows ready definitions in the selected scope. Under a 1-point `#FFFFFF12` separator, use a 43-square agent tile, 10 radius, `#273C3C` fill, `#41615F` stroke and `#ACE5D4` bot, with 12 gap to the selector. Show the observed filename/revision below in 12/500 Plex, `#C1C4D4`. Keep the typed name when host or workspace changes. See the no-ready-agent fixture at Build host → Staging. Disconnected, fenced, empty and read-only states explain how to proceed and disable creation. Accessible names and errors identify the affected field. Creating resolves the definition on the authorized host and opens the new conversation; the first message starts the turn. Cancel discards this creation attempt.

## Window and transient feedback

Closing a window releases its view and leaves the app available to reopen. A running app-owned local turn makes Quit consequential. Identify its owner, offer **Keep OChat open** as the default, and explain that quitting releases the embedded runtime. An independent daemon can continue after the app quits. When reopening, refresh runtime state before offering Resume/Start. The isolated **Preview window behavior** palette command demonstrates this policy for reviewers; native Quit and the macOS window controls implement it in the product. Use `Window.Snapshot` content size, live capabilities, window commands and runtime lifetime ownership. Displaying or hiding a view never sends Stop.

The app owns the [session runtime](../../../desktop/controller/session_runtime.mli) and its selected [session controller](../../../desktop/controller/session_controller.mli). Each window binds to the current reduced observation on the owning Eio domain. Queue a wake for native delivery, reread the latest state before applying it, and recheck the binding and authority before applying a queued command result. Closing the window retires its binding. App Quit waits for controller cleanup before releasing the embedded host.

Use a transient status announcement for reversible feedback. Keep uncertain receipts, trust fences and required decisions inline with their session or host until resolved. The toast cannot be the only means to recover a failed command. A destructive decision uses the scoped confirmation family, explicit outcome and keyboard-safe focus. Native focus restoration, VoiceOver announcements and actual close/quit ownership are acceptance checks.

## Review at feature boundaries

Use 1440×900 and 1280×800 for ordinary layouts, 768 for an intermediate rail and 390 or 320 for compact navigation. Check Cmd-K and Escape, a host-scoped duplicate session ID, Back after a matching conversation hit, a workspace with no ready agent, and a window closing during app-owned work. Inspect keyboard focus after a sheet closes and after permission state changes in the background. Scope window and navigation tests to their existing native qualification.
