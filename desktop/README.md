# OChat Desktop

The workbench is an opt-in native macOS arm64 application with a local Sessions library. Use **New session** to name a conversation, choose a workspace folder and select the ChatMD definition for **This Mac**. The app opens the same embedded runtime and provider configuration as the local terminal client. Set up a provider with the existing `ochat provider` commands before sending. Use **Connect This Mac** with the authorized workspace and definition to open retained sessions without creating another session.

The first message can start a new session. Use **Start** explicitly when opening a previously stopped session. Return inserts a newline in the composer. **⌘Return** sends from the focused composer, and **Send** is available from the conversation. Closing the window retains this process’s unsent draft and leaves local work running. The Dock reopens the workbench. Quitting with active local work or an unsent draft asks for confirmation, including after the last window closes.

On first launch OChat opens **Sessions**. After quitting, open OChat again to return to **Sessions**, **Runtime hosts**, or the **Agent Studio** shell. If your last destination was an eligible conversation on **This Mac**, OChat opens its recent saved history in read-only mode. Choose **Connect This Mac** when you are ready to return to the live conversation. For a named runtime, use **Reconnect** in **Previous conversation** to open the same session under its original approved pairing. If that session or pairing is unavailable, stay in Sessions and choose the next destination yourself. Opening saved history starts no turn.

While OChat is open, it remembers drafts and reading positions for up to eight writable conversations across This Mac and named runtimes. Returning to a conversation under the same verified access restores its draft. If all eight have unsent text or unfinished message edits, return to one of them and send or clear the draft, or finish or dismiss the edit, to make room for another conversation.

### Find a session or a saved message

Open **Sessions** to browse a connected runtime. To narrow the list, click the workspace name or **Select workspace** at the top of the sidebar. The **Workspaces** sheet marks the current workspace. Select a row to open its sessions, or press Escape to keep your current view. A count such as “At least 3 sessions” means the runtime has returned three matches and there are more catalog entries to check.

To search across paired runtimes, choose **All hosts** in the session library. Results show the host so you can distinguish conversations with the same name. Select a matching message to open its place in the saved history. **Jump to latest** returns to the live end of that conversation. **Back** restores the workspace or collection, filter, page and search that you opened the match from. When you return to a search in one runtime, the search field regains keyboard focus. **Forward** reopens the later view. A disconnected host offers a link to **Runtime hosts**, where you can reconnect explicitly.

For a quick lookup from the All hosts view, press **⌘K** and type a session name. When two sessions have the same name, use the host and available workspace label to choose one. For a longer list, choose **See results and runtime status in Library** and use **Next** to browse more matches.

### Run a command in the selected conversation

Use **⌘K** for the launcher or open **Session commands** next to the message field. You can also type a one-line slash command. For example, `/find Review` opens Find in the selected conversation with `Review` as its query. Command names ignore case, and arguments keep the text you entered. Use the arrow keys and Return to choose an available command. To get back to your message, press Escape or click **Close** beside the launcher’s search field. Both restore your draft and its text selection. You can also reach **Close** with Tab from the search field.

The list describes why a command is unavailable. Writer commands depend on the selected attachment and the host's current authorization. **Cancel** targets the current foreground operation. **Continue** uses saved user history on an idle session with a configured provider. Multiline drafts and paths with another slash in the first word remain messages.

### Give a session a goal

Open **Goals** in the session inspector and choose **Create goal**. Enter an objective, its success criteria and a budget in admitted turns. **Save goal** creates it in the **Held** state. When you are ready, choose **Start goal work**, enter the first input and confirm **Start workflow**.

Use **View goal run** to inspect the associated Run and its receipt. If the workflow asks for input, **Resume goal work** sends your response to that same Run. **Hold goal** pauses future Goal work. Use the Run's cancellation action when you also need to interrupt active work.

### Schedule recurring work

Open **Schedules** in the session inspector and choose **Create schedule**. Select the existing session to send it a message, or choose an authored worker to start a fresh Run. An interval takes a first due time in UTC. A calendar rule takes a local time, a time zone and a policy for daylight-saving gaps and repeated times.

Enter the interval in minutes by default, or use whole milliseconds such as `45000 ms`.

For example, to run a review every Monday and Wednesday at 09:00 Chicago time, choose **Weekday calendar**, select both days, and enter the start date, local time and `America/Chicago`. To run on the 2nd and 9th of each month, choose **Day of month calendar** and select those dates. A last date is optional. Use **Apply last date** to confirm it or **Clear last date** to remove it.

Under **Missed occurrences**, choose how the host handles overdue work. Selecting **Catch up** reveals **Maximum catch-up slots**, from 1 to 32. Enter the grace period in whole milliseconds.

For a fresh Run, enter the exact case-sensitive tool name from the controller’s ChatMD in **Declared worker name**. The target must be a persistent authored worker with one versioned lifecycle moderator. For example, a controller that declares a worker tool named `weekly_worker` uses `weekly_worker` here. [Controller and worker example](../docs-src/agent-server/recurring-automation.md)

**Save paused** lets you review the definition before any work starts. Choose **Resume** to enable it. The runtime host owns execution, so you can close the inspector and return later to see what happened. Expand **Occurrence details** to inspect an attempt, and use **View run receipt** when the host has an admitted Run to show.

To change an enabled schedule, choose **Pause**, then **Edit**. Supply the replacement target and its input, review the timing and save it paused again. If a reply is interrupted, **Check original request** asks the host about the original change. [Recurring automation](../docs-src/agent-server/recurring-automation.md)

Stopping the controller pauses future occurrences. Completed runs remain in **Occurrence details**. If a scheduled run created a child session, its ownership link can outlast the run. The host can refuse **Delete session** while that link is active. To take the controller out of your active session list while retaining its history, use **Archive**.

### Recover a message after a lost reply

If the reply to **Send** is interrupted, open **Recovery** in the session inspector. Expand **Original message** to see exactly what you sent and check the host and request ID. **Check receipt** queries that request. A missing or unavailable receipt means its outcome is still unknown.

Choose **Review latest history** to read the current conversation. After reviewing it, a writer can choose **Set original aside…**. The original remains in Recovery and can still be checked. You can now draft an independent message. Sending equivalent text asks **Send a separate message?** because the host might already have processed the first one. A later receipt applies only to the original request. **Show message** is available when the accepted occurrence is visible in the authorized history.

### Review session instruction packages

Open **Skills** in the session inspector and choose **Refresh discovery**
to see the instruction sources granted by that runtime. Open **Inspect
source instructions** to read a member. **Capture snapshot** records the
selected source and verifies its digest. **Read captured snapshot**
opens that member for review. If the source changes before it can be
read or applied, refresh and capture again.

When a selected skill changes on disk, **Source changed** shows the digest
found by the latest discovery. **Effective selection** shows the revision
the session is still using. To adopt the edit, capture the changed source,
read it, and choose **Replace with capture**.

A writer can activate or remove a selection while the session is idle.
Adding a skill preserves the other selected skills. Project guidance is
selected separately. The runtime supplies the active revision and digest.
Instruction packages change guidance. The runtime still grants tool access
through its normal policy.

## Runtime hosts

Open **Runtime hosts** to inspect **This Mac** or pair a named daemon. **Pair runtime** takes the host’s address and, for HTTP, an optional local daemon credential file. Use HTTPS for remote HTTP endpoints. Plain HTTP accepts literal loopback addresses such as `127.0.0.1` and `[::1]`. A Unix socket is also supported. Review the host identity and authenticated account before confirming.

A named profile saves the credential file reference and the verified server, principal and authentication kind. **Reconnect** checks that authority again and shows the scope granted by the daemon. If the identity or account changes, review the expected and received facts before pairing the new authority. **Forget profile** removes the local profile and leaves work on the daemon running. Selecting a host for inspection leaves local sessions running. **Browse sessions** on **This Mac** opens the local Sessions library.

In Sessions, open **New session** and enter a name. The form starts on the catalog you opened it from. In **All hosts**, it starts on **This Mac** when that runtime can create a session. Otherwise, choose a connected, approved runtime in **Runtime host**. Switching hosts keeps the typed name and checks the workspace against that runtime's catalog. Choose a workspace if the previous one is unavailable, then select a ready **Agent definition**. **Create session** opens the new conversation. The first message starts a turn.

If Quit asks about an unresolved named creation, choose **Keep OChat open** to keep the original request available in the running app. If disconnected, use **Reconnect** in **Runtime hosts** for the original approved pairing. In **New session**, select that host and choose **Check creation receipt**. OChat checks the original request, then tries to open the session the host created. If either result is still unknown, reconnect to the original runtime as needed and check the same receipt again. Retrying this way keeps the original session identity.

A retained conversation opens under the current approval and attachment mode. A read-only attachment includes the authorized transcript. The composer requires the daemon's send grant.

Drafts and unresolved requests belong to the original approval and session. A new pairing cannot open those drafts or adopt those requests. If an approval changes in another process, an open conversation checks for the change once per second while idle and validates the approval separately when publishing new results. **Quit** closes OChat's borrowed connections. The daemon continues to own its running sessions and operations.

### Provider access

Choose **Manage provider** on a verified runtime to see its provider profiles,
sign in or out, and select its default when your account has permission. The
runtime stores and exchanges the credentials. **This Mac** can open Browser
authorization when the local runtime supports it. A paired host can offer
Device code when enabled for that profile. If the runtime requires initial
setup, its operator can run `ochat provider setup` on that machine.

When you reopen a saved named runtime from the sidebar, choose **Reconnect** to verify the host and account before managing its provider. In Conversation, **Effective** shows the settings used for the current or last request. Saving a change under **Next request** leaves a running turn on its original settings. The new setting becomes effective when the host starts the next request.

The provider profile popup changes the profile you are inspecting. **Set as
default** applies to future host requests. When a reply is lost, use **Check
status** to reconcile the original request. A privately displayed device code
or browser prompt belongs to the current authorization and is cleared when its
view closes, expires or loses access.

## Build and open

Use a native arm64 Node.js from `website/.nvmrc`, the Apple Command Line Tools in `tooling/darwin-arm64/inputs.json`, and `rustup` on `PATH`. From the repository root, create an isolated Darwin bootstrap and stage the reviewed GPUIO revision from `desktop/pins.json` alongside it. The bootstrap uses the locked OCaml switch and OChat’s Darwin Eio patches. The staging command verifies the GPUIO source archive SHA-256, builds the OCaml libraries and Rust bridge, and records the installed SDK digest in `stage.json`. Packaging reads this receipt alongside `prefix/`. The package records the verified GPUIO revision. A local prefix without a complete staging receipt can still produce a development build with an unverified SDK. Integrated qualification requires the pinned SDK receipt.

```sh
work=$(mktemp -d "${TMPDIR:-/tmp}/ochat-desktop.XXXXXXXX")
work=$(cd "$work" && pwd -P)
node scripts/bootstrap-darwin.mjs create "$work/bootstrap"
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/python3 -B desktop/qualification.py stage-gpuio \
  --output "$work/gpuio" --rustup "$(command -v rustup)"
bridge=$(node -p 'require(process.argv[1]).bridgeSha256' "$work/gpuio/stage.json")
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/python3 -B desktop/qualification.py package \
  --output "$work/package" --prefix "$work/gpuio/prefix" --bridge-sha256 "$bridge" \
  --build-dir "$work/ochat-build"
/usr/bin/open -a "$work/package/OChat.app"
```

Both build commands accept `--jobs 1` for memory-constrained hosts. The default is two concurrent build jobs.

Pass `--build-dir` to reuse an isolated Dune build for the same checkout.

`package` enables `OCHAT_DESKTOP` for its own build and finds the GPUIO libraries through the supplied prefix. Regular OChat builds use the existing toolchain without GPUIO. The resulting archive is `OChat.app.zip`. Its `package.json` records the executable and bundle resource digests, the GPUIO source and bridge, the macOS minimum, and the Mach-O loader dependencies. The package is intended for development and qualification on the recorded host. See [Native qualification](#native-qualification) to verify the packaged app and its installed workflows from this checkout. Production signing and standalone distribution are planned for a later milestone.

Use **⌘K** to search commands, **⌘1** for Sessions, and **⌘[** and **⌘]** to move through available route history. The rail moves into a sidebar drawer on narrow windows. When the title bar runs out of room, Back and Forward move into that drawer. Escape closes the launcher or drawer. Closing the last window keeps the app running, so clicking the Dock icon reopens the workbench. Bundled resources include IBM Plex Mono Regular and Medium with the upstream SIL Open Font License and the Lucide icon license. The app verifies the fonts through CoreText and falls back to Menlo if either face fails to load.

## Native qualification

Quit the open workbench before the test so the extracted candidate receives its own activation and reopen events. Run in an active graphical session with Accessibility and Screen Recording allowed for the terminal or automation process.

```sh
source_name=$(node -p 'require("./desktop/pins.json").gpuio.directory')
source="$work/gpuio/$source_name"
/usr/bin/python3 -B desktop/qualification.py qualify --profile smoke \
  --package "$work/package" --gpuio-source "$source" --prefix "$work/gpuio/prefix" \
  --output "$work/qualification"
```

Smoke extracts the exact archive outside the checkout, verifies file digests, and runs the app with a private home and temp directory. The child is denied access to the checkout and staging directories. The receipt records the loader dependencies and bundled resources of the extracted executable and the native 1280 × 800, 390 × 760 and 320 × 640 captures. It verifies launcher keyboard input and focus return, sidebar visibility, unavailable Back and Forward, native Close, same-process reopen, and Quit. The native loader can still use the host’s platform frameworks and any declared development-host libraries. A successful shell smoke is evidence for this artifact on this host. The installed authoring workflow exercises its own consumer environment.

The optional shared-shell fixture exercises actual native keyboard and accessibility behavior for the ordinary and destructive confirmation sheets. It drives Library → Conversation → Agent Studio → Return, Back and Forward with a test session ID shared by two separate hosts. It uses native pointer events to exercise history in the compact title bar and the narrow sidebar drawer and checks focus on each destination. It also removes two toolbar SVGs from a private resource copy and verifies that both commands remain visible and actionable. The fixture is never copied into the application bundle.

```sh
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/env OCHAT_DESKTOP=true OCAMLPATH="$work/gpuio/prefix/lib" \
  dune build --build-dir _build --no-config --cache=disabled desktop/acceptance/shell_fixture.exe
/usr/bin/python3 -B desktop/acceptance/shell_fixture.py \
  --fixture _build/default/desktop/acceptance/shell_fixture.exe \
  --resources desktop/resources --gpuio-scripts "$source/scripts" \
  --output "$work/shell-fixture"
```

CI routes desktop smoke and integrated profiles through the same producer. `package --profile integrated` builds the app, the OChat CLI and a named-runtime test helper from the same clean checkout and locked toolchain. The helpers live beside the app archive at `fixture/ochat` and `fixture/runtime-hosts`. The package manifest records the source revision and SHA-256 for each. Smoke and the default development package build only the app.

Integrated desktop CI passes `--check-local-catalog` to the package producer. The same build checks local catalog authority, durable source pins and validation offline. Ordinary PR smoke qualifies the packaged app's loader, resources and shell workflow. When changing the catalog or controller, run `OCHAT_DESKTOP=true dune build @desktop/controller/test/desktop-local-catalog` in the repository toolchain. The package option is also available for a local smoke build.

For the focused session-controller check, use `OCHAT_DESKTOP=true dune build @desktop/controller/test/desktop-session-controller`.

Integrated qualification verifies the pinned SDK and helper receipt before launch. It requires `desktop/acceptance/session.py` and `authoring.py`. Each receives the same package archive and must return a passing receipt with the matching source revision and archive SHA-256. The session and authoring drivers receive `--embedded-cli` with the verified helper path and run with system Python and a system-only `PATH`. The integrated session driver also receives `--command-center --runtime-fixture` with the named-runtime helper path. Its receipt identifies the command-center workflow and records both helper digests. For a direct session drive, pass `--embedded-cli "$work/package/fixture/ochat"` to use that helper, or omit the option to use the checkout's local build.

Draft pull requests skip native desktop qualification. On ordinary pull requests, verified prose-only edits to this README use the documentation checks. Changes to the app, its resources or its package pins select desktop smoke.

For focused Runtime hosts qualification, build the loopback fixture and run its service tests, then drive the same extracted package through the native pairing and review flow. The fixture uses synthetic credentials and an Embedded session that keeps running while a named host is inspected.

```sh
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/env OCHAT_DESKTOP=true dune build --build-dir _build --no-config --cache=disabled \
  @desktop/hosts/test/desktop-hosts bin/main.exe
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/python3 -B desktop/acceptance/runtime_hosts.py \
  --package "$work/package" --gpuio-scripts "$source/scripts" --gpuio-prefix "$work/gpuio/prefix" \
  --runtime-fixture _build/default/desktop/hosts/test/runtime_hosts_test.exe \
  --output "$work/runtime-hosts"
```

The borrowed Conversation drive uses the same loopback daemon and an
independent Embedded provider fixture. It opens local and named conversations
through Sessions and sends real requests. It follows Back and Forward between
two approvals for the same session to check that each keeps its own draft.
It drops the physical connection and verifies that Reconnect rechecks the
original approval before restoring the conversation. Manage connection opens
the original saved approval in Runtime hosts and Back returns to the same
disconnected conversation. It replaces a named
approval while its connection is open and again while only Library search is
visible. It also reopens the retained read-only conversation to check that its
daemon operation completed after OChat quit. The output contains window
captures and `borrowed-conversation.json` for the regular and compact sizes.

```sh
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/python3 -B desktop/acceptance/borrowed_conversation.py \
  --package "$work/package" --gpuio-scripts "$source/scripts" \
  --gpuio-prefix "$work/gpuio/prefix" \
  --runtime-fixture _build/default/desktop/hosts/test/runtime_hosts_test.exe \
  --output "$work/borrowed-conversation"
```

The focused Conversation configuration drive uses a disposable provider and the
normal `--local-catalog` file. It holds a real request open while saving new
reasoning settings through Details, checks that an incompatible model stays
unavailable, then verifies a model change on another conversation with portable
history. It checks the actual wire requests, draft and focus retention, and
host provider sign-out at regular and compact sizes.

```sh
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/python3 -B desktop/acceptance/conversation_configuration.py \
  --package "$work/package" --gpuio-scripts "$source/scripts" --gpuio-prefix "$work/gpuio/prefix" \
  --output "$work/conversation-configuration"
```

To exercise a named host, add `--named-daemon` with the path to the stock `bin/ochat_agent_server.exe` build output and `--embedded-cli` with the matching OChat CLI. Use a fresh output directory. This case pairs a loopback daemon, saves a setting during a held request, verifies the next provider request, then reconnects to sign out. It also checks that switching hosts preserves the independent local draft.

The Conversation input drive qualifies the real host approval and pending
input paths on this same extracted package. An isolated loopback daemon
offers an actual tool permission. Native controls deny one request and
observe the host's deadline fallback denying another. The drive sends both
queue timings, edits an exact deferred message, checks that the host adopts
the updated bytes and verifies a separately removed message stays out of
inference. It checks
native sheet focus and preserves the original composer draft when returning
from Sessions. The daemon only uses synthetic provider output and temporary
workspaces.

```sh
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/python3 -B desktop/acceptance/conversation_input.py \
  --package "$work/package" --gpuio-scripts "$source/scripts" \
  --gpuio-prefix "$work/gpuio/prefix" \
  --runtime-fixture _build/default/desktop/hosts/test/runtime_hosts_test.exe \
  --output "$work/conversation-input"
```

The native captures and `conversation-input.json` record both regular and
compact sizes for the package revision and archive digest.

Add `--joined-history` and use a fresh output directory to continue the same journey through **Edit saved message**. The driver saves a correction, returns through Sessions and chooses **Continue saved history**. It checks the provider received the corrected message exactly once and that the unsent composer draft survived.

To exercise the local session independently, launch the same extracted package with the session harness. The harness provisions the existing provider CLI in a private home and connects only to its loopback inference fixture. It creates through the native file pickers, submits Unicode from the focused composer, observes real streaming and tool activity, cancels the exact operation, then reconnects to retained history after an app restart. Its output directory holds both native captures and `session.json`.

```sh
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/python3 -B desktop/acceptance/session.py \
  --package "$work/package" --gpuio-scripts "$source/scripts" \
  --gpuio-prefix "$work/gpuio/prefix" --output "$work/local-session"
```

Add `--background` and use a fresh output path to run the two-session workflow
on the same artifact. The harness holds a real turn while browsing another
session, verifies both drafts and the original result on Back, then confirms
the consequences of Quit after the last window closes. It reopens the durable
store to verify the original result. Run both default sizes for visual and
native accessibility review.

Add `--inspector` and use a fresh output path to exercise the Conversation
inspector through the same real Embedded fixture. The default 1440 × 900,
768 × 760 and 390 × 760 windows cover inline, right overlay and full-track
placements. The driver checks selected native tabs, physical keyboard
navigation, focus return, exact attachment data, a retained draft and text
selection, and window resizing and session switching.

Use `--find-conversation` with a fresh output directory and
`--size 1280x800 --size 390x760` to exercise the selected Conversation Find bar.
The driver enters through the conversation header, Recovery and the command
launcher, resolves exact older and Developer message matches outside the
live window, and checks that an independent session's matching text stays
private. The original draft, text selection and reading position survive
dismissal.

Conversation Find searches one first literal, case-folded occurrence per
displayed message in the selected attachment's authorized canonical history.
It scans bounded pages from newest to oldest. The count names
earlier pages while inspection is incomplete and identifies unavailable text
when a body cannot be searched. Next advances or continues inspection, with
wrap once the first page of history has been inspected. History changes clear
a stale highlight and offer a fresh search.

Use `--context-windows` with a fresh output directory for the selected Recovery
workflow. The owning writer opts in and sends one ordinary turn to the local
loopback fixture. The driver checks the confirmation's Cancel focus, Escape
without changing the active window, a committed cut, the exact last included
archived message, overlay dismissal and return to the live reading track with
the draft intact. Compare the regular and compact Context captures against the
approved Conversation references.

## Add named local catalog entries

The ordinary launch still asks you to select the original workspace and ChatMD
definition for This Mac. If you already have saved conversations, select the
same original pair. To expose additional named entries from a file you trust,
quit OChat and launch the app with the absolute path to that file:

```sh
/usr/bin/open -a "/path/to/OChat.app" --args --local-catalog "/path/to/desktop-catalog.sexp"
```

Use the same Workspace and Prompt records as the [agent server configuration example](../docs-src/examples/learning/agent-teams/server.sexp).
The file accepts the `workspaces` and `prompts` sections and optional
[host-approved configuration choices](../docs-src/agent-server/configuration.md#session-model-and-reasoning-choices).
Paths in records can be relative to the file. This example adds one pairing while preserving
`embedded.workspace` and `embedded.prompt` for the original pair.

```sexp
(workspaces
 (((id documentation)
   (source (physical ./docs))
   (access shared_write))))
(prompts
 (((id documentation.review)
   (path ./agents/review.chatmd)
   (allowed_workspaces (documentation))
   (permission_profile embedded.interactive))))
```

Keep IDs and source paths stable. Definitions use the existing embedded permission
profile. The catalog file supplies the listed workspace and ChatMD sources but
cannot add project source roots, Git permissions, permission profiles, listeners
or a different durable store. The app reports invalid layout, duplicate IDs and
failed admission before opening the local runtime. Correct the file and retry
connecting, or quit and relaunch without the option to use the original pair.
Opening a workspace or retained conversation never loads a catalog file.

## Authorize Studio on This Mac

Quit OChat and launch it with the absolute path to a regular Developer policy
file you trust. Then use **Connect This Mac** with your usual workspace and
ChatMD selection. OChat validates the file when opening the local runtime.
Correct a reported policy error and retry, or quit and launch without the option
to use the ordinary session scopes.

```sh
/usr/bin/open -a "/path/to/OChat.app" --args \
  --developer-policy "/path/to/local-developer-policy.sexp" \
  --local-catalog "/path/to/desktop-catalog.sexp"
```

The catalog option is independent and optional. Use the same local policy
format as `ochat-agent-stdio --local --developer-policy`. Declare the intended
source roots, the Authoring reads and project selections for `Embedded_operator`,
and the Developer execution targets. List only the Developer method scopes you
intend to grant, such as `developer.check` for compilation. Fixture, Live and
REPL require their own scopes and policy. Use `embedded.local` for the
operator's authentication kind. An optional prompt permission-profile override
applies to the original selected definition. An existing session still needs
its pinned profile revision. If a standalone override replaces that profile,
the session remains listed and opening it reports that the pinned revision is
unavailable. To reopen it with the original profile, omit the optional
`permission_profiles` section or use an explicitly trusted catalog definition
that references the original profile and give the override a distinct ID.

The runtime binds this policy to its durable local operator. Catalog definitions,
workspace paths, ChatMD files and retained sessions carry no Developer grants.
Named daemon accounts and credentials are configured separately. Changing the
launch policy affects current authorization. Saved session identities, source
pins and workspaces remain with their original host.

### Open a file in Agent Studio

Open **Explorer**, browse an authorized working copy and select the file. To
inspect `chatml.project.json` itself, choose **Edit**. **Select Project** uses
the manifest to configure the script environment. Opening a captured source
shows the revision that ran and keeps it read-only.

The editor identifies the format in its status bar. For example, open
`server.sexp` to distinguish setting names from quoted paths, or `AGENTS.md`
to see headings and inline code. ChatMD, ChatML, ChatML interfaces, JSON and
JSON Lines also have dedicated highlighting. OCaml, Python, JavaScript, JSX,
TypeScript, TSX and Rust use bundled grammars. An ordinary UTF-8 file such as
`notes.txt` opens as plain text. [Studio file formats](../docs-src/design/desktop-authoring-integration.md#configuration-and-instruction-sources)

### Verify the local policy service

From the repository root, use the bootstrap and SDK from **Build and open**.
This opt-in check uses a private home and a loopback-only provider
configuration. It rejects a captured Project after an independent change to a helper, then
checks the original exact saved Project through the real Studio service without
sending a provider request. It also reopens the original
session with a Check-only policy and with a catalog that explicitly keeps its
pinned profile available. A standalone replacement is refused for that session.

```sh
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/env OCHAT_DESKTOP=true OCAMLPATH="$work/gpuio/prefix/lib" \
  dune build --build-dir _build --no-config --cache=disabled \
  bin/main.exe desktop/app/tests/local_policy_acceptance.exe
fixture=$(mktemp -d "$work/desktop-policy.XXXXXXXX")
mkdir -m 700 "$fixture/home" "$fixture/tmp"
env -i HOME="$fixture/home" TMPDIR="$fixture/tmp" PATH=/usr/bin:/bin \
  API_URL=http://127.0.0.1:9/v1 OPENAI_API_KEY=desktop-policy-test-only \
  /bin/sh -eu -c '
    "$1" provider setup -key local-policy-setup
    "$1" provider configure-environment -key local-policy-configure
    "$2" "$3"
  ' fixture "$PWD/_build/default/bin/main.exe" \
  "$PWD/_build/default/desktop/app/tests/local_policy_acceptance.exe" "$fixture"
```

### Run a saved or published capture in Studio

Open the Testing dock from its tab, **Run & test**, or the command palette.
See [Testing in Studio](studio/README.md#use-testing-in-studio) for the saved
and published capture flow, the exact Fixture inputs, and the Live review.

### Verify latest Studio analysis

The local policy fixture above also uses real authoring contexts to check two
out-of-order replies, replacement of unsent observations, the current draft's
diagnostic digest, and rejection of a borrowed runtime before opening transport
for a locally selected folder. It also checks that a configured member's
first-use completion carries its actual checked signature and a replacement
range in the current draft. Navigation resolves an unopened captured Project
member and rejects a different package with the same path and bytes. To check
deterministic reply reordering with the mounted editor, run the same isolated policy fixture with
`--native-delay` before its fixture root on the macOS desktop. It holds an actual
reply while the native document changes, reopens on a different environment,
and withdraws the retired editor's evidence.

Build the sealed app package and CLI, then pass the package directory and a
fresh evidence directory to `desktop/acceptance/studio_analysis.py`. The
installed app exercises Project Problems at 1440 × 900 and 390 × 760. Use
pointer and keyboard to reveal an exact source range, apply the checker’s
offered repair and undo it once. The repair changes the current draft and
selects the replacement. The fixture verifies unchanged disk bytes and zero
provider calls.

The same driver changes the Project environment, checks a provisional prefix
of an unfinished draft, follows an imported diagnostic to another open tab,
reveals a current ChatMD projection, and
checks that a discontinuous RAW body stays readable in Problems without an
exact jump. It records screenshots, native foreground and underline pixels,
and observed response times for a near-limit dense line and the plain-text
fallback above the editor’s 4,096-span layer limit. Close the source tab to
verify the current analysis is withdrawn.

### Verify Studio local file custody

The Studio acceptance uses a fresh private working copy. Build the regular app
package and CLI, then pass the package directory and a fresh output path to
`desktop/acceptance/studio_files.py`. It exercises native create, rename and
conflict recovery at both content widths with a loopback-only provider fixture.
Run the retained-editor save check on the macOS desktop with an empty private
directory. It pauses a real disk write after native save preparation, applies a
later edit to the same native document, then verifies both versions.

```sh
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/env OCHAT_DESKTOP=true OCAMLPATH="$work/gpuio/prefix/lib" \
  dune build --build-dir _build --no-config --cache=disabled \
  desktop/app/tests/studio_save_acceptance.exe
studio_fixture=$(mktemp -d "$work/studio-late-save.XXXXXXXX")
_build/default/desktop/app/tests/studio_save_acceptance.exe "$studio_fixture"
```

## Organize and search the Sessions library

Open a session’s **Manage** sheet and choose **Export text** to save its
authorized conversation as a ChatMD transcript. Choose the destination in
the macOS Save dialog. The export uses the saved revision and preserves the
runtime’s disclosure for each message. Unsent drafts stay in their session.
If the selected host or session changes, reopen its Manage sheet before
exporting again.

Select a runtime to browse its authorized sessions and catalog. **New session**
uses a workspace and agent definition admitted by that runtime. Projects group
sessions independently of their execution workspace. A session can also belong
to multiple collections. **Organize** manages the groups, and a session's row
menu edits its name, tags and membership. The chooser shows the catalog's
captured agent definition revision when one is available.

Back and Forward restore the approved runtime and incarnation used to open a
conversation. If that saved approval changes, select the current pairing in
Library. OChat hides the former runtime's rows and previews as soon as it learns
that the approval has changed.

Open a row’s **Manage session** to see its current runtime and whether this app
holds an attachment. **Attach to edit** opens an editable attachment on the
selected runtime. **Detach** releases that attachment. A retryable conflict
keeps it open so you can retry. **Save details** updates the name, tags and
organization on the attached writer. Browse-only access can still export the
saved transcript if the host permits it.

Use **Start session** or **Stop session** in Manage when the attached session is
idle and eligible. During an active turn or an approval request, Manage shows
the current activity. Follow the Conversation controls for that turn.

Use **Archive session** on an eligible stopped session. **Archived** keeps the
session available for **Restore session**. Restoring keeps the session stopped
and requires **Allow resume** before it can be opened again. The runtime checks
the revision shown in the original confirmation. If the session changes,
refresh its row and review the new state before confirming again.

Use **Delete…** in Manage to permanently remove an eligible stopped session.
Check the session and runtime shown in the confirmation. If the host permits
it, **Export transcript** can save a copy before deletion. Cancel returns to
the original action. If the runtime reports a changed revision or eligibility,
return to Manage and review its current state. If the response was lost,
**Check original receipt** checks the request that was already sent. Library
removes the row once the runtime confirms permanent removal.

Submit a query in **Find a session…** to search the selected runtime. Select a
conversation match to preview its saved context. **Open in conversation** checks
the saved entry again and opens that exact position if it is still available.
Back returns to the Library query. Paging controls reflect the most recent
authorized page; **First** returns to the start if the bounded Previous trail
has been exhausted.

Use the extracted-package Library fixture for the two-workspace journey. It
keeps a turn running in the first workspace while it creates and organizes a
session in the second, then searches saved text and returns to both drafts. It
also exercises loaded and retained Archive, Restore and Allow resume.
Add `--lifecycle-only` to exercise the Manage panel with a controlled active
turn, explicit Start, Stop, Detach and reattach, and the actual attachment journal.
The borrowed Conversation fixture also exercises the read-only Manage panel and
fences it after a saved approval is replaced.

```sh
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/python3 -B desktop/acceptance/library.py \
  --package "$work/package" --gpuio-scripts "$source/scripts" \
  --gpuio-prefix "$work/gpuio/prefix" --output "$work/library" \
  --size 1280x800 --size 390x760
```


### Isolated session removal check

Use the sealed app package, matching GPUIO scripts and prefix, and the isolated
`desktop/hosts/test/runtime_hosts_test.exe` from the same revision. The
acceptance driver starts its own loopback daemon and app stores. It checks the
safe initial and return focus, exact loaded and retained requests, a lifecycle
change on a second connection, and recovery of the original committed receipt.
The compact case also closes the loaded writer’s subscription before losing its
reply. The fixture uses synthetic credentials and never makes a model request.

```sh
/usr/bin/python3 -B desktop/acceptance/session_removal.py \
  --package "$work/package" --gpuio-scripts "$source/scripts" \
  --gpuio-prefix "$work/gpuio/prefix" --output "$work/removal" \
  --runtime-fixture "$PWD/_build/default/desktop/hosts/test/runtime_hosts_test.exe" \
  --size 1280x800 --size 390x760
```

### Isolated Provider access check

Use the same staged GPUIO prefix and isolated Darwin bootstrap as the desktop
package. This optional native check uses an Embedded runtime and a real
loopback daemon. It scripts the OAuth transport and checks the Browser handoff
without opening a provider page. The driver creates fresh private per-size
stores and saves matched native captures.

```sh
node scripts/bootstrap-darwin.mjs exec "$work/bootstrap" -- \
  /usr/bin/env OCHAT_DESKTOP=true OCAMLPATH="$work/gpuio/prefix/lib" \
  dune build --build-dir _build --no-config --cache=disabled \
  desktop/app/tests/provider_access_acceptance.exe
PYTHONPATH="$source/scripts" /usr/bin/python3 -B desktop/acceptance/provider_access.py \
  _build/default/desktop/app/tests/provider_access_acceptance.exe \
  desktop/resources "$work/provider-access"
```
