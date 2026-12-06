# Studio Testing dock

Testing runs against a saved working copy or an authorized, verified bundle opened
on the selected host. Keep each runnable context separate from the editor's draft
context. Changes to the editor, target or host must supply a fresh capture before
admitting another run. A command keeps the original capture throughout its life.

## Use Testing in Studio

Open the **Testing** dock tab, **Run & test** in the Studio header, or **Open Testing**
from the command palette. Each opens the same dock. The editor and its draft
remain in Studio while you choose whether to run.

Studio retains up to six source tabs across working copies. To free a slot,
close an unused tab after saving any edits you want to keep. **Keep draft and
close** still uses a slot. You can reopen that draft from **Explorer** to save
and close it.

For a local Project, select the entry and environment, **Capture saved sources**, then
choose the authorized **Testing source root** on the selected runtime and select
**Verify saved capture**. The runtime Project must match the saved working copy.
After changing the saved files, capture and verify the new version before running
it. Use **Open published bundle** to test a successfully published and verified
bundle on its original runtime. An imported working copy can also verify its
saved Project against the selected host root. Use **Use saved capture** or **Use
published capture** to switch between the available sources. Resolve any pending
Testing operation on a published bundle before replacing it. If the connection
ends, **Open published bundle** reopens the original capture for recovery. The dock identifies
the capture, host and environment and shows when draft edits are excluded.

- **Check** compiles the capture without executing its initializers.
- **Fixture** uses **Configure fixture…** to set a JSON object such as
  `{"input":"example"}`. Add `"fixtures":{"steps":[…]}` to supply the host’s
  expected tool calls. With no `fixtures` field the run expects zero tool calls.
  You can configure Fixture with all six source tabs open. If you switched from
  the REPL to Testing, choose **Apply input** or **Cancel** to close the form,
  then select the **REPL** dock tab to resume the same unsent expression and
  selection.
- **Live** requires an authorized prompt and workspace from that runtime and an
  explicit JSON input. **Review Live run** shows the exact capture and selected
  target before **Run Live**. The runtime’s execution and approval policy applies.

After an interrupted connection, reconnect to the selected runtime (or reopen
the verified bundle) to recover the exact authorized receipt. **Read original**
checks the original request. **Retry same request** sends that same keyed request.
Cancel acts on the currently admitted command, even after the editor has changed.

## Mount into Studio

Enable the desktop target with `OCHAT_DESKTOP=true`. The private
`studio_testing` library contains capture, service and interaction state.
The native `studio_testing_native` library adds the developer-dock frame and
Testing content. It uses the same appearance and confirmation sheet as the
workbench. See the [Testing design](../../docs-src/design/desktop-ui/studio.md#testing).

- Give `Testing_service.create` a verified physical connection with Authoring
  core and Developer run selected. Negotiate Developer events where supported.
  The workbench owns the connection, one notification reader, and one
  `run_observer` fiber in its application service scope. Pass each envelope
  to `Testing_service.notify` with its originating connection and report
  disconnects with `Testing_service.disconnected`.
- The source owner calls `open_capture` with an authorized saved or bundle
  origin and supplies the current `Testing_model.Admission`. Own the capture
  until its operations settle, then close it. The service retains exact
  command custody across a same-host and same-principal reconnect. Open new
  captures on the new physical connection. For uncertain submissions, reading
  the original receipt is read-only and retry sends the original keyed request.
- Keep one model and consume the returned commands on the owning Eio scope.
  Complete a submission with `finish_submission` even when the service
  reports an error. Use `snapshot` and `await_after` for one wake per mounted
  binding. Re-read the latest snapshot at UI delivery and ignore a retired
  binding. Hiding the dock dismisses its modal and leaves the service alive.
- Mount `Testing_view.render` as the Testing content of
  `Developer_dock.render`. Supply configured names by verified host ID,
  available tools and the workbench's shared registered resources. Keep the
  tab-strip expansion and tool selection in Studio. Supply receipt and trace actions only for
  installed read paths. Read the exact selected command under current host
  authorization using the typed link. The trace action remains subject to
  retention and may produce an unavailable or expired result.

The seven dock and outcome SVGs are unchanged from [Lucide 0.552.0][lucide]
and use the packaged [license notice](../resources/lucide-LICENSE.txt).

[lucide]: https://github.com/lucide-icons/lucide/tree/265770857f26c4f9c4473ee71acac42547fa9611/icons

## Component acceptance

With the installed macOS GPUIO preview and OChat toolchain selected, build the
scoped harness:

```sh
OCHAT_DESKTOP=true dune build desktop/studio/tests/testing_dock_acceptance.exe
```

Run `_build/default/desktop/studio/tests/testing_dock_acceptance.exe --verify DIR`
with an absolute path to a fresh private directory. The harness creates a
transient Embedded host, opens two authoring contexts and applies a deliberately
invalid overlay to only the editor context. It also drops an accepted Submit
reply at the transport boundary to check same-key recovery. The prompt,
workspace and Live grant belong to the deterministic fixture and the inference
policy fails any provider call. Run `--verify-cancel DIR` to isolate exact
cancellation, a fresh Live preparation and clean host shutdown.

Use `fixture DIR 1440 900 RESOURCES`, `fixture DIR 768 700 RESOURCES`,
`live DIR 1440 900 RESOURCES` or `denied DIR 768 700 RESOURCES` instead of
`--verify DIR` to open the corresponding native window. Supply a fresh private
directory each time and the absolute resource directory with the packaged SVGs
and `Fonts/`, such as `"$PWD/desktop/resources"`. Click **Run fixture** to see
the real result and **View trace** to exercise the retained trace lookup.
Click **Review Live run** to inspect the shared confirmation sheet, then use
Cancel or Escape. In the denied scenario the unavailable reason stays in the
dock. The `failed` and `cancelled` scenarios open with a real terminal
Fixture or Live receipt, respectively.

### Trace reader

Build `desktop/studio/tests/trace_acceptance.exe` with the same desktop
toolchain. Run it with `--verify DIR` on a fresh private directory for real
Fixture, statement and Task receipts, incomplete Live resume, exact captured
source and reconnect checks. For the native presentation, run
`python3 desktop/studio/tests/trace_acceptance.py` with `--fixture` pointing to the
built executable, `--resources` to `desktop/resources`, `--gpuio-scripts`
to the installed GPUIO source checkout's `scripts` directory, and `--output`
to a fresh directory. Use the macOS GUI login context with Accessibility
permission. Each fixture uses its own transient Embedded store and disables
provider inference. The driver captures regular and compact pages and the
historical excerpt after editing the native working copy.
