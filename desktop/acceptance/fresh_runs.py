#!/usr/bin/env python3
"""Drive authored fresh Runs against the named and Embedded runtimes on macOS."""

import argparse
from contextlib import suppress
import json
from pathlib import Path
import sys
from threading import Lock

from borrowed_conversation import write_credential
from inspector import focus_is, press_tab, selected
from library import choose, choose_session, in_sidebar, press
from managed_runs import provider_inputs
from qualification import BINARY, REPO, check_host, extract, write_json
import runtime_hosts
from send_receipt_relay import fault_link
import session
from session_provider import serving
from smoke import KEY_ESCAPE, TITLE, deny_profile, window_dimensions


PARENT = "Audit the session"
HOST = "Build host"
READER = "Build host observer"
WORKER = "researcher"
WARMUP = "Initialize the authored Run parent."
PARENT_WORK = "Keep this original parent turn in flight."
DRAFT = "Keep this separate parent draft 🧪"
STALE = "a" * 64
QUERY = "session.run.fresh_query"
START = "session.run.start_fresh"
LOOKUP = "session.run"
APPROVE = "permission.respond"
SEND = "session.send_message"
EMBEDDED_PARENT = f'''<developer>Exercise the embedded authored Run parent.</developer>
<tool name="{WORKER}" agent="fresh-worker.chatmd" local persistence="optional"/>
'''
EMBEDDED_WORKER = '''<developer>Complete this isolated authored Run.</developer>
<script id="worker_lifecycle" language="chatml" kind="moderator" api="extensibility-v1">
let initial_state = 0
let on_event ctx state event = match event with
| `Session_start ->
  Task.map(Run.finish(`Object([
    { key = "kind"; value = `String("finish") },
    { key = "terminal"; value = `Object([{ key = "kind"; value = `String("completed") }]) },
    { key = "relinquish"; value = `Array([]) }])), fun ignored -> state + 1)
| _ -> Task.pure(state)
</script>
'''


class FreshFaults:
    def __init__(self):
        self._lock = Lock()
        self._offers = []
        self._starts = []
        self._receipts = []
        self._lookups = []
        self._approvals = []
        self._sends = []

    def response(self, request, encoded):
        method = request["method"]
        if method not in (QUERY, START, LOOKUP, APPROVE, SEND):
            return encoded
        reply = json.loads(encoded)
        result = reply.get("result")
        if not isinstance(result, dict):
            return encoded
        params = request["params"]
        exchange = {"params": params, "result": result}
        with self._lock:
            if method == QUERY and result["kind"] == "offers" and result["offers"]:
                self._offers.append(exchange)
                if len(self._offers) == 1:
                    exchange["deliveredError"] = "interrupted"
                    reply.pop("result")
                    reply["error"] = {"code": "interrupted", "message": "Fixture offer read interrupted.",
                                      "retryable": True, "data": {}}
                    return json.dumps(reply).encode("utf-8")
                if len(self._offers) == 2:
                    reply["result"] = dict(result, offers=[
                        dict(offer, capture_sha256=STALE) for offer in result["offers"]])
                    return json.dumps(reply).encode("utf-8")
            elif method == QUERY and result["kind"] == "receipt":
                self._receipts.append(exchange)
            elif method == START:
                self._starts.append(exchange)
                if result["kind"] == "admitted":
                    assert sum(row["result"]["kind"] == "admitted" for row in self._starts) == 1
                    return None
            elif method == LOOKUP:
                self._lookups.append(exchange)
            elif method == APPROVE:
                self._approvals.append(exchange)
            elif method == SEND:
                self._sends.append(exchange)
        return encoded

    def facts(self):
        with self._lock:
            return {name: list(getattr(self, "_" + name)) for name in
                    ("offers", "starts", "receipts", "lookups", "approvals", "sends")}


def drive(binary, output, size, sandbox, endpoint, daemon):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    output.mkdir(mode=0o700)
    home, tmp = output / "home", output / "tmp"
    home.mkdir(mode=0o700)
    tmp.mkdir(mode=0o700)
    credential = output / "runtime.token"
    write_credential(credential, "fixture-daemon-inputs")
    env = {"HOME": str(home), "TMPDIR": str(tmp), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}
    faults = FreshFaults()
    captures = {}

    with fault_link(endpoint, faults=faults) as (link, _):
        child = session.launch(binary, output, env, output.name, size, sandbox)
        mac = Mac(child.pid, child)

        def wait(predicate, detail, timeout=35):
            return session.wait(predicate, detail, child, timeout=timeout)

        def enabled(label):
            return session.enabled_button(mac, label)

        def seen(text):
            return session.transcript_contains(mac, text)

        def click(label):
            press(mac, child, label)

        def capture(name):
            measured = window_dimensions(mac)
            assert measured and all(abs(actual - expected) <= 1
                                    for actual, expected in zip(measured, size)), measured
            captures[name] = list(measured)
            screenshot(mac, output / f"fresh-{name}.png", title=TITLE)

        def tab_runs():
            if not enabled("Close inspector"):
                runtime_hosts.invoke_from_focus(mac, child, "Session inspector")
            wait(lambda: enabled("Close inspector"), "the mounted Conversation inspector is open")
            press_tab(mac, "Runs")
            wait(lambda: selected(mac, "Runs") and seen("Managed runs"), "Runs inspector")

        def composer(text):
            if enabled("Close inspector"):
                click("Close inspector")
            session.set_field(mac, "Message", "AXTextArea", text)
            wait(lambda: session.field_equals(mac, "Message", "AXTextArea", text), "parent composer")

        def pair(name, address, path):
            runtime_hosts.activate(mac, child)
            runtime_hosts.pair_form(mac, child, path, address, name=name)
            click("Review pairing")
            wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe verified pairing")
            click("Confirm pairing")
            wait(lambda: seen(f"{name} paired"), f"paired {name}")

        def parent_in_library(host):
            in_sidebar(mac, child, "Sessions")
            choose(mac, child, "Runtime host", host)
            click(PARENT)
            wait(lambda: seen(PARENT), "exact first parent restored")

        def form():
            runtime_hosts.invoke_from_focus(mac, child, "New run")
            wait(lambda: seen("Start managed run"), "native managed Run confirmation")
            if session.find(mac, "Message for the existing session", "AXTextArea"):
                choose(mac, child, "Run target", f"Fresh session · {WORKER}")
            assert not session.find(mac, "Message for the existing session", "AXTextArea")
            if not session.field_equals(mac, "Mode", "AXPopUpButton", "Workflow"):
                choose(mac, child, "Mode", "Workflow")
            wait(lambda: enabled("Start run"), "exact rooted authored target is offered")

        try:
            wait(lambda: enabled("New session"), "native workbench")
            mac.set(mac.app, "AXFrontmost", mac.true)
            pair(HOST, link, credential)
            in_sidebar(mac, child, "Sessions")
            choose(mac, child, "Runtime host", HOST)
            choose_session(mac, child, PARENT, "restart.workspace", "restart.prompt")
            composer(WARMUP)
            click("Send")
            wait(lambda: provider_inputs(daemon, 1)[-1:] == [WARMUP]
                 and seen("Borrowed host completed operation 1."), "first parent turn")
            tab_runs()
            wait(lambda: seen("Could not load fresh targets.") and enabled("Refresh runs"),
                 "an interrupted offer read exposes the refresh control")
            assert len(faults.facts()["offers"]) == 1
            click("Refresh runs")
            wait(lambda: len(faults.facts()["offers"]) == 2
                 and not seen("Could not load fresh targets."),
                 "explicit Refresh re-reads offers on the same attachment")
            form()
            panel_key(mac, KEY_ESCAPE)
            wait(lambda: session.focused(mac, "New run", "AXButton"), "Cancel restores the native opener")
            assert not faults.facts()["starts"]

            form()
            assert seen(STALE[:32])
            click("Start run")
            wait(lambda: ('rejected' in [row["result"]["kind"] for row in faults.facts()["starts"]]
                          and seen("The parent or worker capture changed")),
                 "stock host refused the stale capture before reserving a child")
            panel_key(mac, KEY_ESCAPE)
            wait(lambda: session.focused(mac, "New run", "AXButton"), "stale form closes safely")

            composer(PARENT_WORK)
            click("Send")
            wait(lambda: provider_inputs(daemon, 2)[-1:] == [PARENT_WORK], "live parent turn held by fixture")
            composer(DRAFT)
            tab_runs()
            form()
            offered = [offer for row in faults.facts()["offers"] for offer in row["result"]["offers"]
                       if offer["worker"] == WORKER and offer["mode"] == "workflow"][-1]
            actual = offered["capture_sha256"]
            wait(lambda: seen(actual[:32]) and seen(actual[32:]), "genuine capture in the native form")
            capture("form")
            click("Start run")
            wait(lambda: enabled("Check fresh Run receipt"), "lost actual admission holds the original")
            capture("original")
            session.dock_quit(Mac, binary, child)
            wait(lambda: seen("Keep OChat open to check the original session request"),
                 "the named parent still owns the unresolved fresh intent")
            click("Keep OChat open")
            wait(lambda: seen(PARENT) and enabled("Check fresh Run receipt"),
                 "keeping the app open preserves the original parent and intent")
            click("Check fresh Run receipt")
            wait(lambda: enabled("Open child Run"), "matching original child and Run receipt")
            facts = faults.facts()
            admitted = facts["starts"][-1]
            assert admitted["params"]["intent"]["offer"] == offered
            assert set(admitted["params"]["intent"]) == {"offer", "input", "key"}
            assert admitted["params"]["intent"]["input"] == "authored_start"
            receipt = admitted["result"]["receipt"]
            child_id = receipt["child"]["session_id"]
            parent_id = offered["parent"]["session"]["session_id"]
            child_admission = receipt["phase"]["admission"]
            run_id = child_admission["run_id"]
            assert child_id != parent_id
            assert child_admission["source"]["script_id"] == "native_fresh_worker"
            assert receipt["original"]["key"] == admitted["params"]["intent"]["key"]
            assert receipt["child"]["server_id"] == offered["parent"]["session"]["server_id"]
            restored = facts["receipts"][-1]
            assert restored["params"]["original"] == receipt["original"]
            assert restored["result"]["receipt"] == receipt
            assert seen(parent_id) and seen(child_id) and seen(run_id)
            assert seen(actual[:32]) and seen(actual[32:])
            capture("receipt")

            click("Open child Run")
            wait(lambda: selected(mac, "Runs") and seen(run_id) and enabled("Go to approval")
                 and seen("Fresh run ·") and seen("Manual run · admitted")
                 and focus_is(mac, "Hide Run receipt", "AXButton"),
                 "exact child's verified Run and genuine pending permission")
            assert not seen("Goal episode")
            capture("child-held")
            click("Go to approval")
            wait(lambda: seen("read_file") and enabled("Allow once"), "child's private read approval")
            click("Allow once")
            wait(lambda: seen("Tool permission approved"), "child-specific receipt for approval")
            tab_runs()
            wait(lambda: seen("Completed"), "the authored child finished and committed its Run")
            capture("child-terminal")

            parent_in_library(HOST)
            if enabled("Close inspector"):
                click("Close inspector")
            wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT),
                 "the exact original parent draft survived child work")
            assert len(list(daemon.glob("provider-request-*"))) == 2
            (daemon / "release-2").touch()
            wait(lambda: seen("Borrowed host completed operation 2."), "only the real parent turn was released")
            tab_runs()
            if not enabled("Open child Run"):
                click("Check fresh Run receipt")
            click("Open child Run")
            wait(lambda: selected(mac, "Runs") and seen(run_id) and seen("Terminal result committed")
                 and seen("Fresh run ·") and seen("Manual run · admitted"),
                 "re-entry is the same child and exact terminal receipt")
            assert not seen("Goal episode")
            facts = faults.facts()
            assert [row["result"]["kind"] for row in facts["starts"]] == ["rejected", "admitted"]
            assert all(row["params"]["session_id"] == parent_id for row in facts["sends"])
            assert [row["params"]["session_id"] for row in facts["approvals"]] == [child_id]
            assert any(row["params"]["session"]["session_id"] == child_id
                       and row["params"]["run_id"] == run_id for row in facts["lookups"])

            click("Latest runs")
            wait(lambda: seen("Target session ·") and enabled("Run receipt"),
                 "the generic Run list uses neutral target copy")
            assert not seen("Goal episode") and not seen("Manual run · admitted")
            click("Run receipt")
            wait(lambda: seen(run_id), "the neutral entry has the same exact Run identity")

            reader = output / "reader.token"
            # This credential retains transcript and Run visibility for the
            # same principal. Only the approval and writer grants change.
            write_credential(reader, "fixture-daemon-goals-reader")
            pair(READER, endpoint, reader)
            parent_in_library(READER)
            wait(lambda: seen("Read-only session")
                 and seen("Borrowed host completed operation 2.")
                 and enabled("Session inspector"),
                 "the parent is mounted under the separate read-only approval")
            assert not session.find(mac, "Message", "AXTextArea")
            tab_runs()
            assert not enabled("New run") and not enabled("Open child Run")
            assert not enabled("Check fresh Run receipt") and not seen("Original fresh Run")
            assert not seen(run_id) and not seen(child_id)
            capture("foreign-approval")
            session.dock_quit(Mac, binary, child)
            if enabled("Quit OChat"):
                click("Quit OChat")
            assert child.wait(timeout=25) == 0
        except Exception:
            if child.poll() is None:
                with suppress(Exception):
                    capture("failed")
            raise
        finally:
            session.stop_owned(child)
            write_json(output / "fresh-wire.json", faults.facts())
    return captures


def embedded(binary, output, size, sandbox, cli):
    from test_agent_chat import Mac
    from test_canvas import screenshot

    with serving() as (endpoint, arrivals):
        directory, env, workspace, definition, _, _ = session.setup_run(
            output, endpoint, size, "embedded", cli=cli)
        definition.write_text(EMBEDDED_PARENT)
        (workspace / "fresh-worker.chatmd").write_text(EMBEDDED_WORKER)
        child = session.launch(binary, directory, env, directory.name, size, sandbox)
        mac = Mac(child.pid, child)

        def wait(predicate, detail):
            return session.wait(predicate, detail, child, timeout=35)

        def shown(text):
            return session.transcript_contains(mac, text)

        def enabled(label):
            return session.enabled_button(mac, label)

        def show_runs():
            if not enabled("Close inspector"):
                press(mac, child, "Session inspector")
            press_tab(mac, "Runs")
            wait(lambda: selected(mac, "Runs"), "embedded Runs is selected")

        def ids(prefix):
            def visit(node):
                if mac.text(node, "AXRole") == "AXStaticText":
                    for attribute in ("AXTitle", "AXValue", "AXDescription"):
                        label = mac.text(node, attribute) or ""
                        if label.startswith(prefix) and all(
                                c.isascii() and (c.isalnum() or c in "-_") for c in label):
                            found.add(label)
                children = mac.children(node)
                try:
                    for item in children:
                        visit(item)
                finally:
                    for item in children:
                        mac.release(item)

            found = set()
            with session.retained(mac, mac.window(TITLE)) as window:
                if window:
                    visit(window)
            return found

        try:
            session.connect_local(mac, child, workspace, definition, expected="New session")
            session.create_saved(mac, child, PARENT)
            session.set_field(mac, "Message", "AXTextArea", WARMUP)
            press(mac, child, "Send")
            stream = session.await_request(arrivals, child)
            assert list(stream.user_messages())[-1:] == [WARMUP]
            stream.perform(lambda current: (
                current.message("Embedded parent ready", finalize=True), current.complete()))
            wait(lambda: shown("Embedded parent ready"), "the embedded parent is running")
            session.set_field(mac, "Message", "AXTextArea", DRAFT)
            show_runs()
            wait(lambda: enabled("New run") and session.find(
                mac, "Managed runs", "AXStaticText"), "embedded New run becomes available")
            press(mac, child, "New run")
            choose(mac, child, "Run target", f"Fresh session · {WORKER}")
            wait(lambda: enabled("Start run") and shown("Capture SHA-256"),
                 "the negotiated embedded worker shows its pinned source")
            assert not session.find(mac, "Message for the existing session", "AXTextArea")
            screenshot(mac, directory / "fresh-embedded-form.png", title=TITLE)
            press(mac, child, "Start run")
            wait(lambda: enabled("Open child Run") and shown("Parent session")
                 and shown("Child session") and shown("This Mac"), "the embedded child is admitted")
            family = ids("ses_")
            runs = ids("run_")
            assert len(family) == 2 and len(runs) == 1, (family, runs)
            run_id = next(iter(runs))
            screenshot(mac, directory / "fresh-embedded-parent-receipt.png", title=TITLE)

            press(mac, child, "Open child Run")
            wait(lambda: selected(mac, "Runs") and focus_is(mac, "Hide Run receipt", "AXButton")
                 and shown(run_id) and shown("Terminal result committed")
                 and shown("Fresh run ·") and shown("Manual run · admitted"),
                 "the exact embedded child terminal receipt has focus")
            assert not shown("Goal episode")
            child_ids = ids("ses_") & family
            assert len(child_ids) == 1, child_ids
            screenshot(mac, directory / "fresh-embedded-child-receipt.png", title=TITLE)

            in_sidebar(mac, child, "Sessions")
            press(mac, child, PARENT)
            if enabled("Close inspector"):
                press(mac, child, "Close inspector")
            wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT),
                 "returning retains the embedded parent draft")
            show_runs()
            if not enabled("Open child Run"):
                press(mac, child, "Check fresh Run receipt")
            press(mac, child, "Open child Run")
            wait(lambda: shown(run_id) and shown("Terminal result committed"),
                 "re-entry restores the same embedded child Run")
            assert (ids("ses_") & family) == child_ids
            assert arrivals.empty(), "authored start unexpectedly submitted a provider turn"
            session.dock_quit(Mac, binary, child)
            wait(lambda: enabled("Quit OChat"), "safe Quit for the retained embedded parent draft")
            press(mac, child, "Quit OChat")
            assert child.wait(timeout=25) == 0
            return {"parent": next(iter(family - child_ids)), "child": next(iter(child_ids)),
                    "run": run_id, "size": list(size)}
        except Exception:
            if child.poll() is None:
                with suppress(Exception):
                    screenshot(mac, directory / "fresh-embedded-failed.png", title=TITLE)
            raise
        finally:
            session.stop_owned(child)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--size", action="append")
    args = parser.parse_args()
    check_host()
    sys.path.insert(0, str(args.gpuio_scripts.resolve(strict=True)))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    extracted = output / "extracted"
    extracted.mkdir()
    package = args.package.resolve(strict=True)
    manifest = extract(package, extracted)
    binary = extracted / BINARY
    roots = [REPO, package, args.gpuio_scripts.resolve().parent, args.gpuio_prefix.resolve()]
    assert not any(binary.is_relative_to(root) for root in roots)
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(roots)]
    sizes = [tuple(map(int, size.split("x"))) for size in (args.size or ["1280x800", "390x760"])]
    fixture = args.runtime_fixture.resolve(strict=True)
    cases = {}
    for width, height in sizes:
        case = f"{width}x{height}"
        print(f"Native fresh Run: named {case}", flush=True)
        daemon = output / f"daemon-{case}"
        with runtime_hosts.daemon(fixture, daemon, mode="--serve-fresh-runs") as (endpoint, _, _):
            cases[case] = drive(binary, output / f"named-{case}", (width, height), sandbox,
                                endpoint, daemon)
    local_cases = {}
    for width, height in sizes:
        case = f"{width}x{height}"
        print(f"Native fresh Run: embedded {case}", flush=True)
        local_cases[case] = embedded(binary, output, (width, height), sandbox, args.embedded_cli)
    write_json(output / "fresh-runs.json", {"outcome": "pass", "revision": manifest["revision"],
                                          "artifactSha256": manifest["artifactSha256"], "cases": cases,
                                          "embedded": local_cases})


if __name__ == "__main__":
    main()
