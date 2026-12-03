#!/usr/bin/env python3
"""Drive authored fresh Runs against the production named runtime on macOS."""

import argparse
from contextlib import suppress
import json
from pathlib import Path
import sys
from threading import Lock

from borrowed_conversation import write_credential
from inspector import press_tab, selected
from library import choose, choose_session, in_sidebar, press
from managed_runs import provider_inputs
from qualification import BINARY, REPO, check_host, extract, write_json
import runtime_hosts
from send_receipt_relay import fault_link
import session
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
                click("Session inspector")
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
            wait(lambda: bool(faults.facts()["offers"]), "genuine worker capture list")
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
            run_id = receipt["phase"]["admission"]["run_id"]
            assert child_id != parent_id
            assert receipt["child"]["server_id"] == offered["parent"]["session"]["server_id"]
            restored = facts["receipts"][-1]
            assert restored["params"]["original"] == receipt["original"]
            assert restored["result"]["receipt"] == receipt
            assert seen(parent_id) and seen(child_id) and seen(run_id)
            capture("receipt")

            click("Open child Run")
            wait(lambda: selected(mac, "Runs") and seen(run_id) and enabled("Go to approval"),
                 "exact child's verified Run and genuine pending permission")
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
            wait(lambda: selected(mac, "Runs") and seen(run_id) and seen("Terminal result committed"),
                 "re-entry is the same child and exact terminal receipt")
            facts = faults.facts()
            assert [row["result"]["kind"] for row in facts["starts"]] == ["rejected", "admitted"]
            assert all(row["params"]["session_id"] == parent_id for row in facts["sends"])
            assert [row["params"]["session_id"] for row in facts["approvals"]] == [child_id]
            assert any(row["params"]["session"]["session_id"] == child_id
                       and row["params"]["run_id"] == run_id for row in facts["lookups"])

            reader = output / "reader.token"
            write_credential(reader, runtime_hosts.CREDENTIALS["read"])
            pair(READER, endpoint, reader)
            parent_in_library(READER)
            wait(lambda: seen(READER) and not session.find(mac, "Message", "AXTextArea"),
                 "same session under the separate read-only approval")
            tab_runs()
            assert not enabled("New run") and not enabled("Open child Run")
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


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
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
    write_json(output / "fresh-runs.json", {"outcome": "pass", "revision": manifest["revision"],
                                          "artifactSha256": manifest["artifactSha256"], "cases": cases})


if __name__ == "__main__":
    main()
