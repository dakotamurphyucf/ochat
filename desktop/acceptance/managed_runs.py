#!/usr/bin/env python3
"""Drive real managed runs, original receipts, approvals and cancellation on macOS."""

import argparse
from contextlib import suppress
import json
from pathlib import Path
import sys
from threading import Lock

from borrowed_conversation import write_credential
from inspector import press_tab, selected
from library import choose, choose_session, in_sidebar, press
from qualification import BINARY, REPO, check_host, extract, write_json
import runtime_hosts
from send_receipt_relay import fault_link as receipt_link
import session
from smoke import KEY_ESCAPE, TITLE, deny_profile, window_dimensions


HOST = "Build host"
NAME = "Audit the session"
WORKFLOW = "Review the managed run.\nCheck the notes from cafés."
SINGLE = "Verify the separately admitted single turn."
DRAFT = "Keep this independent conversation draft."
WARMUP = "Begin this existing session before starting managed work."
EDITOR = "Message for the existing session"
START = "session.run.start"
RECEIPT = "command.receipt"
RUN_OPERATOR = "fixture-daemon-inputs"


class RunFaults:
    def __init__(self):
        self._lock = Lock()
        self._admissions = []
        self._receipts = []
        self._masked_receipts = []
        self._receipt_attempts = 0
        self._lookups = []
        self._owned_cancellations = []
        self._permission_answers = []
        self._latest = {}
        self._violation = None

    def stage_unknown_receipts(self):
        with self._lock:
            assert not self._receipts and not self._masked_receipts
            self._masked_receipts = ["pending", "unavailable", "missing"]

    def observe(self, request):
        if request["method"] == RECEIPT and request["params"]["method"] == START:
            with self._lock:
                self._receipt_attempts += 1
        return None  # Observe before forwarding, including attempts the host might deny.

    def response(self, request, encoded):
        method = request["method"]
        if method not in (START, RECEIPT, "session.runs", "session.run", "session.cancel_operation",
                          "permission.respond"):
            return encoded
        reply = json.loads(encoded)
        if "result" not in reply:
            return encoded
        params, result = request["params"], reply["result"]
        with self._lock:
            if method == START:
                self._admissions.append({"params": params, "receipt": result})
                if len(self._admissions) == 1:
                    return None
            elif method == RECEIPT and params["method"] == START:
                admission = self._admissions[0] if self._admissions else {}
                expected = {"status": "committed",
                            "summary": {"kind": "accepted_run",
                                        "session_id": admission.get("params", {}).get("session_id"),
                                        "receipt": admission.get("receipt")}}
                if params["params"] != admission.get("params") or result != expected:
                    self._violation = "The reply did not reconcile the exact original Run admission"
                delivered = self._masked_receipts.pop(0) if self._masked_receipts else result["status"]
                self._receipts.append({"host": result["status"], "delivered": delivered})
                if delivered != result["status"]:
                    reply["result"] = {"status": delivered}
                    if delivered == "pending":
                        reply["result"].update(accepted_sequence=None, expires_at=None)
                    return json.dumps(reply).encode()
            elif method == "session.run" and result.get("kind") == "available":
                run = result["view"]["run"]
                if params["session"] != run["session"] or params["run_id"] != run["id"]:
                    self._violation = "Run lookup did not match its original host, session and Run ID"
                self._lookups.append({"session": run["session"], "id": run["id"],
                                      "lifecycle": run["lifecycle"]["kind"]})
            elif method == "session.runs":
                for row in result["items"]:
                    identity = row["run"]["id"]
                    previous = self._latest.get(identity)
                    if previous is None or int(previous["event_sequence"]) <= int(row["event_sequence"]):
                        self._latest[identity] = row
            elif method == "session.cancel_operation":
                self._owned_cancellations.append(params)
            elif method == "permission.respond":
                self._permission_answers.append(params)
        return encoded

    def facts(self):
        with self._lock:
            if self._violation is not None:
                raise AssertionError(self._violation)
            return {"admissions": list(self._admissions), "lookups": list(self._lookups), "receipts": list(self._receipts),
                    "receiptReadAttempts": self._receipt_attempts,
                    "runs": dict(self._latest), "cancellations": list(self._owned_cancellations),
                    "permissionAnswers": list(self._permission_answers)}


def fault_link(endpoint, *, faults):
    return receipt_link(endpoint, faults=faults, reject=faults.observe)


def provider_inputs(root, operation):
    path = root / f"provider-request-{operation}"
    if not path.exists():
        return []
    return ["".join(part.get("text", "") for part in content) if isinstance(content, list)
            else content for content in (item["content"] for item in json.loads(path.read_text())
                                         if item.get("role") == "user")]


def drive(binary, directory, size, sandbox, endpoint, daemon, faults):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from inspector import SPACE

    directory.mkdir(mode=0o700)
    home, tmp = directory / "home", directory / "tmp"
    home.mkdir(mode=0o700)
    tmp.mkdir(mode=0o700)
    credential = directory / "runtime.token"
    write_credential(credential, RUN_OPERATOR)
    env = {"HOME": str(home), "TMPDIR": str(tmp), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}
    child = session.launch(binary, directory, env, "managed-runs", size, sandbox)
    dimensions = {}
    paired = False

    def wait(predicate, detail):
        return session.wait(predicate, detail, child)

    def seen(text):
        return session.transcript_contains(mac, text)

    def enabled(label):
        return session.enabled_button(mac, label)

    def click(label):
        press(mac, child, label)

    def current(label, role):
        return session.focused(mac, label, role)

    def draft():
        return session.field_equals(mac, "Message", "AXTextArea", DRAFT)

    def capture(name):
        bounds = window_dimensions(mac)
        if not bounds or any(abs(actual - expected) > 1 for actual, expected in zip(bounds, size)):
            raise RuntimeError(f"Window dimension mismatch {bounds}, expected {size}")
        dimensions[name] = list(bounds)
        screenshot(mac, directory / f"{name}.png", title=TITLE)

    def open_runs():
        if not enabled("Close inspector"):
            click("Session inspector")
        press_tab(mac, "Runs")
        wait(lambda: selected(mac, "Runs") and seen("Managed runs"), "mounted Runs inspector")

    def open_form():
        wait(lambda: enabled("New run"), "ready existing-session target")
        with session.retained(mac, mac.wait_find(TITLE, "New run", "AXButton")) as opener:
            mac.set(opener, "AXFocused", mac.true)
        wait(lambda: current("New run", "AXButton"), "native New run trigger focused")
        panel_key(mac, SPACE)
        wait(lambda: current(EDITOR, "AXTextArea") and seen(f"Existing session · {NAME}")
             and not enabled("Start run"), "new run focuses unsubmitted native input")

    def terminal(index, outcome):
        facts = faults.facts()
        if len(facts["admissions"]) <= index:
            return False
        receipt = facts["admissions"][index]["receipt"]
        row = facts["runs"].get(receipt["run_id"], {})
        lifecycle = row.get("run", {}).get("lifecycle", {})
        return (lifecycle.get("terminal", {}).get("kind") == outcome
                and (row.get("terminal_receipt") or {}).get("kind") == "terminal")

    try:
        mac = Mac(child.pid, child)
        wait(lambda: enabled("New session"), "native workbench")
        mac.set(mac.app, "AXFrontmost", mac.true)
        runtime_hosts.activate(mac, child)
        runtime_hosts.pair_form(mac, child, credential, endpoint)
        session.set_field(mac, "Profile name", "AXTextField", HOST)
        click("Review pairing")
        wait(lambda: current("Cancel", "AXButton"), "verified named Pair review")
        click("Confirm pairing")
        wait(lambda: seen(f"{HOST} paired"), "confirmed native named daemon")
        paired = True

        in_sidebar(mac, child, "Sessions")
        choose(mac, child, "Runtime host", HOST)
        choose_session(mac, child, NAME, "restart.workspace", "restart.prompt")
        session.set_field(mac, "Message", "AXTextArea", WARMUP)
        click("Send")
        wait(lambda: provider_inputs(daemon, 1)[-1:] == [WARMUP]
             and seen("Borrowed host completed operation 1."),
             "the existing session entered its normal running lifecycle")
        session.set_field(mac, "Message", "AXTextArea", DRAFT)
        open_runs()
        open_form()
        choose(mac, child, "Mode", "Workflow")
        session.set_field(mac, EDITOR, "AXTextArea", WORKFLOW)
        wait(lambda: enabled("Start run") and
             session.field_equals(mac, EDITOR, "AXTextArea", WORKFLOW),
             "the entire multiline run input and ready admission")
        capture("run-form")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not enabled("Start run") and current("New run", "AXButton"),
             "Escape abandons the form and restores its invoker")
        assert not faults.facts()["admissions"] and not provider_inputs(daemon, 2)

        open_form()
        choose(mac, child, "Mode", "Workflow")
        session.set_field(mac, EDITOR, "AXTextArea", WORKFLOW)
        click("Start run")
        wait(lambda: len(faults.facts()["admissions"]) == 1 and seen("Disconnected"),
             "genuinely admitted Run with its connection lost after commitment")
        if not enabled("Reconnect") and enabled("Close inspector"):
            click("Close inspector")
        wait(lambda: enabled("Reconnect"), "the original named connection can be reverified")
        wait(lambda: provider_inputs(daemon, 2)[-1:] == [WORKFLOW],
             "the exact original multiline input at the controlled provider")
        assert not seen(WORKFLOW) and not draft() and not enabled("Check receipt")
        capture("run-receipt-disconnected")
        click("Reconnect")
        open_runs()
        wait(lambda: enabled("Check receipt"), "original Run pending after verified reconnect")
        capture("run-receipt-unknown")
        first = faults.facts()["admissions"][0]["receipt"]["run_id"]
        original_key = faults.facts()["admissions"][0]["params"]["key"]
        if enabled("Close inspector"):
            click("Close inspector")
        runtime_hosts.activate(mac, child)
        click(HOST)
        click("Reconnect")

        def unknown_on_host():
            return seen(original_key) and enabled("Check receipt") and seen("Result unknown")

        wait(unknown_on_host, "original managed run on the selected host")
        capture("host-run-unknown")
        write_credential(credential, runtime_hosts.CREDENTIALS["read"])
        click("Reconnect")
        wait(lambda: seen("Read-only access") and enabled("Browse sessions"),
             "the original account reverified without the send grant")
        wait(lambda: not seen(original_key) and not seen("Start managed run")
             and not session.find(mac, "Check receipt", "AXButton"),
             "the withdrawn grant hides both the original key and the receipt action")
        capture("host-run-grant-withdrawn")
        assert faults.facts()["receiptReadAttempts"] == 0
        write_credential(credential, RUN_OPERATOR)
        click("Reconnect")
        wait(unknown_on_host, "restored authorized account can check the same original request")
        assert faults.facts()["receiptReadAttempts"] == 0
        assert len(faults.facts()["admissions"]) == 1

        from_hosts = size[0] >= 1000
        if from_hosts:
            faults.stage_unknown_receipts()
            for label in ("Pending on host", "Unavailable", "Receipt missing"):
                click("Check receipt")
                wait(lambda: session.find(mac, label) and enabled("Check receipt")
                     and seen(original_key), f"{label} retains the original run request")
            lookup_start = len(faults.facts()["lookups"])
            click("Check receipt")
            wait(lambda: seen("Committed on host") and seen(first),
                 "host confirms exact run admission independently of its ongoing work")
            assert len(faults.facts()["admissions"]) == 1
            facts = faults.facts()
            assert [row["delivered"] for row in facts["receipts"]] == [
                "pending", "unavailable", "missing", "committed"]
            assert all(row["host"] == "committed" for row in facts["receipts"])
            assert any(row["id"] == first and row["session"]["session_id"] == facts["admissions"][0]["params"]["session_id"]
                       and row["lifecycle"] in ("admitted", "active", "waiting")
                       for row in facts["lookups"][lookup_start:])
            capture("host-run-committed")
            click("Browse sessions")
            click(NAME)
            open_runs()
            click("Run receipt")
        else:
            click("Browse sessions")
            click(NAME)
            open_runs()
            click("Check receipt")
        wait(lambda: bool(faults.facts()["receipts"]) and seen(first)
             and seen("native_runs"), "the recovered Run ID and exact compiled-source receipt")
        capture("run-receipt-admitted")
        assert faults.facts()["receiptReadAttempts"] == (4 if from_hosts else 1)
        (daemon / "release-2").touch()
        def current_offer():
            return faults.facts()["runs"].get(first, {}).get("current_permission")

        wait(lambda: current_offer() and enabled("Go to approval")
             and seen("Waiting for permission"), "the actual permission owned by this Run")
        offer = current_offer()
        capture("run-waiting-approval")
        click("Go to approval")
        wait(lambda: enabled("Deny") and seen("append_to_file"),
             "the exact host-owned permission in the conversation")
        click("Deny")
        wait(lambda: seen("Tool permission denied"), "authoritative permission denial")
        assert not any(daemon.rglob("never-approved-run.txt"))

        open_runs()
        wait(lambda: terminal(0, "completed") and seen("Completed") and not current_offer()
             and not enabled("Go to approval"), "terminal Workflow receipt and retired permission")
        open_form()
        session.set_field(mac, EDITOR, "AXTextArea", SINGLE)
        click("Start run")
        wait(lambda: provider_inputs(daemon, 4)[-1:] == [SINGLE] and enabled("Cancel work"),
             "independent Single turn holds actual work")
        capture("run-cancellable")
        click("Cancel work")
        wait(lambda: terminal(1, "cancelled") and seen("Cancelled"),
             "exact selected work cancelled and its Run terminal receipt committed")
        capture("run-terminal")

        if enabled("Close inspector"):
            click("Close inspector")
        wait(draft, "workflow, new single turn and cancellation preserve composer draft")
        facts = faults.facts()
        original, second = facts["admissions"]
        assert [row["params"]["mode"] for row in facts["admissions"]] == ["workflow", "single_turn"]
        assert original["params"]["session_id"] == second["params"]["session_id"]
        assert original["params"]["key"] != second["params"]["key"]
        assert len(facts["permissionAnswers"]) == len(facts["cancellations"]) == 1
        answer = facts["permissionAnswers"][0]
        assert answer["permission_id"] == offer and answer["choice"] == "deny"
        assert answer["session_id"] == original["params"]["session_id"]
        second_run = facts["runs"][second["receipt"]["run_id"]]["run"]
        cancellation = facts["cancellations"][0]
        assert cancellation["session_id"] == second["params"]["session_id"]
        assert any(entry["work"]["key"] == {"kind": "operation", "id": cancellation["operation_id"]}
                   for entry in second_run["terminal_work"])
        assert len(list(daemon.glob("provider-request-*"))) == 4
        session.dock_quit(Mac, binary, child)
        wait(lambda: current("Keep OChat open", "AXButton"), "safe Quit with private draft")
        click(session.DISCARD_DRAFTS_AND_QUIT)
        if child.wait(timeout=20) != 0:
            raise RuntimeError("Managed Runs app did not quit cleanly")
    except Exception:
        if paired and child.poll() is None:
            with suppress(Exception):
                capture("failed-drive")
        raise
    finally:
        session.stop_owned(child)
        write_json(directory / "run-wire.json", faults.facts())

    return {"requestedContentSize": list(size), "windowDimensions": dimensions,
            "exactOriginalReceipt": True, "checkedFromHosts": from_hosts, "ownedWorkCancellation": True,
            "hostGrantLossWithheldReceipt": True, "hostGrantRestoreRetainedOriginal": True,
            "composerDraftPreserved": True, "syntheticProviderOnly": True}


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
    if any(binary.is_relative_to(root) for root in roots):
        raise ValueError("Extract the package outside development roots")
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(roots)]
    sizes = [tuple(map(int, raw.split("x"))) for raw in (args.size or ["1280x800", "390x760"])]
    fixture = args.runtime_fixture.resolve(strict=True)
    cases = []
    for size in sizes:
        name = f"{size[0]}x{size[1]}"
        daemon = output / f"daemon-{name}"
        with runtime_hosts.daemon(fixture, daemon, mode="--serve-managed-runs") as (endpoint, _, _):
            with fault_link(endpoint, faults=RunFaults()) as (relay, faults):
                cases.append(drive(binary, output / name, size, sandbox, relay, daemon, faults))
    write_json(output / "managed-runs.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
