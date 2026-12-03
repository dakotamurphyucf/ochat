#!/usr/bin/env python3
"""Exercise the native Schedules inspector against a named scheduler with a controlled clock."""

import argparse
from contextlib import suppress
import json
from pathlib import Path
import sys
from threading import Lock
from time import monotonic

from borrowed_conversation import write_credential
from inspector import SPACE, press_tab, selected
from library import choose, in_sidebar, pointer_press, press, reveal_control
from qualification import BINARY, REPO, check_host, extract, write_json
import runtime_hosts
from send_receipt_relay import fault_link
import session
from managed_runs import provider_inputs
from session_removal import independent_client
from smoke import COMMAND as KEY_COMMAND, KEY_ESCAPE, KEY_K, KEY_Q, TITLE, deny_profile, window_dimensions


HOST = "Build host"
TOKEN = "fixture-daemon-schedules"
NAME = "Review scheduled work"
EDITOR = "Message for the existing session"
ORIGINAL = "Review the exact scheduled change.\nThe cafés report is attached to the conversation."
WARMUP = "Open this controller for scheduled work."
DRAFT = "Keep this independent native composer draft."
COMMAND = "session.recurrence.command"
HISTORY = "session.recurrence.history"
LAUNCHER = "Search or run a command"
REMOVAL = ("session.delete", "session.retained_delete")


class ScheduleFacts:
    def __init__(self):
        self.lock = Lock()
        self.commands = []
        self.observations = {}
        self.runs = []
        self.removals = []
        self.disconnected = 0

    def response(self, request, encoded):
        method = request.get("method")
        if method not in (COMMAND, HISTORY, "session.recurrence.status", "session.run", *REMOVAL):
            return encoded
        envelope = json.loads(encoded)
        result = envelope.get("result")
        with self.lock:
            if method == COMMAND:
                self.commands.append({"params": request["params"], "receipt": result,
                                      "error": envelope.get("error")})
                if result and len(self.commands) == 1:
                    return None
            elif method == "session.run" and result and result.get("kind") == "available":
                self.runs.append(result["view"])
            elif method in REMOVAL and result:
                self.removals.append({"method": method, "params": request["params"], "receipt": result})
            elif result:
                self.observations[method] = result
        return encoded

    def sever(self, request, sever):
        if request.get("method") == COMMAND:
            disconnected = sever()
            with self.lock:
                self.disconnected += disconnected

    def snapshot(self):
        with self.lock:
            return {"commands": self.commands.copy(), "observations": self.observations.copy(),
                    "runs": self.runs.copy(), "removals": self.removals.copy(),
                    "disconnectedSubscriptions": self.disconnected}


def drive(binary, directory, size, sandbox, relay, endpoint, daemon, server_id, advance, facts):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    directory.mkdir(mode=0o700)
    home, tmp = directory / "home", directory / "tmp"
    home.mkdir(mode=0o700)
    tmp.mkdir(mode=0o700)
    credential = directory / "runtime.token"
    write_credential(credential, TOKEN)
    env = {"HOME": str(home), "TMPDIR": str(tmp), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}
    child = session.launch(binary, directory, env, "schedules", size, sandbox)
    mac = None
    dimensions = {}

    def wait(predicate, detail):
        return session.wait(predicate, detail, child)

    def seen(text):
        return session.transcript_contains(mac, text)

    def enabled(label):
        return session.enabled_button(mac, label)

    def click(label):
        with session.retained(mac, mac.wait_find(TITLE, label, "AXButton")) as node:
            with suppress(RuntimeError):
                mac.perform(node, "AXScrollToVisible")
        press(mac, child, label)

    def capture(name):
        bounds = window_dimensions(mac)
        if not bounds or any(abs(actual - expected) > 1 for actual, expected in zip(bounds, size)):
            raise RuntimeError(f"Window dimension mismatch {bounds}, expected {size}")
        dimensions[name] = list(bounds)
        screenshot(mac, directory / f"{name}.png", title=TITLE)

    def schedules():
        if not enabled("Close inspector"):
            click("Session inspector")
        press_tab(mac, "Schedules")
        wait(lambda: selected(mac, "Schedules") and seen("Refresh schedules"), "Schedules inspector")

    def fill(label, value, role="AXTextField"):
        with session.retained(mac, mac.wait_find(TITLE, label, role)) as node:
            with suppress(RuntimeError):
                mac.perform(node, "AXScrollToVisible")
        session.set_field(mac, label, role, value)
        wait(lambda: session.field_equals(mac, label, role, value), label)

    def choose_field(label, value):
        with session.retained(mac, mac.wait_find(TITLE, label, "AXPopUpButton")) as node:
            with suppress(RuntimeError):
                mac.perform(node, "AXScrollToVisible")
        choose(mac, child, label, value)

    def interval():
        with session.retained(mac, mac.wait_find(TITLE, "Create schedule", "AXButton")) as opener:
            mac.set(opener, "AXFocused", mac.true)
        wait(lambda: session.focused(mac, "Create schedule", "AXButton"), "Create schedule focused")
        panel_key(mac, SPACE)
        wait(lambda: seen("Create schedule") and not enabled("Save paused"), "empty interval form")
        fill("First due (UTC)", "2030-01-01T01:00:00Z")
        fill(EDITOR, ORIGINAL, "AXTextArea")
        wait(lambda: enabled("Save paused"), "valid interval and exact multiline input")

    def refresh_when(predicate, detail):
        next_refresh = 0.0

        def observe():
            nonlocal next_refresh
            if predicate():
                return True
            if (monotonic() >= next_refresh and enabled("Refresh schedules")
                    and not seen("Reading host occurrence history") and not seen("Reading schedules")):
                press(mac, child, "Refresh schedules")
                next_refresh = monotonic() + 0.3
            return False
        return wait(observe, detail)

    def authored_completion(controller, revision):
        history = facts.snapshot()["observations"].get(HISTORY, {})
        for occurrence in history.get("value", {}).get("occurrences", []):
            nominal = occurrence["nominal"]
            timestamp = nominal["at"]
            second, _, subsecond = timestamp.removesuffix("Z").partition(".")
            if (not timestamp.endswith("Z") or second != "2030-01-02T15:00:00" or subsecond.strip("0")
                    or nominal["occurrence"]["definition"]["revision"] != revision):
                continue
            for attempt in occurrence["attempts"]:
                target = attempt["target"]
                run = target.get("run")
                if (target.get("kind") == "visible" and target["session"] != controller
                        and run and (run.get("retained_outcome") or {}).get("kind") == "completed"):
                    return True
        return False

    try:
        mac = Mac(child.pid, child)
        wait(lambda: enabled("New session"), "native workbench")
        mac.set(mac.app, "AXFrontmost", mac.true)
        runtime_hosts.activate(mac, child)
        runtime_hosts.pair_form(mac, child, credential, relay, name=HOST)
        click("Review pairing")
        wait(lambda: session.focused(mac, "Cancel", "AXButton"), "verified named Pair review")
        click("Confirm pairing")
        wait(lambda: seen(f"{HOST} paired"), "named daemon paired")
        in_sidebar(mac, child, "Sessions")
        choose(mac, child, "Runtime host", HOST)
        click(NAME)
        wait(lambda: seen(NAME) and session.find(mac, "Message", "AXTextArea"), "exact retained controller")
        click("Start")  # The retained fixture creates its controller stopped.
        fill("Message", WARMUP, "AXTextArea")
        click("Send")
        wait(lambda: provider_inputs(daemon, 1)[-1:] == [WARMUP]
             and seen("Borrowed host completed operation 1."), "controller warm-up")
        fill("Message", "/schedules", "AXTextArea")
        wait(lambda: enabled("Run command"), "typed negotiated /schedules command")
        panel_key(mac, session.RETURN)
        wait(lambda: selected(mac, "Schedules") and session.focused(mac, "Schedules", "AXRadioButton"),
             "typed /schedules focuses the exact inspector section")
        click("Close inspector")
        wait(lambda: session.focused(mac, "Message", "AXTextArea")
             and session.field_equals(mac, "Message", "AXTextArea", ""),
             "accepted command consumed and focus restored to the composer")
        fill("Message", DRAFT, "AXTextArea")
        panel_key(mac, KEY_K, KEY_COMMAND)
        wait(lambda: session.focused(mac, LAUNCHER, "AXComboBox"), "native launcher search focused")
        for key in (1, 8, 4, 14, 2, 32, 37, 14, 1):  # schedules
            panel_key(mac, key)
        wait(lambda: session.field_equals(mac, LAUNCHER, "AXComboBox", "schedules"),
             "launcher finds the negotiated Schedules section")
        panel_key(mac, session.RETURN)
        wait(lambda: selected(mac, "Schedules") and session.focused(mac, "Schedules", "AXRadioButton"),
             "launcher opens and focuses the exact Schedules section")
        click("Close inspector")
        wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT),
             "launcher round trip preserved the independent draft")
        assert not provider_inputs(daemon, 2)

        schedules()
        wait(lambda: enabled("Create schedule"), "selected writer and negotiated Schedules controls")
        interval()
        capture("interval-form")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: session.focused(mac, "Create schedule", "AXButton") and not enabled("Save paused"),
             "Escape restores focus and leaves the schedule unset")
        assert not facts.snapshot()["commands"]
        interval()
        click("Save paused")
        wait(lambda: len(facts.snapshot()["commands"]) == 1 and seen("Disconnected"),
             "committed paused schedule with its transport reply lost")
        if enabled("Close inspector"):
            click("Close inspector")
        wait(lambda: enabled("Reconnect"), "named session can reverify access")
        panel_key(mac, KEY_Q, KEY_COMMAND)
        wait(lambda: session.focused(mac, "Keep OChat open", "AXButton")
             and seen("Keep OChat open to check the original session request"),
             "Quit protects named original-request custody")
        click("Keep OChat open")
        wait(lambda: not enabled("Keep OChat open") and enabled("Reconnect"),
             "dismissed Quit leaves the exact reconnect available")
        assert not enabled("Check original request") and not provider_inputs(daemon, 2)
        click("Reconnect")
        schedules()
        wait(lambda: enabled("Check original request"), "retained original after reconnect")
        capture("unconfirmed-receipt")
        click("Check original request")
        wait(lambda: enabled("Resume") and seen("Schedule saved paused."), "exact original paused receipt")
        initial, replay = facts.snapshot()["commands"][:2]
        assert initial["receipt"] == replay["receipt"]
        assert initial["params"]["session"] == replay["params"]["session"] == {
            "server_id": server_id, "session_id": (daemon / "schedule-controller-id").read_text(),
        }
        assert initial["params"]["intent"] == replay["params"]["intent"]
        assert initial["params"]["attachment_id"] != replay["params"]["attachment_id"]
        assert not provider_inputs(daemon, 2)

        click("Resume")
        wait(lambda: enabled("Pause") and not enabled("Edit"), "enabled schedule and guarded Edit")
        click("Close inspector")
        advance("advance 2030-01-01T01:00:01Z")
        wait(lambda: provider_inputs(daemon, 2)[-1:] == [ORIGINAL], "exact host message with inspector closed")
        schedules()
        refresh_when(lambda: seen("Completed") and enabled("Occurrence details"), "terminal host occurrence")
        click("Occurrence details")
        wait(lambda: enabled("View run receipt"), "a Run resolved from the authorized occurrence")
        click("View run receipt")
        wait(lambda: bool(facts.snapshot()["runs"]) and seen("Admission committed")
             and seen("Terminal result committed"), "exact admitted and terminal Run receipts")
        completed = facts.snapshot()["runs"][-1]
        assert completed["run"]["session"] == initial["params"]["session"]
        assert completed["admission_receipt"]["run_id"] == completed["run"]["id"]
        assert completed["terminal_receipt"]["run_id"] == completed["run"]["id"]
        capture("occurrence-receipt")
        advance("advance 2030-01-01T02:10:00Z")
        refresh_when(lambda: seen("Missed") and seen("Grace period expired"), "missed host occurrence")
        assert not provider_inputs(daemon, 3)
        click("Missed occurrence details")
        wait(lambda: seen("Definition revision"), "missed range facts disclosed")
        capture("occurrence-missed")
        click("Pause")
        wait(lambda: enabled("Resume") and enabled("Edit"), "explicit Pause")
        click("Edit")
        wait(lambda: seen("Edit paused schedule") and seen("The original target details are private."),
             "replacement target must be supplied explicitly")
        assert not session.find(mac, EDITOR, "AXTextArea") and not enabled("Save paused")
        choose_field("Run target", "Fresh run · authored worker")
        fill("Declared worker name", "review_worker")
        choose_field("Mode", "Single turn")
        choose_field("Rule", "Weekday calendar")
        fill("First date", "2030-01-02")
        fill("Local time", "09:00")
        fill("Time zone", "America/Chicago")
        choose_field("DST gap", "End of gap")
        choose_field("DST repeat", "Both")
        choose_field("Missed occurrences", "Catch up")
        fill("Maximum catch-up slots", "2")
        wait(lambda: enabled("Save paused"), "complete authored calendar replacement")
        capture("calendar-form")
        click("Save paused")
        wait(lambda: enabled("Resume") and seen("America/Chicago")
             and seen("Fresh run · authored worker"), "paused authored calendar readback")
        assert not provider_inputs(daemon, 3)
        capture("calendar-paused")
        click("Resume")
        wait(lambda: enabled("Pause"), "calendar schedule explicitly enabled")
        advance("advance 2030-01-02T15:00:01Z")
        wait(lambda: (daemon / "provider-request-3").exists(), "authored child admitted from the calendar")
        calendar = facts.snapshot()["commands"][-1]["receipt"]
        refresh_when(lambda: seen("Completed") and authored_completion(
            initial["params"]["session"], calendar["definition_revision"]),
            "actual authored child, nominal Chicago time and terminal Run outcome")
        click("Close inspector")
        wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT), "unchanged independent draft")
        click("Session inspector")
        press_tab(mac, "Details")
        wait(lambda: selected(mac, "Details"), "current controller Details")
        click("Stop session")
        wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe Stop review")
        click("Confirm stop")
        wait(lambda: enabled("Start stopped session"), "graceful Stop of the exact controller")
        schedules()
        stopped_control = {"kind": "paused", "reason": "controller_stop"}

        def stopped_history():
            history = facts.snapshot()["observations"].get(HISTORY, {}).get("value", {})
            return history.get("entry", {}).get("control") == stopped_control

        refresh_when(lambda: seen("The controller is stopped.") and not enabled("Pause")
                     and stopped_history(), "enabled schedule automatically paused by the host")
        history = facts.snapshot()["observations"][HISTORY]["value"]
        assert any((attempt["target"].get("run") or {}).get("id") == completed["run"]["id"]
                   for occurrence in history["occurrences"] for attempt in occurrence["attempts"])
        assert authored_completion(initial["params"]["session"], calendar["definition_revision"])
        capture("controller-stopped")
        advance("advance 2030-01-03T15:00:01Z")
        controller = initial["params"]["session"]
        schedule = {"session": controller, "attachment_id": None,
                    "recurrence_id": initial["receipt"]["recurrence_id"]}
        with independent_client(endpoint, token=TOKEN, features=("sessions.recurrences",)) as observe:
            stopped = observe("session.recurrence.status", schedule)["value"]
        assert stopped["entry"]["control"] == stopped_control and stopped["alarm_due_at"] is None
        assert not provider_inputs(daemon, 4)
        in_sidebar(mac, child, "Sessions")
        choose(mac, child, "Runtime host", HOST)
        click(f"Manage {NAME}")
        reveal_control(mac, child, "Delete…")
        pointer_press(mac, child, "Delete…")
        wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe exact controller Delete review")
        pointer_press(mac, child, "Delete session")
        wait(lambda: bool(facts.snapshot()["removals"]) and not enabled(f"Manage {NAME}"),
             "host-confirmed removal of the stopped controller that owned the schedule")
        advance("advance 2030-01-04T15:00:01Z")
        with independent_client(endpoint, token=TOKEN, features=("sessions.recurrences",)) as observe:
            removed = observe(HISTORY, schedule)
        assert removed == {"kind": "unavailable", "session": controller}
        write_json(directory / "removed-recurrence.json", removed)

        proof = facts.snapshot()
        removal, = proof["removals"]
        assert removal["params"]["policy"] == "remove"
        assert removal["params"]["confirmation"] == initial["params"]["session"]["session_id"]
        receipts = [item["receipt"] for item in proof["commands"] if item["receipt"]]
        assert [item["verb"] for item in receipts] == ["create", "create", "enable", "pause", "edit", "enable"]
        assert len({item["recurrence_id"] for item in receipts}) == 1
        assert proof["disconnectedSubscriptions"] == 1
        assert len(list(daemon.glob("provider-request-*"))) == 3
    except Exception:
        if child.poll() is None and mac is not None:
            with suppress(Exception):
                mac.dump(TITLE)
            with suppress(Exception):
                capture("failed-drive")
        raise
    finally:
        session.stop_owned(child)
        write_json(directory / "schedule-wire.json", facts.snapshot())

    return {"requestedContentSize": list(size), "windowDimensions": dimensions,
            "originalReceiptReconciled": True, "deterministicHostClock": True,
            "authoritativeRunReceipt": True, "existingAndCapturedChild": True,
            "missedOccurrence": True, "composerDraftPreserved": True,
            "typedCommandAndLauncher": True, "namedQuitReceiptCustody": True,
            "stoppedControllerPaused": True, "stoppedControllerRemoved": True}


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
        facts = ScheduleFacts()
        with runtime_hosts.daemon(fixture, daemon, mode="--serve-schedules") as (endpoint, server_id, advance):
            with fault_link(endpoint, faults=facts, disconnect_subscription=facts.sever) as (relay, _):
                cases.append(drive(binary, output / name, size, sandbox, relay, endpoint, daemon,
                                   server_id, advance, facts))
    write_json(output / "session-schedules.json", {"outcome": "pass", "revision": manifest["revision"],
                                                  "artifactSha256": manifest["artifactSha256"], "cases": cases})


if __name__ == "__main__":
    main()
