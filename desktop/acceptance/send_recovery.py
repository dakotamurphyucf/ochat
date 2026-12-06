#!/usr/bin/env python3
"""Test an unknown original send and explicit recovery in the packaged app."""

import argparse
from contextlib import suppress
import json
from pathlib import Path
import sys

from borrowed_conversation import write_credential
from inspector import press_tab, selected
from library import choose, choose_session, in_sidebar, press
from qualification import BINARY, REPO, check_host, extract, write_json
import runtime_hosts
from send_receipt_relay import fault_link
import session
from session_provider import serving
from smoke import KEY_ESCAPE, TITLE, deny_profile, window_dimensions


HOST = "Build host"
NAME = "Audit the session contracts"
ORIGINAL = "Check the current release notes from cafés."
EQUIVALENT = "  " + ORIGINAL + "  "
DIFFERENT = "Summarize the simulator results."
UNSENT = "Keep this newer unsent review draft."
NEW_SESSION = "New session…"
RECOVERY_NAME = "Review another independent session"
ASIDE = "Set the original message aside?"
SEPARATE = "Send a separate message?"


def user_inputs(path):
    result = []
    for item in json.loads(path.read_text()):
        if item.get("role") == "user":
            content = item["content"]
            result.append(content if isinstance(content, str) else "".join(
                part.get("text", "") for part in content
            ))
    return result


def drive(binary, directory, size, sandbox, endpoint, daemon_dir, faults,
          *, recover_into_new, fixture):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    directory.mkdir(mode=0o700)
    home, tmp = directory / "home", directory / "tmp"
    home.mkdir(mode=0o700)
    tmp.mkdir(mode=0o700)
    credential = directory / "runtime.token"
    write_credential(credential, "fixture-daemon-conversation")
    env = {"HOME": str(home), "TMPDIR": str(tmp), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}
    child = session.launch(binary, directory, env, "send-recovery", size, sandbox)
    dimensions = {}
    focus_checks = {}

    def wait(condition, label):
        return session.wait(condition, label, child)

    def capture(name):
        bounds = window_dimensions(mac)
        if bounds is None or any(abs(got - expected) > 2 for got, expected in zip(bounds, size)):
            raise RuntimeError(f"Window size {bounds} did not match {size}")
        dimensions[name] = list(bounds)
        screenshot(mac, directory / f"{name}.png", title=TITLE)

    def seen(text):
        return session.transcript_contains(mac, text)

    def enabled(label):
        return session.enabled_button(mac, label)

    def click(label):
        press(mac, child, label)

    def focus(label, role="AXButton"):
        return session.focused(mac, label, role)

    def focused_element():
        with session.retained(mac, mac.attr(mac.app, "AXFocusedUIElement")) as node:
            if node:
                return {field: mac.text(node, field) for field in ("AXRole", "AXTitle", "AXDescription")}
        return None

    def receipt_identity(original):
        return all(session.find(mac, label, "AXStaticText")
                   for label in ("Host", HOST, "Request", original["key"]))

    def draft(text):
        return session.field_equals(mac, "Message", "AXTextArea", text)

    def set_draft(text):
        session.set_field(mac, "Message", "AXTextArea", text)
        wait(lambda: draft(text), "the exact native draft bytes")

    def open_recovery():
        if not enabled("Close inspector"):
            click("Session inspector")
        press_tab(mac, "Recovery")
        wait(lambda: selected(mac, "Recovery"), "the native Recovery tab is selected")

    def close_inspector():
        if enabled("Close inspector"):
            click("Close inspector")

    def safe_sheet(title, invoker):
        runtime_hosts.invoke_from_focus(mac, child, invoker)
        wait(lambda: seen(title) and focus("Cancel"), f"safe initial native focus for {title}")

    def close_sheet(title, invoker):
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not seen(title) and focus(invoker),
             f"Escape returns to the initiating {invoker} control")

    def finish_turn(index, inputs):
        record = daemon_dir / f"provider-request-{index}"
        wait(record.is_file, f"real daemon observed synthetic provider turn {index}")
        if user_inputs(record) != inputs:
            raise RuntimeError(f"Turn {index} received different canonical user input")
        (daemon_dir / f"release-{index}").touch()
        wait(lambda: seen(f"Borrowed host completed operation {index}."),
             f"authoritative transcript result {index}")

    def recover_into_another_session(original, workspace_name):
        target = faults.creations()[0]["workspace"]

        def open_chooser(capture_name):
            previous = len(faults.catalog())
            runtime_hosts.invoke_from_focus(mac, child, NEW_SESSION)
            wait(lambda: focus("Session name", "AXTextField"), "New Session focuses its name field")
            wait(lambda: session.field_equals(mac, "Workspace", "AXPopUpButton", workspace_name)
                 and session.find(mac, HOST, "AXStaticText"), "original runtime and workspace are preselected")
            wait(lambda: any("firstPage" in row for row in faults.catalog()[previous:]),
                 "the recovery chooser independently loaded its first catalog page")
            catalog = faults.catalog()[previous:]
            assert all(all(target != choice["id"] for choice in page["firstPage"])
                       for page in catalog if "firstPage" in page)
            assert {"lookup": target, "returned": target} in catalog
            assert len(faults.creations()) == 1 and len(faults.sends()) == 1
            capture(capture_name)
            focus_checks[capture_name] = focused_element()

        open_chooser("recovery-new-session")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not focus("Session name", "AXTextField") and focus(NEW_SESSION),
             "Cancel restores the exact original Recovery action")
        assert receipt_identity(original)
        focus_checks["cancelReturn"] = focused_element()
        # The compact inspector intentionally replaces the composer in the AX tree.
        if size[0] <= 660:
            close_inspector()
        wait(lambda: draft(ORIGINAL), "Cancel preserves the exact original draft")
        if size[0] <= 660:
            open_recovery()

        open_chooser("recovery-create")
        session.set_field(mac, "Session name", "AXTextField", RECOVERY_NAME)
        choose(mac, child, "Agent definition", "restart.prompt")
        wait(lambda: enabled("Create session"), "explicit creation is available for the verified pair")
        capture("recovery-ready")
        click("Create session")
        wait(lambda: seen(RECOVERY_NAME) and draft("") and len(faults.creations()) == 2,
             "explicit Create mounts a distinct named conversation with a fresh draft")
        first, second = faults.creations()
        assert first["session"] == original["session"] != second["session"]
        assert first["workspace"] == second["workspace"] == target and first["key"] != second["key"]
        capture("new-session-created")

        in_sidebar(mac, child, "Sessions")
        click(NAME)
        wait(lambda: seen(NAME) and (enabled("Close inspector")
                                     or session.find(mac, "Message", "AXTextArea")),
             "the original exact conversation is mounted")
        if size[0] <= 660:
            close_inspector()
        wait(lambda: draft(ORIGINAL), "the original exact conversation retains its draft")
        open_recovery()
        wait(lambda: seen("Receipt currently unavailable") and receipt_identity(original),
             "the original receipt remains available to inspect after creating another session")
        assert len(faults.sends()) == 1 and len(faults.receipts()) == 2
        assert len(list(daemon_dir.glob("provider-request-*"))) == 1
        capture("original-retained")

        click(NEW_SESSION)
        wait(lambda: session.field_equals(mac, "Workspace", "AXPopUpButton", workspace_name),
             "the original approved workspace on a fresh review")
        session.set_field(mac, "Session name", "AXTextField", "Forbidden replacement creation")
        choose(mac, child, "Agent definition", "restart.prompt")
        wait(lambda: enabled("Create session"), "the original approval before replacement")
        replacement = session.run(fixture, "--repair-approval", env["HOME"], HOST,
                                  cwd=directory, env=env, timeout=10, capture=True)
        assert "approved replacement verified de novo" in replacement
        wait(lambda: seen("The original runtime is no longer verified.")
             and not session.field_equals(mac, "Workspace", "AXPopUpButton", workspace_name)
             and not enabled("Create session"), "quiet replacement invalidates the old form")
        capture("approval-replaced")
        assert len(faults.creations()) == 2
        click("Cancel")
        session.dock_quit(Mac, binary, child)
        wait(lambda: child.poll() is not None or focus("Keep OChat open"),
             "the stale approval cannot intercept native Quit")
        if child.poll() is None:
            label = wait(lambda: session.quit_without_keeping_button(mac), "the explicit Quit action")
            click(label)
        if child.wait(timeout=20) != 0:
            raise RuntimeError("The packaged app did not quit cleanly")
        return {"requestedContentSize": list(size), "windowDimensions": dimensions,
                "nativeFocus": focus_checks, "originalWorkspace": target,
                "independentCreation": True, "originalDraftAndReceiptPreserved": True,
                "replacementFenced": True, "syntheticProviderOnly": True}

    paired = False
    try:
        mac = Mac(child.pid, child)
        wait(lambda: enabled("New session"), "native workbench is ready")
        mac.set(mac.app, "AXFrontmost", mac.true)
        runtime_hosts.activate(mac, child)
        runtime_hosts.pair_form(mac, child, credential, endpoint)
        session.set_field(mac, "Profile name", "AXTextField", HOST)
        click("Review pairing")
        wait(lambda: focus("Cancel"), "verified named pairing review")
        click("Confirm pairing")
        wait(lambda: seen(f"{HOST} paired"), "named daemon is paired")
        paired = True

        in_sidebar(mac, child, "Sessions")
        choose(mac, child, "Runtime host", HOST)
        if recover_into_new:
            click("New session")
            session.set_field(mac, "Session name", "AXTextField", NAME)
            click("More workspace choices")
            wait(lambda: any("laterPage" in page for page in faults.catalog()),
                 "a later page of real workspace definitions")
            workspace = next(page["laterPage"][0] for page in faults.catalog() if "laterPage" in page)
            assert all(workspace not in page["firstPage"] for page in faults.catalog() if "firstPage" in page)
            choose(mac, child, "Workspace", workspace["name"])
            choose(mac, child, "Agent definition", "restart.prompt")
            click("Create session")
            wait(lambda: seen(NAME) and draft(""), "the actual original named conversation")
        else:
            choose_session(mac, child, NAME, "restart.workspace", "restart.prompt")
        close_inspector()

        set_draft(ORIGINAL)
        click("Send")
        wait(lambda: len(faults.sends()) == 1, "the host accepted the original before the relay lost its reply")
        original = faults.sends()[0]
        assert original["replyLost"] and original["text"] == ORIGINAL
        wait(lambda: seen("Message outcome unknown") or seen("Send outcome unknown")
             or enabled("Reconnect"),
             "uncertain original send after the transport lost its response")
        if enabled("Reconnect"):
            click("Reconnect")
        finish_turn(1, [ORIGINAL])
        open_recovery()
        wait(lambda: seen("Send outcome unknown") and receipt_identity(original)
             and enabled("Check receipt"),
             "Recovery shows the retained original identity under the exact host")
        capture("unknown")

        for index, (wire, label) in enumerate(
                (("missing", "No receipt found"), ("unavailable", "Receipt currently unavailable")), 1):
            click("Check receipt")
            wait(lambda: len(faults.receipts()) == index and seen(label),
                 f"the original receipt remains uncertain after {wire}")
            assert faults.receipts()[-1]["deliveredStatus"] == wire
            assert not enabled("Set original aside…") and not enabled("Send")
            capture(wire)

        if recover_into_new:
            return recover_into_another_session(original, workspace["name"])

        previous = len(faults.history())
        click("Review latest history")

        def original_in_review():
            return any(page["anchor"] == "latest" and page["session"] == original["session"]
                       and page["historyIds"].count(original["historyId"]) == 1
                       for page in faults.history()[previous:])

        wait(lambda: original_in_review() and enabled("Set original aside…"),
             "a fresh real canonical page authorizes consideration of the exact original")
        safe_sheet(ASIDE, "Set original aside…")
        capture("aside")
        close_sheet(ASIDE, "Set original aside…")
        assert len(faults.sends()) == 1
        click("Set original aside…")
        click("Set original aside")
        wait(lambda: seen("Original message set aside") and draft(ORIGINAL),
             "set aside preserves the exact original draft")
        wait(lambda: focus("Message", "AXTextArea"),
             "set aside restores native focus to the composer")
        focus_checks["setAsideReturn"] = focused_element()

        safe_sheet(SEPARATE, "Send")
        close_sheet(SEPARATE, "Send")
        assert draft(ORIGINAL) and len(faults.sends()) == 1
        set_draft(EQUIVALENT)
        safe_sheet(SEPARATE, "Send")
        capture("separate")
        close_sheet(SEPARATE, "Send")
        assert draft(EQUIVALENT) and len(faults.sends()) == 1
        click("Send")
        click("Send new message")
        finish_turn(2, [ORIGINAL, EQUIVALENT])
        wait(lambda: draft(""), "independently accepted equivalent draft clears only its own text")

        set_draft(DIFFERENT)
        click("Send")
        finish_turn(3, [ORIGINAL, EQUIVALENT, DIFFERENT])
        wait(lambda: draft(""), "materially different Send proceeds without a confirmation")
        assert not seen(SEPARATE)

        set_draft(UNSENT)
        open_recovery()
        wait(lambda: seen("Original message set aside") and receipt_identity(original)
             and enabled("Check receipt"), "the original receipt still belongs to its own identity")
        click("Check receipt")
        wait(lambda: len(faults.receipts()) == 3 and seen("Message accepted") and enabled("Show message"),
             "the real retained host receipt resolves the original only")
        assert faults.receipts()[-1]["deliveredStatus"] == "committed"
        previous = len(faults.history())
        click("Show message")
        wait(lambda: any(page["anchor"] == "at" and page["session"] == original["session"]
                         and page["requestedHistoryId"] == original["historyId"]
                         and page["historyIds"].count(original["historyId"]) == 1
                         for page in faults.history()[previous:]),
             "the original receipt reveals its exact single canonical occurrence")
        close_inspector()
        wait(lambda: draft(UNSENT), "late original receipt preserves the newer native draft")
        capture("original-recovered")

        sends = faults.sends()
        assert [send["text"] for send in sends] == [ORIGINAL, EQUIVALENT, DIFFERENT]
        assert len({send["key"] for send in sends}) == len({send["historyId"] for send in sends}) == 3
        assert {send["session"] for send in sends} == {original["session"]}
        assert [send["replyLost"] for send in sends] == [True, False, False]
        assert len(list(daemon_dir.glob("provider-request-*"))) == 3

        session.dock_quit(Mac, binary, child)
        wait(lambda: focus("Keep OChat open"), "native Quit keeps the newer draft by default")
        click(session.DISCARD_DRAFTS_AND_QUIT)
        if child.wait(timeout=20) != 0:
            raise RuntimeError("The packaged app did not quit cleanly")
    except Exception:
        if paired and child.poll() is None:
            with suppress(Exception):
                capture("failed-drive")
                write_json(directory / "failed-focus.json", focused_element())
        raise
    finally:
        session.stop_owned(child)
        write_json(directory / "relay-observations.json", {
            "sends": faults.sends(), "receipts": faults.receipts(), "history": faults.history(),
            "catalog": faults.catalog(), "creations": faults.creations(),
        })

    return {"requestedContentSize": list(size), "windowDimensions": dimensions,
            "distinctSendKeys": True, "cancelPreservesDraft": True, "exactOriginalHistory": True,
            "lateReceiptPreservesNewerDraft": True, "syntheticProviderOnly": True,
            "nativeFocus": focus_checks}


def embedded_new_session(binary, out, size, sandbox, cli):
    from test_agent_chat import Mac

    with serving() as (endpoint, arrivals):
        run_dir, env, workspace, definition, _, _ = session.setup_run(
            out, endpoint, size, "embedded", cli=cli
        )
        child = session.launch(binary, run_dir, env, "first", size, sandbox)
        try:
            mac = Mac(child.pid, child)
            session.create_first_session(mac, child, workspace, definition, run_dir)
            bounds = window_dimensions(mac)
            assert all(abs(got - expected) <= 2 for got, expected in zip(bounds, size)), bounds
            assert arrivals.empty(), "native New Session dispatched an inference request"
            session.dock_quit(Mac, binary, child)
            if child.wait(timeout=20) != 0:
                raise RuntimeError("The app did not release its Embedded runtime cleanly")
        finally:
            session.stop_owned(child)
    return {"contentSize": list(size), "workspace": workspace.name, "providerRequests": 0}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--size", action="append")
    parser.add_argument("--new-session", action="store_true", help="Qualify Recovery to New Session")
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path,
                        help="Exact local CLI to seed the optional packaged Embedded form supplement")
    options = parser.parse_args()
    if options.embedded_cli and not options.new_session:
        parser.error("--embedded-cli requires --new-session")
    check_host()
    sys.path.insert(0, str(options.gpuio_scripts.resolve(strict=True)))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    output, package = options.output.resolve(), options.package.resolve(strict=True)
    output.mkdir()
    extracted = output / "extracted"
    extracted.mkdir()
    manifest = extract(package, extracted)
    binary = extracted / BINARY
    denied_roots = [REPO, package, options.gpuio_prefix.resolve(), options.gpuio_scripts.resolve().parent]
    if any(binary.is_relative_to(root) for root in denied_roots):
        raise ValueError("Extract the exact package outside development roots")
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(denied_roots)]
    fixture = options.runtime_fixture.resolve(strict=True)
    sizes = [tuple(map(int, raw.split("x"))) for raw in (options.size or ["1280x800", "390x760"])]
    cases = []
    for width, height in sizes:
        daemon_dir = output / f"daemon-{width}x{height}"
        run_dir = output / f"recovery-{width}x{height}"
        mode = "--serve-recovery-chooser" if options.new_session else "--serve-conversation"
        with runtime_hosts.daemon(fixture, daemon_dir, mode=mode) as (endpoint, _, _):
            with fault_link(endpoint) as (relay, faults):
                case = drive(binary, run_dir, (width, height), sandbox, relay, daemon_dir, faults,
                             recover_into_new=options.new_session, fixture=fixture)
        if options.embedded_cli:
            case["embedded"] = embedded_new_session(
                binary, output, (width, height), sandbox, options.embedded_cli
            )
        cases.append(case)
        write_json(output / f"send-recovery-{width}x{height}.json", case)
    write_json(output / "send-recovery.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
