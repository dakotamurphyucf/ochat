#!/usr/bin/env python3
"""Exercise private recovery notes in a packaged conversation with isolated hosts."""

import argparse
from contextlib import redirect_stdout
import json
from pathlib import Path
import queue
import sys
import time

import inspector
import library
from qualification import BINARY, REPO, check_host, extract, write_json
import session
from session_provider import serving
from smoke import TITLE, deny_profile, window_dimensions


SOURCE = "Review the editor recovery flow"
RECIPIENT = "Review the exact handoff"
OTHER = "Check the unrelated session"
NOTE_PATH = "editor-recovery-follow-up"
NOTE_TEXT = "Review the exact retained editor handoff, including the focused selection."
WRITTEN = "Recovery note saved."


def recovery(mac, child):
    if not session.find(mac, "Recovery", "AXRadioButton"):
        library.press(mac, child, "Session inspector")
    inspector.press_tab(mac, "Recovery")
    session.wait(lambda: session.transcript_contains(mac, "Recovery notes"),
                 "the selected Recovery inspector", child)


def recovery_scroll(mac, child, available, description):
    from test_gallery import element_rect

    for direction, steps in ((-1, 12), (1, 24)):
        for _ in range(steps):
            if available():
                return
            with session.retained(mac, mac.find(TITLE, "Recovery panel", "AXGroup")) as panel:
                if panel:
                    x, y, width, height = element_rect(mac, panel)
                    session.scroll_owned(mac, (x + width * .65, y + height * .66), direction * 225)
            time.sleep(.08)
    session.wait(available, description, child)


def press(mac, child, label):
    recovery_scroll(mac, child, lambda: session.enabled_button(mac, label), label)
    library.press(mac, child, label)


def visible(mac, child, label):
    recovery_scroll(mac, child, lambda: session.transcript_contains(mac, label), label)


def confirm_revoke(mac, child):
    from test_gallery import GalleryMouse, element_rect

    title = "Revoke recovery note share"
    with session.retained(mac, mac.wait_find(TITLE, title, "AXWindow")) as sheet:
        children = mac.children(sheet)
        try:
            targets = [node for node in children
                       if mac.text(node, "AXRole") == "AXButton"
                       and mac.text(node, "AXTitle") == "Revoke share"]
            assert len(targets) == 1, "The revoke sheet needs an exact confirmation control"
            x, y, width, height = element_rect(mac, targets[0])
        finally:
            for node in children:
                mac.release(node)
    assert width >= 24 and height >= 24, (x, y, width, height)
    point = (x + width / 2, y + height * .68)
    mouse = GalleryMouse(mac)
    session.wait(lambda: mouse.owner_at(point)["actual_pid"] == child.pid,
                 "the visible revoke confirmation", child)
    mouse.check_owner(point)
    mouse.send(5, point)
    mouse.send(1, point)
    mouse.send(2, point)
    session.wait(lambda: not session.find(mac, title, "AXWindow"),
                 "confirmed revoke closes the sheet", child)


def capture(mac, root, name, dimensions):
    from test_canvas import screenshot

    size = window_dimensions(mac)
    assert size and all(abs(a - b) <= 1 for a, b in zip(size, dimensions)), size
    screenshot(mac, root / f"{name}.png", title=TITLE)


def diagnostics(mac, root, name, dimensions):
    try:
        capture(mac, root, f"failed-{name}", dimensions)
        with (root / f"failed-{name}-accessibility.txt").open("w") as report:
            with redirect_stdout(report):
                mac.dump(TITLE)
    except Exception as error:
        print(f"Could not capture {name} failure: {error}", file=sys.stderr)


def close_if_open(mac, child):
    if session.enabled_button(mac, "Close inspector"):
        library.press(mac, child, "Close inspector")


def await_written(mac, child, arrivals, original):
    approved = False

    def continued():
        nonlocal approved
        try:
            return arrivals.get_nowait()
        except queue.Empty:
            if (not approved and session.enabled_button(mac, "Allow once")
                    and session.transcript_contains(mac, "recovery_note_write")):
                library.press(mac, child, "Allow once")
                approved = True
            return None

    reply = session.wait(continued, "the exact recovery note write result", child, timeout=30)
    for item in reply.body["input"]:
        if item.get("type") == "function_call_output" and item["call_id"] == (
            f"fixture-tool-call-{original.number}-0"
        ):
            outcome = json.loads(item["output"])
            assert outcome == {"type": "complete", "value": None}, list(outcome)
            return reply
    raise AssertionError("No exact provider tool receipt")


def drive_local(binary, output, endpoint, arrivals, dimensions, sandbox, *, cli):
    from test_agent_chat import Mac

    root, environment, workspace, definition, *_ = session.setup_run(
        output, endpoint, dimensions, "owned-notes", cli=cli)
    definition.write_text(
        '<developer>Use this isolated recovery note fixture.</developer>\n'
        '<tool name="recovery_note_write"/>\n')
    contains = lambda label: session.transcript_contains(mac, label)
    quiet = lambda: not contains(NOTE_TEXT)
    child = session.launch(binary, root, environment, "initial", dimensions, sandbox)
    try:
        mac = Mac(child.pid, child)
        session.connect_local(mac, child, workspace, definition, expected="New session")
        session.create_saved(mac, child, RECIPIENT)
        for name in (OTHER, SOURCE):
            close_if_open(mac, child)
            session.open_library(mac, child)
            session.create_saved(mac, child, name)
        first = session.send_message(mac, child, arrivals, "Write the private recovery note.")
        assert any(tool.get("name") == "recovery_note_write" for tool in first.body["tools"])
        first.perform(lambda stream: (
            stream.function_call("recovery_note_write", {
                "kind": "create", "expected": None, "expected_catalog_revision": "0",
                "path": NOTE_PATH, "content": NOTE_TEXT,
            }),
            stream.complete(),
        ))
        continued = await_written(mac, child, arrivals, first)
        continued.perform(lambda stream: (stream.message(WRITTEN, finalize=True), stream.complete()))
        session.wait(lambda: contains(WRITTEN) and contains("Turn completed"),
                     "the completed real provider turn", child)

        recovery(mac, child)
        visible(mac, child, NOTE_PATH)
        assert quiet()
        press(mac, child, "Read note")
        visible(mac, child, NOTE_TEXT)
        capture(mac, root, "owned-read", dimensions)
        press(mac, child, "Close note")
        session.wait(lambda: quiet() and session.enabled_button(mac, "Read note"),
                     "the native closed note no longer exposes its text", child)
        press(mac, child, "Share a note")
        assert quiet() and not session.enabled_button(mac, "Share exact revision")
        library.choose(mac, child, "Recipient", RECIPIENT, excluded=(SOURCE,))
        library.choose(mac, child, "Expires after", "24 hours")
        session.wait(lambda: session.enabled_button(mac, "Share exact revision"),
                     "the host acknowledged the exact eligible recipient", child)
        capture(mac, root, "share-selected", dimensions)
        library.press(mac, child, "Cancel")
        assert quiet()
        assert not session.enabled_button(mac, "Revoke share")
        press(mac, child, "Share a note")
        library.choose(mac, child, "Recipient", RECIPIENT, excluded=(SOURCE,))
        library.press(mac, child, "Share exact revision")
        recovery_scroll(mac, child, lambda: session.enabled_button(mac, "Revoke share"),
                        "the issued exact share")
        assert quiet()

        close_if_open(mac, child)
        session.open_saved(mac, child, OTHER)
        recovery(mac, child)
        visible(mac, child, "No recovery notes visible")
        assert quiet() and not contains("Shared with this session")
        close_if_open(mac, child)
        session.open_saved(mac, child, RECIPIENT)
        recovery(mac, child)
        visible(mac, child, "Shared with this session")
        assert quiet()
        press(mac, child, "Read shared note")
        visible(mac, child, NOTE_TEXT)
        capture(mac, root, "received-read", dimensions)
        close_if_open(mac, child)
        session.wait(quiet, "closing the inspector clears private text", child)
        session.dock_quit(Mac, binary, child)
        assert child.wait(timeout=20) == 0
    except Exception:
        if child.poll() is None:
            diagnostics(mac, root, "initial", dimensions)
        raise
    finally:
        session.stop_owned(child)

    child = session.launch(binary, root, environment, "reconnected", dimensions, sandbox)
    try:
        mac = Mac(child.pid, child)
        session.connect_local(mac, child, workspace, definition, expected=RECIPIENT)
        session.open_saved(mac, child, RECIPIENT)
        recovery(mac, child)
        visible(mac, child, "Shared with this session")
        assert quiet()
        press(mac, child, "Read shared note")
        visible(mac, child, NOTE_TEXT)
        close_if_open(mac, child)
        session.open_saved(mac, child, SOURCE)
        recovery(mac, child)
        press(mac, child, "Revoke share")
        session.wait(lambda: session.focused(mac, "Cancel", "AXButton"),
                     "safe initial revoke focus", child)
        capture(mac, root, "revoke-confirm", dimensions)
        confirm_revoke(mac, child)
        visible(mac, child, "Revoked")
        close_if_open(mac, child)
        session.open_saved(mac, child, RECIPIENT)
        recovery(mac, child)
        visible(mac, child, "No recovery notes visible")
        assert quiet() and not session.enabled_button(mac, "Read shared note")
        session.dock_quit(Mac, binary, child)
        assert child.wait(timeout=20) == 0
    except Exception:
        if child.poll() is None:
            diagnostics(mac, root, "reconnected", dimensions)
        raise
    finally:
        session.stop_owned(child)

    assert arrivals.empty(), "An operator note action reached inference"
    return {"dimensions": dimensions, "metadataBeforeExplicitRead": True,
            "genuineOwnerAndExactRecipient": True, "cancelDoesNotDeliver": True,
            "unrelatedSessionExcluded": True, "closeClearsBody": True,
            "coldReconnect": True, "revokeDeniesFreshRead": True,
            "noInferenceDuringOperatorActions": True}


def drive_named(binary, output, dimensions, sandbox, endpoint, set_online, *, cli):
    from test_agent_chat import Mac
    import runtime_hosts

    recipient = "Borrowed recovery note recipient"
    text = "Only this selected borrowed conversation can read the fixture note."
    host = "Recovery fixture host"
    root, environment, *_ = session.setup_run(
        output, "http://127.0.0.1:1", dimensions, "borrowed-notes", cli=cli)
    credential = root / "recovery-runtime.token"
    runtime_hosts.replace_credential(credential, "read")
    child = session.launch(binary, root, environment, "borrowed", dimensions, sandbox)
    try:
        mac = Mac(child.pid, child)
        contains = lambda label: session.transcript_contains(mac, label)
        session.wait(lambda: contains("No runtime connected"),
                     "the initial unconnected workbench", child)
        if dimensions[0] > 660:
            session.wait(lambda: session.enabled_button(mac, "Runtime hosts"),
                         "the initial docked Workbench sidebar", child)
        runtime_hosts.activate(mac, child)
        runtime_hosts.pair_form(mac, child, credential, endpoint, name=host)
        library.press(mac, child, "Review pairing")
        session.wait(lambda: session.focused(mac, "Cancel", "AXButton"),
                     "the explicit credential review", child)
        library.press(mac, child, "Confirm pairing")
        session.wait(lambda: contains(f"{host} paired")
                     and not session.find(mac, "Profile name", "AXTextField"),
                     "the saved runtime approval", child)
        library.in_sidebar(mac, child, "Sessions")
        session.wait(lambda: session.find(mac, "Runtime host", "AXPopUpButton"),
                     "the unconnected Library host chooser", child)
        library.choose(mac, child, "Runtime host", host)
        library.press(mac, child, recipient)
        session.wait(lambda: contains(recipient) and contains(host)
                     and session.enabled_button(mac, "Session inspector"),
                     "the verified borrowed recipient is mounted", child)
        recovery(mac, child)
        visible(mac, child, "Shared with this session")
        assert not contains(text)
        assert not session.enabled_button(mac, "Share a note")
        assert not session.enabled_button(mac, "Revoke share")
        press(mac, child, "Read shared note")
        visible(mac, child, text)
        capture(mac, root, "borrowed-received", dimensions)
        set_online(False)
        session.wait(lambda: contains("Disconnected") and not contains(text)
                     and not contains("Shared with this session"),
                     "physical link loss clears the note and its metadata", child, timeout=30)
        close_if_open(mac, child)
        set_online(True)
        library.press(mac, child, "Reconnect")
        session.wait(lambda: contains(recipient) and not contains("Disconnected")
                     and session.enabled_button(mac, "Session inspector"),
                     "the same named approval is verified again", child, timeout=30)
        recovery(mac, child)
        visible(mac, child, "Shared with this session")
        assert not contains(text), "Reconnect must not reopen private note contents"
        press(mac, child, "Read shared note")
        visible(mac, child, text)
        capture(mac, root, "borrowed-reconnected-read", dimensions)
        close_if_open(mac, child)
        session.wait(lambda: not contains(text), "borrowed disclosure closed", child)
        session.dock_quit(Mac, binary, child)
        assert child.wait(timeout=20) == 0
    except Exception:
        if child.poll() is None:
            diagnostics(mac, root, "borrowed", dimensions)
        raise
    finally:
        set_online(True)
        session.stop_owned(child)
    return {"dimensions": dimensions, "borrowedReader": True,
            "linkLossClearsPrivateContent": True,
            "explicitReadAfterExactReconnect": True,
            "borrowedMutationUnavailable": True}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runtime-fixture", type=Path)
    parser.add_argument("--named-only", action="store_true")
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--size", action="append")
    args = parser.parse_args()
    if args.named_only and not args.runtime_fixture:
        parser.error("--named-only needs --runtime-fixture")
    check_host()
    package = args.package.resolve(strict=True)
    scripts = args.gpuio_scripts.resolve(strict=True)
    prefix = args.gpuio_prefix.resolve(strict=True)
    sys.path.insert(0, str(scripts))
    from test_agent_chat import Mac
    Mac.require_accessibility()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    extracted = output / "extracted"
    extracted.mkdir(mode=0o700)
    manifest = extract(package, extracted)
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile([REPO, package, scripts.parent, prefix])]
    cases = []
    if args.runtime_fixture:
        from loopback_link import interruptible_link
        import runtime_hosts
    for size in args.size or ["1280x800", "390x760"]:
        dimensions = tuple(map(int, size.split("x")))
        if not args.named_only:
            with serving() as (endpoint, arrivals):
                cases.append(drive_local(extracted / BINARY, output, endpoint, arrivals, dimensions,
                                         sandbox, cli=args.embedded_cli))
            print(f"PASS Embedded recovery notes {size}", flush=True)
        if args.runtime_fixture:
            daemon_dir = output / f"named-{dimensions[0]}x{dimensions[1]}"
            with (runtime_hosts.daemon(args.runtime_fixture.resolve(strict=True), daemon_dir,
                                       mode="--serve-recovery-notes") as (endpoint, _, _),
                  interruptible_link(endpoint) as (relay, set_online)):
                cases.append(drive_named(extracted / BINARY, output, dimensions, sandbox,
                                         relay, set_online, cli=args.embedded_cli))
                print(f"PASS borrowed recovery notes {size}", flush=True)
    write_json(output / "recovery-notes.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
