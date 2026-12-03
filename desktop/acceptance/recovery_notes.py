#!/usr/bin/env python3
"""Exercise private recovery notes in a packaged conversation with isolated hosts."""

import argparse
from contextlib import redirect_stdout
from pathlib import Path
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
        for name in (RECIPIENT, OTHER, SOURCE):
            close_if_open(mac, child)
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
        continued = session.await_request(arrivals, child)
        continued.perform(lambda stream: (stream.message(WRITTEN, finalize=True), stream.complete()))
        session.wait(lambda: contains(WRITTEN), "the completed real provider turn", child)

        recovery(mac, child)
        visible(mac, child, NOTE_PATH)
        assert quiet()
        press(mac, child, "Read note")
        visible(mac, child, NOTE_TEXT)
        capture(mac, root, "owned-read", dimensions)
        press(mac, child, "Close note")
        assert quiet()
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
        library.press(mac, child, "Revoke share")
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


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--size", action="append")
    args = parser.parse_args()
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
    for size in args.size or ["1280x800", "390x760"]:
        dimensions = tuple(map(int, size.split("x")))
        with serving() as (endpoint, arrivals):
            results = drive_local(extracted / BINARY, output, endpoint, arrivals, dimensions,
                                  sandbox, cli=args.embedded_cli)
            cases.append(results)
    write_json(output / "recovery-notes.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
