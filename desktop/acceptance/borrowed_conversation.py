#!/usr/bin/env python3
"""Qualify borrowed Conversation with an isolated Embedded app and loopback daemon."""

import argparse
import json
from pathlib import Path
import sys

import runtime_hosts
from qualification import BINARY, REPO, check_host, extract, run, write_json
import session
from session_provider import serving
from smoke import TITLE, deny_profile, window_dimensions


HOST = "Build host"
LOCAL = "Local editor review"
REMOTE = "Review the daemon workspace"
LOCAL_DRAFT = "Keep this draft on This Mac."
REMOTE_DRAFT = "Keep this draft with the original Build host approval."
TOKEN_WRITER = "fixture-daemon-conversation"
TOKEN_READER = runtime_hosts.CREDENTIALS["read"]


def write_credential(file, value):
    next_file = file.with_suffix(".next")
    next_file.write_text(value)
    next_file.chmod(0o600)
    next_file.replace(file)


def drive(binary, fixture, output, size, sandbox, daemon_endpoint, daemon_dir,
          provider_endpoint, arrivals):
    from library import choose, choose_session, in_sidebar, press
    from test_agent_chat import Mac
    from test_canvas import screenshot

    wait = session.wait
    contains = session.transcript_contains
    enabled = session.enabled_button
    run_dir, env, workspace, definition, _, _ = session.setup_run(
        output, provider_endpoint, size, "borrowed"
    )
    credential = run_dir / "borrowed-daemon.token"
    write_credential(credential, TOKEN_WRITER)
    child = session.launch(binary, run_dir, env, "borrowed", size, sandbox)
    dimensions = {}

    def capture(name):
        bounds = window_dimensions(mac)
        if bounds:
            dimensions[name] = list(bounds)
        screenshot(mac, run_dir / f"{name}.png", title=TITLE)

    def host(name):
        in_sidebar(mac, child, "Sessions")
        wait(lambda: session.find(mac, "Runtime host", "AXPopUpButton"),
             "the current Library host chooser", child)
        choose(mac, child, "Runtime host", name)
        wait(lambda: session.find(mac, "Search this runtime", "AXTextField"),
             f"authorized Library on {name}", child)

    def verify_named_identity():
        if size[0] <= 440:
            press(mac, child, "Session inspector")
            wait(lambda: contains(mac, HOST), "the native Details runtime host", child)
            capture("named-runtime-details")
            press(mac, child, "Close inspector")
        else:
            wait(lambda: contains(mac, HOST), "the native Conversation runtime host", child)

    def open_named_session(*, readonly=False):
        host(HOST)
        press(mac, child, REMOTE)
        wait(lambda: contains(mac, REMOTE), "the exact named conversation", child)
        if readonly:
            wait(lambda: not session.find(mac, "Message", "AXTextArea")
                 and not enabled(mac, "Send"), "read-only composition", child)
        else:
            wait(lambda: session.find(mac, "Message", "AXTextArea"),
                 "the verified named composer", child)

    def send_remote(index, text):
        session.set_field(mac, "Message", "AXTextArea", text)
        press(mac, child, "Send")
        admission = daemon_dir / f"provider-request-{index}"
        wait(admission.is_file, f"the exact remote provider call {index}", child, timeout=25)
        items = json.loads(admission.read_text())
        user = [item["content"] for item in items if item.get("role") == "user"][-1]
        received = user if isinstance(user, str) else "".join(
            part.get("text", "") for part in user
        )
        if received != text:
            raise RuntimeError("The borrowed runtime received different composer bytes")

    def release_remote(index):
        (daemon_dir / f"release-{index}").touch()

    try:
        mac = Mac(child.pid, child)
        session.connect_local(mac, child, workspace, definition, expected="New session")
        choose_session(mac, child, LOCAL)
        local_output = session.send_message(mac, child, arrivals, "Hold this local operation.")
        local_output.perform(lambda stream: stream.message("Local turn is still running.", finalize=False))
        wait(lambda: contains(mac, "Local turn is still running."), "streaming Embedded work", child)
        session.set_field(mac, "Message", "AXTextArea", LOCAL_DRAFT)

        runtime_hosts.activate(mac, child)
        runtime_hosts.pair_form(mac, child, credential, daemon_endpoint)
        session.set_field(mac, "Profile name", "AXTextField", HOST)
        press(mac, child, "Review pairing")
        wait(lambda: session.focused(mac, "Cancel", "AXButton"), "verified Pair review", child)
        press(mac, child, "Confirm pairing")
        wait(lambda: contains(mac, f"{HOST} paired"), "paired authority", child)
        host(HOST)
        press(mac, child, "New session")
        session.set_field(mac, "Session name", "AXTextField", REMOTE)
        choose(mac, child, "Workspace", "restart.workspace")
        choose(mac, child, "Agent definition", "restart.prompt")
        assert contains(mac, HOST)
        capture("named-new-session")
        press(mac, child, "Create session")
        wait(lambda: contains(mac, REMOTE)
             and session.find(mac, "Message", "AXTextArea"), "verified borrowed create", child)
        verify_named_identity()
        assert not (daemon_dir / "provider-request-1").exists()
        send_remote(1, "Send exactly this borrowed message.")
        release_remote(1)
        wait(lambda: contains(mac, "Borrowed host completed operation 1."),
             "authoritative borrowed transcript", child)
        session.set_field(mac, "Message", "AXTextArea", REMOTE_DRAFT)
        capture("named-conversation")

        host("This Mac")
        press(mac, child, LOCAL)
        wait(lambda: session.field_equals(mac, "Message", "AXTextArea", LOCAL_DRAFT)
             and contains(mac, "Local turn is still running."), "local text and working operation", child)
        capture("local-conversation")
        session.set_field(mac, "Message", "AXTextArea", "")
        local_output.perform(lambda stream: stream.message("Local turn finished independently."))
        wait(lambda: contains(mac, "Local turn finished independently."), "exact local result", child)

        open_named_session()
        wait(lambda: session.field_equals(mac, "Message", "AXTextArea", REMOTE_DRAFT),
             "the original named approval retains its draft", child)
        send_remote(2, "Keep this remote operation running when OChat closes.")
        session.set_field(mac, "Message", "AXTextArea", REMOTE_DRAFT)

        # Another process uses the normal durable store, while this app and its
        # previously admitted HTTP connection remain open and receive no events.
        replacement = run(fixture, "--repair-approval", env["HOME"], HOST,
                          cwd=run_dir, env=env, timeout=10, capture=True)
        assert "approved replacement verified de novo" in replacement
        wait(lambda: contains(mac, "This saved approval changed")
             and not session.find(mac, "Message", "AXTextArea")
             and not contains(mac, "Borrowed host completed operation 1."),
             "quiet old view fenced before republishing new data", child, timeout=5)
        capture("revoked-conversation")

        write_credential(credential, TOKEN_READER)
        open_named_session(readonly=True)
        wait(lambda: contains(mac, "Borrowed host completed operation 1."),
             "the new reader verifies the retained transcript independently", child)
        assert not contains(mac, REMOTE_DRAFT)
        capture("read-only-conversation")

        session.dock_quit(Mac, binary, child)
        wait(lambda: contains(mac, "Quit with unsent drafts?"),
             "Quit custody is the previous private draft alone", child)
        press(mac, child, "Quit")
        assert child.wait(timeout=20) == 0
        release_remote(2)

        child = session.launch(binary, run_dir, env, "reopen", size, sandbox)
        mac = Mac(child.pid, child)
        open_named_session(readonly=True)
        wait(lambda: contains(mac, "Borrowed host completed operation 2."),
             "the independently owned remote turn completed after app Quit", child, timeout=25)
        capture("retained-after-quit")
        session.dock_quit(Mac, binary, child)
        assert child.wait(timeout=20) == 0
    except Exception as error:
        if child.poll() is None:
            try:
                capture("failed-drive")
            except Exception as capture_error:
                error.add_note(f"Could not capture failed drive: {capture_error}")
        raise
    finally:
        session.stop_owned(child)

    return {
        "requestedContentSize": list(size), "windowDimensions": dimensions,
        "guardedBorrowedCreateAndOpen": True, "localTurnAndDraft": True,
        "liveRevocationAndFreshReader": True, "borrowedOperationSurvivedQuit": True,
    }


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
    output.mkdir()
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
        daemon_dir = output / f"daemon-{size[0]}x{size[1]}"
        with (runtime_hosts.daemon(fixture, daemon_dir, mode="--serve-conversation") as
              (endpoint, _server_id, _shutdown), serving() as (provider_endpoint, arrivals)):
            cases.append(drive(binary, fixture, output, size, sandbox, endpoint, daemon_dir,
                               provider_endpoint, arrivals))
    write_json(output / "borrowed-conversation.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
