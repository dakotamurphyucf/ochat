#!/usr/bin/env python3
"""Exercise native Runtime hosts against an isolated loopback daemon and Embedded."""

import argparse
from contextlib import contextmanager
import ctypes as C
from pathlib import Path
import select
import subprocess
import sys

from session import (
    HELD_MESSAGE, choose, dock_quit, enabled_button, field_equals, focused, launch,
    send_message, set_field, stop_owned, transcript_contains,
)
from session_provider import serving
from smoke import KEY_ESCAPE, TITLE, deny_profile, find, wait, window_dimensions
from qualification import BINARY, REPO, check_host, extract, run, write_json


CREDENTIALS = {
    "view": "fixture-daemon-viewer",
    "read": "fixture-daemon-reader",
    "write": "fixture-daemon-writer",
    "different": "fixture-daemon-other",
}


@contextmanager
def daemon(fixture, directory, *, mode="--serve", resume=False, arguments=()):
    directory.mkdir(mode=0o700, exist_ok=resume)
    with (directory / "daemon.log").open("ab" if resume else "wb") as log:
        child = subprocess.Popen(
            [fixture, mode, directory, *arguments],
            cwd=directory, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=log, start_new_session=True,
            env={"HOME": str(directory), "TMPDIR": str(directory), "PATH": "/usr/bin:/bin"},
        )
        try:
            if not select.select([child.stdout], [], [], 8)[0]:
                raise RuntimeError("Timed out starting the owned loopback daemon")
            registration = child.stdout.readline().decode().split()
            if len(registration) != 2 or not registration[0].startswith("http://127.0.0.1:"):
                raise RuntimeError("Fixture did not publish a literal loopback endpoint and identity")
            endpoint, server_id = registration
            def control(command="stop"):
                if child.poll() is None:
                    child.stdin.write(command.encode("ascii") + b"\n")
                    child.stdin.flush()
                if command == "stop" and child.wait(timeout=15):
                    raise RuntimeError("Loopback daemon did not close cleanly")

            yield endpoint, server_id, control
            control()
        finally:
            stop_owned(child)
            child.stdin.close()
            child.stdout.close()


def activate(mac, child):
    if not enabled_button(mac, "Runtime hosts"):
        mac.press(TITLE, "Toggle sidebar")
        wait(lambda: enabled_button(mac, "Runtime hosts"), "compact Runtime hosts navigation", child)
    mac.press(TITLE, "Runtime hosts")
    wait(lambda: enabled_button(mac, "Pair runtime"), "Runtime hosts pair action", child)


def replace_credential(path, variant):
    new_file = path.with_suffix(".next")
    new_file.write_text(CREDENTIALS[variant])
    new_file.chmod(0o600)
    new_file.replace(path)


def invoke_from_focus(mac, child, label):
    from test_gallery_desktop_macos import panel_key

    button = mac.wait_find(TITLE, label, "AXButton")
    try:
        mac.set(button, "AXFocused", mac.true)
        wait(lambda: focused(mac, label, "AXButton"), f"focus on {label}", child)
        panel_key(mac, 49)  # Space invokes the focused native button.
    finally:
        mac.release(button)


def pair_form(mac, child, credential, endpoint, *, name="This Mac"):
    invoke_from_focus(mac, child, "Pair runtime")
    wait(lambda: focused(mac, "Profile name", "AXTextField"), "native initial profile field focus", child)
    if not field_equals(mac, "Profile name", "AXTextField", ""):
        raise RuntimeError("A new Pair dialog retained a dismissed profile name")
    if not field_equals(mac, "Daemon endpoint", "AXTextField", ""):
        raise RuntimeError("A new Pair dialog retained a dismissed endpoint")
    set_field(mac, "Profile name", "AXTextField", name)
    set_field(mac, "Daemon endpoint", "AXTextField", endpoint)
    wait(lambda: field_equals(mac, "Profile name", "AXTextField", name)
         and field_equals(mac, "Daemon endpoint", "AXTextField", endpoint),
         "the exact edited pairing fields", child)
    choose(mac, child, credential, label="Choose file…", accept="Choose file")


def resize_host_width(mac, child, width, height, *, stacked):
    from test_gallery import element_rect

    window = mac.window(TITLE)
    create = mac.ax.AXValueCreate
    create.restype, create.argtypes = C.c_void_p, [C.c_int, C.c_void_p]
    size = create(2, (C.c_double * 2)(width, height))
    try:
        mac.set(window, "AXSize", size)
    finally:
        mac.release(size)
        mac.release(window)

    def layout_changed():
        bounds = window_dimensions(mac)
        if not bounds or abs(bounds[0] - width) > 1:
            return False
        local = mac.find(TITLE, "This Mac", "AXButton")
        remote = mac.find(TITLE, "Build host", "AXButton")
        try:
            if not local or not remote:
                return False
            local_x = element_rect(mac, local)[0]
            remote_x = element_rect(mac, remote)[0]
            return (remote_x > local_x + 20) == stacked
        finally:
            if local:
                mac.release(local)
            if remote:
                mac.release(remote)

    wait(layout_changed, f"host selector reflow at {width} points", child)
    wait(lambda: focused(mac, "Pair runtime", "AXButton"),
         "resizing does not replay completed pairing focus", child)


def open_local_session(mac, child, workspace, definition):
    mac.press(TITLE, "New session")
    wait(lambda: focused(mac, "Session name", "AXTextField"), "initial session form", child)
    set_field(mac, "Session name", "AXTextField", "Local work stays on This Mac")
    choose(mac, child, workspace, label="Choose workspace…", accept="Choose workspace")
    choose(mac, child, definition, label="Choose agent definition…", accept="Choose definition")
    wait(lambda: enabled_button(mac, "Create session"), "enabled local create", child)
    mac.press(TITLE, "Create session")
    wait(lambda: find(mac, "Message", "AXTextArea"), "verified local conversation", child, timeout=30)


def drive(binary, run_dir, size, sandbox, daemon_endpoint, server_id, stop_daemon,
          provider_endpoint, arrivals):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    home = run_dir / "home"
    tmp = run_dir / "tmp"
    workspace = run_dir / "Workspace"
    for directory in (home, tmp, workspace):
        directory.mkdir(mode=0o700)
    definition = workspace / "runtime.chatmd"
    definition.write_text("<developer>Use only the isolated native fixture.</developer>")
    credential = run_dir / "daemon.token"
    replace_credential(credential, "view")
    environment = {
        "HOME": str(home), "TMPDIR": str(tmp), "LC_ALL": "C",
        "PATH": "/usr/bin:/bin:/usr/sbin:/sbin",
        "API_URL": provider_endpoint, "OPENAI_API_KEY": "runtime-hosts-synthetic-provider-secret",
    }
    cli = REPO / "_build/default/bin/main.exe"
    for operation in ("setup", "configure-environment"):
        run(cli, "provider", operation, "-key", f"runtime-hosts-{operation}",
            cwd=run_dir, env=environment, timeout=30)
    child = launch(binary, run_dir, environment, "hosts", size, sandbox)
    def capture(name):
        screenshot(mac, run_dir / (name + ".png"), title=TITLE)
    try:
        mac = Mac(child.pid, child)
        wait(lambda: enabled_button(mac, "New session"), "initial Sessions", child)
        mac.set(mac.app, "AXFrontmost", mac.true)
        open_local_session(mac, child, workspace, definition)
        held = send_message(mac, child, arrivals, HELD_MESSAGE)
        wait(lambda: enabled_button(mac, "Cancel operation"), "exact active local operation", child)
        activate(mac, child)
        capture("this-mac")

        invoke_from_focus(mac, child, "Pair runtime")
        wait(lambda: focused(mac, "Profile name", "AXTextField"), "profile form input focus", child)
        set_field(mac, "Profile name", "AXTextField", "Dismissed draft")
        set_field(mac, "Daemon endpoint", "AXTextField", "https://dismissed.invalid")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: focused(mac, "Pair runtime", "AXButton"), "Escape restores the pairing invoker", child)
        pair_form(mac, child, credential, daemon_endpoint)
        wait(lambda: transcript_contains(mac, credential.name), "selected daemon credential reference", child)
        capture("pair-entry")
        mac.press(TITLE, "Review pairing")
        wait(lambda: transcript_contains(mac, "Enter a different runtime profile name"),
             "reserved runtime profile name validation", child)
        set_field(mac, "Profile name", "AXTextField", "Build host preview")
        set_field(mac, "Daemon endpoint", "AXTextField", daemon_endpoint.replace("127.0.0.1", "localhost"))
        mac.press(TITLE, "Review pairing")
        wait(lambda: transcript_contains(mac, "literal loopback address"),
             "plain HTTP rejected for a hostname", child)
        set_field(mac, "Daemon endpoint", "AXTextField", daemon_endpoint)
        panel_key(mac, 36)
        wait(lambda: find(mac, "Pair Build host preview"), "first exact pair review", child)
        wait(lambda: focused(mac, "Cancel", "AXButton"), "safe focus in the verified pairing review", child)
        panel_key(mac, 48)
        wait(lambda: focused(mac, "Edit connection", "AXButton"), "Edit is reachable from Cancel", child)
        panel_key(mac, 49)
        wait(lambda: focused(mac, "Profile name", "AXTextField"), "editable profile focus restored", child)
        if not (field_equals(mac, "Profile name", "AXTextField", "Build host preview")
                and field_equals(mac, "Daemon endpoint", "AXTextField", daemon_endpoint)):
            raise RuntimeError("Edit connection did not restore the initiating dialog's draft")
        set_field(mac, "Profile name", "AXTextField", "Build host")
        set_field(mac, "Daemon endpoint", "AXTextField", daemon_endpoint.replace("127.0.0.1", "localhost"))
        mac.press(TITLE, "Review pairing")
        wait(lambda: transcript_contains(mac, "literal loopback address"), "edited endpoint independently validated", child)
        set_field(mac, "Daemon endpoint", "AXTextField", daemon_endpoint)
        panel_key(mac, 36)
        wait(lambda: find(mac, "Pair Build host"), "updated exact pair review", child)
        wait(lambda: focused(mac, "Cancel", "AXButton"), "safe Cancel in updated review", child)
        wait(lambda: all(transcript_contains(mac, fact) for fact in
                         (daemon_endpoint, server_id, "pri_named_fixture", "synthetic.bearer")),
             "review displays actual endpoint, host identity, principal and authentication kind", child)
        capture("pair-review")
        mac.press(TITLE, "Confirm pairing")
        wait(lambda: transcript_contains(mac, "Build host paired"), "pair saved from fresh authority", child)
        wait(lambda: focused(mac, "Build host", "AXButton"), "focus on the newly paired runtime", child)
        wait(lambda: transcript_contains(mac, "has provider view permission"),
             "provider-only grant distinguished from session authority", child)
        if enabled_button(mac, "Browse sessions"):
            raise RuntimeError("Provider-only access exposed a session catalog action")
        capture("remote-provider-only")
        if size[0] == 1280:
            pair = mac.wait_find(TITLE, "Pair runtime", "AXButton")
            try:
                mac.set(pair, "AXFocused", mac.true)
                wait(lambda: focused(mac, "Pair runtime", "AXButton"), "focus moved off the paired row", child)
            finally:
                mac.release(pair)
            resize_host_width(mac, child, 390, size[1], stacked=True)
            capture("resized-retained-focus")
            resize_host_width(mac, child, *size, stacked=False)

        replace_credential(credential, "write")
        mac.press(TITLE, "Reconnect")
        wait(lambda: transcript_contains(mac, "Read and write"), "same verified named runtime", child)
        capture("remote")
        replace_credential(credential, "read")
        mac.press(TITLE, "Reconnect")
        wait(lambda: transcript_contains(mac, "Read-only access"), "verified read-only grant", child)
        capture("remote-read-only")
        invoke_from_focus(mac, child, "Browse sessions")
        wait(lambda: find(mac, "Build host", "AXHeading") and find(mac, "Runtime catalog")
             and find(mac, "No matching sessions."),
             "read-only Build host catalog returned its own empty page", child)
        if enabled_button(mac, "Local work stays on This Mac"):
            raise RuntimeError("Named catalog exposed the previous embedded session")
        capture("browsed-named-catalog")
        activate(mac, child)
        mac.press(TITLE, "This Mac")
        wait(lambda: enabled_button(mac, "Browse sessions"), "embedded host selected", child)
        invoke_from_focus(mac, child, "Browse sessions")
        wait(lambda: find(mac, "This Mac", "AXHeading") and find(mac, "Runtime catalog")
             and enabled_button(mac, "Local work stays on This Mac"),
             "local Browse replaces the still-paired named catalog", child)
        capture("browsed-local-catalog")
        activate(mac, child)
        mac.press(TITLE, "Build host")
        wait(lambda: enabled_button(mac, "Reconnect"), "saved named profile", child)
        replace_credential(credential, "different")
        mac.press(TITLE, "Reconnect")
        wait(lambda: enabled_button(mac, "Review connection"), "changed account fence", child)
        if enabled_button(mac, "Browse sessions"):
            raise RuntimeError("Changed account retained the previous catalog action")
        invoke_from_focus(mac, child, "Review connection")
        wait(lambda: focused(mac, "Close", "AXButton"), "safe identity review focus", child)
        wait(lambda: transcript_contains(mac, "pri_different_fixture"), "actual received account", child)
        capture("identity-review")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: focused(mac, "Review connection", "AXButton"), "identity review focus restoration", child)

        mac.press(TITLE, "This Mac")
        wait(lambda: enabled_button(mac, "Browse sessions"), "local host selection", child)
        mac.press(TITLE, "Build host")
        wait(lambda: enabled_button(mac, "Reconnect"), "saved profile without reusable authority", child)
        replace_credential(credential, "read")
        stop_daemon()
        mac.press(TITLE, "Reconnect")
        wait(lambda: transcript_contains(mac, "Could not verify the runtime"), "named daemon is offline", child)
        if enabled_button(mac, "Browse sessions"):
            raise RuntimeError("Disconnected host exposed an online Browse action")
        capture("remote-offline")

        invoke_from_focus(mac, child, "Forget profile")
        wait(lambda: focused(mac, "Cancel", "AXButton"), "safe destructive focus", child)
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: enabled_button(mac, "Reconnect"), "cancelled removal preserves pair", child)
        wait(lambda: focused(mac, "Forget profile", "AXButton"), "cancelled removal restores invoker", child)
        invoke_from_focus(mac, child, "Forget profile")
        wait(lambda: focused(mac, "Cancel", "AXButton"), "reopened removal sheet", child)
        # Native Tab moves within the modal; Return invokes its destructive action.
        panel_key(mac, 48)
        panel_key(mac, 36)
        wait(lambda: not enabled_button(mac, "Build host"), "confirmed forget removes only the profile", child)
        wait(lambda: focused(mac, "Pair runtime", "AXButton"), "successful removal focuses pairing", child)

        mac.press(TITLE, "Browse sessions")
        wait(lambda: find(mac, "This Mac", "AXHeading") and find(mac, "Runtime catalog")
             and enabled_button(mac, "Local work stays on This Mac"), "authorized local Browse", child)
        mac.press(TITLE, "Local work stays on This Mac")
        wait(lambda: enabled_button(mac, "Cancel operation"), "same active local operation after remote inspection", child)
        held.perform(lambda stream: stream.message("Local work remained active.", finalize=True))
        held.perform(lambda stream: stream.complete())
        held.perform(None)
        wait(lambda: transcript_contains(mac, "Local work remained active."),
             "embedded operation completes after remote profile inspection", child)
        wait(lambda: find(mac, "Turn completed"), "terminal local operation", child)
        dock_quit(Mac, binary, child)
        if child.wait(timeout=20) != 0:
            raise RuntimeError("Embedded host did not close cleanly")
    except Exception:
        if child.poll() is None:
            try:
                capture("failed-drive")
            except Exception:
                pass
        raise
    finally:
        stop_owned(child)
    receipt = {"size": list(size), "localWorkPreserved": True, "nativePairing": True,
               "verifiedNamedAndLocalBrowse": True, "restrictedGrant": True, "identityReview": True, "offline": True, "confirmedForget": True,
               "settledFocus": True, "cancelledFocusRestored": True}
    if size[0] == 1280:
        receipt["resizeRetainedFocus"] = True
    return receipt


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--size", action="append", help="Logical width x height for local review")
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
        raise ValueError("Extract the exact artifact outside development roots")
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(roots)]
    dimensions = [(1280, 800), (390, 800)]
    if args.size:
        dimensions = [tuple(map(int, raw.split("x"))) for raw in args.size]
    cases = []
    for size in dimensions:
        run_dir = output / f"hosts-{size[0]}x{size[1]}"
        run_dir.mkdir(mode=0o700)
        with (daemon(args.runtime_fixture.resolve(strict=True), run_dir / "loopback-daemon") as
              (peer, server_id, stop_daemon), serving() as (provider, arrivals)):
            cases.append(drive(binary, run_dir, size, sandbox, peer, server_id, stop_daemon,
                               provider, arrivals))
    write_json(output / "runtime-hosts.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
