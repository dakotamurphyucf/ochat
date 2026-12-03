#!/usr/bin/env python3
"""Opt-in native Provider access through real isolated Embedded and HTTP hosts."""

import argparse
from pathlib import Path
import subprocess
import time

from runtime_hosts import invoke_from_focus
from session import choose, enabled_button, focused, set_field, stop_owned, transcript_contains
from smoke import KEY_ESCAPE, TITLE, find, wait, window_dimensions
from qualification import check_host, digest, write_json


def run_case(binary, resources, output, width, height):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    output.mkdir(mode=0o700)
    root = output / "fixture"
    root.mkdir(mode=0o700)
    tmp = output / "tmp"
    tmp.mkdir(mode=0o700)
    env = {"HOME": str(root), "TMPDIR": str(tmp), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}
    with (output / "native.log").open("xb") as log:
        child = subprocess.Popen(
            [binary, root, resources, str(width), str(height)],
            cwd=root,
            env=env,
            start_new_session=True,
            stdout=log,
            stderr=subprocess.STDOUT,
        )
        try:
            mac = Mac(child.pid, child)

            def text(value, *, timeout=12):
                wait(lambda: transcript_contains(mac, value), repr(value), child, timeout=timeout)

            def ready(label):
                wait(lambda: enabled_button(mac, label), f"enabled {label}", child)

            def press(label):
                ready(label)
                mac.press(TITLE, label)

            def capture(name):
                screenshot(mac, output / f"{name}.png", title=TITLE)

            def picker(label, option):
                node = mac.wait_find(TITLE, label, "AXPopUpButton")
                try:
                    mac.set(node, "AXFocused", mac.true)
                    wait(lambda: focused(mac, label, "AXPopUpButton"), f"focus {label}", child)
                    panel_key(mac, 49)
                    panel_key(mac, 115 if option == "first" else 119)
                    panel_key(mac, 36)
                finally:
                    mac.release(node)

            def pair(name, fixture_credential):
                invoke_from_focus(mac, child, "Pair runtime")
                set_field(mac, "Profile name", "AXTextField", name)
                set_field(mac, "Daemon endpoint", "AXTextField", (root / "named-endpoint").read_text())
                choose(mac, child, root / fixture_credential, label="Choose file…", accept="Choose file")
                press("Review pairing")
                wait(lambda: focused(mac, "Cancel", "AXButton"), "safe review focus", child)
                press("Confirm pairing")
                text(f"{name} paired")

            def begin():
                press("Sign in on host")
                wait(
                    lambda: find(mac, "Authorization method", "AXPopUpButton"),
                    "native authorization popup",
                    child,
                )
                press("Begin sign-in")
                text("Waiting for authorization")

            ready("Manage provider")
            mac.set(mac.app, "AXFrontmost", mac.true)
            observed = window_dimensions(mac)
            assert all(abs(a - b) <= 2 for a, b in zip(observed, (width, height))), observed
            text("Provider credentials stay on This Mac.")
            panel = lambda: find(mac, "Provider profile", "AXPopUpButton")
            invoke_from_focus(mac, child, "Manage provider")
            wait(panel, "local provider sheet", child)
            press("Sign in on host")
            text("The runtime on This Mac starts authorization")
            capture("browser-method")
            press("Begin sign-in")
            text("Browser sign-in is pending on This Mac")
            capture("browser-pending")
            assert not (root / "browser-invoked").exists()
            press("Open sign-in page")
            wait((root / "browser-invoked").exists, "single explicit browser handoff", child)
            press("Cancel sign-in")
            text("Sign-in cancelled")
            press("Done")
            wait(lambda: focused(mac, "Manage provider", "AXButton"), "restored Manage provider focus", child)
            assert (root / "starts-local").read_text() == "1"
            assert not (root / "exchanges-local").exists()

            pair("Build host", "owner.bearer")
            text("Provider credentials stay on Build host.")
            capture("named-provider-card")
            press("Manage provider")
            text("Current host default")
            capture("provider-access")
            begin()
            text("TEST-ONLY")
            capture("device-pending")
            panel_key(mac, KEY_ESCAPE)
            text("Sign-in cancelled")
            assert not transcript_contains(mac, "TEST-ONLY")
            assert not (root / "exchanges-named").exists()

            begin()
            text("TEST-ONLY")
            (root / "complete-device").touch()
            text("Signed in on this runtime.")
            assert not transcript_contains(mac, "TEST-ONLY")
            assert (root / "exchanges-named").read_text() == "1"
            # Both configured templates must remain independent. Select the other
            # profile draft, configure it, and explicitly move the host default.
            picker("Provider profile", "first")
            text("Available to select for this host")
            begin()
            text("TEST-ONLY")
            text("Signed in on this runtime.")
            press("Set as default")
            text("The host default changed for future requests.")
            text("Current host default")

            press("Sign out…")
            text("Sign out on host?")
            wait(lambda: focused(mac, "Cancel", "AXButton"), "safe sign-out focus", child)
            capture("sign-out")
            panel_key(mac, KEY_ESCAPE)
            ready("Sign out…")
            press("Sign out…")
            press("Sign out on host")
            text("Signed out on this runtime.")
            text("Disabled")
            assert (root / "exchanges-named").read_text() == "2"

            (root / "complete-device").unlink()
            begin()
            text("TEST-ONLY")
            text("expired", timeout=25)
            assert not transcript_contains(mac, "TEST-ONLY")
            press("Done")
            pair("Observer", "viewer.bearer")
            press("Manage provider")
            text("This account can view status. Changes require provider management.")
            assert not enabled_button(mac, "Sign out…")
            assert not enabled_button(mac, "Sign in on host")
            assert not enabled_button(mac, "Set as default")
            capture("read-only")
            press("Done")
            mac.close(TITLE)
            assert child.wait(timeout=15) == 0
        finally:
            if child.poll() is None:
                try:
                    screenshot(mac, output / "unfinished.png", title=TITLE)
                except Exception:
                    pass
            stop_owned(child)
    assert not any(
        secret in (output / "native.log").read_text(errors="replace")
        for secret in ("TEST-ONLY", "synthetic-device", "synthetic-provider-owner", "code_challenge")
    ), "private challenge or bearer leaked to normal log"
    return list(observed)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary", type=Path)
    parser.add_argument("resources", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--size", action="append", metavar="WIDTHxHEIGHT")
    args = parser.parse_args()
    check_host()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    binary = args.binary.resolve(strict=True)
    resources = args.resources.resolve(strict=True)
    results = {}
    for size in args.size or ("1280x800", "390x780"):
        width, height = map(int, size.split("x"))
        started = time.monotonic()
        observed = run_case(binary, resources, output / size, width, height)
        results[size] = {"observed": observed, "seconds": round(time.monotonic() - started, 2)}
    write_json(output / "receipt.json", {"binary_sha256": digest(binary), "sizes": results})


if __name__ == "__main__":
    main()
