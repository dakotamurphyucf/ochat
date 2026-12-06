#!/usr/bin/env python3
"""Opt-in native Provider access through real isolated Embedded and HTTP hosts."""

import argparse
from contextlib import contextmanager, nullcontext
from http.client import HTTPConnection, IncompleteRead
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
import socket
import subprocess
from threading import Event, Lock, Thread
import time
from urllib.parse import urlsplit

from runtime_hosts import invoke_from_focus
from session import choose, enabled_button, field_equals, focused, retained, scroll_owned, set_field, stop_owned, transcript_contains
from smoke import KEY_ESCAPE, TITLE, find, wait, window_dimensions
from qualification import check_host, digest, write_json


@contextmanager
def drop_one_logout_reply(daemon_endpoint):
    """Forward to the explicitly owned daemon and discard one committed reply."""
    daemon = urlsplit(daemon_endpoint)
    if daemon.scheme != "http" or daemon.hostname != "127.0.0.1":
        raise ValueError("The synthetic reply fault requires the fixture loopback daemon")
    dropped = Event()
    submitted = []
    upstreams = set()
    lock = Lock()

    class Relay(BaseHTTPRequestHandler):
        def log_message(self, *_):
            pass

        def forward(self):
            upstream = HTTPConnection("127.0.0.1", daemon.port, timeout=30)
            connection = None
            try:
                body = self.rfile.read(int(self.headers.get("Content-Length", "0")))
                headers = {
                    name: value for name, value in self.headers.items()
                    if name.lower() not in ("connection", "transfer-encoding", "host")
                }
                upstream.connect()
                connection = upstream.sock
                with lock:
                    upstreams.add(connection)
                upstream.request(self.command, self.path, body=body or None, headers=headers)
                response = upstream.getresponse()
                stream = "text/event-stream" in response.getheader("Content-Type", "")
                if stream:
                    # An idle event subscription is a live transport, as on the host.
                    connection.settimeout(None)
                result = None if stream else response.read()
                if self.command == "POST" and body:
                    request = json.loads(body)
                    if isinstance(request, dict) and request.get("method") == "provider.logout":
                        submitted.append(True)
                        original = json.loads(result)
                        if not dropped.is_set() and isinstance(original, dict) and "result" in original:
                            self.close_connection = True
                            dropped.set()
                            return
                self.send_response_only(response.status)
                for name, value in response.getheaders():
                    if name.lower() not in ("connection", "transfer-encoding", "content-length"):
                        self.send_header(name, value)
                if not stream:
                    self.send_header("Content-Length", str(len(result)))
                self.end_headers()
                if stream:
                    while (chunk := response.read1(65536)):
                        self.wfile.write(chunk)
                        self.wfile.flush()
                elif result:
                    self.wfile.write(result)
            except (BrokenPipeError, ConnectionResetError, IncompleteRead, TimeoutError):
                pass  # The fixture intentionally closes per-operation and event lanes.
            finally:
                upstream.close()
                with lock:
                    upstreams.discard(connection)

        do_GET = forward
        do_POST = forward
        do_DELETE = forward

    with ThreadingHTTPServer(("127.0.0.1", 0), Relay) as relay:
        worker = Thread(target=relay.serve_forever, daemon=True)
        worker.start()
        try:
            yield f"http://127.0.0.1:{relay.server_port}", dropped
            assert len(submitted) == 1, "the exact logout must not be automatically repeated"
        finally:
            relay.shutdown()
            with lock:
                for connection in upstreams:
                    try:
                        connection.shutdown(socket.SHUT_RDWR)
                    except OSError:
                        pass
            worker.join(timeout=3)


def run_case(binary, resources, output, width, height, *, lose_reply):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery import GalleryMouse, element_rect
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

            def choose_second_profile():
                label = "Provider profile"
                role = "AXPopUpButton"
                node = mac.wait_find(TITLE, label, role)
                try:
                    mac.set(node, "AXFocused", mac.true)
                    wait(lambda: focused(mac, label, role), f"focus {label}", child)
                    mac.key(49)  # Space opens the native chooser.
                    mac.key(119)  # End reaches the fixture's second profile.
                    mac.key(36)
                    wait(lambda: field_equals(mac, label, role, "build-subscription"),
                         "full selected provider profile", child)
                finally:
                    mac.release(node)

            def pair_with_pointer():
                with retained(mac, mac.window(TITLE)) as window:
                    x, y, width, height = element_rect(mac, window)

                def pair_point():
                    with retained(mac, mac.find(TITLE, "Pair runtime", "AXButton")) as button:
                        if button:
                            left, top, size_x, size_y = element_rect(mac, button)
                            if size_x > 0 and size_y > 0 and y + 55 <= top < y + height - size_y:
                                return left + size_x / 2, top + size_y / 2

                point = pair_point()
                if point is None:
                    scroll_owned(mac, (x + 0.70 * width, y + 0.42 * height), round(height))
                    point = wait(pair_point, "the visible Pair runtime control", child)
                mouse = GalleryMouse(mac)
                mouse.check_owner(point)
                for event in (5, 1, 2):
                    mouse.send(event, point)
                wait(lambda: focused(mac, "Profile name", "AXTextField"),
                     "the pointer-opened pair form", child)
                print("Native pointer opened Pair runtime", flush=True)

            def pair_with_keyboard():
                def focus_position():
                    with retained(mac, mac.attr(mac.app, "AXFocusedUIElement")) as node:
                        if node:
                            return (mac.text(node, "AXRole"), mac.text(node, "AXTitle"),
                                    mac.text(node, "AXDescription"), tuple(element_rect(mac, node)))

                wait(lambda: focused(mac, "Manage provider", "AXButton"),
                     "restored Manage provider focus after expiry", child)
                position = focus_position()
                visited = []
                while position not in visited:
                    if focused(mac, "Pair runtime", "AXButton"):
                        print(f"Native keyboard reached Pair runtime via {visited}", flush=True)
                        panel_key(mac, 49)  # Space activates a keyboard-focused button.
                        wait(lambda: focused(mac, "Profile name", "AXTextField"),
                             "the keyboard-opened pair form", child)
                        return True
                    visited.append(position)
                    panel_key(mac, 48, 1 << 17)  # Shift-Tab from the card toward the title.
                    try:
                        position = wait(lambda: (value := focus_position()) != position and value,
                                        "a different native focus stop", child, timeout=1)
                    except RuntimeError:
                        break
                print(f"Native keyboard did not reach Pair runtime via {visited}", flush=True)
                return False

            def pair(name, fixture_credential, endpoint, *, open_form):
                open_form()
                set_field(mac, "Profile name", "AXTextField", name)
                set_field(mac, "Daemon endpoint", "AXTextField", endpoint)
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

            daemon_endpoint = (root / "named-endpoint").read_text()
            relay = drop_one_logout_reply(daemon_endpoint) if lose_reply else nullcontext((daemon_endpoint, None))
            with relay as (endpoint, dropped):
                pair("Build host", "owner.bearer", endpoint,
                     open_form=lambda: invoke_from_focus(mac, child, "Pair runtime"))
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
                choose_second_profile()
                text("Available to select for this host")
                (root / "complete-device").unlink()
                begin()
                text("TEST-ONLY")
                (root / "complete-device").touch()
                text("Signed in on this runtime.")
                press("Set as default")
                text("The host default changed for future requests.")
                text("Current host default")
                press("Done")
                wait(lambda: focused(mac, "Manage provider", "AXButton"),
                     "restored Manage provider after setting a default", child)
                text("Default for this host")
                capture("named-provider-card-configured")
                press("Manage provider")

                press("Sign out…")
                text("Sign out on host?")
                wait(lambda: focused(mac, "Cancel", "AXButton"), "safe sign-out focus", child)
                capture("sign-out")
                panel_key(mac, KEY_ESCAPE)
                ready("Sign out…")
                press("Sign out…")
                press("Sign out on host")
                if dropped is not None:
                    wait(dropped.is_set, "the real committed reply was lost", child)
                    text("The original result is unconfirmed")
                    assert not enabled_button(mac, "Sign in on host")
                    capture("unconfirmed-logout")
                    press("Check status")
                    text("The original provider operation was confirmed")
                else:
                    text("Signed out on this runtime.")
                text("Disabled")
                assert (root / "exchanges-named").read_text() == "2"

                (root / "complete-device").unlink()
                begin()
                text("TEST-ONLY")
                text("expired", timeout=25)
                assert not transcript_contains(mac, "TEST-ONLY")
                press("Done")
                keyboard_pair = pair_with_keyboard()
                if keyboard_pair:
                    panel_key(mac, KEY_ESCAPE)
                    wait(lambda: not find(mac, "Profile name", "AXTextField"),
                         "the pair form dismissed", child)
                pair("Observer", "viewer.bearer", daemon_endpoint, open_form=pair_with_pointer)
                assert keyboard_pair, "Pair runtime must also remain reachable by keyboard"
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
    parser.add_argument("--lose-reply", action="store_true", help="drop one committed synthetic logout reply")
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
        observed = run_case(binary, resources, output / size, width, height, lose_reply=args.lose_reply)
        results[size] = {"observed": observed, "seconds": round(time.monotonic() - started, 2)}
    write_json(output / "receipt.json", {"binary_sha256": digest(binary), "sizes": results, "lost_reply_fault": args.lose_reply})


if __name__ == "__main__":
    main()
