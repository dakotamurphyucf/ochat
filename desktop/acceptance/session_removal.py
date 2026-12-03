#!/usr/bin/env python3
"""Exercise exact stopped-session removal through a packaged desktop and real daemon."""

import argparse
from contextlib import contextmanager, suppress
from http.client import HTTPConnection
import json
from pathlib import Path
import sys
from threading import Lock
from urllib.parse import urlsplit
from uuid import uuid4

from borrowed_conversation import write_credential
import library
from qualification import BINARY, REPO, check_host, extract, write_json
import runtime_hosts
from send_receipt_relay import fault_link
import session
from smoke import KEY_ESCAPE, TITLE, deny_profile, window_dimensions


HOST = "Build host"
INDEPENDENT = "Review the unrelated release notes"
LOADED = "Retire the reviewed working session"
RETAINED = "Retire the archived editor session"
REVIEW = "Delete session?"
INVOKER = "Delete…"
CHECK_RECEIPT = "Check original receipt"
TOKEN = "fixture-daemon-removal"
LOADED_METHOD = "session.delete"
RETAINED_METHOD = "session.retained_delete"


class RemovalWitness:
    def __init__(self, *, drop_loaded):
        self.lock = Lock()
        self.operations = []
        self.receipts = []
        self.creations = []
        self.originals = {}
        self.drop_loaded = drop_loaded
        self.disconnected_events = 0

    def read(self):
        with self.lock:
            return {"operations": self.operations[:], "receipts": self.receipts[:],
                    "creations": self.creations[:], "disconnectedEvents": self.disconnected_events}

    def disconnect_subscription(self, request, disconnect):
        if request["method"] == LOADED_METHOD:
            count = disconnect()
            assert count >= 1, "The committed loaded removal's event stream was not live"
            with self.lock:
                self.disconnected_events = count

    def response(self, request, encoded):
        method, params = request.get("method"), request.get("params", {})
        if method not in ("session.create", LOADED_METHOD, RETAINED_METHOD, "command.receipt"):
            return encoded
        reply = json.loads(encoded)
        result = reply.get("result")
        with self.lock:
            if method == "session.create" and result is not None:
                self.creations.append(result["session"]["id"])
            elif method in (LOADED_METHOD, RETAINED_METHOD):
                reference = params["expected"]["reference"] if method == RETAINED_METHOD else params
                assert reference["session_id"] == params["confirmation"]
                self.operations.append({"method": method, "params": params, "result": result,
                                        "error": reply.get("error")})
                if (params["policy"] == "remove" and result is not None
                        and (method == RETAINED_METHOD or self.drop_loaded)):
                    assert method not in self.originals, "A second destructive request was dispatched"
                    if method == RETAINED_METHOD:
                        assert result["status"] == "removed"
                    self.originals[method] = params
                    return None
            elif method == "command.receipt" and params["method"] in self.originals:
                original_method = params["method"]
                original = self.originals[original_method]
                assert params["params"] == original, "A different receipt request was dispatched"
                assert result is not None and result["status"] == "committed"
                summary = result["summary"]
                assert summary["kind"] == "deleted_session"
                assert summary["session_id"] == original["confirmation"]
                first_retained = (original_method == RETAINED_METHOD
                                  and not any(r["method"] == RETAINED_METHOD for r in self.receipts))
                delivered = "missing" if first_retained else "committed"
                self.receipts.append({"method": original_method, "originalKey": original["idempotency_key"],
                                      "status": result["status"], "delivered": delivered,
                                      "session": summary["session_id"]})
                if delivered == "missing":
                    reply["result"] = {"status": delivered}
                    return json.dumps(reply).encode()
        return encoded


@contextmanager
def independent_client(endpoint):
    target = urlsplit(endpoint)
    if (target.scheme, target.hostname, target.path) != ("http", "127.0.0.1", ""):
        raise ValueError("A literal isolated fixture endpoint is required")
    headers = {"Authorization": f"Bearer {TOKEN}", "Content-Type": "application/json",
               "ochat-protocol-version": "2.0"}
    version = {"major": 2, "minor": 0}

    def request(method, params):
        payload = json.dumps({"jsonrpc": "2.0", "id": uuid4().hex, "method": method, "params": params})
        connection = HTTPConnection("127.0.0.1", target.port, timeout=6)
        try:
            connection.request("POST", "/v1/rpc", payload, headers)
            with connection.getresponse() as response:
                reply = json.load(response)
                assert response.status == 200, reply
                assert "result" in reply, reply
                if "ochat-connection-id" not in headers:
                    headers["ochat-connection-id"] = response.getheader("ochat-connection-id")
                return reply["result"]
        finally:
            connection.close()

    request("protocol.initialize", {
        "implementation": {"name": "isolated-removal-witness", "version": "1"},
        "protocol_min": version, "protocol_max": version,
        "features": ["sessions.retained_lifecycle.v1"],
        "event_encodings": ["json"], "max_inbound_event_bytes": 1048576,
    })
    try:
        yield request
    finally:
        connection = HTTPConnection("127.0.0.1", target.port, timeout=6)
        try:
            connection.request("DELETE", "/v1/connection", headers=headers)
            with connection.getresponse() as response:
                assert response.status == 200 and json.load(response) == {"closed": True}
        finally:
            connection.close()


def drive(binary, directory, size, sandbox, relay, daemon, server_id, witness):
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
    child = session.launch(binary, directory, env, "session-removal", size, sandbox)
    mac = None
    dimensions = {}

    def wait(condition, label):
        return session.wait(condition, label, child)

    def seen(label):
        return session.transcript_contains(mac, label)

    def enabled(label):
        return session.enabled_button(mac, label)

    def focus(label):
        return session.focused(mac, label, "AXButton")

    def click(label):
        library.press(mac, child, label)

    def pointer(label):
        library.pointer_press(mac, child, label)

    def capture(label):
        bounds = window_dimensions(mac)
        assert bounds and all(abs(a - b) <= 2 for a, b in zip(bounds, size)), bounds
        dimensions[label] = list(bounds)
        screenshot(mac, directory / f"{label}.png", title=TITLE)

    def create(name):
        library.choose_session(mac, child, name, "restart.workspace", "restart.prompt")
        library.enter_library(mac, child)
        wait(lambda: enabled(f"Manage {name}"), f"visible exact Library row {name}")

    def manage(name, action, *, stop=False):
        click(f"Manage {name}")
        if stop:
            wait(lambda: enabled("Start session") or enabled("Stop session"),
                 "current loaded lifecycle in Manage")
            if enabled("Stop session"):
                assert not enabled(INVOKER)
                library.reveal_control(mac, child, "Stop session")
                pointer("Stop session")
                wait(lambda: enabled("Start session"), "the exact loaded target is stopped")
        library.reveal_control(mac, child, action)

    def review(name):
        pointer(INVOKER)
        wait(lambda: seen(REVIEW) and seen(name) and seen(HOST)
             and focus("Cancel") and enabled("Export transcript"),
             "exact session and host, safe initial Cancel and export")

    try:
        mac = Mac(child.pid, child)
        wait(lambda: enabled("New session"), "packaged desktop workbench")
        mac.set(mac.app, "AXFrontmost", mac.true)
        runtime_hosts.activate(mac, child)
        runtime_hosts.pair_form(mac, child, credential, relay, name=HOST)
        click("Review pairing")
        wait(lambda: focus("Cancel"), "verified runtime trust review")
        click("Confirm pairing")
        wait(lambda: seen(f"{HOST} paired"), "paired isolated runtime")
        library.in_sidebar(mac, child, "Sessions")
        library.choose(mac, child, "Runtime host", HOST)
        wait(lambda: session.find(mac, "Search this runtime", "AXTextField"),
             "the verified named runtime's catalog")

        create(INDEPENDENT)
        create(LOADED)
        independent_id, loaded_id = witness.read()["creations"]
        manage(LOADED, INVOKER, stop=True)
        capture("manage-stopped")
        review(LOADED)
        capture("loaded-confirmation")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not seen(REVIEW) and focus(INVOKER), "Escape restores the exact Delete action")
        assert not witness.read()["operations"]
        review(LOADED)
        pointer("Delete session")
        if witness.drop_loaded:
            wait(lambda: witness.read()["disconnectedEvents"] >= 1 and enabled(CHECK_RECEIPT),
                 "the original loaded removal survives losing both reply and subscription")
            capture("loaded-receipt-unknown")
            pointer(CHECK_RECEIPT)
        wait(lambda: not seen(REVIEW) and not enabled(f"Manage {LOADED}")
             and enabled(f"Manage {INDEPENDENT}"), "host-confirmed loaded removal only")
        wait(lambda: focus(f"Manage {INDEPENDENT}"), "focus settles on the surviving row")
        records = witness.read()["operations"]
        assert len(records) == 1 and records[0]["method"] == LOADED_METHOD, records
        loaded = records[0]
        assert loaded["result"] and loaded["params"]["session_id"] == loaded_id, loaded
        assert loaded["params"]["attachment_id"] and loaded["params"]["expected_revision"] >= 0

        create(RETAINED)
        retained_id = witness.read()["creations"][-1]
        manage(RETAINED, "Archive session", stop=True)
        pointer("Archive session")
        wait(lambda: focus("Cancel"), "safe Archive review for the retained fixture")
        pointer("Archive session")
        wait(lambda: not enabled(f"Manage {RETAINED}"), "Archive leaves All after the host reply")
        click("Archived")
        manage(RETAINED, INVOKER)
        review(RETAINED)
        with independent_client(daemon) as rpc:
            snapshot = rpc("session.get", {"session_id": retained_id})
            archived = snapshot["lifecycle"]
            assert archived["expected"]["reference"]["server_id"] == server_id
            assert archived["status"] == "archived", archived
            restored = rpc("session.restore", {
                "expected": archived["expected"], "idempotency_key": uuid4().hex,
            })
            assert restored["status"] == "active" and restored["admission"] == "explicit_resume_required"
            assert restored["expected"] != archived["expected"]
        if enabled("Delete session"):
            pointer("Delete session")
        wait(lambda: seen(REVIEW) and not enabled("Delete session"),
             "the original review cannot delete after independently committed Restore")
        capture("stale-review")
        assert not any(item["result"] for item in witness.read()["operations"]
                       if item["params"]["policy"] == "remove"
                       and item["params"]["confirmation"] == retained_id)
        pointer("Cancel")
        click("Close session settings")
        click("All")
        manage(RETAINED, INVOKER)
        review(RETAINED)
        capture("retained-confirmation")

        pointer("Delete session")
        wait(lambda: enabled(CHECK_RECEIPT), "a lost committed response keeps its original receipt")
        capture("receipt-unknown")
        pointer(CHECK_RECEIPT)
        def retained_receipts():
            return [r for r in witness.read()["receipts"] if r["method"] == RETAINED_METHOD]

        wait(lambda: len(retained_receipts()) == 1 and enabled(CHECK_RECEIPT),
             "a missing original receipt keeps the review checkable")
        pointer(CHECK_RECEIPT)
        wait(lambda: not seen(REVIEW) and len(retained_receipts()) == 2
             and not enabled(f"Manage {RETAINED}") and enabled(f"Manage {INDEPENDENT}"),
             "the exact authoritative original receipt removes just the deleted row")
        settled = witness.read()
        successes = [item for item in settled["operations"]
                     if item["method"] == RETAINED_METHOD and item["result"]]
        assert len(successes) == 1, successes
        assert successes[0]["params"]["expected"] == restored["expected"], successes
        assert all(item["session"] == retained_id for item in retained_receipts())
        loaded_receipts = [r for r in settled["receipts"] if r["method"] == LOADED_METHOD]
        assert [r["session"] for r in loaded_receipts] == ([loaded_id] if witness.drop_loaded else [])
        assert independent_id not in (loaded_id, retained_id)
        capture("retained-confirmed")
        click(INDEPENDENT)
        wait(lambda: seen(INDEPENDENT) and session.find(mac, "Message", "AXTextArea"),
             "the unaffected session is still accessible")
        session.dock_quit(Mac, binary, child)
        session.wait(lambda: child.poll() is not None or focus("Keep OChat open"), "native Quit")
        if child.poll() is None:
            click("Quit OChat")
        assert child.wait(timeout=20) == 0
    except BaseException:
        if mac is not None and child.poll() is None:
            with suppress(Exception):
                capture("failure")
        raise
    finally:
        session.stop_owned(child)
        write_json(directory / "wire.json", witness.read())
    return {"dimensions": dimensions, "originalReceiptOnly": True, "staleBasisRejected": True,
            "escapedToOriginalControl": True, "independentSessionPreserved": True,
            "loadedReceiptAfterSubscriptionLoss": witness.drop_loaded}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for field in ("package", "runtime-fixture", "gpuio-scripts", "gpuio-prefix", "output"):
        parser.add_argument(f"--{field}", type=Path, required=True)
    parser.add_argument("--size", action="append")
    options = parser.parse_args()
    check_host()
    scripts = options.gpuio_scripts.resolve(strict=True)
    sys.path.insert(0, str(scripts))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    package, output = options.package.resolve(strict=True), options.output.resolve()
    output.mkdir()
    extracted = output / "extracted"
    extracted.mkdir()
    manifest = extract(package, extracted)
    binary = extracted / BINARY
    denied = [REPO, package, scripts.parent, options.gpuio_prefix.resolve(strict=True)]
    assert all(not binary.is_relative_to(root) for root in denied)
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(denied)]
    fixture = options.runtime_fixture.resolve(strict=True)
    cases = []
    for label in options.size or ["1280x800", "390x760"]:
        width, height = map(int, label.split("x"))
        daemon_dir = output / f"daemon-{label}"
        witness = RemovalWitness(drop_loaded=width <= 660)
        with runtime_hosts.daemon(fixture, daemon_dir, mode="--serve-conversation") as (endpoint, identity, _):
            with fault_link(endpoint, faults=witness,
                            disconnect_subscription=witness.disconnect_subscription) as (relay, _):
                case = drive(binary, output / label, (width, height), sandbox, relay, endpoint,
                             identity, witness)
        assert not list(daemon_dir.glob("provider-request-*"))
        cases.append(case)
    write_json(output / "session-removal.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
