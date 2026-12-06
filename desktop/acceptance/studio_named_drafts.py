#!/usr/bin/env python3
"""Exercise named Studio draft recovery in the installed app at 1280×800."""

import argparse
from base64 import b64decode
from contextlib import contextmanager, suppress
from dataclasses import asdict
from hashlib import sha256
import json
from pathlib import Path
import re
import sys
from threading import Lock
from time import monotonic

from authoring_fixture import Candidate, HOST, NAME, PRINCIPAL, SessionPins, profile_identity
from authoring_stages import assert_known_pin
from borrowed_conversation import write_credential
import library
from qualification import BINARY, REPO, check_host, digest, extract, write_json
import runtime_hosts
from send_receipt_relay import SEND, fault_link
import session
from smoke import (AxEnabledUnavailable, COMMAND, KEY_Q, TITLE, deny_profile, enabled, find,
                   retry_missing_ax_enabled, verify_focus, wait, window_dimensions)
import studio_files as files
import studio_publication as publication
import studio_workspace as studio

SIZE = (1280, 800)
TOKEN = "fixture-daemon-authoring"
ROOT_RECOVERY = "authoring.root.recovery"
DRAFT_MARKER = "Private Studio restart fixture"
SELECTED = "Qt"
WORK_METHODS = (SEND, "developer.submit", publication.BEGIN, publication.CHUNK, publication.COMMIT)
SAVED = publication.UTILITY_BYTES.decode("utf-8")
DRAFT = SAVED + f"(* π and 🎛: {DRAFT_MARKER} {SELECTED} *)\n"
SOURCE_REQUIRES_ORIGINAL = "Connect to the original Studio runtime to recover this draft."
FAILURE_CONTROLS = {
    ("AXHeading", "Session overview"), ("AXHeading", "Runtime hosts"),
    ("AXHeading", "Studio"), ("AXHeading", "No source file open"),
    ("AXStaticText", "No runtime connected"), ("AXStaticText", "Quit with unsaved drafts?"),
    *(("AXButton", label) for label in (
        "Toggle sidebar", "Runtime hosts", "Connect This Mac", "Pair runtime", "New session",
        "Review pairing", "Confirm pairing", "Review connection", "Reconnect", "Close",
        "File actions", "Open working copy…", "Browse source roots", "Keep OChat open",
        "Keep drafts and quit", session.DISCARD_DRAFTS_AND_QUIT,
    )),
    (studio.ROLE, studio.EDITOR),
}


class Wire:
    """Summarize live daemon responses without retaining bodies or credentials."""

    def __init__(self):
        self.pins = SessionPins(NAME)
        self.lock = Lock()
        self.events = []

    def response(self, request, encoded):
        if not isinstance(request, dict):
            return encoded
        self.pins.response(request, encoded)
        method = request.get("method", "")
        draft_in_request = DRAFT_MARKER in json.dumps(request)
        admitted_work = method in WORK_METHODS or (
            method.startswith("developer.repl.") and method != "developer.repl.capabilities")
        if not (draft_in_request or admitted_work) and method not in (
                "protocol.initialize", ROOT_RECOVERY, "authoring.context.open", "authoring.source.read"):
            return encoded
        params = request.get("params", {})
        reply = json.loads(encoded)
        result = reply.get("result") or {}
        row = {"method": method, "draftInRequest": draft_in_request,
               "workRequest": admitted_work}
        if method == "protocol.initialize" and isinstance(result.get("principal"), dict):
            row.update(server=result["server_id"], principal=result["principal"]["id"])
        elif method == ROOT_RECOVERY:
            row["root"] = params["root"]
            if result:
                assert result["root"] == row["root"], "Root recovery answered for another handle"
                if (binding := result.get("binding")) is not None:
                    assert re.fullmatch(r"[0-9a-f]{64}", binding), "Malformed root recovery binding"
                    row["bindingSha256"] = sha256(binding.encode("ascii")).hexdigest()
        elif method == "authoring.context.open" and result.get("origin", {}).get("kind") == "host_project":
            origin = result["origin"]
            assert (params["kind"], params["root"], params["project_member"]) == (
                "host_project", origin["root"], origin["project_member"]), "Project open changed its origin"
            expected = {"context_id": result["id"], "host": result["host"],
                        "generation": result["generation"], "basis_fingerprint": result["basis_fingerprint"]}
            row.update(context=expected, root=origin["root"],
                       project=origin["project_member"])
        elif method == "authoring.source.read" and result:
            source = result["source"]
            assert (result["context"], source["id"]) == (params["context"], params["source_id"]), (
                "Source read changed the requested context or source")
            contents = b64decode(result["contents_base64"], validate=True)
            assert sha256(contents).hexdigest() == source["digest"], "Source digest does not match the reply bytes"
            row.update(context=result["context"], member=source["id"]["member"], digest=source["digest"])
        elif not (admitted_work or draft_in_request):
            return encoded
        with self.lock:
            self.events.append(row)
        return encoded

    def mark(self):
        with self.lock:
            return len(self.events)

    def since(self, offset):
        with self.lock:
            return self.events[offset:]

    def prove_member(self, after, server, *, original=None):
        events = self.since(after)
        contexts = {row["context"]["context_id"]: row for row in events
                    if row["method"] == "authoring.context.open" and "context" in row
                    and row["context"]["host"] == server and row["project"] == publication.PROJECT}
        matching_roots = set()
        for row in events:
            if row["method"] != "authoring.source.read" or "context" not in row:
                continue
            context = contexts.get(row["context"]["context_id"])
            if (context and row["context"] == context["context"]
                    and row["member"] == "src/util.chatml"
                    and row["digest"] == sha256(publication.UTILITY_BYTES).hexdigest()):
                matching_roots.add(context["root"])
        assert matching_roots, "No verified original Project member on the wire"
        bindings = [row for row in events if row["method"] == ROOT_RECOVERY
                    and row["root"] in matching_roots and "bindingSha256" in row]
        assert bindings, "No recovery binding for the verified original Project member on the wire"
        observed = bindings[-1]
        if original is not None:
            assert observed["root"] != original["root"], "Recovery reused the pre-restart root handle"
            assert observed["bindingSha256"] == original["bindingSha256"], "Recovery changed the original root binding"
        return {"root": observed["root"], "bindingSha256": observed["bindingSha256"]}


def backing(member):
    facts = member.stat()
    assert not member.is_symlink()
    return facts.st_dev, facts.st_ino, facts.st_mode, facts.st_mtime_ns, digest(member)


def editor(mac, child, text, status):
    studio.expect_editor(mac, child, text)
    wait(lambda: find(mac, status, "AXStaticText")
         and find(mac, publication.UTILITY, studio.TAB_ROLE),
         "the exact imported source member and editor status", child)


def open_copy(mac, child, copy):
    library.press(mac, child, "Open working copy…")
    wait(lambda: find(mac, "Open working copy", "AXStaticText")
         and session.enabled_button(mac, "Choose folder"), "the local working-copy picker", child)
    session.choose(mac, child, copy, label="Choose folder", accept="Choose folder")


def open_saved_member(mac, child, *, status="Opened source"):
    for directory in ("packages", "packages/utility", "packages/utility/src"):
        library.press(mac, child, f"Browse folder {directory}")
    library.press(mac, child, f"Open {publication.UTILITY}")
    editor(mac, child, SAVED, status)
    assert not find(mac, "Unsaved draft", "AXStaticText")


def select_runtime(mac, child):
    runtime_hosts.activate(mac, child)
    if not session.enabled_button(mac, "Reconnect"):
        library.press(mac, child, HOST)
    library.press(mac, child, "Reconnect")


def original_studio(mac, child, wire, pin):
    mark = wire.pins.checkpoint()
    select_runtime(mac, child)
    wait(lambda: session.transcript_contains(mac, "Read and write")
         and session.enabled_button(mac, "Browse sessions"),
         "the explicitly reconnected original named runtime", child)
    library.in_sidebar(mac, child, "Sessions")
    publication.select_paired_host(mac, child, HOST)
    library.press(mac, child, NAME)
    wait(lambda: find(mac, "Message", "AXTextArea"), "the original writable conversation", child)
    assert_known_pin(mac, child, pin)
    wire.pins.unchanged_after(mark)
    studio.enter_studio(mac, child, NAME, expect_pinned_fallback=False)
    wait(lambda: session.field_equals(mac, "Studio runtime", "AXPopUpButton", HOST)
         and find(mac, "Source root", "AXPopUpButton"),
         "fresh original Studio source access before opening the working copy", child)


def selection(mac, child, *, create=False):
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection, utf16

    start = utf16(DRAFT[:DRAFT.index(SELECTED)])
    selected = Selection(mac)
    with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
        if create:
            selected.set(node, start + 2, 0)
            wait(lambda: selected.read(node) == [start + 2, 0], "initial UTF-16 caret", child)
            panel_key(mac, studio.LEFT, studio.SHIFT)
            selected.expect(node, "t", start + 1, 1)
            panel_key(mac, studio.LEFT, studio.SHIFT)
        selected.expect(node, SELECTED, start, 2)
        if not create:
            panel_key(mac, studio.RIGHT, studio.SHIFT)
            selected.expect(node, "t", start + 1, 1)
            panel_key(mac, studio.LEFT, studio.SHIFT)
            selected.expect(node, SELECTED, start, 2)
    return [start, 2]


def quit_app(mac, child, *, choice=None, on_review=None):
    from test_gallery_desktop_macos import panel_key

    panel_key(mac, KEY_Q, COMMAND)
    if choice:
        wait(lambda: find(mac, "Quit with unsaved drafts?", "AXStaticText")
             and session.focused(mac, "Keep OChat open", "AXButton")
             and session.enabled_button(mac, choice), "the explicit dirty Studio Quit decision", child)
        on_review(mac)
        library.press(mac, child, choice)
    assert child.wait(timeout=20) == 0, "Studio did not exit normally"


def await_fresh_workbench(mac, child):
    # A correctly sized window can appear before the initial route is usable.
    # This fresh regular window starts with a docked sidebar and no local runtime.
    with retry_missing_ax_enabled():
        wait(lambda: find(mac, "Session overview", "AXHeading")
             and session.enabled_button(mac, "Connect This Mac")
             and session.enabled_button(mac, "Runtime hosts"),
             "the fresh Sessions page with its docked Runtime hosts action", child)


def failure_ax(mac, child):
    """Read a bounded set of named controls from the owned fixture window."""
    report = {"pid": child.pid, "windowTitle": TITLE, "controls": []}
    assert mac.pid == child.pid
    with session.retained(mac, mac.window(TITLE)) as window:
        report["windowPresent"] = bool(window)
        if not window:
            return report
        deadline = monotonic() + 2
        remaining = 180
        report["truncated"] = False

        def visit(node):
            nonlocal remaining
            if remaining == 0 or monotonic() >= deadline:
                report["truncated"] = True
                return
            remaining -= 1
            (role, title, description, value), children = mac.node_values(node)
            try:
                label = next((text for text in (title, description, value)
                              if (role, text) in FAILURE_CONTROLS), None)
                if label is not None:
                    row = {"role": role, "label": label, "focused": verify_focus(mac, node)}
                    if role == "AXButton":
                        with suppress(AxEnabledUnavailable):
                            row["enabled"] = enabled(mac, node)
                    report["controls"].append(row)
                for child_node in children:
                    visit(child_node)
            finally:
                for child_node in children:
                    mac.release(child_node)

        visit(window)
    return report


def drive(binary, path, candidate, scripts):
    from test_agent_chat import Mac
    from test_canvas import screenshot

    app_root = path / "app"
    daemon_root = path / "daemon"
    copy_parent = app_root / "copies"
    for directory in (app_root, copy_parent, app_root / "home", app_root / "tmp"):
        directory.mkdir(mode=0o700)
    home = app_root / "home"
    credential = app_root / "named.token"
    copy = copy_parent / publication.PACKAGE
    local = copy / publication.UTILITY
    remote = daemon_root / "project" / publication.UTILITY
    env = {"HOME": str(home), "TMPDIR": str(app_root / "tmp"), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin",
           "LC_ALL": "C", "API_URL": "http://127.0.0.1:1"}
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(sorted({
        REPO, candidate.package, scripts.parent, candidate.prefix, daemon_root,
    }))]
    pids = []
    wire = Wire()

    def capture(name, mac):
        screenshot(mac, path / (name + ".png"), title=TITLE)

    @contextmanager
    def launch(phase):
        child = session.launch(binary, app_root, env, phase, SIZE, sandbox)
        mac = None
        try:
            assert child.pid not in pids, "A cold launch reused an existing app PID"
            pids.append(child.pid)
            mac = Mac(child.pid, child)
            measured = wait(lambda: window_dimensions(mac), "the actual Studio window size", child)
            assert all(abs(actual - expected) <= 2 for actual, expected in zip(measured, SIZE)), measured
            mac.set(mac.app, "AXFrontmost", mac.true)
            yield mac, child
        except Exception:
            report = {"pid": child.pid, "windowTitle": TITLE, "appExit": child.poll()}
            if mac is not None and child.poll() is None:
                try:
                    report.update(failure_ax(mac, child))
                except Exception as error:
                    report["axError"] = type(error).__name__
                try:
                    capture(phase + "-failure", mac)
                except Exception as error:
                    report["captureError"] = type(error).__name__
            with suppress(Exception):
                write_json(path / (phase + "-failure-ax.json"), report)
            raise
        finally:
            session.stop_owned(child)

    def unchanged():
        assert backing(local) == local_before, "The exact working-copy backing file changed"
        assert backing(remote) == remote_before, "The original remote member changed"
        assert profile_identity(home, server, stable_endpoint) == approval

    def cold_shell(mac, child):
        files.expect_cold_draft_shell(mac, child)
        assert not session.transcript_contains(mac, DRAFT_MARKER)

    try:
        with runtime_hosts.daemon(candidate.runtime, daemon_root, mode="--serve-studio-authoring") as first:
            target, server, stop = first
            with fault_link(lambda: target, faults=wire) as (stable_endpoint, _):
                write_credential(credential, TOKEN)
                with launch("keep") as (mac, child):
                    await_fresh_workbench(mac, child)
                    publication.create_named_session(mac, child, credential, stable_endpoint,
                                                     host=HOST, name=NAME)
                    approval = wait(lambda: profile_identity(home, server, stable_endpoint),
                                    "the exact saved named approval", child)
                    pin = wire.pins.initial()
                    assert pin.principal == PRINCIPAL
                    assert_known_pin(mac, child, pin)
                    studio.enter_studio(mac, child, NAME, expect_pinned_fallback=False)
                    library.choose(mac, child, "Studio runtime", HOST)
                    wait(lambda: session.field_equals(mac, "Studio runtime", "AXPopUpButton", HOST),
                         "the original named Studio runtime", child)
                    capture_start = wire.mark()
                    publication.open_capture(mac, child, False)
                    publication.copy_review(mac, child)
                    publication.install_copy(mac, child, copy_parent)
                    editor(mac, child, SAVED, "Opened source")
                    original = wire.prove_member(capture_start, server)
                    local_before, remote_before = backing(local), backing(remote)
                    files.editor_text(mac, DRAFT)
                    editor(mac, child, DRAFT, "Unsaved draft")
                    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
                    chosen = selection(mac, child, create=True)
                    quit_app(mac, child, choice="Keep drafts and quit",
                             on_review=lambda app: capture("keep-review", app))
                    unchanged()
                stop()
                with runtime_hosts.daemon(candidate.runtime, daemon_root, mode="--serve-studio-authoring",
                                          resume=True) as restarted:
                    target, restarted_server, _ = restarted
                    assert restarted_server == server
                    rejected = wire.mark()
                    runtime_hosts.replace_credential(credential, "different")
                    with launch("wrong-account") as (mac, child):
                        cold_shell(mac, child)
                        select_runtime(mac, child)
                        library.press(mac, child, "Review connection")
                        wait(lambda: session.transcript_contains(mac, "pri_different_fixture"),
                             "the daemon's changed principal and withheld approval", child)
                        wait(lambda: session.focused(mac, "Close", "AXButton"),
                             "safe dismissal of the unapproved identity", child)
                        capture("wrong-account", mac)
                        library.press(mac, child, "Close")
                        library.in_sidebar(mac, child, "Agent Studio")
                        open_copy(mac, child, copy)
                        wait(lambda: session.transcript_contains(mac, "Connect to the original Studio runtime"),
                             "the wrong account cannot admit this retained copy", child)
                        assert not session.transcript_contains(mac, DRAFT_MARKER)
                        open_saved_member(mac, child, status=SOURCE_REQUIRES_ORIGINAL)
                        capture("wrong-account-saved-only", mac)
                        quit_app(mac, child)
                        unchanged()
                    negative = wire.since(rejected)
                    assert any(row.get("principal") == "pri_different_fixture" and row["server"] == server
                               for row in negative)
                    assert all(row["method"] != ROOT_RECOVERY and not row["draftInRequest"] for row in negative)
                    write_credential(credential, TOKEN)
                    with launch("restore-discard") as (mac, child):
                        cold_shell(mac, child)
                        original_studio(mac, child, wire, pin)
                        restore_start = wire.mark()
                        open_copy(mac, child, copy)
                        editor(mac, child, DRAFT, "Unsaved draft")
                        restored = wire.prove_member(restore_start, server, original=original)
                        studio.focus(mac, child, studio.EDITOR, studio.ROLE)
                        assert selection(mac, child) == chosen
                        capture("restored-dirty", mac)
                        unchanged()
                        quit_app(mac, child, choice=session.DISCARD_DRAFTS_AND_QUIT,
                                 on_review=lambda app: capture("discard-review", app))
                        unchanged()
                    with launch("verify-discard") as (mac, child):
                        cold_shell(mac, child)
                        original_studio(mac, child, wire, pin)
                        open_copy(mac, child, copy)
                        open_saved_member(mac, child)
                        assert not session.transcript_contains(mac, DRAFT_MARKER)
                        capture("discarded-saved-only", mac)
                        quit_app(mac, child)
                        unchanged()
    finally:
        credential.unlink(missing_ok=True)
        write_json(path / "wire.json", wire.since(0))
    assert not any(row["workRequest"] for row in wire.since(0)), "Cold Studio draft exercise started host work"
    return {"size": list(SIZE), "appPids": pids, "daemonRestarted": True,
            "session": asdict(pin), "server": server, "approval": approval,
            "wrongAccountSawOnlySavedBacking": True, "exactDirtyDraftRestored": True,
            "reverseSelectionUtf16": chosen, "original": original, "restored": restored,
            "discardRetiredDraft": True, "localAndRemoteBackingUnchanged": True,
            "hostWorkRequests": 0}


def main():
    if not __debug__:
        raise RuntimeError("Studio recovery qualification requires enabled assertions")
    parser = argparse.ArgumentParser(description=__doc__)
    for option in ("package", "gpuio-prefix", "gpuio-scripts", "embedded-cli", "runtime-fixture"):
        parser.add_argument("--" + option, type=Path, required=True)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--verify", action="store_true", help="Check sealed inputs without launching anything")
    args = parser.parse_args()
    if not args.verify and args.output is None:
        parser.error("--output is required for native qualification")
    candidate = Candidate.read(args.package, args.gpuio_prefix, args.embedded_cli, args.runtime_fixture)
    scripts = args.gpuio_scripts.resolve(strict=True)
    for module in ("test_agent_chat.py", "test_canvas.py", "test_gallery.py",
                   "test_gallery_desktop_macos.py", "test_macos_text_selection.py"):
        if not (scripts / module).is_file():
            raise ValueError(f"The GPUIO scripts directory lacks {module}")
    if args.verify:
        print(json.dumps(candidate.receipt_identity(), sort_keys=True))
        return
    check_host()
    sys.path.insert(0, str(scripts))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    extract(candidate.package, output / "extracted")
    binary = output / "extracted" / BINARY
    original_binary = digest(binary)
    result = drive(binary, output, candidate, scripts)
    candidate.recheck()
    assert digest(binary) == original_binary
    write_json(output / "receipt.json", {**candidate.receipt_identity(), "binarySha256": original_binary,
                                        "outcome": "pass", "scenario": "named-studio-cold-drafts", **result})


if __name__ == "__main__":
    main()
