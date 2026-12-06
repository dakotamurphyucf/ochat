#!/usr/bin/env python3
"""Drive authored fresh Runs against the named and Embedded runtimes on macOS."""

import argparse
from contextlib import suppress
import json
from pathlib import Path
import sys
from threading import Lock

from borrowed_conversation import write_credential
from inspector import focus_is, press_tab, selected
from library import choose, choose_session, in_sidebar, pointer_press, press
from managed_runs import provider_inputs
from qualification import BINARY, REPO, check_host, extract, write_json
import runtime_hosts
from send_receipt_relay import fault_link
import session
from session_provider import serving
from session_removal import independent_client
from smoke import KEY_ESCAPE, TITLE, deny_profile, window_dimensions


PARENT = "Audit the session"
HOST = "Build host"
READER = "Build host observer"
WORKER = "researcher"
WARMUP = "Initialize the authored Run parent."
PARENT_WORK = "Keep this original parent turn in flight."
DRAFT = "Keep this separate parent draft 🧪"
STALE = "a" * 64
QUERY = "session.run.fresh_query"
START = "session.run.start_fresh"
LOOKUP = "session.run"
ATTACH = "session.attach"
ATTACH_OBSERVED = "session.attach_observed"
APPROVE = "permission.respond"
SEND = "session.send_message"
CHILD_PROVIDER_PROMPT = "The captured child owns its private workspace read."
READ_FILE = "fresh-worker-value.txt"
READ_VALUE = "OCHAT-FRESH-NATIVE-VALUE"
READ_ARGUMENTS = {"root": "private", "file": READ_FILE}
READ_INPUT = json.dumps(READ_ARGUMENTS, separators=(",", ":"))
READ_CALL_ID = "permission-call-3"
FIXTURE_TOKEN = "fixture-daemon-inputs"
EMBEDDED_PARENT = f'''<developer>Exercise the embedded authored Run parent.</developer>
<tool name="{WORKER}" agent="fresh-worker.chatmd" local persistence="optional"/>
'''
EMBEDDED_WORKER = '''<developer>Complete this isolated authored Run.</developer>
<script id="worker_lifecycle" language="chatml" kind="moderator" api="extensibility-v1">
let initial_state = 0
let on_event ctx state event = match event with
| `Session_start ->
  Task.map(Run.finish(`Object([
    { key = "kind"; value = `String("finish") },
    { key = "terminal"; value = `Object([{ key = "kind"; value = `String("completed") }]) },
    { key = "relinquish"; value = `Array([]) }])), fun ignored -> state + 1)
| _ -> Task.pure(state)
</script>
'''


class FreshFaults:
    def __init__(self):
        self._lock = Lock()
        self._offers = []
        self._starts = []
        self._receipts = []
        self._lookups = []
        self._attachments = []
        self._approvals = []
        self._sends = []

    def response(self, request, encoded):
        method = request["method"]
        if method not in (QUERY, START, LOOKUP, ATTACH, ATTACH_OBSERVED, APPROVE, SEND):
            return encoded
        reply = json.loads(encoded)
        result = reply.get("result")
        if not isinstance(result, dict):
            return encoded
        params = request["params"]
        exchange = {"params": params, "result": result}
        with self._lock:
            if method == QUERY and result["kind"] == "offers" and result["offers"]:
                self._offers.append(exchange)
                if len(self._offers) == 1:
                    exchange["deliveredError"] = "interrupted"
                    reply.pop("result")
                    reply["error"] = {"code": "interrupted", "message": "Fixture offer read interrupted.",
                                      "retryable": True, "data": {}}
                    return json.dumps(reply).encode("utf-8")
                if len(self._offers) == 2:
                    reply["result"] = dict(result, offers=[
                        dict(offer, capture_sha256=STALE) for offer in result["offers"]])
                    return json.dumps(reply).encode("utf-8")
            elif method == QUERY and result["kind"] == "receipt":
                self._receipts.append(exchange)
            elif method == START:
                self._starts.append(exchange)
                if result["kind"] == "admitted":
                    assert sum(row["result"]["kind"] == "admitted" for row in self._starts) == 1
                    return None
            elif method == LOOKUP:
                self._lookups.append(exchange)
            elif method in (ATTACH, ATTACH_OBSERVED):
                attachment = result["attachment"]
                expected = (params["session_id"] if method == ATTACH
                            else params["expected"]["reference"]["session_id"])
                assert attachment["session_id"] == expected
                self._attachments.append({"session_id": expected, "attachment_id": attachment["id"],
                                          "mode": attachment["mode"]})
            elif method == APPROVE:
                self._approvals.append(exchange)
            elif method == SEND:
                self._sends.append(exchange)
        return encoded

    def facts(self):
        with self._lock:
            return {name: list(getattr(self, "_" + name)) for name in
                    ("offers", "starts", "receipts", "lookups", "attachments", "approvals", "sends")}


def provider_child_request(daemon, operation):
    source = daemon / f"provider-request-{operation}"
    if not source.is_file():
        return None
    items = json.loads(source.read_text())
    if not any(item.get("role") == "developer" and any(
            part.get("text") == CHILD_PROVIDER_PROMPT for part in item["content"]) for item in items):
        raise AssertionError(f"Provider operation {operation} did not belong to the authored child")
    assert not provider_inputs(daemon, operation), "authored child received an unexpected user message"
    return items


def exact_read_output(items):
    output = [item for item in items if item.get("type") == "function_call_output"]
    if len(output) != 1 or output[0]["call_id"] != READ_CALL_ID:
        return False
    encoded = output[0].get("output")
    if not isinstance(encoded, str):
        return False
    try:
        outcome = json.loads(encoded)
    except json.JSONDecodeError:
        return False
    return outcome == {"type": "complete", "value": f"{READ_FILE}:1-1:\n[total_lines=1]\n{READ_VALUE}"}


def verify_read_permission(request, child_id, permission_id, generation, state):
    assert (request["id"], request["session_id"], request["generation"], request["call_id"],
            request["tool_name"], request["state"]) == (
        permission_id, child_id, generation, READ_CALL_ID, "read_file", state)
    assert request["invocation_id"] and "approve_once" in request["choices"]
    assert len(request["runtime_identity"]) == 64
    assert all(c in "0123456789abcdef" for c in request["runtime_identity"])


def pending_read(rpc, child_ref, view, admission):
    child_id = child_ref["session_id"]
    generation = admission["source"]["generation"]
    permission_id = view["current_permission"]
    assert view["admission_receipt"] == admission
    assert view["run"]["id"] == admission["run_id"] and view["run"]["mode"] == "workflow"
    child = rpc("session.get", {"session_id": child_id, "history": {
        "position": "tail", "tail_count": 8, "limit": 8, "effective": False}})
    assert child["session"]["id"] == child_id and view["run"]["session"] == child_ref
    pending, = [request for request in child["permissions"] if request["state"] == "pending"]
    verify_read_permission(pending, child_id, permission_id, generation, "pending")
    invocation, = [entry for entry in child["extension_status"]
                   if entry["kind"] == "invocation" and entry["state"] == "dispatching"]
    assert (invocation["id"], invocation["generation"]) == (pending["invocation_id"], generation)

    call = None
    for entry in child["canonical_history"]["entries"]:
        body = entry["body"]
        if body["type"] != "full":
            continue
        semantic = body["payload"]["payload"]["semantic"]
        if semantic["type"] == "call" and semantic["metadata"].get("call_id") == READ_CALL_ID:
            assert call is None, "the same Fresh read call was published twice"
            assert (semantic["kind"], semantic["name"], semantic["input_bytes"]) == (
                "function", "read_file", READ_INPUT)
            call = {"entry": entry["id"], "input": semantic["input_bytes"]}
    assert call is not None, "the exact canonical read arguments must be visible under the fixture authority"
    operation = child["session"]["active_operation"]
    assert operation["generation"] == generation
    work = {"key": {"kind": "operation", "id": operation["id"]}, "generation": generation}
    assert work in view["run"]["owned_work"]
    return {"permission": pending, "work": work, "call": call}


def drive(binary, output, size, sandbox, endpoint, daemon):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    output.mkdir(mode=0o700)
    home, tmp = output / "home", output / "tmp"
    home.mkdir(mode=0o700)
    tmp.mkdir(mode=0o700)
    credential = output / "runtime.token"
    write_credential(credential, FIXTURE_TOKEN)
    env = {"HOME": str(home), "TMPDIR": str(tmp), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}
    faults = FreshFaults()
    captures = {}

    with fault_link(endpoint, faults=faults) as (link, _):
        child = session.launch(binary, output, env, output.name, size, sandbox)
        mac = Mac(child.pid, child)

        def wait(predicate, detail, timeout=35):
            return session.wait(predicate, detail, child, timeout=timeout)

        def enabled(label):
            return session.enabled_button(mac, label)

        def seen(text):
            return session.transcript_contains(mac, text)

        def click(label):
            press(mac, child, label)

        def exact_child_view(child_ref, run_id):
            for row in reversed(faults.facts()["lookups"]):
                if (row["params"]["session"] == child_ref and row["params"]["run_id"] == run_id
                        and row["result"]["kind"] == "available"):
                    return row["result"]["view"]
            return {}

        def child_writers(child_id):
            return [row["attachment_id"] for row in faults.facts()["attachments"]
                    if row["session_id"] == child_id and row["mode"] in ("read_write", "owner_read_write")]

        def capture(name):
            measured = window_dimensions(mac)
            assert measured and all(abs(actual - expected) <= 1
                                    for actual, expected in zip(measured, size)), measured
            captures[name] = list(measured)
            screenshot(mac, output / f"fresh-{name}.png", title=TITLE)

        def tab_runs():
            if not enabled("Close inspector"):
                pointer_press(mac, child, "Session inspector")
            wait(lambda: enabled("Close inspector"), "the mounted Conversation inspector is open")
            press_tab(mac, "Runs")
            wait(lambda: selected(mac, "Runs") and seen("Managed runs"), "Runs inspector")

        def composer(text):
            if enabled("Close inspector"):
                click("Close inspector")
            session.set_field(mac, "Message", "AXTextArea", text)
            wait(lambda: session.field_equals(mac, "Message", "AXTextArea", text), "parent composer")

        def pair(name, address, path):
            runtime_hosts.activate(mac, child)
            runtime_hosts.pair_form(mac, child, path, address, name=name)
            click("Review pairing")
            wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe verified pairing")
            click("Confirm pairing")
            wait(lambda: seen(f"{name} paired"), f"paired {name}")

        def parent_in_library(host, mounted):
            in_sidebar(mac, child, "Sessions")
            choose(mac, child, "Runtime host", host)
            click(PARENT)
            wait(mounted, "exact first parent restored")

        def form():
            runtime_hosts.invoke_from_focus(mac, child, "New run")
            wait(lambda: seen("Start managed run"), "native managed Run confirmation")
            if session.find(mac, "Message for the existing session", "AXTextArea"):
                choose(mac, child, "Run target", f"Fresh session · {WORKER}")
            assert not session.find(mac, "Message for the existing session", "AXTextArea")
            if not session.field_equals(mac, "Mode", "AXPopUpButton", "Workflow"):
                choose(mac, child, "Mode", "Workflow")
            wait(lambda: enabled("Start run"), "exact rooted authored target is offered")

        try:
            wait(lambda: enabled("New session"), "native workbench")
            mac.set(mac.app, "AXFrontmost", mac.true)
            pair(HOST, link, credential)
            in_sidebar(mac, child, "Sessions")
            choose(mac, child, "Runtime host", HOST)
            choose_session(mac, child, PARENT, "restart.workspace", "restart.prompt")
            composer(WARMUP)
            click("Send")
            wait(lambda: provider_inputs(daemon, 1)[-1:] == [WARMUP]
                 and seen("Borrowed host completed operation 1."), "first parent turn")
            tab_runs()
            wait(lambda: seen("Could not load fresh targets.") and enabled("Refresh runs"),
                 "an interrupted offer read exposes the refresh control")
            assert len(faults.facts()["offers"]) == 1
            click("Refresh runs")
            wait(lambda: len(faults.facts()["offers"]) == 2
                 and not seen("Could not load fresh targets."),
                 "explicit Refresh re-reads offers on the same attachment")
            form()
            panel_key(mac, KEY_ESCAPE)
            wait(lambda: session.focused(mac, "New run", "AXButton"), "Cancel restores the native opener")
            assert not faults.facts()["starts"]

            form()
            assert seen(STALE[:32])
            click("Start run")
            wait(lambda: ('rejected' in [row["result"]["kind"] for row in faults.facts()["starts"]]
                          and seen("The parent or worker capture changed")),
                 "stock host refused the stale capture before reserving a child")
            panel_key(mac, KEY_ESCAPE)
            wait(lambda: session.focused(mac, "New run", "AXButton"), "stale form closes safely")

            composer(PARENT_WORK)
            click("Send")
            wait(lambda: provider_inputs(daemon, 2)[-1:] == [PARENT_WORK], "live parent turn held by fixture")
            composer(DRAFT)
            tab_runs()
            form()
            offered = [offer for row in faults.facts()["offers"] for offer in row["result"]["offers"]
                       if offer["worker"] == WORKER and offer["mode"] == "workflow"][-1]
            actual = offered["capture_sha256"]
            wait(lambda: seen(actual[:32]) and seen(actual[32:]), "genuine capture in the native form")
            capture("form")
            click("Start run")
            wait(lambda: any(row["result"]["kind"] == "admitted" for row in faults.facts()["starts"])
                 and seen("Disconnected") and seen("Verify access to this session to open this section."),
                 "the host admitted the child before reply loss and the private Runs view is fenced")
            assert not enabled("Check fresh Run receipt") and not seen(actual[:32])
            assert not session.find(mac, "Message", "AXTextArea")
            if not enabled("Reconnect") and enabled("Close inspector"):
                click("Close inspector")
            wait(lambda: enabled("Reconnect"), "the original named host can be verified again")
            capture("disconnected")
            session.dock_quit(Mac, binary, child)
            wait(lambda: session.focused(mac, "Keep OChat open", "AXButton")
                 and seen("Quitting discards this app's request record")
                 and seen("if the original runtime and approval are available."),
                 "the named parent still owns the unresolved fresh intent")
            click("Keep OChat open")
            wait(lambda: enabled("Reconnect"), "keeping OChat open preserves the disconnected parent")
            assert not faults.facts()["receipts"]
            click("Reconnect")
            wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT)
                 and seen("Borrowed host completed operation 1.") and not seen("Disconnected"),
                 "the verified writer restores the original parent and draft")
            tab_runs()
            wait(lambda: enabled("Check fresh Run receipt"), "only the verified parent can check the original")
            capture("original")
            click("Check fresh Run receipt")
            wait(lambda: enabled("Open child Run"), "matching original child and Run receipt")
            facts = faults.facts()
            admitted = facts["starts"][-1]
            assert admitted["params"]["intent"]["offer"] == offered
            assert set(admitted["params"]["intent"]) == {"offer", "input", "key"}
            assert admitted["params"]["intent"]["input"] == "authored_start"
            receipt = admitted["result"]["receipt"]
            child_id = receipt["child"]["session_id"]
            parent_id = offered["parent"]["session"]["session_id"]
            child_admission = receipt["phase"]["admission"]
            run_id = child_admission["run_id"]
            assert child_id != parent_id
            assert child_admission["source"]["script_id"] == "native_fresh_worker"
            assert receipt["original"]["key"] == admitted["params"]["intent"]["key"]
            assert receipt["child"]["server_id"] == offered["parent"]["session"]["server_id"]
            restored = facts["receipts"][-1]
            assert restored["params"]["original"] == receipt["original"]
            recovered = restored["result"]["receipt"]
            assert recovered["original"] == receipt["original"]
            assert recovered["child"] == receipt["child"]
            assert recovered["phase"]["admission"] == child_admission
            assert not recovered["phase"].get("terminal")
            assert seen(parent_id) and seen(child_id) and seen(run_id)
            assert seen(actual[:32]) and seen(actual[32:])
            capture("receipt")

            wait(lambda: provider_child_request(daemon, 3), "the child's own held provider request")
            source = daemon / READ_FILE
            source_stat = source.stat()
            assert source.read_bytes() == (READ_VALUE + "\n").encode()
            emitted = daemon / "provider-tool-call.json"
            click("Open child Run")
            wait(lambda: selected(mac, "Runs") and seen(run_id) and child_writers(child_id)
                 and seen("Fresh run ·") and seen("Manual run · admitted")
                 and focus_is(mac, "Hide Run receipt", "AXButton"),
                 "the admitted Run is open on the exact child's writable attachment")
            child_writer = child_writers(child_id)[-1]
            assert not enabled("Go to approval") and not emitted.exists()
            assert not (daemon / "provider-request-4").exists() and not (daemon / "release-2").exists()
            (daemon / "release-3").touch()
            wait(lambda: enabled("Go to approval") and emitted.is_file()
                 and exact_child_view(receipt["child"], run_id).get("current_permission"),
                 "the exact child Run owns the pending private read")
            assert json.loads(emitted.read_text()) == {
                "operation": 3, "call_id": READ_CALL_ID, "name": "read_file", "arguments": READ_ARGUMENTS}
            permission = exact_child_view(receipt["child"], run_id)["current_permission"]
            assert not seen("Goal episode")
            capture("child-held")
            click("Go to approval")
            wait(lambda: seen("read_file(<redacted>)") and enabled("Allow once"), "child's private read approval")
            click("Scope and request details")
            generation = child_admission["source"]["generation"]
            wait(lambda: seen(f"Request {permission} · generation {generation}")
                 and seen(f"Call {READ_CALL_ID}") and enabled("Allow once"),
                 "visible Allow once is the exact read call and child permission")
            with independent_client(endpoint, token=FIXTURE_TOKEN, features=()) as rpc:
                pending = pending_read(rpc, receipt["child"], exact_child_view(receipt["child"], run_id), child_admission)
            assert pending["permission"]["id"] == permission
            write_json(output / "fresh-read-pending.json", pending)
            assert not faults.facts()["approvals"] and not (daemon / "provider-request-4").exists()
            capture("read-approval")
            click("Allow once")
            wait(lambda: seen("Tool permission approved") and provider_child_request(daemon, 4)
                 and seen("Borrowed host completed operation 4."),
                 "the same child's approved tool output and completed assistant reply")
            assert exact_read_output(provider_child_request(daemon, 4)), "the exact file contents did not reach the child"
            after_read = source.stat()
            assert (after_read.st_ino, after_read.st_size, after_read.st_mtime_ns) == (
                source_stat.st_ino, source_stat.st_size, source_stat.st_mtime_ns)
            assert source.read_bytes() == (READ_VALUE + "\n").encode()
            assert not (daemon / "release-2").exists()

            parent_in_library(HOST, lambda: enabled("Open child Run")
                              or seen("Borrowed host completed operation 1."))
            if enabled("Close inspector"):
                click("Close inspector")
            wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT),
                 "the exact original parent draft survived child work")
            assert len(list(daemon.glob("provider-request-*"))) == 4
            assert not seen("Borrowed host completed operation 2.")
            (daemon / "release-2").touch()
            wait(lambda: seen("Borrowed host completed operation 2."), "only the real parent turn was released")
            tab_runs()
            if not enabled("Open child Run"):
                click("Check fresh Run receipt")
            click("Open child Run")
            wait(lambda: selected(mac, "Runs") and seen(run_id) and seen("Terminal result committed")
                 and seen("Fresh run ·") and seen("Manual run · admitted"),
                 "re-entry is the same child and exact terminal receipt")
            assert not seen("Goal episode")
            facts = faults.facts()
            assert [row["result"]["kind"] for row in facts["starts"]] == ["rejected", "admitted"]
            assert [(row["params"]["session_id"], row["params"]["content"]["text"])
                    for row in facts["sends"]] == [(parent_id, WARMUP), (parent_id, PARENT_WORK)]
            approved, = facts["approvals"]
            params = approved["params"]
            assert (params["session_id"], params["permission_id"], params["permission_generation"], params["choice"]) == (
                child_id, permission, generation, "approve_once")
            assert params["attachment_id"] == child_writer
            resolved = approved["result"]["permission"]
            verify_read_permission(resolved, child_id, permission, generation, "approved")
            for field in ("invocation_id", "runtime_identity"):
                assert resolved[field] == pending["permission"][field]
            assert resolved["resolution"]["choice"] == "approve_once"
            terminal = exact_child_view(receipt["child"], run_id)
            assert terminal["run"]["session"] == receipt["child"]
            assert terminal["admission_receipt"] == child_admission
            assert terminal["terminal_receipt"]["run_id"] == run_id
            assert terminal["run"]["lifecycle"]["terminal"]["kind"] == "completed"
            assert any(work["work"] == pending["work"]
                       and work["outcome"] == "succeeded" for work in terminal["run"]["terminal_work"])
            capture("child-terminal")

            click("Hide Run receipt")
            click("Latest runs")
            wait(lambda: seen("Target session ·") and enabled("Run receipt"),
                 "the generic Run list uses neutral target copy")
            assert not seen("Goal episode") and not seen("Manual run · admitted")
            click("Run receipt")
            wait(lambda: seen(run_id), "the neutral entry has the same exact Run identity")

            reader = output / "reader.token"
            # This credential retains transcript and Run visibility for the
            # same principal. Only the approval and writer grants change.
            reader_token = "fixture-daemon-goals-reader"
            write_credential(reader, reader_token)
            pair(READER, endpoint, reader)
            parent_in_library(READER, lambda: seen("Read-only session"))
            wait(lambda: seen("Read-only session")
                 and seen("Borrowed host completed operation 2.")
                 and enabled("Session inspector"),
                 "the parent is mounted under the separate read-only approval")
            assert not session.find(mac, "Message", "AXTextArea")
            tab_runs()
            wait(lambda: seen("Starting a run requires a ready write attachment."),
                 "the read-only parent's managed Run page is ready")
            assert not enabled("New run") and not enabled("Open child Run")
            assert not enabled("Check fresh Run receipt") and not seen("Original fresh Run")
            with independent_client(endpoint, token=reader_token, features=()) as rpc:
                catalog = rpc("session.list", {"limit": 8})
            creators = {row["id"]: row.get("creator") for row in catalog["items"]}
            assert creators.get(parent_id) == creators.get(child_id) == "pri_named_fixture"
            child_shortcut = f"Recent session: {child_id}"
            recent = session.find(mac, child_shortcut, "AXButton")
            write_json(output / "fresh-reader-catalog.json", {
                "parent": parent_id, "child": child_id, "recentShortcut": recent,
            })
            # The expanded sidebar's authorized catalog contains the child ID.
            # Collapse it before looking for a retained child in the parent's view.
            if recent:
                click("Recent sessions")
                wait(lambda: not session.find(mac, child_shortcut, "AXButton"),
                     "the Recent sessions catalog shortcuts are unmounted")
            assert selected(mac, "Runs") and seen("Managed runs")
            assert not seen(run_id) and not seen(child_id), "the parent exposed the original Fresh Run"
            assert not seen(receipt["original"]["key"]) and not seen(actual[:32])
            assert not enabled("Allow once")
            capture("foreign-approval")
            session.dock_quit(Mac, binary, child)
            wait(lambda: enabled(session.DISCARD_DRAFTS_AND_QUIT),
                 "explicit Discard for the retained named parent draft")
            click(session.DISCARD_DRAFTS_AND_QUIT)
            assert child.wait(timeout=25) == 0
        except Exception:
            if child.poll() is None:
                with suppress(Exception):
                    capture("failed")
            raise
        finally:
            session.stop_owned(child)
            write_json(output / "fresh-wire.json", faults.facts())
    return captures


def embedded(binary, output, size, sandbox, cli):
    from test_agent_chat import Mac
    from test_canvas import screenshot

    with serving() as (endpoint, arrivals):
        directory, env, workspace, definition, _, _ = session.setup_run(
            output, endpoint, size, "embedded", cli=cli)
        definition.write_text(EMBEDDED_PARENT)
        (workspace / "fresh-worker.chatmd").write_text(EMBEDDED_WORKER)
        child = session.launch(binary, directory, env, directory.name, size, sandbox)
        mac = Mac(child.pid, child)

        def wait(predicate, detail):
            return session.wait(predicate, detail, child, timeout=35)

        def shown(text):
            return session.transcript_contains(mac, text)

        def enabled(label):
            return session.enabled_button(mac, label)

        def show_runs():
            if not enabled("Close inspector"):
                press(mac, child, "Session inspector")
            press_tab(mac, "Runs")
            wait(lambda: selected(mac, "Runs"), "embedded Runs is selected")

        def ids(prefix):
            def visit(node):
                if mac.text(node, "AXRole") == "AXStaticText":
                    for attribute in ("AXTitle", "AXValue", "AXDescription"):
                        label = mac.text(node, attribute) or ""
                        if label.startswith(prefix) and all(
                                c.isascii() and (c.isalnum() or c in "-_") for c in label):
                            found.add(label)
                children = mac.children(node)
                try:
                    for item in children:
                        visit(item)
                finally:
                    for item in children:
                        mac.release(item)

            found = set()
            with session.retained(mac, mac.window(TITLE)) as window:
                if window:
                    visit(window)
            return found

        try:
            session.connect_local(mac, child, workspace, definition, expected="New session")
            session.create_saved(mac, child, PARENT)
            session.set_field(mac, "Message", "AXTextArea", WARMUP)
            press(mac, child, "Send")
            stream = session.await_request(arrivals, child)
            assert list(stream.user_messages())[-1:] == [WARMUP]
            stream.perform(lambda current: (
                current.message("Embedded parent ready", finalize=True), current.complete()))
            wait(lambda: shown("Embedded parent ready"), "the embedded parent is running")
            session.set_field(mac, "Message", "AXTextArea", DRAFT)
            show_runs()
            wait(lambda: enabled("New run") and session.find(
                mac, "Managed runs", "AXStaticText"), "embedded New run becomes available")
            press(mac, child, "New run")
            choose(mac, child, "Run target", f"Fresh session · {WORKER}")
            wait(lambda: enabled("Start run") and shown("Capture SHA-256"),
                 "the negotiated embedded worker shows its pinned source")
            assert not session.find(mac, "Message for the existing session", "AXTextArea")
            screenshot(mac, directory / "fresh-embedded-form.png", title=TITLE)
            press(mac, child, "Start run")
            wait(lambda: enabled("Open child Run") and shown("Parent session")
                 and shown("Child session") and shown("This Mac"), "the embedded child is admitted")
            family = ids("ses_")
            runs = ids("run_")
            assert len(family) == 2 and len(runs) == 1, (family, runs)
            run_id = next(iter(runs))
            screenshot(mac, directory / "fresh-embedded-parent-receipt.png", title=TITLE)

            press(mac, child, "Open child Run")
            wait(lambda: selected(mac, "Runs") and focus_is(mac, "Hide Run receipt", "AXButton")
                 and shown(run_id) and shown("Terminal result committed")
                 and shown("Fresh run ·") and shown("Manual run · admitted"),
                 "the exact embedded child terminal receipt has focus")
            assert not shown("Goal episode")
            child_ids = ids("ses_") & family
            assert len(child_ids) == 1, child_ids
            screenshot(mac, directory / "fresh-embedded-child-receipt.png", title=TITLE)

            in_sidebar(mac, child, "Sessions")
            press(mac, child, PARENT)
            wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT)
                 or (enabled("Close inspector") and enabled("Open child Run")
                     and (family - child_ids).issubset(ids("ses_")) and shown(run_id)),
                 "the original embedded parent mounts its draft or retained Run inspector")
            if enabled("Close inspector"):
                press(mac, child, "Close inspector")
            wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT),
                 "returning retains the embedded parent draft")
            show_runs()
            if not enabled("Open child Run"):
                press(mac, child, "Check fresh Run receipt")
            press(mac, child, "Open child Run")
            wait(lambda: shown(run_id) and shown("Terminal result committed"),
                 "re-entry restores the same embedded child Run")
            assert (ids("ses_") & family) == child_ids
            assert arrivals.empty(), "authored start unexpectedly submitted a provider turn"
            session.dock_quit(Mac, binary, child)
            wait(lambda: enabled(session.DISCARD_DRAFTS_AND_QUIT),
                 "explicit Discard for the retained embedded parent draft")
            press(mac, child, session.DISCARD_DRAFTS_AND_QUIT)
            assert child.wait(timeout=25) == 0
            return {"parent": next(iter(family - child_ids)), "child": next(iter(child_ids)),
                    "run": run_id, "size": list(size)}
        except Exception:
            if child.poll() is None:
                with suppress(Exception):
                    screenshot(mac, directory / "fresh-embedded-failed.png", title=TITLE)
            raise
        finally:
            session.stop_owned(child)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path, required=True)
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
    assert not any(binary.is_relative_to(root) for root in roots)
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(roots)]
    sizes = [tuple(map(int, size.split("x"))) for size in (args.size or ["1280x800", "390x760"])]
    fixture = args.runtime_fixture.resolve(strict=True)
    cases = {}
    for width, height in sizes:
        case = f"{width}x{height}"
        print(f"Native fresh Run: named {case}", flush=True)
        daemon = output / f"daemon-{case}"
        with runtime_hosts.daemon(fixture, daemon, mode="--serve-fresh-runs") as (endpoint, _, _):
            cases[case] = drive(binary, output / f"named-{case}", (width, height), sandbox,
                                endpoint, daemon)
    local_cases = {}
    for width, height in sizes:
        case = f"{width}x{height}"
        print(f"Native fresh Run: embedded {case}", flush=True)
        local_cases[case] = embedded(binary, output, (width, height), sandbox, args.embedded_cli)
    write_json(output / "fresh-runs.json", {"outcome": "pass", "revision": manifest["revision"],
                                          "artifactSha256": manifest["artifactSha256"], "cases": cases,
                                          "embedded": local_cases})


if __name__ == "__main__":
    main()
