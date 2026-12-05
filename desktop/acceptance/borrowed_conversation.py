#!/usr/bin/env python3
"""Qualify borrowed Conversation with an isolated Embedded app and loopback daemon."""

import argparse
from contextlib import ExitStack, redirect_stdout
import fcntl
import json
from pathlib import Path
import sys
from time import monotonic

import runtime_hosts
from inspector import press_tab, selected
from loopback_link import interruptible_link
from qualification import BINARY, REPO, check_host, extract, run, write_json
from send_receipt_relay import NamedCreationRecovery, fault_link
import session
from session_provider import serving
from smoke import (COMMAND, KEY_K, KEY_Q, TITLE, brand_visible, deny_profile,
                   toolbar_glyphs_visible, window_dimensions)


HOST = "Build host"
ALTERNATE = "Build host alternate"
LOCAL = "Local editor review"
REMOTE = "Review the daemon workspace"
LOCAL_DRAFT = "Keep this draft on This Mac."
REMOTE_DRAFT = "Keep this draft with the original Build host approval."
ALTERNATE_DRAFT = "Keep this draft with the alternate approval only."
HOLD_REMOTE = "Keep this remote operation running when OChat closes."
QUIT_NAMED_REQUEST = "Quit with an unresolved session request?"
TOKEN_WRITER = "fixture-daemon-conversation"
TOKEN_READER = runtime_hosts.CREDENTIALS["read"]


def write_credential(file, value):
    next_file = file.with_suffix(".next")
    next_file.write_text(value)
    next_file.chmod(0o600)
    next_file.replace(file)


def probe_write_lease(file):
    try:
        fcntl.flock(file, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except BlockingIOError:
        return False
    fcntl.flock(file, fcntl.LOCK_UN)
    return True


def drive(binary, fixture, output, size, sandbox, daemon_endpoint, daemon_dir, set_online,
          provider_endpoint, arrivals, *, cli=None, contended_pairing=False, context_access=False,
          creation_faults=None):
    from library import (activate, choose, choose_session, export_sandbox, in_sidebar,
                         open_shortcut, press, reveal_control, save_transcript)
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery import element_rect
    from test_gallery_desktop_macos import panel_key

    wait = session.wait
    contains = session.transcript_contains
    enabled = session.enabled_button
    run_dir, env, workspace, definition, _, _ = session.setup_run(
        output, provider_endpoint, size, "borrowed", cli=cli
    )
    sandbox = export_sandbox(sandbox, run_dir)
    credential = run_dir / "borrowed-daemon.token"
    write_credential(credential, TOKEN_WRITER)
    child = session.launch(binary, run_dir, env, "borrowed", size, sandbox)
    dimensions = {}
    cold_artwork = {}
    named_quit = {}
    pairing = False
    busy_send_retried = False

    def capture(name):
        bounds = window_dimensions(mac)
        if bounds:
            dimensions[name] = list(bounds)
        screenshot(mac, run_dir / f"{name}.png", title=TITLE)

    def capture_cold_artwork(name, launch):
        started = monotonic()
        capture(f"{name}-initial")
        log = run_dir / f"process-{launch}.log"
        compact = size[0] <= 660
        labels = ("Toggle sidebar", "Search or run a command") if compact else ("Toggle sidebar",)
        png = run_dir / f"{name}.png"

        def painted():
            if "OChat Desktop brand: decoded" not in log.read_text(errors="replace"):
                return False
            capture(name)
            return (brand_visible(mac, png, TITLE, compact=compact)
                    and toolbar_glyphs_visible(mac, png, TITLE, decoded=True, labels=labels))

        wait(painted, "the actual settled cold shell cube and toolbar artwork", child, timeout=5)
        cold_artwork[name] = {"process": child.pid, "observedAfterRouteMs":
                              round((monotonic() - started) * 1000)}

    def host(name):
        in_sidebar(mac, child, "Sessions")
        wait(lambda: session.find(mac, "Runtime host", "AXPopUpButton"),
             "the saved runtime choices in Library", child)
        activate(mac, "Runtime host", "AXPopUpButton")

        def choose_current_option():
            with session.retained(mac, mac.find(TITLE, "Runtime host", "AXList")) as options:
                if not options:
                    return False
                children = mac.children(options)
                try:
                    for option in children:
                        if mac.text(option, "AXTitle") == name:
                            mac.perform(option, "AXPress")
                            return True
                    return False
                finally:
                    for option in children:
                        mac.release(option)

        wait(choose_current_option, f"the named option {name} in the host chooser", child)
        wait(lambda: session.field_equals(mac, "Runtime host", "AXPopUpButton", name)
             and not session.find(mac, "Runtime host", "AXList")
             and session.find(mac, "Search this runtime", "AXTextField"),
             f"authorized Library on {name}", child)

    def show_inspector():
        if not enabled(mac, "Close inspector"):
            press(mac, child, "Session inspector")
        wait(lambda: enabled(mac, "Close inspector"), "the mounted Session inspector", child)

    def show_context():
        show_inspector()
        press_tab(mac, "Recovery")
        wait(lambda: selected(mac, "Recovery") and contains(mac, "Recovery windows are off"),
             "the exact connected session's Recovery status", child)

    def verify_named_identity():
        if size[0] <= 440:
            show_inspector()
            wait(lambda: contains(mac, HOST), "the native Details runtime host", child)
            capture("named-runtime-details")
            press(mac, child, "Close inspector")
        else:
            wait(lambda: contains(mac, HOST), "the native Conversation runtime host", child)

    def open_catalog_conversation(*, readonly):
        press(mac, child, REMOTE)
        wait(lambda: contains(mac, REMOTE) and enabled(mac, "Session inspector"),
             "the exact named conversation", child)
        if readonly:
            wait(lambda: not session.find(mac, "Message", "AXTextArea")
                 and not enabled(mac, "Send"), "read-only composition", child)
        else:
            wait(lambda: session.find(mac, "Message", "AXTextArea"),
                 "the verified named composer", child)

    def open_named_session(name=HOST):
        host(name)
        open_catalog_conversation(readonly=False)

    def browse_as_reader():
        runtime_hosts.activate(mac, child)
        press(mac, child, HOST)
        press(mac, child, "Reconnect")
        wait(lambda: contains(mac, "Read-only access") and enabled(mac, "Browse sessions"),
             "the reader verified on the selected host", child)
        press(mac, child, "Browse sessions")
        wait(lambda: session.field_equals(mac, "Runtime host", "AXPopUpButton", HOST)
             and enabled(mac, REMOTE), "the reverified reader's own catalog", child)

    def pair(name):
        nonlocal pairing
        runtime_hosts.activate(mac, child)
        pairing = True
        runtime_hosts.pair_form(mac, child, credential, daemon_endpoint, name=name)
        wait(lambda: contains(mac, credential.name), "the chosen daemon credential file", child)
        press(mac, child, "Review pairing")
        wait(lambda: session.find(mac, f"Pair {name}")
             and session.focused(mac, "Cancel", "AXButton"),
             f"verified Pair review for {name}", child)
        if name == ALTERNATE and contended_pairing:
            lease = Path(env["HOME"]) / ".ochat" / "desktop" / "runtime-hosts.lock"
            saved = lease.with_suffix(".json")
            with lease.open("rb") as reader:
                fcntl.flock(reader, fcntl.LOCK_SH | fcntl.LOCK_NB)
                original = saved.read_bytes()
                try:
                    press(mac, child, "Confirm pairing")
                    wait(lambda: contains(mac, "Saved profiles are being updated. Try again.")
                         and enabled(mac, "Confirm pairing")
                         and session.find(mac, f"Pair {name}"),
                         "a contended profile save preserves the exact reviewed pairing", child)
                    if saved.read_bytes() != original:
                        raise RuntimeError("Pairing modified the profiles while the read lease was held")
                finally:
                    fcntl.flock(reader, fcntl.LOCK_UN)
            with lease.open("rb") as free:
                wait(lambda: probe_write_lease(free), "the profile lease to be free for retry", child)
        press(mac, child, "Confirm pairing")
        try:
            wait(lambda: contains(mac, f"{name} paired") and session.focused(mac, name, "AXButton"),
                 f"paired authority and focus for {name}", child)
        except RuntimeError as error:
            review = bool(session.find(mac, f"Pair {name}"))
            confirm = enabled(mac, "Confirm pairing")
            paired = contains(mac, f"{name} paired")
            focus = session.focused(mac, name, "AXButton")
            notice = next((message for message in (
                "Saved profiles are being updated. Try again.",
                "Saved profiles are unavailable.",
                "Could not verify the runtime. Check the endpoint and try again.",
                "The host identity changed during review. Close and check it again.",
                "Saved profiles could not be refreshed.",
            ) if contains(mac, message)), None)
            raise RuntimeError(f"{error}; review={review}, confirm={confirm}, "
                               f"paired={paired}, focused={focus}, notice={notice!r}") from error
        pairing = False

    def draft(text):
        return session.field_equals(mac, "Message", "AXTextArea", text)

    def history_way(direction, expected_draft):
        # Entering Sessions and then choosing a different host create distinct visits.
        catalogs = (ALTERNATE, HOST) if direction == "Go back" else (HOST, ALTERNATE)
        for catalog in catalogs:
            in_sidebar(mac, child, direction)
            wait(lambda: session.field_equals(mac, "Runtime host", "AXPopUpButton", catalog)
                 and session.find(mac, "Search this runtime", "AXTextField")
                 and not session.find(mac, "Message", "AXTextArea"),
                 f"the intervening Library visit on {catalog}", child)
        in_sidebar(mac, child, direction)
        wait(lambda: contains(mac, REMOTE) and draft(expected_draft),
             "the exact approval's Conversation history and draft", child)

    def replace_approval():
        replacement = run(fixture, "--repair-approval", env["HOME"], HOST,
                          cwd=run_dir, env=env, timeout=10, capture=True)
        assert "approved replacement verified de novo" in replacement

    def send_remote(index, text):
        nonlocal busy_send_retried
        session.set_field(mac, "Message", "AXTextArea", text)
        admission = daemon_dir / f"provider-request-{index}"
        assert not admission.exists(), "Unexpected provider call before pressing Send"
        press(mac, child, "Send")
        if index == 2:
            def initial_outcome():
                if admission.is_file():
                    return "admitted"
                if (contains(mac, "Message was not sent")
                        and contains(mac, "session lifecycle is already reserved")
                        and enabled(mac, "Send") and draft(text)):
                    return "busy"
                return None

            # This exact host Conflict occurs before the command claims an
            # idempotency key. An unknown outcome must go through Check receipt.
            if wait(initial_outcome, "the first reconnect Send outcome", child, timeout=25) == "busy":
                capture("send-busy-draft-retained")
                assert not admission.exists(), "Rejected Send reached the provider"
                press(mac, child, "Send")
                busy_send_retried = True
        wait(admission.is_file, f"the exact remote provider call {index}", child, timeout=25)
        items = json.loads(admission.read_text())
        user_inputs = [
            content if isinstance(content, str) else "".join(part.get("text", "") for part in content)
            for content in (item["content"] for item in items if item.get("role") == "user")
        ]
        if not user_inputs or user_inputs[-1] != text or user_inputs.count(text) != 1:
            raise RuntimeError("The borrowed runtime did not receive exactly one matching message")

    def release_remote(index):
        (daemon_dir / f"release-{index}").touch()

    def keep_named_creation(phase, same_form):
        panel_key(mac, KEY_Q, COMMAND)
        wait(lambda: contains(mac, QUIT_NAMED_REQUEST)
             and enabled(mac, "Quit OChat")
             and session.focused(mac, "Keep OChat open", "AXButton")
             and not session.find(mac, "Session name", "AXTextField")
             and not session.find(mac, "Create session", "AXButton")
             and not session.find(mac, "Check creation receipt", "AXButton"),
             f"safe Quit focus for the named request {phase}", child, timeout=5)
        capture(f"named-quit-{phase}")
        press(mac, child, "Keep OChat open")
        wait(lambda: not contains(mac, QUIT_NAMED_REQUEST) and same_form(),
             f"Keep returns to the original named Create form {phase}", child, timeout=5)
        named_quit[phase] = {"safeFocus": "Keep OChat open", "sameNamedForm": True}

    try:
        mac = Mac(child.pid, child)
        if creation_faults is None:
            session.connect_local(mac, child, workspace, definition, expected="New session")
            choose_session(mac, child, LOCAL)
            local_output = session.send_message(mac, child, arrivals, "Hold this local operation.")
            local_output.perform(lambda stream: stream.message("Local turn is still running.", finalize=False))
            wait(lambda: contains(mac, "Local turn is still running."), "streaming Embedded work", child)
            session.set_field(mac, "Message", "AXTextArea", LOCAL_DRAFT)
        else:
            wait(lambda: enabled(mac, "New session"), "the initial Sessions view", child)

        pair(HOST)
        if creation_faults is None:
            pair(ALTERNATE)
        host(HOST)
        press(mac, child, "New session")
        if creation_faults is not None:
            session.set_field(mac, "Session name", "AXTextField", "Discard this fixture name")
            press(mac, child, "Cancel")
            wait(lambda: not session.find(mac, "Session name", "AXTextField"),
                 "the first named Create form dismissed", child)
            press(mac, child, "New session")
            wait(lambda: session.field_equals(mac, "Session name", "AXTextField", ""),
                 "the replacement named Create form starts empty", child)
        session.set_field(mac, "Session name", "AXTextField", REMOTE)
        choose(mac, child, "Workspace", "restart.workspace")
        choose(mac, child, "Agent definition", "restart.prompt")
        assert contains(mac, HOST)
        capture("named-new-session")
        press(mac, child, "Create session")
        if creation_faults is not None:
            def original_form():
                return (session.field_equals(mac, "Session name", "AXTextField", REMOTE)
                        and session.field_equals(mac, "Runtime host for new session", "AXPopUpButton", HOST)
                        and session.field_equals(mac, "Workspace", "AXPopUpButton", "restart.workspace")
                        and session.field_equals(mac, "Agent definition", "AXPopUpButton", "restart.prompt"))

            def checking_selection():
                return (creation_faults.create_is_held()
                        and original_form()
                        and contains(mac, f"Checking the selection on {HOST}…")
                        and not enabled(mac, "Create session")
                        and not enabled(mac, "Check creation receipt"))

            def check_ready(steps, notice):
                return (creation_faults.reached(steps)
                        and original_form() and contains(mac, notice)
                        and enabled(mac, "Check creation receipt")
                        and not enabled(mac, "Create session")
                        and not session.find(mac, "Message", "AXTextArea"))

            wait(checking_selection, "the original named Create held before host dispatch", child)
            keep_named_creation("in-flight", checking_selection)
            creation_faults.release_create()
            lost_creation = "Creation outcome unknown"
            wait(lambda: check_ready(1, lost_creation),
                 "committed Create reply lost and Check creation receipt available", child)
            capture("named-create-receipt")
            keep_named_creation("retained", lambda: check_ready(1, lost_creation))
            press(mac, child, "Check creation receipt")
            wait(lambda: check_ready(3, "The host could not confirm the original attachment"),
                 "original Create receipt and lost guarded Attach remain on the same form", child)
            capture("named-attachment-receipt")
            press(mac, child, "Check creation receipt")
        wait(lambda: contains(mac, REMOTE)
             and session.find(mac, "Message", "AXTextArea"), "verified borrowed create", child)
        verify_named_identity()
        capture("named-ready")
        if creation_faults is not None:
            assert creation_faults.reached(5), "Conversation opened before exact Attach recovery"
            assert not enabled(mac, "Check creation receipt"), "Recovered form is still open"
        assert not (daemon_dir / "provider-request-1").exists()
        send_remote(1, "Send exactly this borrowed message from cafés 🧪.")
        release_remote(1)
        wait(lambda: contains(mac, "Borrowed host completed operation 1."),
             "authoritative borrowed transcript", child)
        if creation_faults is not None:
            from session_removal import independent_client

            receipts = creation_faults.evidence(finish=True)
            with independent_client(daemon_endpoint, token=TOKEN_WRITER) as request:
                page = request("session.list", {"limit": 20})
            ids = [row["id"] for row in page["items"] if row["spec"].get("display_name") == REMOTE]
            assert not page.get("next_cursor") and ids == [receipts["events"][0]["session"]], (
                "Expected exactly the original committed Create on the bounded fixture catalog")
            assert arrivals.empty(), "Named Create recovery unexpectedly used the Embedded provider"
            named_quit["singleCommittedSession"] = ids[0]
            capture("named-conversation")
            session.dock_quit(Mac, binary, child)
            assert child.wait(timeout=20) == 0
            return {"size": list(size), "windows": dimensions, "namedCreateQuit": named_quit,
                    "namedCreateAndAttachmentReceipts": receipts}
        session.set_field(mac, "Message", "AXTextArea", REMOTE_DRAFT)
        capture("named-conversation")

        # Both pairings address the same initialized principal and session.
        # The route and draft still belong to their particular saved approval.
        open_named_session(ALTERNATE)
        wait(lambda: draft("") and contains(mac, "Borrowed host completed operation 1."),
             "a second approval reads the same session but has its own draft", child)
        session.set_field(mac, "Message", "AXTextArea", ALTERNATE_DRAFT)
        capture("alternate-approval-conversation")
        open_shortcut(mac, child, f"Open runtime: {ALTERNATE}", size[0])
        wait(lambda: contains(mac, ALTERNATE) and enabled(mac, "Forget profile"),
             "sidebar footer opened the exact alternate approval", child)
        in_sidebar(mac, child, "Go back")
        wait(lambda: draft(ALTERNATE_DRAFT) and not contains(mac, REMOTE_DRAFT),
             "return from runtime management restores only the alternate draft", child)
        history_way("Go back", REMOTE_DRAFT)
        history_way("Go forward", ALTERNATE_DRAFT)
        session.set_field(mac, "Message", "AXTextArea", "")
        history_way("Go back", REMOTE_DRAFT)

        host("This Mac")
        press(mac, child, LOCAL)
        wait(lambda: session.field_equals(mac, "Message", "AXTextArea", LOCAL_DRAFT)
             and contains(mac, "Local turn is still running."), "local text and working operation", child)
        capture("local-conversation")
        session.set_field(mac, "Message", "AXTextArea", "")
        local_output.perform(
            lambda stream: stream.append_text(" Local turn finished independently.", finalize=True)
        )
        local_output.perform(lambda stream: stream.complete())
        local_output.perform(None)
        if not local_output.finished.wait(timeout=5) or local_output.error:
            raise RuntimeError("The independently held local operation did not finish")
        wait(lambda: contains(mac, "Local turn finished independently."), "exact local result", child)

        open_named_session()
        wait(lambda: session.field_equals(mac, "Message", "AXTextArea", REMOTE_DRAFT),
             "the original named approval retains its draft", child)

        if context_access:
            show_context()
            capture("context-connected")

        launcher = "Search or run a command"
        matched_message = f"Open message in {REMOTE} · {HOST}"
        if not context_access:
            panel_key(mac, KEY_K, COMMAND)
            wait(lambda: session.focused(mac, launcher, "AXComboBox"),
                 "named search from the original conversation draft", child)
            for keycode in (14, 7, 0, 8, 17, 37, 16):  # e x a c t l y
                panel_key(mac, keycode)
            wait(lambda: session.field_equals(mac, launcher, "AXComboBox", "exactly")
                 and session.find(mac, matched_message, "AXStaticText"),
                 "saved message on the original named host", child)
            capture("named-launcher-original-message")

        set_online(False)
        if not context_access:
            wait(lambda: not session.find(mac, matched_message, "AXStaticText"),
                 "disconnect retires the previously visible message result", child, timeout=30)
            if session.focused(mac, launcher, "AXComboBox"):
                panel_key(mac, session.RETURN)
                assert not session.find(mac, matched_message, "AXStaticText")
                panel_key(mac, session.KEY_ESCAPE)
            wait(lambda: not session.find(mac, launcher, "AXComboBox"),
                 "unavailable result leaves the original conversation recoverable", child)
        if context_access:
            wait(lambda: contains(mac, "Disconnected")
                 and contains(mac, "Verify access to this session to open this section.")
                 and enabled(mac, "Close inspector"),
                 "the selected Recovery pane reports lost access", child, timeout=30)
            assert not contains(mac, "Recovery windows are off")
            assert not enabled(mac, "Enable recovery windows")
            assert not enabled(mac, "Show checkpoint in history")
            assert not contains(mac, "Borrowed host completed operation 1.")
            capture("context-disconnected")
            press(mac, child, "Close inspector")
        wait(lambda: enabled(mac, "Reconnect") and not session.find(mac, "Message", "AXTextArea")
             and contains(mac, f"Reconnect to {HOST} to view this conversation.")
             and not contains(mac, "Borrowed host completed operation 1."),
             "a physical link failure withholds the conversation", child, timeout=30)
        capture("disconnected-conversation")
        press(mac, child, "Manage connection")
        wait(lambda: contains(mac, HOST) and enabled(mac, "Forget profile")
             and contains(mac, "Reconnect to verify access to this saved runtime."),
             "the original saved profile's native connection details", child)
        capture("managed-original-runtime")
        in_sidebar(mac, child, "Go back")
        wait(lambda: enabled(mac, "Reconnect")
             and contains(mac, f"Reconnect to {HOST} to view this conversation.")
             and not session.find(mac, "Message", "AXTextArea")
             and not contains(mac, "Borrowed host completed operation 1."),
             "Back returns to the same disconnected and fenced conversation", child)
        set_online(True)
        assert not session.find(mac, "Message", "AXTextArea")
        press(mac, child, "Reconnect")
        if context_access:
            wait(lambda: enabled(mac, "Session inspector"),
                 "the inspector after explicit authenticated reconnect", child, timeout=25)
            show_context()
            capture("context-reconnected")
            press(mac, child, "Close inspector")
        wait(lambda: session.field_equals(mac, "Message", "AXTextArea", REMOTE_DRAFT)
             and contains(mac, "Borrowed host completed operation 1."),
             "explicit reattachment restores the exact approval's draft and transcript", child)
        capture("reconnected-conversation")
        if context_access:
            session.set_field(mac, "Message", "AXTextArea", "")
            wait(lambda: draft(""), "the fixture draft is explicitly cleared", child)
            session.dock_quit(Mac, binary, child)
            assert child.wait(timeout=20) == 0
            return {"size": list(size), "windows": dimensions,
                    "recoveryWithheldUntilExplicitReconnect": True,
                    "exactDraftAndOriginalApproval": True}

        send_remote(2, HOLD_REMOTE)
        session.set_field(mac, "Message", "AXTextArea", REMOTE_DRAFT)

        # Another process uses the normal durable store, while this app and its
        # previously admitted HTTP connection remain open and receive no events.
        replace_approval()
        wait(lambda: contains(mac, "This saved approval changed")
             and not session.find(mac, "Message", "AXTextArea")
             and not contains(mac, "Borrowed host completed operation 1.")
             and not enabled(mac, "Reconnect"),
             "quiet old view fenced before republishing new data", child, timeout=5)
        if size[0] <= 660:
            press(mac, child, "Toggle sidebar")
        assert not session.find(mac, f"Recent session: {REMOTE}", "AXButton")
        assert not session.find(mac, f"Open runtime: {HOST}", "AXButton")
        if size[0] <= 660:
            press(mac, child, "Close")
        capture("revoked-conversation")

        write_credential(credential, TOKEN_READER)
        # The replacement approval has no verified catalog connection yet.
        browse_as_reader()
        open_catalog_conversation(readonly=True)
        wait(lambda: contains(mac, "Borrowed host completed operation 1."),
             "the new reader verifies the retained transcript independently", child)
        assert not contains(mac, REMOTE_DRAFT)
        capture("read-only-conversation")
        if size[0] >= 1280:
            wait(lambda: enabled(mac, "Close inspector"),
                 "the wide Details inspector opened without interaction", child)
        else:
            show_inspector()
        wait(lambda: contains(mac, "Model configuration")
             and contains(mac, "synthetic")
             and not contains(mac, "Reading host configuration…"),
             "the named reader's settled, authorized model configuration", child)
        assert not session.find(mac, "Next request model", "AXPopUpButton")
        capture("read-only-configuration")
        press(mac, child, "Close inspector")

        session.dock_quit(Mac, binary, child)
        wait(lambda: contains(mac, "Quit with unsaved drafts?")
             and session.focused(mac, "Keep OChat open", "AXButton"),
             "Quit custody is the previous private draft alone", child)
        press(mac, child, session.DISCARD_DRAFTS_AND_QUIT)
        assert child.wait(timeout=20) == 0
        release_remote(2)

        child = session.launch(binary, run_dir, env, "reopen", size, sandbox)
        mac = Mac(child.pid, child)
        wait(lambda: contains(mac, "Previous conversation") and enabled(mac, "Reconnect")
             and not contains(mac, "Borrowed host completed operation 1.")
             and not session.find(mac, "Message", "AXTextArea"),
             "cold Named restoration waits for the original approval's explicit connection", child)
        capture_cold_artwork("cold-named-recovery", "reopen")
        # Keep this process's Library-only revocation test independent of any
        # borrowed Conversation. The final relaunch takes the reconnect action.
        press(mac, child, "Dismiss")
        browse_as_reader()
        press(mac, child, f"Manage {REMOTE}")
        wait(lambda: contains(mac, "Browsing only on this host.")
             and contains(mac, "This approval cannot view projects or collections.")
             and session.focused(mac, "Close session settings", "AXButton"),
             "the actual scoped reader is browse-only", child)
        for control in ("Attach to edit", "Save details", "Start session", "Stop session", "Detach"):
            assert not enabled(mac, control), control
        capture("read-only-manage-session")
        reveal_control(mac, child, "Export text")
        text = save_transcript(mac, child, run_dir)
        assert "Borrowed host completed operation 1." in text
        assert text.count(HOLD_REMOTE) == 1, "Expected one committed message after reconnect"
        assert all(draft not in text for draft in (LOCAL_DRAFT, REMOTE_DRAFT, ALTERNATE_DRAFT))
        replace_approval()
        wait(lambda: contains(mac, "Session unavailable")
             and contains(mac, "Verify the saved host and account to inspect this session.")
             and not session.find(mac, "Session name", "AXTextField")
             and not enabled(mac, "Export text")
             and session.focused(mac, "Close session settings", "AXButton"),
             "a quiet approval replacement fences the open read-only form", child, timeout=5)
        with session.retained(mac, mac.wait_find(TITLE, "Close session settings", "AXButton")) as close:
            _, close_y, _, close_height = element_rect(mac, close)
        with session.retained(mac, mac.wait_find(
            TITLE, "Verify the saved host and account to inspect this session."
        )) as guidance:
            _, text_y, _, text_height = element_rect(mac, guidance)
        assert text_height > 0 and text_y >= close_y + close_height + 20, (
            close_y, close_height, text_y, text_height
        )
        capture("revoked-manage-session")
        press(mac, child, "Close session settings")
        browse_as_reader()
        query = "Borrowed host completed operation 1"
        session.set_field(mac, "Search this runtime", "AXTextField", query)
        wait(lambda: session.focused(mac, "Search this runtime", "AXTextField")
             and session.field_equals(mac, "Search this runtime", "AXTextField", query),
             "the visible Library search owns the full query", child)
        panel_key(mac, session.RETURN)
        with session.retained(mac, mac.wait_find(TITLE, "Preview match:", "AXButton", contains=True)) as match:
            mac.perform(match, "AXPress")
        wait(lambda: enabled(mac, "Open in conversation"), "verified cold Library search preview", child)
        capture("library-before-revocation")
        replace_approval()
        wait(lambda: contains(mac, "This saved approval changed")
             and not enabled(mac, "Open in conversation")
             and not contains(mac, "Borrowed host completed operation 1."),
             "a quiet Library-only revocation retires search results and preview", child, timeout=5)
        capture("library-after-revocation")
        in_sidebar(mac, child, "Runtime hosts")
        wait(lambda: session.find(mac, "Pair runtime", "AXButton"),
             "leave the retired Library entry for the Runtime hosts surface", child)
        in_sidebar(mac, child, "Go back")
        wait(lambda: contains(mac, "This saved approval changed")
             and not enabled(mac, REMOTE) and not enabled(mac, "Open in conversation")
             and not contains(mac, "Borrowed host completed operation 1."),
             "Back rejects the original retired Library approval", child, timeout=5)
        capture("library-history-retired-approval")
        browse_as_reader()
        open_catalog_conversation(readonly=True)
        wait(lambda: contains(mac, "Borrowed host completed operation 2."),
             "the independently owned remote turn completed after app Quit", child, timeout=25)
        assert {path.name for path in daemon_dir.glob("provider-request-*")} == {
            "provider-request-1", "provider-request-2",
        }, "Unexpected additional remote operation"
        capture("retained-after-quit")
        session.dock_quit(Mac, binary, child)
        assert child.wait(timeout=20) == 0

        previous_pid = child.pid
        child = session.launch(binary, run_dir, env, "cold-named", size, sandbox)
        mac = Mac(child.pid, child)
        wait(lambda: contains(mac, "Previous conversation") and enabled(mac, "Reconnect")
             and not contains(mac, "Borrowed host completed operation 2.")
             and not session.find(mac, "Message", "AXTextArea"),
             "the original conversation is fenced on the fresh process", child)
        assert child.pid != previous_pid
        press(mac, child, "Reconnect")
        wait(lambda: contains(mac, REMOTE)
             and contains(mac, "Borrowed host completed operation 2.")
             and enabled(mac, "Session inspector")
             and not session.find(mac, "Message", "AXTextArea")
             and not enabled(mac, "Send"),
             "explicit reconnect opens the exact retained Named conversation without write access",
             child, timeout=25)
        assert not contains(mac, REMOTE_DRAFT)
        assert {path.name for path in daemon_dir.glob("provider-request-*")} == {
            "provider-request-1", "provider-request-2",
        }, "Cold Named replay started an unexpected operation"
        capture_cold_artwork("cold-named-read-only", "cold-named")
        session.dock_quit(Mac, binary, child)
        assert child.wait(timeout=20) == 0
    except Exception:
        if child.poll() is None and not pairing:
            try:
                capture("failed-drive")
                with (run_dir / "failed-accessibility.txt").open("w") as report:
                    with redirect_stdout(report):
                        mac.dump(TITLE)
            except Exception as capture_error:
                print(f"Could not capture failed drive: {capture_error}", file=sys.stderr)
        raise
    finally:
        if creation_faults is not None:
            creation_faults.cancel_create_hold()
        session.stop_owned(child)
        if creation_faults is not None:
            write_json(run_dir / "named-create-quit.json", named_quit)
            write_json(run_dir / "named-create-recovery-wire.json", creation_faults.evidence())

    case = {
        "requestedContentSize": list(size), "windowDimensions": dimensions,
        "guardedBorrowedCreateAndOpen": True, "localTurnAndDraft": True,
        "physicalLinkLossAndExplicitReconnect": True, "liveRevocationAndFreshReader": True,
        "manageOriginalProfileAndReturn": True, "revokedSidebarFenced": True,
        "sameReferenceApprovalHistoryAndDrafts": True, "quietLibraryOnlyRevocation": True,
        "retiredLibraryHistoryRejected": True, "coldNamedReconnect": True,
        "coldShellArtwork": cold_artwork,
        "borrowedOperationSurvivedQuit": True, "readOnlyTranscriptExport": True,
        "readOnlyManageAndQuietApprovalFence": True,
        "authorizedReadOnlyModelConfiguration": True,
        "openedDetailsAutomatically": size[0] >= 1280,
        "busyPairingRetainedReviewAndRetry": contended_pairing,
        "busySendRetriedAfterReconnect": busy_send_retried,
    }
    return case


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path,
                        help="Use this already-built local OChat CLI to initialize the fixture")
    parser.add_argument("--size", action="append")
    parser.add_argument("--contended-pairing", action="store_true",
                        help="Hold the real profile read lease through the first alternate confirmation")
    parser.add_argument("--context-access", action="store_true",
                        help="Check named Recovery status before link loss and after reconnect")
    parser.add_argument("--lost-create-and-attach", action="store_true",
                        help="Check safe Quit and recover the original named Create and Attach receipts")
    args = parser.parse_args()
    if args.lost_create_and_attach and (args.context_access or args.contended_pairing):
        parser.error("--lost-create-and-attach is a separate case from --context-access and --contended-pairing")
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
        with ExitStack() as resources:
            daemon_endpoint, server_id, _ = resources.enter_context(
                runtime_hosts.daemon(fixture, daemon_dir, mode="--serve-conversation"))
            faults = None
            if args.lost_create_and_attach:
                faults = NamedCreationRecovery(name=REMOTE, server_id=server_id, hold_create=True)
                daemon_endpoint, _ = resources.enter_context(
                    fault_link(daemon_endpoint, faults=faults, reject=faults.reject))
                resources.callback(faults.cancel_create_hold)
            endpoint, set_online = resources.enter_context(interruptible_link(daemon_endpoint))
            provider_endpoint, arrivals = resources.enter_context(serving())
            cases.append(drive(binary, fixture, output, size, sandbox, endpoint, daemon_dir,
                               set_online, provider_endpoint, arrivals, cli=args.embedded_cli,
                               contended_pairing=args.contended_pairing, context_access=args.context_access,
                               creation_faults=faults))
    write_json(output / "borrowed-conversation.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
