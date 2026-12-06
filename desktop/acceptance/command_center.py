"""The installed command-center journey through an owned named runtime."""

from contextlib import redirect_stdout
import json
from pathlib import Path
import platform

from borrowed_conversation import write_credential
from conversation_input import provider_requests, request_users
from library import choose, choose_session, in_sidebar, press
from loopback_link import interruptible_link
import runtime_hosts
import session
from smoke import TITLE, retry_missing_ax_enabled, window_dimensions


HOST = "Command center fixture"
PRINCIPAL = "pri_named_fixture"
FIRST = "Verify the command center"
SECOND = "Review a separate session"
DRAFT = "Keep this draft in the command-center session."
OTHER_DRAFT = "Keep this draft in the second session."
HISTORY = "Create the command-center history receipts."
CANCEL = "Hold this exact turn until I cancel."
APPROVAL = "Review one exact tool offer."
OLDER_RECEIPT = "Command center history receipt 01."
LATEST_RECEIPT = "Command center history receipt 33."
TOOL = "append_to_file"


def terminal_evidence(report, pending):
    rows = {row["session"]["spec"]["display_name"]: row for row in report["sessions"]}
    assert len(report["sessions"]) == 2 and rows.keys() == {FIRST, SECOND}, rows.keys()
    primary, other = rows[FIRST], rows[SECOND]
    summary, events = primary["session"], primary["events"]
    session_id = summary["id"]
    assert session_id != other["session"]["id"] and not other["events"]
    assert summary["creator"] == other["session"]["creator"] == PRINCIPAL
    assert summary["observed_state"]["type"] == "idle" and "active_operation" not in summary
    assert all(event["session_id"] == session_id for event in events)
    assert not any(event["kind"] in {"operation.failed", "operation.interrupted"} for event in events)
    starts = [event for event in events if event["kind"] == "operation.started"]
    finishes = [event for event in events if event["kind"] == "operation.completed"]
    started = [event["payload"]["id"] for event in starts]
    completed = [event["payload"]["id"] for event in finishes]
    cancelled = [event["payload"]["id"] for event in events if event["kind"] == "operation.cancelled"]
    assert len(started) == len(set(started)) == 3, started
    assert completed == [started[0], started[2]] and cancelled == [started[1]], (completed, cancelled)
    offered, = [event for event in events if event["kind"] == "permission.requested"]
    denied, = [event for event in events if event["kind"] == "permission.resolved"]
    offer, resolution = offered["payload"], denied["payload"]
    assert pending["session"]["id"] == session_id and pending["session"]["creator"] == PRINCIPAL
    assert pending["operation"]["id"] == started[2]
    assert pending["operation"]["generation"] == summary["generation"] == offer["generation"]
    assert pending["permission"] == offer
    match_keys = ("id", "session_id", "call_id", "tool_name", "generation", "operation_id", "invocation_id")
    assert all(offer.get(key) == resolution.get(key) for key in match_keys)
    assert (offer["session_id"], offer["call_id"], offer["tool_name"], offer["state"]) == (
        session_id, "permission-call-3", TOOL, "pending"
    )
    if "operation_id" in offer:
        assert offer["operation_id"] == started[2]
    assert resolution["state"] == "denied"
    assert resolution["resolution"]["choice"] == "deny"
    assert resolution["resolution"]["principal_id"] == PRINCIPAL
    sequence = [starts[2]["sequence"], offered["sequence"], denied["sequence"], finishes[1]["sequence"]]
    assert all(int(a) < int(b) for a, b in zip(sequence, sequence[1:]))
    assert int(sequence[-1]) <= int(summary["latest_event_sequence"])
    assert report["deniedToolExecuted"] is False
    return {"session": session_id, "secondSession": other["session"]["id"],
            "cancelledOperation": started[1], "permissionOperation": started[2], "permission": offer["id"],
            "terminalRevision": summary["revision"], "terminalCursor": summary["latest_event_sequence"]}


def drive(binary, output, provider_endpoint, arrivals, size, sandbox, *, fixture, cli):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    run_dir, env, workspace, definition, *_ = session.setup_run(
        output, provider_endpoint, size, "command-center", cli=cli
    )
    daemon_dir = run_dir / "daemon"
    credential = run_dir / "fixture.token"
    write_credential(credential, "fixture-daemon-inputs")
    measured = {}
    with runtime_hosts.daemon(fixture, daemon_dir, mode="--serve-command-center") as daemon:
        daemon_endpoint, server, control = daemon
        with interruptible_link(daemon_endpoint) as (endpoint, set_online):
            child = session.launch(binary, run_dir, env, "named", size, sandbox)
            mac = None

            def capture(name):
                measured[name] = list(window_dimensions(mac))
                screenshot(mac, run_dir / f"{name}.png", title=TITLE)

            def contains(text):
                return session.transcript_contains(mac, text)

            def visible(label):
                return session.enabled_button(mac, label)

            def wait_for(predicate, description):
                return session.wait(predicate, description, child)

            def check_draft(value):
                return session.field_equals(mac, "Message", "AXTextArea", value)

            def saved_approval():
                profiles_file = Path(env["HOME"]) / ".ochat/desktop/runtime-hosts.json"
                if not profiles_file.is_file():
                    return None
                profile, = json.loads(profiles_file.read_text())["payload"]["profiles"]
                assert (profile["server"], profile["principal"], profile["authentication_kind"]) == (
                    server, PRINCIPAL, "synthetic.bearer"
                )
                descriptor = profile["descriptor"]["payload"]
                assert (descriptor["name"], descriptor["endpoint"]) == (HOST, endpoint)
                return profile["approval"]

            def library():
                in_sidebar(mac, child, "Sessions")
                wait_for(lambda: session.find(mac, "Runtime host", "AXPopUpButton"), "Library host chooser")
                if not session.field_equals(mac, "Runtime host", "AXPopUpButton", HOST):
                    choose(mac, child, "Runtime host", HOST)
                wait_for(lambda: session.field_equals(mac, "Runtime host", "AXPopUpButton", HOST)
                         and session.find(mac, "Search this runtime", "AXTextField"), "named Library")

            def search(text):
                session.set_field(mac, "Search this runtime", "AXTextField", text)
                wait_for(lambda: session.field_equals(mac, "Search this runtime", "AXTextField", text)
                         and session.focused(mac, "Search this runtime", "AXTextField"), "native search query ownership")
                panel_key(mac, session.RETURN)

            def reopen(name, draft):
                def ready_catalog_row():
                    # The count witnesses a ready, unsearched page with both fixture sessions.
                    # The native text field can already be empty before Return is handled.
                    if not (session.field_equals(mac, "Runtime host", "AXPopUpButton", HOST)
                            and session.find(mac, "Session library", "AXHeading")
                            and session.find(mac, "2", "AXStaticText")
                            and session.field_equals(mac, "Search this runtime", "AXTextField", "")
                            and not session.find(mac, "Conversation matches", "AXHeading")):
                        return None
                    with session.retained(mac, mac.find(TITLE, name, "AXButton")) as row:
                        if row and session.enabled(mac, row):
                            return mac.retain(row)
                    return None

                with retry_missing_ax_enabled():
                    row = wait_for(ready_catalog_row, f"the ready named catalog row for {name}")
                with session.retained(mac, row):
                    print("AX_PRESS", name, flush=True)
                    mac.perform(row, "AXPress")
                wait_for(lambda: session.find(mac, name, "AXStaticText")
                         and session.find(mac, "Message", "AXTextArea"), f"the mounted Conversation for {name}")
                wait_for(lambda: check_draft(draft), f"{name} with its own draft")

            def submit(index, text):
                file = f"provider-request-{index}"
                assert not (daemon_dir / file).exists()
                session.set_field(mac, "Message", "AXTextArea", text)
                press(mac, child, "Send")
                wait_for(lambda: (daemon_dir / file).is_file(), f"admission of {text}")
                assert list(request_users(provider_requests(daemon_dir)[file]))[-1:] == [text]

            pairing = True
            try:
                mac = Mac(child.pid, child)
                session.connect_local(mac, child, workspace, definition, expected="New session")
                runtime_hosts.activate(mac, child)
                runtime_hosts.pair_form(mac, child, credential, endpoint, name=HOST)
                press(mac, child, "Review pairing")
                wait_for(lambda: session.focused(mac, "Cancel", "AXButton"), "verified pairing safety focus")
                press(mac, child, "Confirm pairing")
                approval = wait_for(lambda: contains(f"{HOST} paired") and saved_approval(),
                                    "the exact persisted host, principal and approval")
                pairing = False
                capture("paired-runtime")
                library()
                choose_session(mac, child, FIRST, "restart.workspace", "restart.prompt")
                submit(1, HISTORY)
                wait_for(lambda: contains("Turn completed") and contains(LATEST_RECEIPT), "seed history completed")
                session.set_field(mac, "Message", "AXTextArea", DRAFT)
                wait_for(lambda: check_draft(DRAFT), "the first private draft")
                library()
                choose_session(mac, child, SECOND, "restart.workspace", "restart.prompt")
                assert check_draft("")
                session.set_field(mac, "Message", "AXTextArea", OTHER_DRAFT)
                wait_for(lambda: check_draft(OTHER_DRAFT), "the second private draft")

                library()
                search(LATEST_RECEIPT)
                with session.retained(mac, mac.wait_find(TITLE, "Preview match:", "AXButton", contains=True)) as match:
                    mac.perform(match, "AXPress")
                wait_for(lambda: visible("Open in conversation") and contains(LATEST_RECEIPT), "host search preview")
                capture("library-search-preview")
                press(mac, child, "Open in conversation")
                wait_for(lambda: contains(FIRST) and check_draft(DRAFT), "exact matched Conversation and draft")
                press(mac, child, "Go back")
                wait_for(lambda: session.field_equals(mac, "Runtime host", "AXPopUpButton", HOST)
                         and session.find(mac, "Conversation matches", "AXHeading")
                         and session.field_equals(mac, "Search this runtime", "AXTextField", LATEST_RECEIPT),
                         "the original named transcript search after Back")
                search("")
                reopen(SECOND, OTHER_DRAFT)
                library()
                reopen(FIRST, DRAFT)

                session.scroll_to_history_controls(mac, child, "Load older history")
                assert not contains(OLDER_RECEIPT)
                press(mac, child, "Load older history")
                wait_for(lambda: visible("Jump to latest") and contains(OLDER_RECEIPT), "independent older history page")
                assert not contains(LATEST_RECEIPT)
                capture("older-history")
                press(mac, child, "Jump to latest")
                wait_for(lambda: not visible("Jump to latest") and contains(LATEST_RECEIPT), "original bounded tail")

                submit(2, CANCEL)
                press(mac, child, "Cancel operation")
                wait_for(lambda: contains("Turn cancelled") and not visible("Cancel operation"), "authoritative cancel")
                (daemon_dir / "release-2").touch()
                session.set_field(mac, "Message", "AXTextArea", DRAFT)
                wait_for(lambda: check_draft(DRAFT), "the private draft before link loss")
                set_online(False)
                wait_for(lambda: visible("Reconnect") and not session.find(mac, "Message", "AXTextArea")
                         and not contains(LATEST_RECEIPT), "broken HTTP link fences named transcript and draft")
                capture("named-link-lost")
                set_online(True)
                assert not session.find(mac, "Message", "AXTextArea")
                press(mac, child, "Reconnect")
                wait_for(lambda: contains(FIRST) and contains(LATEST_RECEIPT)
                         and check_draft(DRAFT) and saved_approval() == approval,
                         "same named approval and private draft after explicit reconnect")
                capture("named-reconnected")

                submit(3, APPROVAL)
                wait_for(lambda: contains("Tool permission requested") and contains(TOOL) and visible("Deny"),
                         "the actual named tool offer")
                press(mac, child, "Scope and request details")
                wait_for(lambda: contains("Allow once applies to this invocation."), "the authority of the exact offer")
                control("read-offer")
                pending = daemon_dir / "offer.json"
                wait_for(pending.is_file, "independent host readback of the still-pending permission")
                capture("permission-scope")
                press(mac, child, "Deny")
                wait_for(lambda: contains("Tool permission denied") and contains("Turn completed")
                         and not visible("Deny"), "resolved permission and terminal named turn")
                capture("permission-denied")
                assert arrivals.empty(), "The Embedded provider was unexpectedly invoked"
                session.dock_quit(Mac, binary, child)
                wait_for(lambda: contains("Quit with unsaved drafts?") and session.focused(mac, "Keep OChat open", "AXButton"),
                         "safe default for the remaining isolated draft")
                press(mac, child, session.DISCARD_DRAFTS_AND_QUIT)
                assert child.wait(timeout=20) == 0, "The installed command center did not quit normally"
            except Exception:
                if mac is not None and child.poll() is None and not pairing:
                    try:
                        with (run_dir / "failed-accessibility.txt").open("w") as report, redirect_stdout(report):
                            mac.dump(TITLE)
                        capture("failed-command-center")
                    except Exception as diagnostic:
                        print(f"Unable to capture command-center failure: {diagnostic}")
                raise
            finally:
                session.stop_owned(child)

        control("read-terminal")
        control()
        terminal = daemon_dir / "terminal.json"
        evidence = terminal_evidence(json.loads(terminal.read_text()), json.loads(pending.read_text()))
        requests = provider_requests(daemon_dir)
        assert set(requests) == {f"provider-request-{index}" for index in range(1, 5)}, requests.keys()
        assert list(request_users(requests["provider-request-4"]))[-1:] == [APPROVAL]
        assert not any(text in {DRAFT, OTHER_DRAFT} for request in requests.values() for text in request_users(request))

    return {"contentSize": list(size), "measuredWindows": measured,
            "macOS": platform.mac_ver()[0], "architecture": platform.machine(),
            "server": server, "principal": PRINCIPAL, "approval": approval,
            "terminal": evidence, "providerCalls": len(requests), "normalExit": True}
