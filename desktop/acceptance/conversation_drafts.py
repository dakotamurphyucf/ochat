"""Exercise the installed Keep and Discard lifecycle against disposable sessions."""

import json
from pathlib import Path

import session
from smoke import COMMAND, TITLE


TEXT = "  Keep cafés 🧪 before leaving.\nKeep this exact second line.  \n"
SELECTED = "cafés 🧪"
MESSAGE, ROLE = "Message", "AXTextArea"
QUIT_TITLE = "Quit with unsaved drafts?"
KEEP = "Keep drafts and quit"
DISCARD = "Discard drafts and quit"
SELECT_ALL, BACKSPACE = 0, 51


def route_identity(run_dir, environment, origin):
    home = run_dir / "home"
    assert Path(environment["HOME"]) == home and not home.is_symlink()
    checkpoint = home / ".ochat" / "desktop" / "workbench-route.json"
    payload = json.loads(checkpoint.read_text())["payload"]
    assert payload["route"] == "conversation", payload
    target = payload["session"]
    assert target["origin"] == origin and target["identity"] and target["generation"] >= 0, target
    assert all(target["reference"].values()), target
    return target


def confirm(mac, child, binary, label):
    from test_agent_chat import Mac

    session.dock_quit(Mac, binary, child)
    session.wait(lambda: session.transcript_contains(mac, QUIT_TITLE)
                 and session.focused(mac, "Keep OChat open", "AXButton")
                 and session.enabled_button(mac, label),
                 "safe focus and the explicit draft decision", child)
    mac.press(TITLE, label)
    assert child.wait(timeout=20) == 0, "Draft decision did not exit OChat normally"


def round_trip(binary, run_dir, environment, size, sandbox, child, mac, *,
               origin, reconnect, assert_no_send, clear_restored=False,
               before_keep=None, after_restore=None):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection, utf16

    def capture(name, app):
        screenshot(app, run_dir / f"checkpoint-{name}.png", title=TITLE)

    start = utf16(TEXT[:TEXT.index(SELECTED)])
    length = utf16(SELECTED)
    selection = Selection(mac)
    session.set_field(mac, MESSAGE, ROLE, TEXT)
    session.wait(lambda: session.field_equals(mac, MESSAGE, ROLE, TEXT),
                 "exact unsent checkpoint fixture bytes", child)
    with session.retained(mac, mac.wait_find(TITLE, MESSAGE, ROLE)) as editor:
        selection.set(editor, start, length)
        before = selection.expect(editor, SELECTED, start, length)
    if before_keep:
        before_keep(mac, child)
    capture("before-keep", mac)
    original_pid = child.pid
    confirm(mac, child, binary, KEEP)
    identity = route_identity(run_dir, environment, origin)
    assert_no_send()

    restored = session.launch(binary, run_dir, environment, "checkpoint-restored", size, sandbox)
    try:
        assert restored.pid != original_pid
        readmitted = Mac(restored.pid, restored)
        reconnect(readmitted, restored)
        session.wait(lambda: session.field_equals(readmitted, MESSAGE, ROLE, TEXT)
                     and session.transcript_contains(readmitted, "Draft restored from this Mac"),
                     "readmitted exact saved draft and recovery status", restored)
        with session.retained(readmitted, readmitted.wait_find(TITLE, MESSAGE, ROLE)) as editor:
            after = Selection(readmitted).expect(editor, SELECTED, start, length)
        assert after == before
        if after_restore:
            after_restore(readmitted, restored)
        assert_no_send()
        capture("restored", readmitted)
        if clear_restored:
            with session.retained(readmitted, readmitted.wait_find(TITLE, MESSAGE, ROLE)) as editor:
                readmitted.set(editor, "AXFocused", readmitted.true)
                session.wait(lambda: session.focused(readmitted, MESSAGE, ROLE),
                             "focus on the restored composer", restored)
                panel_key(readmitted, SELECT_ALL, COMMAND)
                Selection(readmitted).expect(editor, TEXT, 0, utf16(TEXT))
                panel_key(readmitted, BACKSPACE)
            session.wait(lambda: session.field_equals(readmitted, MESSAGE, ROLE, ""),
                         "the restored composer cleared by the keyboard", restored)
            assert_no_send()
        confirm(readmitted, restored, binary, KEEP if clear_restored else DISCARD)
        assert route_identity(run_dir, environment, origin) == identity
    finally:
        session.stop_owned(restored)

    final_phase = "checkpoint-cleared" if clear_restored else "checkpoint-discarded"
    discarded = session.launch(binary, run_dir, environment, final_phase, size, sandbox)
    try:
        assert discarded.pid not in (original_pid, restored.pid)
        readmitted = Mac(discarded.pid, discarded)
        reconnect(readmitted, discarded)
        session.wait(lambda: session.field_equals(readmitted, MESSAGE, ROLE, "")
                     and session.enabled_button(readmitted, "Send") is False,
                     "the composer opens empty after the explicit Quit decision", discarded)
        assert not session.transcript_contains(readmitted, "Draft restored from this Mac")
        assert_no_send()
        capture("cleared" if clear_restored else "discarded", readmitted)
        session.dock_quit(Mac, binary, discarded)
        assert discarded.wait(timeout=20) == 0, "Empty composer did not quit normally"
        assert route_identity(run_dir, environment, origin) == identity
        assert_no_send()
    finally:
        session.stop_owned(discarded)
    return {"origin": origin, "session": identity, "size": list(size),
            "processes": [original_pid, restored.pid, discarded.pid],
            "selection": after, "providerRequestsDuringRecovery": 0,
            "exactDraftRestored": True, "discardRetiredDraft": not clear_restored,
            "keepRetiredClearedDraft": clear_restored}


def drive_embedded(binary, output, endpoint, arrivals, size, sandbox, *, cli=None):
    from test_agent_chat import Mac

    run_dir, environment, workspace, definition, *_ = session.setup_run(
        output, endpoint, size, "embedded-checkpoint", cli=cli)
    child = session.launch(binary, run_dir, environment, "checkpoint-original", size, sandbox)
    reply = "Embedded draft checkpoint fixture reply."
    try:
        mac = Mac(child.pid, child)
        session.create_first_session(mac, child, workspace, definition, run_dir)
        stream = session.send_message(mac, child, arrivals, "Seed the disposable reading transcript.")
        stream.perform(lambda provider: provider.message(reply, finalize=True))
        stream.perform(lambda provider: provider.complete())
        stream.perform(None)

        def settled_seed_turn():
            if not (session.transcript_contains(mac, reply)
                    and session.transcript_contains(mac, "Turn completed")
                    and session.field_equals(mac, MESSAGE, ROLE, "")):
                return False
            with session.retained(mac, mac.find(TITLE, "Send", "AXButton")) as send:
                return bool(send) and not session.enabled(mac, send)

        session.wait(settled_seed_turn, "the completed seed turn and cleared composer", child)

        def reconnect(app, process):
            session.wait(lambda: session.transcript_contains(app, "Saved history")
                         and session.transcript_contains(app, reply)
                         and not session.find(app, MESSAGE, ROLE)
                         and session.enabled_button(app, "Connect This Mac"),
                         "cold Embedded read-only history before explicit admission", process)
            session.configure_local(app, process, workspace, definition)
            session.wait(lambda: session.transcript_contains(app, "Pinned agent definition")
                         and session.transcript_contains(app, reply)
                         and session.find(app, MESSAGE, ROLE)
                         and not session.transcript_contains(app, "Saved history"),
                         "the same Embedded conversation readmitted for writing", process)

        def assert_no_send():
            assert arrivals.empty(), "Reopening or discarding sent another Embedded message"

        return round_trip(binary, run_dir, environment, size, sandbox, child, mac,
                          origin="embedded", reconnect=reconnect, assert_no_send=assert_no_send,
                          clear_restored=size[0] <= 510)
    finally:
        session.stop_owned(child)
