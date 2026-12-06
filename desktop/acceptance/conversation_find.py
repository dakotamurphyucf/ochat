"""Check selected-conversation Find with real pages on a loopback runtime."""

from inspector import CLOSE as CLOSE_INSPECTOR, TRIGGER as INSPECTOR, press_tab, selected
from session import (RETURN, connect_local, create_saved, dock_quit, enabled_button, field_equals,
                     focused, launch, open_library, open_saved, retained, scroll_to_history_controls,
                     send_message, set_field, setup_run, stop_owned, transcript_contains)
from smoke import COMMAND, KEY_K, TITLE, find, wait

FIRST = "Verify the attached review"
SECOND = "The other review"
FIND = "Find in conversation"
QUERY = "CAFÉ exact occurrence"
ORIGINAL = "Café exact occurrence"
DEVELOPER = "Read only the isolated acceptance fixture."
OLD = "The earlier verified result"
NEW = "The latest verified result"
FOREIGN = "A different session result"
DRAFT = "Retain my composer selection 🧪"
SELECTION = (10, 8)


def completed_turn(mac, child, arrivals, prompt, messages, expected):
    turn = send_message(mac, child, arrivals, prompt)

    def complete(stream):
        for message in messages:
            stream.message(message, finalize=True)
        stream.complete()

    turn.perform(complete)
    turn.perform(None)
    wait(lambda: find(mac, "Turn completed") and transcript_contains(mac, expected),
         "the completed durable turn", child, timeout=30)


def close_inspector(mac, child):
    if enabled_button(mac, CLOSE_INSPECTOR):
        mac.press(TITLE, CLOSE_INSPECTOR)
        wait(lambda: not find(mac, CLOSE_INSPECTOR, "AXButton"),
             "the closed inspector", child)


def stop_fixture_session(mac, child):
    mac.press(TITLE, INSPECTOR)
    wait(lambda: enabled_button(mac, "Stop session"), "the current session's Stop action", child)
    mac.press(TITLE, "Stop session")
    wait(lambda: enabled_button(mac, "Confirm stop"), "the exact session's stop confirmation", child)
    mac.press(TITLE, "Confirm stop")
    wait(lambda: enabled_button(mac, "Start stopped session"),
         "release of the default same-prompt/workspace runtime quota", child)
    close_inspector(mac, child)


def open_header(mac, child):
    mac.press(TITLE, FIND)
    wait(lambda: focused(mac, FIND, "AXTextField"), "the focused search field", child)


def drive(binary, output, endpoint, arrivals, dimensions, sandbox, *, cli=None):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery import element_rect
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection

    def y_position(mac, label):
        with retained(mac, mac.find(TITLE, label, "AXStaticText", contains=True)) as node:
            return element_rect(mac, node)[1] if node else None

    run_dir, environment, workspace, definition, _, _ = setup_run(
        output, endpoint, dimensions, "conversation-find", cli=cli)
    child = launch(binary, run_dir, environment, "initial", dimensions, sandbox)
    try:
        mac = Mac(child.pid, child)
        connect_local(mac, child, workspace, definition, expected="New session")
        create_saved(mac, child, SECOND)
        close_inspector(mac, child)
        completed_turn(mac, child, arrivals, "Complete the independent review.",
                       [f"{FOREIGN}. {ORIGINAL}."], FOREIGN)
        stop_fixture_session(mac, child)
        open_library(mac, child)
        create_saved(mac, child, FIRST)
        close_inspector(mac, child)
        completed_turn(mac, child, arrivals, "Populate the bounded conversation window.",
                       [f"{OLD}. {ORIGINAL}."]
                       + [f"History marker {index:02}." for index in range(1, 33)]
                       + [f"{NEW}. {ORIGINAL}."], NEW)

        scroll_to_history_controls(mac, child, "Load older history")
        wait(lambda: transcript_contains(mac, "Conversation history"),
             "the pre-Find history viewport", child)
        original_divider_y = wait(lambda: y_position(mac, "Conversation history"),
                                  "the ordinary history anchor", child)
        assert not transcript_contains(mac, OLD), "The earlier result was in the live bounded tail"

        set_field(mac, "Message", "AXTextArea", DRAFT)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", DRAFT),
             "the original composer draft", child)
        selection = Selection(mac)
        with retained(mac, mac.wait_find(TITLE, "Message", "AXTextArea")) as composer:
            selection.set(composer, *SELECTION)
            selection.expect(composer, "composer", *SELECTION)

        open_header(mac, child)
        set_field(mac, FIND, "AXTextField", QUERY)
        wait(lambda: transcript_contains(mac, "1 found") and transcript_contains(mac, NEW)
             and find(mac, ORIGINAL, "AXStaticText"),
             "the latest exact selected occurrence and partial count", child)
        screenshot(mac, run_dir / "find-newer.png", title=TITLE)
        panel_key(mac, RETURN)
        wait(lambda: transcript_contains(mac, "2 matching messages") and transcript_contains(mac, OLD)
             and find(mac, ORIGINAL, "AXStaticText"),
             "the older exact occurrence outside the attached history window", child)
        assert not transcript_contains(mac, FOREIGN), "A different session entered the Find results"
        screenshot(mac, run_dir / "find-older.png", title=TITLE)
        mac.press(TITLE, "Next match")
        wait(lambda: transcript_contains(mac, NEW) and not transcript_contains(mac, OLD),
             "Next wrapped to the newest exact occurrence", child)

        mac.press(TITLE, "Close find")
        wait(lambda: focused(mac, FIND, "AXButton")
             and not find(mac, FIND, "AXTextField")
             and field_equals(mac, "Message", "AXTextArea", DRAFT),
             "the header focus and unchanged draft after Find", child)
        with retained(mac, mac.wait_find(TITLE, "Message", "AXTextArea")) as composer:
            selection.expect(composer, "composer", *SELECTION)
        wait(lambda: (current := y_position(mac, "Conversation history")) is not None
             and abs(current - original_divider_y) < 2,
             "the pre-Find reading position after dismissal", child)

        mac.press(TITLE, INSPECTOR)
        press_tab(mac, "Recovery")
        wait(lambda: selected(mac, "Recovery"), "the Context and recovery card", child)
        # Scope AX lookup to the card, since the header shares this action's name.
        def context_button(node):
            children = mac.children(node)
            try:
                for child_node in children:
                    if (mac.text(child_node, "AXRole") == "AXButton"
                            and mac.text(child_node, "AXTitle") == FIND):
                        return mac.retain(child_node)
                    if button := context_button(child_node):
                        return button
                return None
            finally:
                for child_node in children:
                    mac.release(child_node)

        with retained(mac, mac.wait_find(TITLE, "Recovery panel")) as panel:
            with retained(mac, wait(lambda: context_button(panel),
                                    "the real Recovery Find action", child)) as button:
                mac.perform(button, "AXPress")
        wait(lambda: focused(mac, FIND, "AXTextField") and field_equals(mac, FIND, "AXTextField", ""),
             "Find from Recovery starts a fresh input", child)
        set_field(mac, FIND, "AXTextField", DEVELOPER.upper())
        wait(lambda: transcript_contains(mac, "1 matching message")
             and find(mac, "Developer", "AXStaticText")
             and find(mac, DEVELOPER, "AXStaticText"),
             "the exact authorized canonical Developer message", child)
        mac.press(TITLE, "Close find")

        panel_key(mac, KEY_K, COMMAND)
        wait(lambda: find(mac, "Search or run a command", "AXComboBox"),
             "the native command launcher", child)
        for key in (3, 34, 45, 2):  # f i n d
            panel_key(mac, key)
        panel_key(mac, RETURN)
        wait(lambda: focused(mac, FIND, "AXTextField"), "Find from the command launcher", child)
        set_field(mac, FIND, "AXTextField", FOREIGN)
        wait(lambda: transcript_contains(mac, "0 matching messages"),
             "a bounded empty result for the other session's content", child)
        screenshot(mac, run_dir / "find-empty.png", title=TITLE)
        changed = send_message(mac, child, arrivals, "Change the canonical history.")
        wait(lambda: transcript_contains(mac, "History changed") and enabled_button(mac, "Refresh"),
             "the explicit stale search after a durable append", child)
        changed.perform(lambda stream: stream.message("The history was changed.", finalize=True))
        changed.perform(lambda stream: stream.complete())
        changed.perform(None)
        wait(lambda: changed.finished.is_set() and find(mac, "Turn completed"),
             "the latest completed history before Refresh", child)
        mac.press(TITLE, "Refresh")
        wait(lambda: transcript_contains(mac, "0 matching messages"),
             "a new exact search after Refresh", child)
        set_field(mac, "Message", "AXTextArea", DRAFT)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", DRAFT), "the second draft witness", child)

        open_saved(mac, child, SECOND)
        close_inspector(mac, child)
        wait(lambda: transcript_contains(mac, FOREIGN) and not find(mac, FIND, "AXTextField"),
             "the independent second attachment with no prior query", child)
        open_saved(mac, child, FIRST)
        close_inspector(mac, child)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", DRAFT)
             and not find(mac, FIND, "AXTextField"), "the original draft on Back", child)
        set_field(mac, "Message", "AXTextArea", "")
        wait(lambda: field_equals(mac, "Message", "AXTextArea", ""), "the cleared test draft", child)

        assert arrivals.empty(), "Find implicitly sent a provider request"
        dock_quit(Mac, binary, child)
        if child.wait(timeout=20) != 0:
            raise RuntimeError("Find workflow did not join the real Embedded runtime")
        return {"contentSize": list(dimensions), "realEmbedded": True, "olderExactMatch": True,
                "partialAndEmptyCounts": True, "staleRefresh": True, "retainedDraftSelectionAndReading": True,
                "headerRecoveryAndLauncher": True, "canonicalDeveloperMatch": True,
                "isolatedOtherSession": True}
    except Exception:
        if child.poll() is None:
            mac.dump(TITLE)
            screenshot(mac, run_dir / "find-failure.png", title=TITLE)
        raise
    finally:
        stop_owned(child)
