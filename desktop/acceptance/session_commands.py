"""Drive the shared commands via the retained native composer and launcher."""

from conversation_find import close_inspector
from inspector import TAB, selected
from session import (RETURN, connect_local, create_saved, dock_quit, enabled_button, field_equals,
                     focused, launch, retained, send_message, set_field, setup_run, stop_owned,
                     transcript_contains)
from smoke import COMMAND, KEY_ESCAPE, KEY_K, TITLE, enabled, find, wait

SESSION = "Review the selected preview"
MESSAGE = "Message"
FIND = "Find in conversation"
LAUNCHER = "Search or run a command"
CLOSE_LAUNCHER = "Close command launcher"
DRAFT = "Keep Account=AcmeNorth and Agents/MixedCase.chatml 🧪"
QUERY = "PreviewCaseSensitive"
SELECTED_TEXT = "Account=AcmeNorth"
SELECTION = (5, len(SELECTED_TEXT))
IDLE_CANCEL = "There is no cancellable foreground operation."
IDLE_CANCEL_LABEL = f"Cancel current operation. {IDLE_CANCEL}"


def open_launcher(mac, child):
    from test_gallery_desktop_macos import panel_key

    panel_key(mac, KEY_K, COMMAND)
    wait(lambda: focused(mac, LAUNCHER, "AXComboBox")
         and enabled_button(mac, CLOSE_LAUNCHER),
         "focused native command search and its Close button", child)


def drive(binary, output, endpoint, arrivals, dimensions, sandbox, *, cli=None):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery import GalleryMouse, element_rect
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection

    directory, env, workspace, definition, _, _ = setup_run(
        output, endpoint, dimensions, "session-commands", cli=cli)
    child = launch(binary, directory, env, "session-commands", dimensions, sandbox)
    mac = Mac(child.pid, child)
    selection = Selection(mac)
    mouse = GalleryMouse(mac)

    def press(button):
        wait(lambda: enabled_button(mac, button), button, child)
        mac.press(TITLE, button)

    def focus_draft():
        with retained(mac, mac.wait_find(TITLE, MESSAGE, "AXTextArea")) as field:
            mac.set(field, "AXFocused", mac.true)
        wait(lambda: focused(mac, MESSAGE, "AXTextArea"), "focused composer", child)

    def draft(text):
        close_inspector(mac, child)
        set_field(mac, MESSAGE, "AXTextArea", text)
        wait(lambda: field_equals(mac, MESSAGE, "AXTextArea", text), "exact draft", child)
        focus_draft()

    def highlighted(label):
        punctuation = "" if label.endswith(".") else "."
        return find(mac, f"{label}{punctuation} Highlighted command", "AXButton")

    def capture(name):
        screenshot(mac, directory / f"{name}.png", title=TITLE)

    try:
        connect_local(mac, child, workspace, definition, expected="New session")
        create_saved(mac, child, SESSION)
        draft(DRAFT)
        with retained(mac, mac.wait_find(TITLE, MESSAGE, "AXTextArea")) as field:
            selection.set(field, *SELECTION)

        press("Session commands")
        wait(lambda: transcript_contains(mac, IDLE_CANCEL_LABEL)
             and find(mac, "Session details and model", "AXButton"),
             "available and unavailable scoped commands", child)
        capture("composer-commands")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not find(mac, "Session details and model", "AXButton")
             and field_equals(mac, MESSAGE, "AXTextArea", DRAFT)
             and focused(mac, MESSAGE, "AXTextArea"), "Escape to the intact composer", child)
        with retained(mac, mac.wait_find(TITLE, MESSAGE, "AXTextArea")) as field:
            selection.expect(field, SELECTED_TEXT, *SELECTION)

        press("Session commands")
        wait(lambda: highlighted("Find in conversation")
             and focused(mac, MESSAGE, "AXTextArea"), "accepted menu and native focus", child)
        panel_key(mac, 126)  # Up wraps to the last row and reveals it.
        wait(lambda: highlighted("Open pinned source. Pinned source is unavailable in Agent Studio."),
             "the last command scrolled into view", child)
        panel_key(mac, 125)  # Down wraps back to Find.
        wait(lambda: highlighted("Find in conversation"), "the first command scrolled into view", child)
        panel_key(mac, 125)  # Down to Details.
        wait(lambda: highlighted("Session details and model"), "highlighted Details row", child)
        panel_key(mac, RETURN)
        wait(lambda: selected(mac, "Details"), "keyboard command opens exact Details", child)
        press("Close inspector")
        wait(lambda: focused(mac, MESSAGE, "AXTextArea")
             and field_equals(mac, MESSAGE, "AXTextArea", DRAFT),
             "return to the original draft from Details", child)
        with retained(mac, mac.wait_find(TITLE, MESSAGE, "AXTextArea")) as field:
            selection.expect(field, SELECTED_TEXT, *SELECTION)

        draft(f"/FiNd {QUERY}")
        wait(lambda: enabled_button(mac, "Run command"), "typed Find command", child)
        panel_key(mac, RETURN)
        wait(lambda: focused(mac, FIND, "AXTextField")
             and field_equals(mac, FIND, "AXTextField", QUERY)
             and field_equals(mac, MESSAGE, "AXTextArea", ""),
             "typed command consumed and exact argument focused in Find", child)
        press("Close find")
        wait(lambda: focused(mac, MESSAGE, "AXTextArea"), "Find returns to composer", child)

        draft("/cancel")
        wait(lambda: enabled_button(mac, "Run command"), "typed Cancel command while idle", child)
        panel_key(mac, RETURN)
        wait(lambda: transcript_contains(mac, IDLE_CANCEL)
             and field_equals(mac, MESSAGE, "AXTextArea", "/cancel"),
             "the unavailable command kept its draft", child)
        panel_key(mac, KEY_ESCAPE)
        assert arrivals.empty(), "A slash command reached the provider"

        def search_launcher():
            open_launcher(mac, child)
            for key in (3, 34, 45, 2):  # f i n d
                panel_key(mac, key)
            wait(lambda: field_equals(mac, LAUNCHER, "AXComboBox", "find")
                 and transcript_contains(mac, "Open Find in the selected conversation."),
                 "the exact query and shared command help", child)

        draft(DRAFT)
        with retained(mac, mac.wait_find(TITLE, MESSAGE, "AXTextArea")) as field:
            selection.set(field, *SELECTION)
        search_launcher()
        capture("launcher-commands")
        with retained(mac, mac.wait_find(TITLE, CLOSE_LAUNCHER, "AXButton")) as button:
            x, y, width, height = element_rect(mac, button)
        with retained(mac, mac.wait_find(TITLE, LAUNCHER, "AXComboBox")) as query:
            query_x, query_y, query_width, query_height = element_rect(mac, query)
        assert query_width > 100 and query_x + query_width <= x
        assert abs((query_y + query_height / 2) - (y + height / 2)) <= 3
        assert width > 0 and height > 0, "Launcher Close has no pointer bounds"
        point = (x + width / 2, y + height / 2)
        mouse.check_owner(point)
        for event in (5, 1, 2):
            mouse.send(event, point)
        wait(lambda: not find(mac, LAUNCHER, "AXComboBox")
             and focused(mac, MESSAGE, "AXTextArea")
             and field_equals(mac, MESSAGE, "AXTextArea", DRAFT),
             "pointer Close returns to the intact composer", child)
        with retained(mac, mac.wait_find(TITLE, MESSAGE, "AXTextArea")) as field:
            selection.expect(field, SELECTED_TEXT, *SELECTION)

        open_launcher(mac, child)
        for key in (8, 0, 45, 8, 14, 37):  # c a n c e l
            panel_key(mac, key)

        def disabled_cancel_result():
            with retained(mac, mac.find(TITLE, IDLE_CANCEL_LABEL, "AXStaticText")) as row:
                if not row or enabled(mac, row):
                    return False
                _, _, width, height = element_rect(mac, row)
                return width > 0 and height > 0

        wait(lambda: field_equals(mac, LAUNCHER, "AXComboBox", "cancel")
             and disabled_cancel_result(), "the disabled Cancel result and its reason", child)
        capture("launcher-disabled-command")
        panel_key(mac, RETURN)
        panel_key(mac, TAB)
        wait(lambda: focused(mac, CLOSE_LAUNCHER, "AXButton")
             and field_equals(mac, LAUNCHER, "AXComboBox", "cancel")
             and disabled_cancel_result(),
             "Return leaves the disabled result in the palette and Tab reaches Close", child)
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not find(mac, LAUNCHER, "AXComboBox")
             and focused(mac, MESSAGE, "AXTextArea")
             and field_equals(mac, MESSAGE, "AXTextArea", DRAFT),
             "Escape from the inline Close restores the original composer", child)
        with retained(mac, mac.wait_find(TITLE, MESSAGE, "AXTextArea")) as field:
            selection.expect(field, SELECTED_TEXT, *SELECTION)
        assert arrivals.empty(), "The disabled launcher command reached the provider"

        search_launcher()
        panel_key(mac, RETURN)
        wait(lambda: focused(mac, FIND, "AXTextField")
             and field_equals(mac, MESSAGE, "AXTextArea", DRAFT),
             "launcher Find operates on this selected session and preserves its draft", child)
        press("Close find")

        literal = "/Users/example/CaseSensitive\nKeep the literal path in this message."
        turn = send_message(mac, child, arrivals, literal)
        wait(lambda: enabled_button(mac, "Cancel operation"), "the actual literal turn", child)
        draft("/cancel")
        wait(lambda: enabled_button(mac, "Run command"), "typed Cancel command", child)
        panel_key(mac, RETURN)
        wait(lambda: find(mac, "Turn cancelled")
             and field_equals(mac, MESSAGE, "AXTextArea", ""),
             "the shared command cancels the exact live operation", child)
        turn.perform(None)
        # Use the canonical message created above. Both widths reuse the same
        # installed app, session, provider call and native launcher journey.
        draft(DRAFT)
        with retained(mac, mac.wait_find(TITLE, MESSAGE, "AXTextArea")) as field:
            selection.set(field, *SELECTION)

        def search_literal():
            open_launcher(mac, child)
            for key in (37, 34, 17, 14, 15, 0, 37):  # l i t e r a l
                panel_key(mac, key)
            wait(lambda: field_equals(mac, LAUNCHER, "AXComboBox", "literal")
                 and find(mac, f"Open message in {SESSION} · This Mac", "AXStaticText"),
                 "the scoped message result in the native launcher", child)

        search_literal()
        capture("launcher-message-result")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: focused(mac, MESSAGE, "AXTextArea")
             and field_equals(mac, MESSAGE, "AXTextArea", DRAFT),
             "Escape from a message search returns to the draft", child)
        with retained(mac, mac.wait_find(TITLE, MESSAGE, "AXTextArea")) as field:
            selection.expect(field, SELECTED_TEXT, *SELECTION)
        search_literal()
        panel_key(mac, RETURN)
        wait(lambda: not find(mac, LAUNCHER, "AXComboBox")
             and enabled_button(mac, "Jump to latest")
             and transcript_contains(mac, "Keep the literal path in this message.")
             and field_equals(mac, MESSAGE, "AXTextArea", DRAFT),
             "Enter opens the exact saved passage with its own draft", child)
        with retained(mac, mac.wait_find(TITLE, MESSAGE, "AXTextArea")) as field:
            selection.expect(field, SELECTED_TEXT, *SELECTION)
        capture("launcher-original-passage")
        draft("")
        assert arrivals.empty(), "A command created an extra provider request"
        dock_quit(Mac, binary, child)
        assert child.wait(timeout=20) == 0
        return {"contentSize": list(dimensions), "realEmbedded": True, "launcher": True,
                "launcherCloseRestoredSelection": True,
                "inlineLauncherRowAndKeyboardDismissal": True,
                "disabledLauncherQueryPreservedDraft": True,
                "draftAndSelectionRetained": True, "commandArgumentExact": True,
                "unavailableVisible": True, "literalMultiline": True,
                "selectedCancellation": True, "originalLauncherPassage": True, "providerCalls": 1}
    except Exception:
        if child.poll() is None:
            mac.dump(TITLE)
            capture("failure")
        raise
    finally:
        stop_owned(child)
