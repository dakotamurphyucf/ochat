"""Scoped real Embedded Conversation inspector acceptance."""

import ctypes as C

from session import (NAME, connect_local, create_saved, dock_quit, enabled_button, field_equals,
                     launch, open_saved, retained, scroll_owned, send_message, set_field, setup_run,
                     stop_owned, transcript_contains)
from smoke import KEY_ESCAPE, TITLE, find, verify_focus, wait, window_dimensions

TRIGGER = "Session inspector"
CLOSE = "Close inspector"
TABS = ("Details", "Runs", "Goals", "Schedules", "Skills", "Recovery")
RIGHT, LEFT, DOWN, UP, HOME, END, TAB, SPACE = 124, 123, 125, 126, 115, 119, 48, 49
DRAFT = "Review the saved selection 🧪"
SELECTION = (11, 5)


def rect(mac, label, role):
    from test_gallery import element_rect

    with retained(mac, mac.wait_find(TITLE, label, role)) as node:
        return element_rect(mac, node)


def resize(mac, child, width, height):
    from test_gallery import element_rect
    from test_tree_outline import Point

    create = mac.ax.AXValueCreate
    create.restype, create.argtypes = C.c_void_p, [C.c_int, C.c_void_p]
    with retained(mac, mac.window(TITLE)) as window:
        for attribute, kind, point in (
            ("AXPosition", 1, Point(35, 55)), ("AXSize", 2, Point(width, height))
        ):
            with retained(mac, create(kind, C.byref(point))) as value:
                mac.set(window, attribute, value)
        wait(lambda: all(abs(a - b) < 1 for a, b in
                         zip(element_rect(mac, window)[2:], (width, height))),
             f"the {width}×{height} window to settle", child)


def selected(mac, name):
    tab = mac.find(TITLE, name, "AXRadioButton")
    if not tab:
        return False
    with retained(mac, tab):
        with retained(mac, mac.attr(tab, "AXSelected")) as flag:
            if flag:
                boolean = mac.cf.CFBooleanGetValue
                boolean.restype, boolean.argtypes = C.c_bool, [C.c_void_p]
                return bool(boolean(flag))
        with retained(mac, mac.attr(tab, "AXValue")) as value:
            if not value:
                return False
            read = mac.cf.CFNumberGetValue
            read.restype, read.argtypes = C.c_bool, [C.c_void_p, C.c_int, C.c_void_p]
            number = C.c_int()
            return bool(read(value, 9, C.byref(number)) and number.value)


def focus_is(mac, label, role=None):
    with retained(mac, mac.find(TITLE, label, role)) as node:
        return bool(node and verify_focus(mac, node))


def press_tab(mac, name):
    with retained(mac, mac.wait_find(TITLE, name, "AXRadioButton")) as node:
        mac.perform(node, "AXPress")


def verify_grid(mac, child):
    wait(lambda: all(find(mac, label, "AXRadioButton") for label in TABS),
         "the six native inspector tabs", child)
    cells = [rect(mac, label, "AXRadioButton") for label in TABS]
    for row in (cells[:3], cells[3:]):
        assert abs(row[0][1] - row[2][1]) < 1, cells
        assert row[0][0] < row[1][0] < row[2][0], cells
    assert cells[3][1] - cells[0][1] >= 31, cells
    assert abs(cells[3][0] - cells[0][0]) < 1, cells


def painted_label_width(mac, path, frame):
    from test_gallery import element_rect
    from window_pixels import read_png

    with retained(mac, mac.window(TITLE)) as window:
        window_x, window_y, width, height = element_rect(mac, window)
    image = read_png(mac, path)
    scale_x, scale_y = image.width / width, image.height / height
    x, y, w, h = frame
    left, right = round((x - window_x) * scale_x), round((x + w - window_x) * scale_x)
    top, bottom = round((y - window_y) * scale_y), round((y + h - window_y) * scale_y)
    ink = [column for column in range(left, right)
           if any(min(image.rgb(column, row)) >= 100 for row in range(top, bottom))]
    return (ink[-1] - ink[0] + 1) / scale_x if ink else 0


def verify_header(mac, child, run_dir, arrivals, dimensions, agent, pin):
    from test_canvas import screenshot
    from test_gallery import element_rect

    pin_label = f"Pinned revision {pin}"
    measured = window_dimensions(mac)
    assert measured and all(abs(a - b) <= 2 for a, b in zip(measured, dimensions)), measured
    activities = {}

    def capture(activity):
        wait(lambda: find(mac, activity, "AXStaticText"), f"the actual {activity} header", child)
        with retained(mac, mac.wait_find(TITLE, agent, "AXStaticText")) as node:
            agent_frame = element_rect(mac, node)
            agent_description = mac.text(node, "AXHelp")
        with retained(mac, mac.find(TITLE, pin_label, "AXStaticText")) as node:
            pin_frame = element_rect(mac, node) if node else None
        if dimensions[0] >= 390:
            assert pin_frame, f"The visible pin was omitted at {dimensions} during {activity}"
        if pin_frame:
            assert agent_frame[0] + agent_frame[2] <= pin_frame[0], (agent_frame, pin_frame)
        else:
            assert agent_description == pin_label, agent_description
        badge_label = rect(mac, activity, "AXStaticText")
        search = rect(mac, "Find in conversation", "AXButton")
        inspector = rect(mac, TRIGGER, "AXButton")
        metadata = pin_frame or agent_frame
        assert metadata[2] > 0 and metadata[0] + metadata[2] + 8 <= badge_label[0], (
            metadata, badge_label)
        assert badge_label[0] + badge_label[2] <= search[0] and search[0] + search[2] <= inspector[0], (
            badge_label, search, inspector)
        assert enabled_button(mac, "Find in conversation") and enabled_button(mac, TRIGGER)
        path = run_dir / f"header-{activity.lower().replace(' ', '-')}.png"
        screenshot(mac, path, title=TITLE)
        painted_width = painted_label_width(mac, path, agent_frame)
        assert painted_width >= 24, (activity, dimensions, agent_frame, painted_width)
        activities[activity] = {
            "agent": agent_frame, "agentPaintedWidth": painted_width,
            "pin": pin_frame, "status": badge_label, "find": search, "inspector": inspector,
        }

    wait(lambda: find(mac, "Stopped", "AXStaticText"), "the new session before its first send", child)
    stream = send_message(mac, child, arrivals, "Review the workspace with the permitted file tool.")
    capture("Running")
    stream.perform(lambda request: request.read_workspace())
    stream.perform(lambda request: request.complete())
    stream.perform(None)
    capture("Needs approval")
    wait(lambda: enabled_button(mac, "Cancel operation"), "cancel the exact held tool operation", child)
    mac.press(TITLE, "Cancel operation")
    wait(lambda: find(mac, "Turn cancelled"), "the authoritative tool-turn cancellation", child)
    capture("Ready")
    return {"contentSize": list(measured), "activities": activities}


def identity(mac, prefix):
    # Full identities are carried by named native groups.
    with retained(mac, mac.window(TITLE)) as window:
        def visit(node):
            if mac.text(node, "AXRole") == "AXGroup":
                label = mac.text(node, "AXTitle") or ""
                for token in label.split():
                    if token.startswith(prefix):
                        return token
            children = mac.children(node)
            try:
                for child in children:
                    if pin := visit(child):
                        return pin
                return None
            finally:
                for child in children:
                    mac.release(child)
        return visit(window)


def verify_scroll(mac, child, width, height):
    from test_gallery import element_rect

    resize(mac, child, width, 425)
    press_tab(mac, "Details")
    wait(lambda: selected(mac, "Details"), "Details in the short viewport", child)
    with retained(mac, mac.wait_find(TITLE, "Details panel")) as body:
        x, y, pane_width, pane_height = element_rect(mac, body)
    assert pane_height > 30, (x, y, pane_width, pane_height)
    pin_y = rect(mac, "Pinned agent", "AXStaticText")[1]
    tab_y = rect(mac, "Details", "AXRadioButton")[1]
    editor = rect(mac, "Message", "AXTextArea")
    scroll_owned(mac, (x + pane_width / 2, y + pane_height / 2), -44)

    def scrolled_pin():
        pin = mac.find(TITLE, "Pinned agent", "AXStaticText")
        if pin:
            with retained(mac, pin):
                new_y = element_rect(mac, pin)[1]
                if new_y < pin_y - 15:
                    return new_y
        return None

    scrolled_y = wait(scrolled_pin, "the panel to scroll independently", child)
    assert abs(rect(mac, "Details", "AXRadioButton")[1] - tab_y) < 1
    assert rect(mac, "Message", "AXTextArea") == editor
    mac.press(TITLE, CLOSE)
    wait(lambda: not find(mac, CLOSE, "AXButton"), "scroll test dismissal", child)
    mac.press(TITLE, TRIGGER)
    wait(lambda: (actual := scrolled_pin()) is not None and abs(actual - scrolled_y) < 2,
         "the selected panel's scroll position after reopening", child)
    resize(mac, child, width, height)
    press_tab(mac, "Recovery")
    wait(lambda: selected(mac, "Recovery"), "recovery after the scroll test", child)


def checkpoint_window(mac, child, run_dir, arrivals, *, docked):
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    enable = "Enable recovery windows"
    start = "Start a new window"
    confirm = "Checkpoint and roll over"
    reveal = "Show checkpoint in history"
    back = "Return to current conversation"
    checkpoint_text = "The last included checkpoint message."
    wait(lambda: enabled_button(mac, enable), "verified owner opt-in for recovery windows", child)
    assert not find(mac, start, "AXButton"), "rollover action entered before opt-in"
    screenshot(mac, run_dir / "context-opt-in.png", title=TITLE)
    mac.press(TITLE, enable)
    wait(lambda: find(mac, start, "AXButton") and find(mac, "Current window 1"),
         "the initial committed recovery window", child)
    mac.press(TITLE, CLOSE)
    wait(lambda: not find(mac, CLOSE, "AXButton"), "uncovered composer for a real turn", child)
    stream = send_message(mac, child, arrivals, "Use this exact selected recovery window.")
    stream.perform(lambda output: output.message(checkpoint_text, finalize=True))
    stream.perform(lambda output: output.complete())
    stream.perform(None)
    wait(lambda: find(mac, "Turn completed") and transcript_contains(mac, checkpoint_text),
         "the committed ordinary conversation message", child, timeout=25)
    set_field(mac, "Message", "AXTextArea", DRAFT)
    wait(lambda: field_equals(mac, "Message", "AXTextArea", DRAFT),
         "saved draft before rollover", child)
    mac.press(TITLE, TRIGGER)
    wait(lambda: selected(mac, "Recovery") and enabled_button(mac, start),
         "review of the settled current window", child)
    screenshot(mac, run_dir / "context-current.png", title=TITLE)
    mac.press(TITLE, start)
    wait(lambda: enabled_button(mac, confirm) and focus_is(mac, "Cancel", "AXButton"),
         "exact cut review with safe default focus", child)
    screenshot(mac, run_dir / "context-review.png", title=TITLE)
    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not find(mac, confirm, "AXButton") and enabled_button(mac, start)
         and find(mac, "Current window 1") and not find(mac, reveal, "AXButton"),
         "Escape kept the original active window", child)
    mac.press(TITLE, start)
    wait(lambda: enabled_button(mac, confirm), "renewed review of the exact same cut", child)
    mac.press(TITLE, confirm)
    wait(lambda: find(mac, "Current window 2") and find(mac, "Previous window 1", "AXButton"),
         "the committed cut and its exact history action", child, timeout=25)
    with retained(mac, mac.wait_find(TITLE, "Previous window 1", "AXButton")) as window:
        mac.perform(window, "AXPress")
    wait(lambda: enabled_button(mac, reveal) and find(mac, "2 messages"),
         "the expanded sealed window and its exact checkpoint action", child)
    screenshot(mac, run_dir / "context-committed.png", title=TITLE)
    mac.press(TITLE, reveal)
    wait(lambda: find(mac, "Checkpoint in history") and find(mac, checkpoint_text)
         and focus_is(mac, back, "AXButton")
         and find(mac, CLOSE, "AXButton") == docked,
         "the exact archived message and history focus", child)
    assert field_equals(mac, "Message", "AXTextArea", DRAFT)
    screenshot(mac, run_dir / "context-history.png", title=TITLE)
    mac.press(TITLE, back)
    wait(lambda: not find(mac, "Checkpoint in history")
         and field_equals(mac, "Message", "AXTextArea", DRAFT)
         and focus_is(mac, "Message", "AXTextArea"),
         "the live reading track with its original draft", child)
    if not docked:
        mac.press(TITLE, TRIGGER)
        wait(lambda: selected(mac, "Recovery") and find(mac, "Current window 2"),
             "the current inspector placement after returning from the archive", child)


def drive(binary, output, endpoint, arrivals, dimensions, sandbox, *, cli=None, context=False):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection

    width, height = dimensions
    rail = 0 if width <= 660 else 178 if width <= 800 else 204 if width <= 1080 else 232
    content_width = width - rail
    run_dir, environment, workspace, definition, _, _ = setup_run(
        output, endpoint, dimensions, "inspector", cli=cli)
    if not context:
        workspace = workspace.rename(run_dir / "Desktop release configuration review")
        definition = (workspace / definition.name).rename(
            workspace / "Review desktop session provenance and permissions.chatmd")
    child = launch(binary, run_dir, environment, "initial", dimensions, sandbox)
    try:
        mac = Mac(child.pid, child)
        connect_local(mac, child, workspace, definition, expected="New session")
        create_saved(mac, child, NAME)
        wait(lambda: find(mac, TRIGGER, "AXButton"), "the inspector opener", child)
        automatically_open = content_width >= 1020
        if automatically_open:
            wait(lambda: selected(mac, "Details"), "fresh wide Details", child)
            mac.press(TITLE, CLOSE)
            wait(lambda: focus_is(mac, TRIGGER, "AXButton"), "focus returned to the opener", child)
        else:
            assert not find(mac, CLOSE, "AXButton"), "Inspector opened below the initial breakpoint"

        set_field(mac, "Message", "AXTextArea", DRAFT)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", DRAFT)
             and focus_is(mac, "Message", "AXTextArea") and enabled_button(mac, "Send"),
             "the committed native draft and its reflected send state", child)
        selection = Selection(mac)
        with retained(mac, mac.wait_find(TITLE, "Message", "AXTextArea")) as node:
            selection.set(node, *SELECTION)
            selection.expect(node, "saved", *SELECTION)
        closed_editor = rect(mac, "Message", "AXTextArea")
        with retained(mac, mac.wait_find(TITLE, TRIGGER, "AXButton")) as node:
            mac.set(node, "AXFocused", mac.true)
        panel_key(mac, SPACE)
        wait(lambda: selected(mac, "Details"), "the selected Details tab", child)
        verify_grid(mac, child)
        wait(lambda: find(mac, "Runtime host") and find(mac, "Pinned agent")
             and find(mac, definition.name) and find(mac, workspace.name)
             and find(mac, "Owner · Read/write"), "verified runtime, pin, workspace and attachment", child)
        pin = wait(lambda: identity(mac, "prv_"), "the exact accessible captured prompt revision", child)
        session = wait(lambda: identity(mac, "ses_"), "the exact accessible session ID", child)
        if content_width <= 540:
            assert not find(mac, "Message", "AXTextArea"), "Covered composer remains in AX"
            assert not find(mac, "Read only the isolated acceptance fixture."), "Covered history remains in AX"
        else:
            open_editor = rect(mac, "Message", "AXTextArea")
            if content_width <= 760:
                assert all(abs(a - b) < 1 for a, b in zip(open_editor, closed_editor)), (
                    open_editor, closed_editor)
            else:
                assert open_editor[0] < closed_editor[0] or open_editor[2] < closed_editor[2], (
                    open_editor, closed_editor)
        screenshot(mac, run_dir / "details.png", title=TITLE)

        for arrow, wanted in ((RIGHT, "Runs"), (DOWN, "Skills"), (HOME, "Details"),
                              (UP, "Schedules"), (END, "Recovery"), (RIGHT, "Details"),
                              (LEFT, "Recovery")):
            panel_key(mac, arrow)
            wait(lambda: selected(mac, wanted), f"{wanted} selected by the physical arrow", child)
        panel_key(mac, TAB)
        wait(lambda: focus_is(mac, "Recovery panel"), "Tab reached the active panel", child)
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not find(mac, CLOSE, "AXButton") and focus_is(mac, TRIGGER, "AXButton"),
             "Escape dismissed the inspector and restored opener focus", child)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", DRAFT), "uncovered exact draft", child)
        with retained(mac, mac.wait_find(TITLE, "Message", "AXTextArea")) as node:
            selection.expect(node, "saved", *SELECTION)

        mac.press(TITLE, TRIGGER)
        wait(lambda: selected(mac, "Recovery"), "the last selected inspector tab", child)
        if context:
            checkpoint_window(mac, child, run_dir, arrivals, docked=content_width > 760)
        if width == 1440:
            for next_width in (768, 390, 1440):
                resize(mac, child, next_width, height)
                wait(lambda: selected(mac, "Recovery")
                     and find(mac, "Message", "AXTextArea") == (next_width > 540),
                     f"the same open section and coverage at {next_width}", child)
                panel_key(mac, HOME)
                wait(lambda: selected(mac, "Details") and identity(mac, "prv_") == pin,
                     "the same exact pin after resize", child)
                panel_key(mac, END)
                wait(lambda: selected(mac, "Recovery"), "the same keyboard focus after resize", child)
            verify_scroll(mac, child, width, height)
            mac.press(TITLE, CLOSE)
            mac.press(TITLE, "Session overview")
            create_saved(mac, child, "Second inspected session")
            wait(lambda: selected(mac, "Details"), "independent inspector placement B", child)
            new_session = wait(lambda: identity(mac, "ses_"), "the second session identity", child)
            assert new_session != session, "The prior session identity crossed the route"
            assert field_equals(mac, "Message", "AXTextArea", ""), "The prior draft crossed the route"
            mac.press(TITLE, CLOSE)
            open_saved(mac, child, NAME)
            wait(lambda: field_equals(mac, "Message", "AXTextArea", DRAFT)
                 and not find(mac, CLOSE, "AXButton"), "restored first placement", child)
            mac.press(TITLE, TRIGGER)
            wait(lambda: selected(mac, "Recovery"), "first placement's preserved section", child)
            press_tab(mac, "Details")
            wait(lambda: identity(mac, "prv_") == pin and identity(mac, "ses_") == session,
                 "the authorized first session and pin after remount", child)

        mac.press(TITLE, CLOSE)
        set_field(mac, "Message", "AXTextArea", "")
        wait(lambda: field_equals(mac, "Message", "AXTextArea", ""), "cleared fixture draft", child)
        if not arrivals.empty():
            raise RuntimeError("Inspector navigation implicitly sent a provider request")
        header = {}
        if not context:
            header["header"] = verify_header(mac, child, run_dir, arrivals, dimensions, definition.name, pin)
            if not arrivals.empty():
                raise RuntimeError("Header review unexpectedly started another provider request")
        dock_quit(Mac, binary, child)
        if child.wait(timeout=20) != 0:
            raise RuntimeError("Inspector workflow did not join the real Embedded runtime")
        return {"contentSize": list(dimensions), "placement": (
            "dock" if content_width > 760 else "overlay" if content_width > 540 else "full-track"),
                "realEmbedded": True, "exactPin": pin, "sixNativeTabs": True,
                "keyboardAndDraftRetention": True, "routeResizeAndScroll": width == 1440,
                "realCheckpointAndReturn": context, **header}
    except Exception:
        if child.poll() is None:
            mac.dump(TITLE)
            screenshot(mac, run_dir / "inspector-failure.png", title=TITLE)
        raise
    finally:
        stop_owned(child)
