"""Exercise the installed REPL and routed traces after a real Studio publication."""

import re

import library
import session
import studio_workspace as studio
from inspector import selected
from qualification import write_json
from smoke import COMMAND, KEY_ESCAPE, KEY_K, TITLE, find, verify_focus, wait, window_dimensions

COMPOSER = "ChatML expression"
LAUNCHER = "Search or run a command"
RECEIPT = "Execution receipt"
RADIO = "AXRadioButton"
TAB, CONTROL = 48, 1 << 18
DRAFT = "Task.pure(17)"
DRAFT_RANGE = (5, 4)
TRACE_LABEL = re.compile(r"([0-9a-f]{8}) · (Statement|Task) · ([0-9a-f]{8})")


def identity(mac, label, description, prefix):
    with session.retained(
            mac, mac.find(TITLE, label + " ", "AXStaticText", contains=True)) as row:
        if not row:
            return None
        visible = [mac.text(row, field) or "" for field in ("AXTitle", "AXDescription", "AXValue")]
        if not any(re.fullmatch(re.escape(label) + r" [0-9a-f]{8}", text) for text in visible):
            return None
        help_text = mac.text(row, "AXHelp") or ""
        match = re.fullmatch(re.escape(description + " " + prefix) + r"[A-Za-z0-9_-]+",
                             help_text)
        return help_text.removeprefix(description + " ") if match else None


def instance(mac):
    identifier = identity(mac, "REPL", "REPL instance ID", "ri_")
    epoch = identity(mac, "Epoch", "REPL epoch ID", "re_")
    return {"instance": identifier, "epoch": epoch} if identifier and epoch else None


def composer_count(mac):
    def count(node):
        return int(mac.text(node, "AXRole") == "AXTextField"
                   and COMPOSER in (mac.text(node, "AXTitle"), mac.text(node, "AXDescription")))

    with session.retained(mac, mac.window(TITLE)) as window:
        if not window:
            return 0
        remaining = mac.children(window)
        total = visited = 0
        try:
            while remaining:
                with session.retained(mac, remaining.pop()) as node:
                    visited += 1
                    if visited > 512:
                        raise AssertionError("REPL window exceeded the bounded AX traversal")
                    total += count(node)
                    remaining.extend(mac.children(node))
            return total
        finally:
            for node in remaining:
                mac.release(node)


def open_repl(mac, child):
    from test_gallery_desktop_macos import panel_key

    panel_key(mac, KEY_K, COMMAND)
    wait(lambda: session.focused(mac, LAUNCHER, "AXComboBox"),
         "focus in the installed command launcher", child)
    for key in (15, 14, 35, 37):  # repl
        panel_key(mac, key)
    wait(lambda: session.field_equals(mac, LAUNCHER, "AXComboBox", "repl"),
         "the exact REPL command search", child)
    panel_key(mac, studio.RETURN)
    wait(lambda: not find(mac, LAUNCHER, "AXComboBox"), "REPL command closed its launcher", child)
    wait(lambda: selected(mac, "REPL") and find(mac, "Open REPL as tab", "AXButton"),
         "the installed REPL dock opened", child)


def exercise(mac, child, output, width, *, source, prompt="restart.prompt",
             workspace="restart.workspace", trace_receipt=None):
    """Keep the existing native app and its already verified published capture.

    If provided, trace_receipt(kind, label) supplies bounded independent
    observations from the existing disposable host's trace transport.
    """
    from test_canvas import screenshot
    from test_gallery import element_rect
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection

    selection = Selection(mac)
    facts = {"window": window_dimensions(mac), "target": {"prompt": prompt, "workspace": workspace},
             "placements": {}, "traces": {}}
    assert facts["window"][0] == width, facts["window"]

    def record(stage):
        write_json(output / f"repl-checkpoint-{stage}.json", facts)

    def press(label):
        library.press(mac, child, label)

    def text(value):
        return session.transcript_contains(mac, value)

    def composer_bounds():
        with session.retained(mac, mac.window(TITLE)) as window:
            assert window, "Studio window is missing"
            bounds = {"window": element_rect(mac, window)}
        wx, wy, ww, wh = bounds["window"]
        # The Workbench status bar reserves at least 26 logical points.
        workbench_bottom = wy + wh - 26
        for label, role in ((COMPOSER, "AXTextField"), ("Submit", "AXButton")):
            with session.retained(mac, mac.find(TITLE, label, role)) as control:
                if not control:
                    return None
                bounds[label] = element_rect(mac, control)
            x, y, width, height = bounds[label]
            if not (width > 0 and height > 0 and wx <= x and wy <= y
                    and x + width <= wx + ww and y + height <= workbench_bottom):
                return None
        return bounds

    def reach_composer():
        for steps in range(33):
            if session.focused(mac, COMPOSER, "AXTextField"):
                return steps
            if steps == 32:
                break
            flags = CONTROL if session.focused(mac, studio.EDITOR, studio.ROLE) else 0
            with session.retained(mac, mac.attr(mac.app, "AXFocusedUIElement")) as previous:
                panel_key(mac, TAB, flags)

                def advanced():
                    with session.retained(mac, mac.attr(mac.app, "AXFocusedUIElement")) as node:
                        return node and (not previous or not verify_focus(mac, previous))

                wait(advanced, "native Tab advances to the next focus owner", child, timeout=2)
        raise AssertionError("The installed composer was unreachable by keyboard")

    def submit(value, result):
        session.set_field(mac, COMPOSER, "AXTextField", value)
        wait(lambda: session.field_equals(mac, COMPOSER, "AXTextField", value)
             and session.enabled_button(mac, "Submit"),
             "the committed REPL expression becomes eligible", child)
        panel_key(mac, studio.RETURN)
        wait(lambda: text(result) and session.field_equals(mac, COMPOSER, "AXTextField", ""),
             f"the settled REPL result {result}", child)

    def trace(kind):
        label = f"View {kind.lower() if kind == 'Statement' else kind} trace"
        press(label)

        def current():
            with session.retained(mac, mac.find(TITLE, RECEIPT, "AXPopUpButton")) as control:
                value = mac.text(control, "AXValue") if control else ""
            match = TRACE_LABEL.fullmatch(value or "")
            if (match and match[2] == kind and selected(mac, "Traces")
                    and find(mac, "Page 1") and text("From the execution receipt")):
                return value, match[3]
            return None

        receipt, basis = wait(current, f"the actual selected {kind} trace and first page", child)
        details = {"selectedReceipt": receipt, "capturePrefix": basis}
        if trace_receipt is not None:
            details["hostReceipt"] = trace_receipt(kind, receipt)
            assert details["hostReceipt"], (kind, receipt)
        facts["traces"][kind] = details
        screenshot(mac, output / f"repl-{kind.lower()}-trace.png", title=TITLE)
        record(f"{kind.lower()}-trace")

    def dock():
        library.activate(mac, "REPL", RADIO)
        wait(lambda: selected(mac, "REPL") and find(mac, "Open REPL as tab", "AXButton"),
             "the developer tab reopened the original docked REPL", child)
        assert instance(mac) == facts["identity"]

    def capture(placement):
        wait(lambda: session.field_equals(mac, COMPOSER, "AXTextField", DRAFT)
             and session.focused(mac, COMPOSER, "AXTextField"),
             f"the retained focused composer in {placement}", child)
        with session.retained(mac, mac.wait_find(TITLE, COMPOSER, "AXTextField")) as field:
            evidence = selection.expect(field, DRAFT[5:9], *DRAFT_RANGE)
        assert instance(mac) == facts["identity"], placement
        assert composer_count(mac) == 1, placement
        bounds = wait(composer_bounds, f"the visible composer and Submit in {placement}", child)
        facts["placements"][placement] = {"composerCount": 1, "bounds": bounds, **evidence}
        screenshot(mac, output / f"repl-{placement}.png", title=TITLE)
        record(placement)

    def source_selection():
        studio.expect_editor(mac, child, source)
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as field:
            return selection.read(field)

    original_file_range = source_selection()
    open_repl(mac, child)
    wait(lambda: find(mac, "Published · verified") and find(mac, "Choose REPL target…", "AXButton"),
         "the verified published capture's independent REPL setup", child)
    assert not session.enabled_button(mac, "Create REPL") and instance(mac) is None
    press("Choose REPL target…")
    library.choose(mac, child, "REPL prompt", prompt)
    library.choose(mac, child, "REPL workspace", workspace)
    press("Use target")
    press("Create REPL")
    facts["identity"] = wait(lambda: instance(mac), "the exact admitted REPL instance and epoch", child)
    record("created")
    facts["createdBounds"] = wait(composer_bounds, "the visible docked composer and Submit", child)
    facts["composerKeyboardSteps"] = reach_composer()
    record("identity")

    submit("21 + 21", "int = 42")
    trace("Statement")
    dock()

    submit("Task.pure(8)", "Task 1")
    wait(lambda: session.enabled_button(mac, "Run Task 1"), "the unexecuted Task is ready", child)
    assert not text("Task succeeded 8"), "Evaluating the Task value started its work"
    press("Run Task 1")
    wait(lambda: text("Task succeeded 8"), "the explicitly run Task settled", child)

    reach_composer()
    session.set_field(mac, COMPOSER, "AXTextField", DRAFT)
    wait(lambda: session.field_equals(mac, COMPOSER, "AXTextField", DRAFT),
         "the new retained REPL draft", child)
    with session.retained(mac, mac.wait_find(TITLE, COMPOSER, "AXTextField")) as field:
        selection.set(field, *DRAFT_RANGE)
    capture("dock")
    studio.expect_editor(mac, child, source)
    press("Open REPL as tab")
    wait(lambda: selected(mac, "ChatML REPL") and not find(mac, studio.EDITOR, studio.ROLE),
         "the adjacent REPL tab hides the retained source placement", child)
    capture("tab")

    press("Expand REPL")
    wait(lambda: find(mac, "Return to tab", "AXButton")
         and not find(mac, "Toggle sidebar", "AXButton")
         and not find(mac, "REPL", RADIO),
         "expanded REPL vacates the shell sidebar and developer strip", child)
    capture("expanded")
    if width <= 510:
        press("Return to tab")
    else:
        panel_key(mac, KEY_ESCAPE)
    wait(lambda: selected(mac, "ChatML REPL") and find(mac, "Dock REPL", "AXButton"),
         "expanded REPL returned to its original tab", child)
    capture("returned-tab")

    dock()
    capture("returned-dock")
    studio.expect_editor(mac, child, source)

    trace("Task")
    assert facts["traces"]["Task"]["capturePrefix"] == facts["traces"]["Statement"]["capturePrefix"]
    assert facts["traces"]["Task"]["selectedReceipt"] != facts["traces"]["Statement"]["selectedReceipt"]
    dock()
    assert source_selection() == original_file_range, "The source selection moved"
    wait(lambda: session.field_equals(mac, COMPOSER, "AXTextField", DRAFT),
         "the original draft survives the Task trace and return", child)
    facts["sourceSelectionUtf16"] = original_file_range
    write_json(output / "repl-evidence.json", facts)
    return facts
