"""Testing continuation for the installed Studio assistance acceptance journey."""

from contextlib import suppress
import re

import library
import session
import studio_files as files
import studio_workspace as studio
from inspector import selected
from qualification import write_json
from smoke import COMMAND, KEY_ESCAPE, KEY_K, TITLE, find, wait, window_dimensions

RADIO = "AXRadioButton"
TAB = 48
INPUT = "Execution input JSON"
LAUNCHER = "Search or run a command"
FIXTURE_INPUT = '{"input":"Studio Testing fixture","fixtures":{"steps":[]}}'
LIVE_INPUT = '"Studio Testing review only"'
SELECTED_SYMBOL = "normalize"
RECEIPT_ID = re.compile(r"Receipt ([A-Za-z0-9_-]{13,256})")
CAPTURE_DIGEST = re.compile(r"Captured revision ([0-9a-f]{64})")


def prepare_policy(path):
    """Keep the existing Embedded Project selection and disabled model/tools policy."""
    policy = path.read_text()
    check_only = "(developer_scopes (developer.check))"
    assert policy.count(check_only) == 1 and "(model Disabled) (approvals Disabled)" in policy
    path.write_text(policy.replace(
        check_only, "(developer_scopes (developer.check developer.fixture.run developer.live.run))"
    ))


def runtime_footer(mac, label):
    from test_gallery import element_rect

    # This Mac can also appear in the sidebar and capture controls. Read the
    # exact label inside the real window's bottom status strip.
    def visit(node, bottom):
        values, children = mac.node_values(node)
        try:
            if label in values[1:]:
                _, top, _, height = element_rect(mac, node)
                if height > 0 and bottom - 29 <= top and top + height <= bottom + 2:
                    return True
            return any(visit(child, bottom) for child in reversed(children))
        finally:
            for child in children:
                mac.release(child)

    with session.retained(mac, mac.window(TITLE)) as window:
        if not window:
            return False
        _, y, _, height = element_rect(mac, window)
        return visit(window, y + height)


def receipt_label(mac, fragment, *, contains=True):
    with session.retained(mac, mac.find(TITLE, fragment, "AXStaticText", contains=contains)) as node:
        if node:
            return {attribute: (mac.text(node, attribute) or "")[:320]
                    for attribute in ("AXTitle", "AXValue", "AXDescription", "AXHelp")}
    return {}


def receipt_sheet(mac):
    def visible_field(fragment, pattern):
        label = receipt_label(mac, fragment)
        for attribute in ("AXTitle", "AXValue", "AXDescription"):
            match = pattern.fullmatch(label.get(attribute, ""))
            if match:
                return match[1]
        return None

    command = visible_field("Receipt ", RECEIPT_ID)
    basis = visible_field("Captured revision ", CAPTURE_DIGEST)
    return (command, basis) if command and basis else None


def receipt_row(mac, basis, *, command=None):
    prefix = f"{basis[:12]} · "
    # The published capture caption also contains this prefix. Use the exact
    # abbreviated label when the authenticated host supplied the command ID.
    fragment = prefix + command[:12] if command is not None else prefix
    label = receipt_label(mac, fragment, contains=command is None)
    # AccessKit projects descriptions as AXHelp on macOS. The title/value
    # contains the short visible label, which must agree with the full ID.
    help_id = RECEIPT_ID.fullmatch(label.get("AXHelp", ""))
    if help_id:
        observed = help_id[1]
        visible = prefix + observed[:12]
        if (command is None or command == observed) and any(
            label.get(attribute) == visible for attribute in ("AXTitle", "AXValue", "AXDescription")
        ):
            return observed
    return None


def prepare_draft(mac, child, selector, draft, position, checkpoint):
    files.editor_text(mac, draft)
    studio.expect_editor(mac, child, draft)
    checkpoint("draft-value", source=studio.EDITOR, exact=True)
    # The AX replacement moves the caret to the end. The range setter uses
    # revision-bound text runs, so wait for both the new AX value and Studio's
    # own document observer before obtaining the editor for selection.
    wait(lambda: find(mac, "Unsaved draft", "AXStaticText")
         and session.field_equals(mac, studio.EDITOR, studio.ROLE, draft),
         "Studio observed the exact unsaved source revision", child)
    checkpoint("draft-model", status="Unsaved draft")
    with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
        selector.set(editor, position, len(SELECTED_SYMBOL))
        selection = selector.expect(editor, SELECTED_SYMBOL, position, len(SELECTED_SYMBOL))
    checkpoint("draft-selection", **selection)


def exercise(mac, child, output, width, workspace, member, saved_text):
    from test_canvas import screenshot
    from test_gallery import element_rect
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection, utf16

    evidence = {}
    checkpoints = output / "testing-checkpoints"
    checkpoints.mkdir(mode=0o700)
    selector = Selection(mac)
    compact = width <= 510
    origin = f"Back to {studio.NAME}"
    working_copy = f'Pinned source unavailable. Working copy “{workspace.name}” on Local folder.'
    saved_file = workspace / member
    draft = saved_text + "let unfinished_testing_draft ="
    position = utf16(draft[:draft.index(SELECTED_SYMBOL)])

    def reveal(label, role):
        with session.retained(mac, mac.wait_find(TITLE, label, role)) as node:
            with suppress(RuntimeError):
                mac.perform(node, "AXScrollToVisible")

    def press(label):
        reveal(label, "AXButton")
        library.press(mac, child, label)

    def open_from_keyboard(label):
        reveal(label, "AXButton")
        studio.focus(mac, child, label, "AXButton")
        panel_key(mac, studio.SPACE)

    def checkpoint(name, **facts):
        write_json(checkpoints / f"{name}.json", facts)

    def snapshot(name, **facts):
        dimensions = window_dimensions(mac)
        assert dimensions and abs(dimensions[0] - width) <= 2, dimensions
        evidence[name] = list(dimensions)
        image = f"testing-{name}.png"
        screenshot(mac, output / image, title=TITLE)
        checkpoint(name, screenshot=image, dimensions=list(dimensions), **facts)

    def focused(label, role=RADIO):
        return session.focused(mac, label, role)

    def focus_mode(label):
        wait(lambda: selected(mac, "Testing") and selected(mac, label) and focused(label),
             f"the selected {label} mode owns native focus", child)

    def expect_working_copy(location):
        wait(lambda: find(mac, working_copy, "AXStaticText"),
             f"local working-copy provenance in the {location}", child)
        checkpoint("working-copy", source="Local folder", location=location)

    def expect_draft():
        studio.expect_editor(mac, child, draft)
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
            selector.expect(editor, SELECTED_SYMBOL, position, len(SELECTED_SYMBOL))
        assert saved_file.read_bytes() == saved_text.encode("utf-8"), "Testing saved the draft"

    def wait_receipt(condition, description, *fragments):
        try:
            return wait(condition, description, child)
        except RuntimeError:
            if child.poll() is None:
                with suppress(OSError, RuntimeError):
                    write_json(output / "testing-receipt-ax.json", {
                        "expected": description,
                        "labels": {fragment: receipt_label(mac, fragment) for fragment in fragments},
                    })
            raise

    def sheet_bounds(*actions):
        with session.retained(mac, mac.window(TITLE)) as window:
            x, y, w, h = element_rect(mac, window)
        for label in actions:
            with session.retained(mac, mac.wait_find(TITLE, label, "AXButton")) as node:
                left, top, action_w, action_h = element_rect(mac, node)
            assert action_w >= 24 and action_h >= 24, (label, action_w, action_h)
            assert x <= left and y <= top and left + action_w <= x + w and top + action_h <= y + h, label

    # Keep the real Studio workspace and Conversation origin from the shared setup.
    wait(lambda: selected(mac, "Problems") and not find(mac, "Run check", "AXButton"),
         "ordinary Studio opens on Problems", child)
    assert session.enabled_button(mac, origin)
    studio.expect_editor(mac, child, saved_text)
    wait(lambda: runtime_footer(mac, "This Mac"), "This Mac in the Studio shell status strip", child)
    checkpoint("shell-runtime", host="This Mac")
    if not compact:
        expect_working_copy("Studio header")
    prepare_draft(mac, child, selector, draft, position, checkpoint)
    expect_draft()

    capture = "Capture saved sources"
    if not find(mac, capture, "AXButton"):
        press("Toggle agent definition")
    if compact:
        wait(lambda: find(mac, "Hide Agent definition", "AXButton"),
             "the compact Agent definition inspector", child)
        expect_working_copy("Agent definition inspector")
    press(capture)
    wait(lambda: find(mac, "Saved capture"), "captured saved Project", child)
    if compact:
        files.close_pane(mac, child, "Agent definition", "Toggle agent definition")

    # Roving inside the tab strip must not perform the explicit opener's autofocus.
    studio.focus(mac, child, "Problems", RADIO)
    panel_key(mac, studio.RIGHT)
    wait(lambda: selected(mac, "Testing") and focused("Testing"), "roving to Testing", child)
    panel_key(mac, studio.LEFT)
    wait(lambda: selected(mac, "Problems") and focused("Problems"), "roving back to Problems", child)
    panel_key(mac, studio.RIGHT)
    wait(lambda: selected(mac, "Testing") and focused("Testing"), "roving retains tab focus", child)
    panel_key(mac, TAB)
    wait(lambda: focused("Hide developer panel", "AXButton"), "Tab advances out of the tab strip", child)
    checkpoint("tab-roving", selected="Testing", tab_destination="Hide developer panel")

    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    library.pointer_press(mac, child, "Run & test")
    focus_mode("Check")
    assert not find(mac, "View receipt", "AXButton"), "Opening Testing unexpectedly ran a Check"
    if not session.field_equals(mac, "Testing source root", "AXPopUpButton", "Root 1"):
        library.choose(mac, child, "Testing source root", "Root 1")
    press("Verify saved capture")
    wait(lambda: session.enabled_button(mac, "Run check") and find(mac, "Draft edits excluded"),
         "ready Check for the saved capture with an excluded draft", child)
    expect_draft()
    snapshot("ready", mode="Check", draft_edits_excluded=True, origin=origin)

    press("Run check")
    wait(lambda: session.enabled_button(mac, "View receipt") and find(mac, "Passed"),
         "the completed Check receipt", child)
    open_from_keyboard("View receipt")
    wait(lambda: find(mac, "Check receipt") and session.enabled_button(mac, "Done"),
         "the opened Check receipt sheet", child)
    check_id, basis = wait_receipt(lambda: receipt_sheet(mac), "full receipt and capture in the Check sheet",
                                   "Receipt ", "Captured revision ")
    sheet_bounds("Cancel", "Done")
    snapshot("check-receipt", capture=basis, receipt=check_id)
    press("Done")
    wait(lambda: focused("View receipt", "AXButton"), "receipt returns to its opener", child)
    wait_receipt(lambda: receipt_row(mac, basis) == check_id,
                 "the same Check receipt in the result row and sheet", f"{basis[:12]} · ")
    wait(lambda: find(mac, f"Saved {basis[:12]}") and find(mac, "This Mac")
         and find(mac, "review"), "the receipt matches the named saved capture", child)
    checkpoint("check-row", capture=basis, receipt=check_id)

    library.activate(mac, "Fixture", RADIO)
    press("Configure fixture…")
    session.set_field(mac, INPUT, "AXTextArea", FIXTURE_INPUT)
    wait(lambda: session.field_equals(mac, INPUT, "AXTextArea", FIXTURE_INPUT),
         "exact deterministic fixture input", child)
    sheet_bounds("Cancel", "Apply input")
    snapshot("fixture-input", captured_revision=basis)
    press("Apply input")
    wait(lambda: session.enabled_button(mac, "Run fixture"), "configured Fixture", child)

    # Both explicit entry points are exercised from the retained editor while Testing is open.
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    library.pointer_press(mac, child, "Run & test")
    focus_mode("Fixture")
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    panel_key(mac, KEY_K, COMMAND)
    wait(lambda: focused(LAUNCHER, "AXComboBox"), "native command search", child)
    for key in (17, 14, 1, 17, 34, 45, 5):  # testing
        panel_key(mac, key)
    # The palette owns its option nodes. Exercise its selected command through
    # Return and verify the actual destination and original receipt below.
    panel_key(mac, studio.RETURN)
    wait(lambda: not find(mac, LAUNCHER, "AXComboBox"), "Testing command closed its launcher", child)
    focus_mode("Fixture")
    assert session.enabled_button(mac, origin)
    wait_receipt(lambda: receipt_row(mac, basis) == check_id,
                 "the same Check receipt after reopening Testing", f"{basis[:12]} · ")
    expect_draft()
    checkpoint("explicit-openers", mode="Fixture", focus_restored=True, origin=origin)
    snapshot("fixture-ready", mode="Fixture", capture=basis, previous_check=check_id)

    press("Run fixture")

    def fixture_receipt():
        receipt = receipt_row(mac, basis)
        if receipt and receipt != check_id and find(mac, "Passed"):
            return receipt
        return None

    fixture_id = wait_receipt(fixture_receipt, "a separate passing Fixture on the same saved capture",
                              f"{basis[:12]} · ")
    reveal(f"{basis[:12]} · {fixture_id[:12]}", "AXStaticText")
    snapshot("fixture-result", mode="Fixture", capture=basis, receipt=fixture_id)
    press("Hide developer panel")
    wait(lambda: selected(mac, "Testing") and not find(mac, "Run fixture", "AXButton"),
         "collapse Testing without discarding its selection", child)
    expect_draft()
    press("Open developer panel")
    wait_receipt(lambda: selected(mac, "Fixture") and fixture_receipt() == fixture_id,
                 "the exact Fixture receipt survived hiding and reopening", f"{basis[:12]} · ")

    # Check the live review on the catalog-authorized pure fixture. No Live is dispatched.
    library.activate(mac, "Live", RADIO)
    open_from_keyboard("Configure Live…")
    library.choose(mac, child, "Live prompt", "embedded.prompt")
    library.choose(mac, child, "Live workspace", "embedded.workspace")
    session.set_field(mac, INPUT, "AXTextArea", LIVE_INPUT)
    wait(lambda: session.field_equals(mac, INPUT, "AXTextArea", LIVE_INPUT), "exact Live input", child)
    press("Apply input")
    wait(lambda: not find(mac, "Apply input", "AXButton")
         and focused("Configure Live…", "AXButton")
         and session.enabled_button(mac, "Review Live run"),
         "the Live input sheet returned to its opener with review enabled", child)
    open_from_keyboard("Review Live run")
    wait(lambda: focused("Cancel", "AXButton")
         and find(mac, f"Saved {basis[:12]}")
         and find(mac, "Prompt embedded.prompt · Workspace embedded.workspace")
         and find(mac, "developer.live.run")
         and find(mac, "Unsaved draft edits stay in the editor."),
         "the exact Live capture, target, grant and draft exclusion", child)
    sheet_bounds("Cancel", "Run Live")
    snapshot("live-review", capture=basis, prompt="embedded.prompt", workspace="embedded.workspace")
    if compact:
        panel_key(mac, KEY_ESCAPE)
    else:
        library.pointer_press(mac, child, "Cancel")
    wait(lambda: not find(mac, "Run Live", "AXButton")
         and focused("Review Live run", "AXButton"), "Live review dismisses to its opener", child)
    wait_receipt(lambda: receipt_row(mac, basis) == fixture_id,
                 "the exact Fixture receipt survived Cancel", f"{basis[:12]} · ")
    expect_draft()
    checkpoint("live-dismissal", policy="canceled before dispatch", receipt=fixture_id,
               dismiss="Escape" if compact else "pointer Cancel")
    return {"captures": evidence, "saved_capture": basis, "check": check_id, "fixture": fixture_id,
            "header_and_palette_repeat_focus": True, "tab_roving": True,
            "editor_draft_and_selection_retained": True, "conversation_origin": origin,
            "live_review": "canceled before dispatch"}
