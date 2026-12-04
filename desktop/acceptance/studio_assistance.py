#!/usr/bin/env python3
"""Exercise checked Studio assistance from the packaged retained source editor."""

import argparse
import ctypes as C
from functools import partial
from hashlib import sha256
from math import isfinite
from pathlib import Path
from time import monotonic

import library
import session
import studio_analysis as analysis
import studio_completion_lease as lease
import studio_files as files
import studio_testing_dock as testing
import studio_workspace as studio
from qualification import BINARY, FIXTURE_CLI, REPO, digest, extract, verified_fixture, write_json
from smoke import COMMAND, KEY_ESCAPE, TITLE, find, wait

CONTROL, TAB, F12, DOWN = 1 << 18, 48, 111, 125
ENTRY = ("(* é 😀 *)\r\n"
         'let marker = "review"\r\n'
         "let first = Review_policy.normalize(`String(marker))\r\n"
         "let second = Review_policy.normalize(`String(first))\r\n"
         "let main input = Task.pure(`String(second))\r\n")
PREFIX = ENTRY.replace("Review_policy.normalize", "Review_policy.", 1)
SIGNATURE_INPUT = "{mode: [`Pass | `Review(string)]; request: {context: json; title: string}}"
LONG_SIGNATURE = f"fun({SIGNATURE_INPUT}) -> string"
HELPERS = ("let fallback : json -> string = fun input -> Json.stringify(input)\n"
           "let normalize : json -> string = fun input -> Json.stringify(input)\n"
           f"let render_signature : {SIGNATURE_INPUT} -> string = fun input -> input.request.title\n"
           "let preview_signature = render_signature\n")
DEPENDENCY = analysis.EXACT_DOCUMENT.replace(
    "let main input = Task.pure(missing)",
    'let decode thing = thing\r\nlet main input = Task.pure(`String(decode("ready")))')
APPROXIMATE = DEPENDENCY.replace('decode("ready")', 'deRAW|code|RAW("ready")')


def require_pointer_owner(mac, pid, point):
    assert mac.pid == pid, "The pointer probe must use the fixture's application"
    boolean = mac.cf.CFBooleanGetValue
    boolean.restype, boolean.argtypes = C.c_bool, [C.c_void_p]
    with session.retained(mac, mac.attr(mac.app, "AXFrontmost")) as frontmost:
        assert frontmost and boolean(frontmost), "Studio must own foreground input"

    system = mac.ax.AXUIElementCreateSystemWide
    system.restype, system.argtypes = C.c_void_p, []
    hit_at = mac.ax.AXUIElementCopyElementAtPosition
    hit_at.restype = C.c_int
    hit_at.argtypes = [C.c_void_p, C.c_float, C.c_float, C.POINTER(C.c_void_p)]
    get_pid = mac.ax.AXUIElementGetPid
    get_pid.restype, get_pid.argtypes = C.c_int, [C.c_void_p, C.POINTER(C.c_int)]
    hit, owner = C.c_void_p(), C.c_int()
    with session.retained(mac, system()) as root:
        assert root, "Could not verify pointer ownership"
        status = hit_at(root, *point, C.byref(hit))
        # The system-wide hit is used only to verify its process identity.
        with session.retained(mac, hit.value) as target:
            assert status == 0 and target and get_pid(target, C.byref(owner)) == 0 and owner.value == pid, (
                "Studio's completion target is occluded")


def contains_rect(outer, inner):
    left, top, width, height = outer
    x, y, row_width, row_height = inner
    return (row_width > 0 and row_height > 0 and left <= x and top <= y
            and x + row_width <= left + width and y + row_height <= top + height)


def clipped_above(rect, top):
    _, y, width, height = rect
    # macOS can report AppKit's empty NSRect at a translated screen origin.
    # A laid-out caret also has zero width, but has positive line height.
    return all(map(isfinite, rect)) and (
        width == height == 0 or (width >= 0 and height > 0 and y + height <= top))


def fixture(output, *, testing_dock=False, lease_checks=False):
    workspace, policy = analysis.fixture(output, include_unshared_link=False)
    for member, contents in (
            (analysis.ENTRY, ENTRY), (analysis.HELPERS, HELPERS),
            (analysis.DOCUMENT, DEPENDENCY)):
        (workspace / member).write_bytes(contents.encode("utf-8"))
    if testing_dock:
        testing.prepare_policy(policy)
    if lease_checks:
        lease.prepare(workspace)
    return workspace, policy


def open_project(mac, child, width, workspace):
    compact = width <= 510
    studio.enter_studio(mac, child)
    studio.reopen_explorer(mac, child, compact=compact)
    library.choose(mac, child, "Source root", "Root 1")
    if compact:
        files.close_pane(mac, child, "Explorer", "Toggle Explorer")
    files.open_local(mac, child, workspace)
    studio.reopen_explorer(mac, child, compact=compact)
    library.press(mac, child, "Select Project chatml.project.json")
    if not compact:
        # The declaration is loaded asynchronously. The root listing remains
        # visible while Studio replaces its actions for the selected Project.
        wait(lambda: session.enabled_button(mac, "Capture saved sources"),
             "the selected local Project before browsing its sources", child)
    if compact and find(mac, "Hide Explorer", "AXButton"):
        files.close_pane(mac, child, "Explorer", "Toggle Explorer")
    studio.reopen_explorer(mac, child, compact=compact)
    library.press(mac, child, "Browse folder src")
    library.press(mac, child, f"Open {analysis.ENTRY}")
    studio.expect_editor(mac, child, ENTRY)
    library.press(mac, child, "Open developer panel")


def hover_color_pixels(mac, screenshot_path, window, panel):
    from math import ceil, floor

    from window_pixels import read_png

    pixels = read_png(mac, screenshot_path)
    wx, wy, ww, wh = window
    x, y, width, height = panel
    sx, sy = pixels.width / ww, pixels.height / wh
    # Exclude the tooltip border and the editor outside its painted bounds.
    left = max(0, ceil((x - wx + 2) * sx))
    right = min(pixels.width, floor((x - wx + width - 2) * sx))
    top = max(0, ceil((y - wy + 2) * sy))
    bottom = min(pixels.height, floor((y - wy + height - 2) * sy))
    assert left < right and top < bottom, (window, panel)
    colors = {"keyword": (203, 181, 250), "type": (163, 196, 255),
              "variant": (240, 173, 214)}
    matches = dict.fromkeys(colors, 0)
    for py in range(top, bottom):
        for px in range(left, right):
            red, green, blue = pixels.rgb(px, py)[:3]
            for role, (r, g, b) in colors.items():
                if max(abs(red - r), abs(green - g), abs(blue - b)) <= 14:
                    matches[role] += 1
    return matches


def exercise_assistance(mac, child, output, width, workspace, *, lease_checks=False):
    from test_canvas import screenshot
    from test_gallery import GalleryMouse, element_rect
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Geometry, Selection, utf16
    from studio_sensitive_input import _completion_input_owner, _completion_option

    compact = width <= 510
    selection = Selection(mac)
    mouse = GalleryMouse(mac)

    def belongs(label, role=None, *, contains=False):
        with session.retained(mac, mac.find(TITLE, label, role, contains=contains)) as node:
            return bool(node)

    def geometry(label, role=None, *, contains=False):
        with session.retained(mac, mac.wait_find(TITLE, label, role, contains=contains)) as node:
            return element_rect(mac, node)

    def click(point):
        require_pointer_owner(mac, child.pid, point)
        mouse.send(5, point)
        mouse.send(1, point)
        mouse.send(2, point)

    def caret(index, length=0):
        studio.focus(mac, child, studio.EDITOR, studio.ROLE)
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            selection.set(node, index, length)
            wait(lambda: selection.read(node) == [index, length], "native source selection", child)

    def selected(text, index, length):
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            return selection.expect(node, text, index, length)["range_utf16"]

    def source_bounds(index, length):
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            return Geometry(mac, node).bounds(index, length)

    def point_at(index):
        bounds = source_bounds(index, 1)
        return bounds["x"] + bounds["width"] / 2, bounds["y"] + bounds["height"] / 2

    def menu(label):
        with session.retained(mac, mac.wait_find(TITLE, "Assistance")) as node:
            mac.perform(node, "AXPress")
        with session.retained(mac, mac.wait_find(TITLE, label)) as node:
            mac.perform(node, "AXPress")

    def expect_completion(label, detail):
        wait(lambda: belongs("Completions") and belongs(label), label, child)
        with session.retained(mac, mac.wait_find(TITLE, label)) as node:
            assert mac.text(node, "AXHelp") == detail

    def expect_editor(text):
        studio.expect_editor(mac, child, text)

    def expect_editor_focus():
        wait(lambda: session.focused(mac, studio.EDITOR, studio.ROLE), "native editor focus", child)

    def raw_editor_state():
        with session.retained(mac, mac.find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            if not node or mac.text(node, "AXValue") != APPROXIMATE:
                return {"exactDraft": False}
            try:
                observed_range = selection.read(node)
            except AssertionError:
                # A re-render can replace the AX element during a sample.
                observed_range = None
            return {"exactDraft": True, "rangeUtf16": observed_range,
                    "focused": session.verify_focus(mac, node)}

    def observe_raw_refusal(action, invoke, delimiter_caret):
        message = "This position has no exact authored script mapping."
        receipt = {"action": action, "expectedRangeUtf16": [delimiter_caret, 0],
                   "alreadyVisible": belongs(message), "before": raw_editor_state(),
                   "inputPosted": False, "passed": False, "transitions": []}
        started = monotonic()

        def refusal():
            visible = belongs(message)
            state = {**raw_editor_state(), "refusalVisible": visible}
            samples = receipt["transitions"]
            if not samples or samples[-1]["state"] != state:
                samples.append({"elapsedMs": round((monotonic() - started) * 1000),
                                "state": state})
            return visible and state.get("focused") and state.get("rangeUtf16") == [delimiter_caret, 0]

        try:
            assert receipt["before"] == {"exactDraft": True, "rangeUtf16": [delimiter_caret, 0],
                                         "focused": True}, receipt["before"]
            assert not receipt["alreadyVisible"], "An earlier RAW result was still visible"
            invoke()
            receipt["inputPosted"] = True
            wait(refusal, f"the RAW delimiter refusal after {action}", child)
            receipt["passed"] = True
        finally:
            receipt["checkedDraft"] = belongs(analysis.CHECKED_EMPTY)
            if not receipt["passed"]:
                receipt["otherVisibleStatuses"] = [status for status in (
                    "The source editor is unavailable.",
                    "This source has no current checked evidence.",
                    "Place the caret on a checked binding.",
                    "The destination changed. Look up the binding again.",
                    "Assistance is unavailable for this source.",
                    "Unsaved draft",
                ) if belongs(status)]
            write_json(output / f"raw-delimiter-{action}.json", receipt)

    wait(lambda: belongs(analysis.CHECKED_EMPTY), "clean selected Project", child)

    start = utf16(ENTRY[:ENTRY.index("normalize")])
    caret(start, len("normalize"))
    panel_key(mac, studio.BACKSPACE)
    expect_editor(PREFIX)
    panel_key(mac, studio.SPACE, CONTROL)
    wait(lambda: belongs("Completions") and belongs("normalize"),
         "first-use configured member completions", child)
    screenshot(mac, output / "completion.png", title=TITLE)
    panel_key(mac, DOWN)
    panel_key(mac, TAB)
    expect_editor(ENTRY)
    expect_editor_focus()
    panel_key(mac, studio.UNDO, COMMAND)
    expect_editor(PREFIX)
    selected("", start, 0)

    # Keep the same caret in an ordinary focused editor, but scroll its
    # source line out of the painted viewport. A positive sentinel range
    # distinguishes a real scroll from an unpainted or inaccessible editor.
    sentinel = "(* Scrolled completion witness *)"
    padding = "(* padding *)\r\n" * 34 + sentinel + "\r\n"
    partial_member = "normali"
    clipped_draft = ENTRY.replace("Review_policy.normalize", "Review_policy." + partial_member, 1) + padding
    head = start + utf16(partial_member)
    files.editor_text(mac, clipped_draft)
    expect_editor(clipped_draft)
    caret(head)
    expect_editor_focus()
    sentinel_index = clipped_draft.index(sentinel) + sentinel.index("witness")
    sentinel_point = utf16(clipped_draft[:sentinel_index])
    editor_bounds = geometry(studio.EDITOR, studio.ROLE)
    with session.retained(mac, mac.window(TITLE)) as window:
        window_bounds = element_rect(mac, window)
    mouse_point = (editor_bounds[0] + editor_bounds[2] / 2,
                   editor_bounds[1] + editor_bounds[3] / 2)

    def range_rect(offset, length):
        bounds = source_bounds(offset, length)
        return [bounds[key] for key in ("x", "y", "width", "height")]

    def visible_head():
        x, y, width, height = range_rect(head, 0)
        left, top, editor_width, editor_height = editor_bounds
        if width == 0 and height > 0 and left <= x < left + editor_width and (
                top <= y and y + height <= top + editor_height):
            return [x, y, width, height]
        return None

    initial_head = wait(visible_head, "a painted caret in the source editor", child)
    require_pointer_owner(mac, child.pid, mouse_point)
    session.scroll_owned(mac, mouse_point, -5000)

    geometry_sample = {}

    def clipped_geometry():
        geometry_sample.clear()
        with session.retained(mac, mac.find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            if not node:
                return None
            current_bounds = element_rect(mac, node)
            geometry_sample["editorBounds"] = current_bounds
            geometry_sample["selectedRangeUtf16"] = selection.read(node)
            ranges = Geometry(mac, node)
            for label, offset, length in (("clippedCaret", head, 0), ("clippedGlyph", head - 1, 1),
                                          ("visibleSentinel", sentinel_point, 1)):
                bounds = ranges.bounds(offset, length)
                geometry_sample[label] = [bounds[key] for key in ("x", "y", "width", "height")]
        if (geometry_sample["selectedRangeUtf16"] == [head, 0]
                and contains_rect(current_bounds, geometry_sample["visibleSentinel"])
                and all(clipped_above(geometry_sample[label], current_bounds[1])
                        for label in ("clippedCaret", "clippedGlyph"))):
            return geometry_sample.copy()
        return None

    def record_geometry_failure():
        write_json(output / "completion-editor-strip-geometry.json", {
            "initialCaret": initial_head, "initialEditorBounds": editor_bounds,
            "expectedSelectedRangeUtf16": [head, 0], "sentinelRangeUtf16": [sentinel_point, 1],
            "windowBounds": window_bounds, "observed": geometry_sample})

    def strip_option():
        with session.retained(mac, mac.find(TITLE, "Completions", "AXList")) as popup, \
                session.retained(mac, mac.find(TITLE, "normalize", "AXStaticText")) as option, \
                session.retained(mac, mac.find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
            if not (_completion_option(mac, option, popup)
                    and _completion_input_owner(mac, editor, popup, allow_editor=compact)):
                return None
            if not compact:
                with session.retained(mac, mac.attr(mac.app, "AXFocusedUIElement")) as focused:
                    if not focused or not mac.cf.CFEqual(focused, option):
                        return None
            assert mac.text(option, "AXHelp") == "Provisional · fun(json) -> string"
            return element_rect(mac, popup), element_rect(mac, option)

    def observe_strip():
        popup, row = wait(strip_option, "the exact normalize option in editor-strip completions", child)
        assert all(contains_rect(bounds, popup) for bounds in (editor_bounds, window_bounds))
        assert contains_rect(popup, row)
        # The strip aligns to the editor text clip's upper trailing corner.
        # Allow its 8-point popup inset and any inner editor/accessibility chrome.
        assert 0 <= popup[1] - editor_bounds[1] <= 32, (editor_bounds, popup)
        right_gap = editor_bounds[0] + editor_bounds[2] - popup[0] - popup[2]
        assert 0 <= right_gap <= 32, (editor_bounds, popup)
        try:
            assert clipped_geometry(), "Opening completions changed the clipped editor geometry or selection"
        except AssertionError:
            record_geometry_failure()
            raise
        expect_editor(clipped_draft)
        selected("", head, 0)
        return popup, row

    try:
        clipped = wait(clipped_geometry, "the offscreen caret and visible lower source", child)
    except (AssertionError, RuntimeError):
        record_geometry_failure()
        raise
    selected("", head, 0)
    expect_editor_focus()
    panel_key(mac, studio.SPACE, CONTROL)
    popup, row = observe_strip()
    screenshot(mac, output / "completion-editor-strip.png", title=TITLE)
    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not belongs("Completions"), "dismissed editor strip completion", child)
    expect_editor(clipped_draft)
    expect_editor_focus()
    selected("", head, 0)
    panel_key(mac, studio.SPACE, CONTROL)
    _, repeated_row = observe_strip()
    if compact:
        x, y, row_width, row_height = repeated_row
        click((x + row_width / 2, y + row_height / 2))
    else:
        panel_key(mac, TAB)
    expect_editor(ENTRY + padding)
    expect_editor_focus()
    accepted = selected("", start + len("normalize"), 0)
    panel_key(mac, studio.UNDO, COMMAND)
    expect_editor(clipped_draft)
    restored = selected("", head, 0)
    strip_evidence = {**clipped, "initialCaret": initial_head, "editorBounds": editor_bounds,
                      "popupBounds": popup, "rowBounds": row,
                      "accept": "pointer" if compact else "tab", "acceptedRangeUtf16": accepted,
                      "undoRangeUtf16": restored}
    write_json(output / "completion-editor-strip.json", strip_evidence)
    files.editor_text(mac, PREFIX)
    expect_editor(PREFIX)
    caret(start)

    lease_evidence = {}
    if lease_checks:
        probe = lease.Probe(mac, child)
        lease_evidence["environment"] = lease.environment(
            mac, child, probe, PREFIX, start, "normalize", compact=compact,
            original="Project default", alternate=analysis.ALTERNATE_ENVIRONMENT)
        studio.focus(mac, child, studio.EDITOR, studio.ROLE)

    menu("Show completions")
    wait(lambda: belongs("Completions"), "menu-triggered native completions", child)
    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not belongs("Completions"), "dismissed completion offer", child)
    expect_editor_focus()
    selected("", start, 0)
    menu("Show completions")
    wait(lambda: belongs("Completions"), "reopened completion offer", child)
    x, y, row_width, row_height = geometry("normalize")
    click((x + row_width / 2, y + row_height / 2))
    expect_editor(ENTRY)
    expect_editor_focus()
    assert (workspace / analysis.ENTRY).read_bytes() == ENTRY.encode("utf-8")

    caret(start + 3)
    symbol_point = point_at(start + 3)
    mouse.check_owner(symbol_point)
    mouse.send(5, symbol_point)
    hover_type = "fun(json) -> string"
    hover_label = hover_type + "\nChecked · review"
    wait(lambda: belongs(hover_label), "exact checked pointer hover", child)
    screenshot(mac, output / "hover.png", title=TITLE)
    x, y, card_width, card_height = geometry("Hover information")
    source_x, source_y = symbol_point
    occurrence = source_bounds(start, len("normalize"))
    left = max(x, occurrence["x"])
    right = min(x + card_width, occurrence["x"] + occurrence["width"])
    travel = {"sourcePoint": symbol_point, "occurrence": occurrence,
              "panel": [x, y, card_width, card_height], "overlap": [left, right], "moves": []}

    def hover_move(target, leg):
        mouse.check_owner(target)
        mouse.send(5, target)
        visible = belongs(hover_label)
        travel["moves"].append({"point": target, "leg": leg, "visible": visible})
        assert visible, f"hover disappeared {leg}"

    try:
        assert right - left >= 2, "hover panel has no usable overlap with the active occurrence"
        # Move within the occurrence first if the panel is offset, then cross
        # the actual shared gap. Every intermediate point must retain the card.
        cross_x = min(max(source_x, left + 1), right - 1)
        if cross_x != source_x:
            for step in range(1, 5):
                hover_move((source_x + (cross_x - source_x) * step / 4, source_y),
                           "moving within the source occurrence")
        inside_y = y + card_height / 2
        for step in range(1, 13):
            hover_move((cross_x, source_y + (inside_y - source_y) * step / 12),
                       "crossing its source-to-panel gap")
        hover_move((x + card_width / 2, inside_y), "moving inside its panel")
    finally:
        write_json(output / "hover-pointer-travel.json", travel)
    expect_editor_focus()
    selected("", start + 3, 0)
    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not belongs(hover_label), "dismissed hover", child)

    menu("Show symbol info")
    wait(lambda: belongs("Definition", "AXButton") and belongs("References", "AXButton"),
         "explicit checked symbol actions", child)
    wait(lambda: session.focused(mac, "Definition", "AXButton"),
         "symbol actions enter keyboard focus", child)
    panel_key(mac, TAB)
    wait(lambda: session.focused(mac, "References", "AXButton"),
         "keyboard access to References", child)
    screenshot(mac, output / "symbol-focus.png", title=TITLE)
    panel_key(mac, KEY_ESCAPE)
    expect_editor_focus()
    selected("", start + 3, 0)

    panel_key(mac, F12, studio.SHIFT)
    declaration = f"Declaration {analysis.HELPERS}:2:5"
    wait(lambda: belongs("2 references") and belongs(declaration, "AXButton"),
         "checked declaration and reference rows", child)
    wait(lambda: session.focused(mac, declaration, "AXButton"), "first reference row focus", child)
    screenshot(mac, output / "references.png", title=TITLE)
    panel_key(mac, studio.RETURN)
    expect_editor(HELPERS)
    expect_editor_focus()
    selected("normalize", utf16(HELPERS[:HELPERS.index("normalize")]), len("normalize"))
    screenshot(mac, output / "definition.png", title=TITLE)
    long_label = LONG_SIGNATURE + "\nChecked · review"
    long_caret = utf16(HELPERS[:HELPERS.rindex("render_signature") + 4])
    caret(long_caret)
    long_point = point_at(long_caret)
    require_pointer_owner(mac, child.pid, long_point)
    mouse.send(5, long_point)
    wait(lambda: belongs(long_label), "complete attributed record and variant hover", child)
    long_panel = geometry("Hover information")
    with session.retained(mac, mac.window(TITLE)) as window:
        window_bounds = element_rect(mac, window)
    editor_bounds = geometry(studio.EDITOR, studio.ROLE)
    assert contains_rect(window_bounds, long_panel) and contains_rect(editor_bounds, long_panel), (
        window_bounds, editor_bounds, long_panel)
    assert long_panel[3] > card_height and long_panel[3] <= 181, (long_panel, card_height)
    long_screenshot = output / "hover-long-signature.png"
    screenshot(mac, long_screenshot, title=TITLE)
    colors = hover_color_pixels(mac, long_screenshot, window_bounds, long_panel)
    assert all(count > 0 for count in colors.values()), colors
    expect_editor(HELPERS)
    expect_editor_focus()
    selected("", long_caret, 0)
    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not belongs(long_label), "dismissed attributed hover", child)
    expect_editor_focus()
    selected("", long_caret, 0)
    library.press(mac, child, f"Close {analysis.HELPERS}")
    expect_editor(ENTRY)
    caret(start + 3)
    panel_key(mac, F12)
    expect_editor(HELPERS)
    expect_editor_focus()
    selected("normalize", utf16(HELPERS[:HELPERS.index("normalize")]), len("normalize"))
    library.press(mac, child, f"Close {analysis.HELPERS}")
    expect_editor(ENTRY)

    helper = workspace / analysis.HELPERS
    original_helper = helper.read_bytes()
    assert original_helper == HELPERS.encode("utf-8")
    try:
        helper.write_bytes(original_helper.replace(b"let normalize", b"let moved_normalize"))
        caret(start + 3)
        panel_key(mac, F12)
        refused = (
            "This source has no current checked evidence.",
            "The destination changed. Look up the binding again.",
            "The checked destination is unavailable in this working copy.",
        )
        destination_result = wait(lambda: next((message for message in refused if belongs(message)), None),
                                  "withdrawal of the checked destination after its saved source changed", child)
        expect_editor(ENTRY)
        selected("", start + 3, 0)
    finally:
        helper.write_bytes(original_helper)

    studio.reopen_explorer(mac, child, compact=compact)
    library.press(mac, child, "Up to parent folder")
    library.press(mac, child, f"Open {analysis.DOCUMENT}")
    expect_editor(DEPENDENCY)
    authored_call = utf16(DEPENDENCY[:DEPENDENCY.index('decode("ready")')])
    authored_declaration = utf16(DEPENDENCY[:DEPENDENCY.index("decode thing")])
    caret(authored_call + 2)
    panel_key(mac, F12)
    wait(lambda: session.focused(mac, studio.EDITOR, studio.ROLE), "projected source focus", child)
    expected = [authored_declaration, len("decode")]
    last_range = None

    def at_definition(text=DEPENDENCY):
        nonlocal last_range
        # A native reveal can replace the accessibility element for the editor.
        # Read the current editor each time, without changing focus or selection.
        with session.retained(mac, mac.find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            if not node or mac.text(node, "AXValue") != text:
                return False
            last_range = selection.read(node)
            return last_range == expected and mac.text(node, "AXSelectedText") == "decode"

    try:
        wait(at_definition, "exact authored declaration projection", child)
    except RuntimeError:
        write_json(output / "authored-definition-selection.json",
                   {"call": authored_call, "expected": expected, "observed": last_range,
                    "focused": session.focused(mac, studio.EDITOR, studio.ROLE)})
        raise
    screenshot(mac, output / "projected-definition.png", title=TITLE)

    # The explicit opt-in offers a whole selected script body, not a
    # speculative expansion of the current token or a mutation on open.
    label = "Checked one-off script example"
    detail = "Checked template · Replaces the selected script body"
    caret(authored_call + 2)
    menu("Show checked script example")
    expect_completion(label, detail)
    screenshot(mac, output / "checked-template.png", title=TITLE)
    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not belongs("Completions"), "dismissed checked template", child)
    expect_editor(DEPENDENCY)
    expect_editor_focus()
    selected("", authored_call + 2, 0)

    menu("Show checked script example")
    expect_completion(label, detail)
    panel_key(mac, TAB)
    body_start = DEPENDENCY.index(">", DEPENDENCY.index("<script")) + 1
    body_end = DEPENDENCY.index("</script>", body_start)
    example = "let main input = Task.pure(input)"
    expect_editor(DEPENDENCY[:body_start] + example + DEPENDENCY[body_end:])
    expect_editor_focus()
    panel_key(mac, studio.UNDO, COMMAND)
    expect_editor(DEPENDENCY)
    selected("", authored_call + 2, 0)

    # Put a real partial path in an unsaved authored attribute. The host must
    # supply the eligible file and the native offer must preserve the rest.
    prefix = "src/helpe"
    path_draft = DEPENDENCY + (f'<script id="path-preview" language="chatml" '
                               f'kind="tool" src="{prefix}"/>\r\n')
    files.editor_text(mac, path_draft)
    expect_editor(path_draft)
    path_start = path_draft.index(prefix)
    path_caret = utf16(path_draft[:path_start + len(prefix)])
    caret(path_caret)
    panel_key(mac, studio.SPACE, CONTROL)
    expect_completion(analysis.HELPERS, "Authorized path")
    screenshot(mac, output / "authorized-path.png", title=TITLE)
    row_bounds = geometry(analysis.HELPERS)
    editor_bounds = geometry(studio.EDITOR, studio.ROLE)
    with session.retained(mac, mac.window(TITLE)) as window:
        window_bounds = element_rect(mac, window)
    assert contains_rect(editor_bounds, row_bounds) and contains_rect(window_bounds, row_bounds), (
        "The full path completion row must fit inside its editor and window", row_bounds, editor_bounds)
    x, y, row_width, row_height = row_bounds
    click((x + row_width / 2, y + row_height / 2))
    accepted_caret = utf16(path_draft[:path_start] + analysis.HELPERS)
    expect_editor(path_draft[:path_start] + analysis.HELPERS + path_draft[path_start + len(prefix):])
    expect_editor_focus()
    accepted_range = selected("", accepted_caret, 0)
    assert not belongs("Completions"), "Accepted path completion stayed open"
    panel_key(mac, studio.UNDO, COMMAND)
    expect_editor(path_draft)
    expect_editor_focus()
    undo_range = selected("", path_caret, 0)

    if lease_checks:
        lease_evidence["typingUndo"] = lease.current_edit(mac, probe, path_draft, path_caret, analysis.HELPERS)
        lease_evidence["hideRemount"] = lease.retained_remount(
            mac, child, probe, path_draft, path_caret, analysis.HELPERS, analysis.DOCUMENT, compact=compact)
        lease_evidence["pathAuthority"] = lease.paths(mac, child, output, DEPENDENCY)

    files.editor_text(mac, APPROXIMATE)
    expect_editor(APPROXIMATE)
    # RAW markup splits the range of the use "decode", but the "code"
    # payload still has exact authored bytes. The delimiter itself does not.
    payload_caret = utf16(APPROXIMATE[:APPROXIMATE.index("code|RAW")]) + 2
    caret(payload_caret)
    panel_key(mac, F12)
    wait(lambda: at_definition(APPROXIMATE),
         "the exact declaration from the mapped RAW payload", child)
    delimiter_caret = utf16(APPROXIMATE[:APPROXIMATE.index("RAW|code")]) + 1
    write_json(output / "raw-payload-definition.json", {
        "draftSha256": sha256(APPROXIMATE.encode()).hexdigest(),
        "payloadRangeUtf16": [payload_caret, 0], "delimiterRangeUtf16": [delimiter_caret, 0],
        "declaration": raw_editor_state(), "expectedDeclarationRangeUtf16": expected,
    })
    caret(delimiter_caret)
    try:
        observe_raw_refusal("f12", lambda: panel_key(mac, F12), delimiter_caret)
    except RuntimeError:
        # Preserve the failed shortcut. The ordinary menu is a separate
        # observation from the same verified caret, never a retry for this gate.
        if child.poll() is None:
            try:
                screenshot(mac, output / "raw-delimiter-f12-failed.png", title=TITLE)
                observe_raw_refusal("menu", lambda: menu("Go to definition"), delimiter_caret)
                screenshot(mac, output / "raw-delimiter-menu-refused.png", title=TITLE)
            except (AssertionError, RuntimeError) as diagnostic:
                print(f"Separate RAW menu diagnostic ended: {diagnostic}", flush=True)
        raise
    screenshot(mac, output / "raw-delimiter-refused.png", title=TITLE)
    selected("", delimiter_caret, 0)
    assert (workspace / analysis.DOCUMENT).read_bytes() == DEPENDENCY.encode("utf-8")
    assert (workspace / analysis.HELPERS).read_bytes() == HELPERS.encode("utf-8")
    return {"completion": "first-use Tab and pointer, one Undo", "hover": "pointer travel and Escape",
            "editorStripCompletion": strip_evidence,
            "chatmd_completion": "checked body Escape, Tab and Undo; authorized path click and Undo",
            "authorized_path": {"rowBounds": row_bounds, "editorBounds": editor_bounds,
                                "acceptedRangeUtf16": accepted_range, "undoRangeUtf16": undo_range},
            "hover_signature": hover_type,
            "attributed_hover": {"shortLabel": hover_label, "shortBounds": travel["panel"],
                                 "longLabel": long_label, "longBounds": long_panel,
                                 "editorBounds": editor_bounds, "colorPixels": colors},
            "symbol": "checked details and both focused actions", "references": "focused admitted rows",
            "definition": "imported and ChatMD exact projection", "projection_refused": "RAW source",
            "destination_refused": destination_result, "completionLeases": lease_evidence,
            "source_unchanged": True}


def exercise(mac, child, output, width, workspace, *, testing_dock, testing_only):
    open_project(mac, child, width, workspace)
    evidence = {}
    if testing_dock or testing_only:
        evidence["testing"] = testing.exercise(mac, child, output, width, workspace, analysis.ENTRY, ENTRY)
        write_json(output / "testing.json", evidence["testing"])
        if testing_only:
            return {**evidence, "ime": {"status": "untested"}}
        library.activate(mac, "Problems", studio.TAB_ROLE)
        files.editor_text(mac, ENTRY)
        studio.expect_editor(mac, child, ENTRY)
    assistance = exercise_assistance(mac, child, output, width, workspace)
    if testing_dock:
        write_json(output / "assistance.json", assistance)
        return {**assistance, **evidence}
    return assistance


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("package", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path)
    parser.add_argument("--size", action="append")
    scenario = parser.add_mutually_exclusive_group()
    scenario.add_argument("--testing-dock", action="store_true",
                          help="exercise Testing then assistance in the same Studio workspace")
    scenario.add_argument("--testing-only", action="store_true",
                          help="exercise only Testing in the same admitted Studio workspace")
    parser.add_argument("--ime", action="store_true",
                        help="explicitly allow temporary OS input-source changes for the IME check")
    args = parser.parse_args()
    testing_requested = args.testing_dock or args.testing_only
    if testing_requested and args.embedded_cli is None:
        parser.error("Testing qualification requires the packaged candidate's --embedded-cli")
    if args.testing_only and args.ime:
        parser.error("--ime requires the assistance scenario")
    package = args.package.resolve()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    manifest = extract(package, output / "extracted")
    app = output / "extracted" / BINARY
    cli = args.embedded_cli or REPO / "_build/default/bin/main.exe"
    if testing_requested:
        if manifest.get("sourceClean") is not True:
            raise ValueError("Testing qualification requires a clean package source revision")
        cli = verified_fixture(package, manifest, "fixtureCli", FIXTURE_CLI)
        if args.embedded_cli != cli:
            parser.error("--embedded-cli must identify the package's verified fixture/ochat")
        from test_agent_chat import Mac

        Mac.require_accessibility()
    results = []
    sizes = args.size or (["1280x800", "390x760"] if testing_requested else ["1440x900", "390x760"])
    for size in sizes:
        dimensions = tuple(map(int, size.split("x")))
        ime = {"status": "untested"}
        if args.ime:
            from studio_sensitive_input import ime_phase

            ime = ime_phase(app, dimensions, cli, output)
        with session.serving() as (endpoint, arrivals):
            result = analysis.drive(app, output / size, dimensions, endpoint, arrivals, cli=cli,
                                    prepare_fixture=partial(fixture, testing_dock=testing_requested),
                                    exercise_studio=partial(exercise, testing_dock=args.testing_dock,
                                                            testing_only=args.testing_only))
            result["native_interactions"]["ime"] = ime
            results.append({name: result[name] for name in (
                "requested", "actual", "provider_calls", "native_interactions")})
    receipt = {"package": manifest, "binary_sha256": digest(app), "results": results}
    if args.embedded_cli is not None:
        receipt["fixture_cli_sha256"] = digest(cli)
    write_json(output / "receipt.json", receipt)


if __name__ == "__main__":
    main()
