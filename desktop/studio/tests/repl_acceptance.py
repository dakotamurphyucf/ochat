#!/usr/bin/env python3
"""Exercise the retained Studio REPL with AppKit input and a real Embedded host."""

import argparse
import ctypes as C
import hashlib
import json
import os
from pathlib import Path
import re
import signal
import subprocess
import sys
import time

TITLE = "OChat Studio REPL"
COMPOSER = "ChatML expression"
SOURCE = "Saved ChatML source"
DRAFT = "Task.pure(17)"
SHIFT = 1 << 17
CONTROL = 1 << 18
PRIMARY = 1 << 20


def wait_for(check, description):
    deadline = time.monotonic() + 12
    while time.monotonic() < deadline:
        result = check()
        if result:
            return result
        time.sleep(.05)
    raise AssertionError(description)


def press(mac, name, role="AXButton"):
    node = mac.wait_find(TITLE, name, role)
    try:
        mac.perform(node, "AXPress")
    finally:
        mac.release(node)


def visible(mac, text, role=None):
    node = mac.find(TITLE, text, role)
    if node:
        mac.release(node)
    return bool(node)


def latest(log, kind):
    for line in reversed(log.read_text().splitlines()):
        if line.startswith("NATIVE "):
            try:
                record = json.loads(line.removeprefix("NATIVE "))
            except json.JSONDecodeError:
                continue
            if record["kind"] == kind:
                return record
    return {}


def draft(mac, expected):
    mac.field(TITLE, COMPOSER, "AXTextField", expected)
    wait_for(lambda: mac.field(TITLE, COMPOSER, "AXTextField") == expected, expected)


def native_input(log, *, text=None, marked=False, focused=True, selection=None):
    def matches():
        state = latest(log, "composer")
        if (state.get("marked") == marked and state.get("focused") == focused
                and (text is None or state["text"] == text)
                and (selection is None or (state["anchor"], state["head"]) == selection)):
            return state
        return None

    return wait_for(matches, f"Expected composer state text={text!r} marked={marked} "
                             f"focused={focused} selection={selection}; last={latest(log, 'composer')}")


def reach_composer(mac, log):
    for _ in range(20):
        if latest(log, "composer").get("focused"):
            return
        focused = mac.attr(mac.app, "AXFocusedUIElement")
        try:
            flags = CONTROL if focused and mac.text(focused, "AXRole") == "AXTextArea" else 0
            mac.key(48, flags=flags)
            if focused:
                equal = mac.cf.CFEqual
                equal.restype, equal.argtypes = C.c_bool, [C.c_void_p, C.c_void_p]

                def advanced():
                    current = mac.attr(mac.app, "AXFocusedUIElement")
                    if not current:
                        return False
                    try:
                        return not equal(current, focused)
                    finally:
                        mac.release(current)

                wait_for(advanced, "Native Tab did not advance REPL focus")
        finally:
            if focused:
                mac.release(focused)
    raise AssertionError("The composer was unreachable by keyboard")


def submit(mac, log, expression):
    draft(mac, expression)
    mac.key(36)
    native_input(log, text="")


def rectangle(mac, title, role):
    from test_gallery import element_rect

    node = mac.wait_find(TITLE, title, role)
    try:
        return element_rect(mac, node)
    finally:
        mac.release(node)


def scroll(mac, target, role, delta):
    from test_gallery import GalleryMouse

    x, y, w, h = rectangle(mac, target, role)
    point = x + w / 2, y + h / 2
    mouse = GalleryMouse(mac)
    mouse.check_owner(point)
    mouse.send(5, point)
    create = mac.cg.CGEventCreateScrollWheelEvent2
    create.restype = C.c_void_p
    create.argtypes = [C.c_void_p, C.c_uint, C.c_uint, C.c_int, C.c_int, C.c_int]
    locate = mac.cg.CGEventSetLocation
    locate.restype = None
    locate.argtypes = [C.c_void_p, GalleryMouse.Point]
    event = create(None, 0, 1, delta, 0, 0)
    try:
        assert event
        locate(event, GalleryMouse.Point(*point))
        mouse.post(0, event)
    finally:
        if event:
            mac.release(event)


def source_pixels(mac, output):
    from PIL import Image
    from test_canvas import screenshot
    from test_gallery import element_rect

    window = mac.window(TITLE)
    try:
        wx, wy, ww, wh = element_rect(mac, window)
    finally:
        mac.release(window)
    x, y, w, h = rectangle(mac, SOURCE, "AXTextArea")
    screenshot(mac, output, title=TITLE)
    with Image.open(output) as image:
        sx, sy = image.width / ww, image.height / wh
        # Exclude the outer native border, focus ring, and scrollbar.
        bounds = (round((x - wx + 7) * sx), round((y - wy + 6) * sy),
                  round((x - wx + w - 18) * sx), round((y - wy + h - 6) * sy))
        return hashlib.sha256(image.crop(bounds).tobytes()).hexdigest()


def exact_identity(mac, visible_label, description, wire_prefix):
    node = mac.find(TITLE, visible_label + " ", "AXStaticText", contains=True)
    if not node:
        return None
    try:
        values = [mac.text(node, field) for field in ("AXTitle", "AXHelp", "AXValue")]
    finally:
        mac.release(node)
    compact = next((value for value in values
                    if value and re.fullmatch(visible_label + r" [a-f0-9]{8}", value)), None)
    exact = next((value.removeprefix(description + " ") for value in values
                  if value and value.startswith(description + " " + wire_prefix)), None)
    return (compact, exact) if compact and exact else None


def verify_reset_identity(mac, width):
    def current():
        instance = exact_identity(mac, "REPL", "REPL instance ID", "ri_")
        epoch = exact_identity(mac, "Epoch", "REPL epoch ID", "re_")
        return (instance, epoch) if instance and epoch else None

    original_instance, original_epoch = wait_for(current, "Missing exact REPL identities")
    press(mac, "Reset REPL")
    instance, epoch = wait_for(
        lambda: result if (result := current()) and result[1] != original_epoch else None,
        "Real Reset did not publish a changed Epoch label and identity",
    )
    assert instance == original_instance, (instance, original_instance)
    assert epoch[0] != original_epoch[0] and epoch[1] != original_epoch[1]
    print(f"REPL_RESET_IDENTITY_OK {width} {instance[0]} {original_epoch[0]} -> {epoch[0]}",
          flush=True)


def exercise(mac, log, output, width, height):
    from PIL import Image
    from mac_input_source import MODE, Sources, foreground_keys, japanese_source
    from test_canvas import screenshot
    from test_gallery import GalleryMouse

    if width <= 570:
        press(mac, "Toggle sidebar")
    press(mac, "Agent Studio")
    press(mac, "REPL", "AXRadioButton")
    press(mac, "Create REPL")
    mac.release(mac.wait_find(TITLE, COMPOSER, "AXTextField"))
    reach_composer(mac, log)
    native_input(log, text="")
    submit(mac, log, "21 + 21")
    mac.wait_text(TITLE, "int = 42")
    submit(mac, log, "Task.pure(8)")
    assert not visible(mac, "Task succeeded 8")
    press(mac, "Run Task 1")
    mac.wait_text(TITLE, "Task succeeded 8")

    unscrolled = source_pixels(mac, output / "source-before-scroll.png")
    scroll(mac, SOURCE, "AXTextArea", -135)
    time.sleep(.2)
    scrolled = source_pixels(mac, output / "source-pre-move.png")
    assert scrolled != unscrolled, "Source did not actually scroll"

    reach_composer(mac, log)
    draft(mac, DRAFT)
    mac.key(124, flags=PRIMARY)  # End of the single-line draft.
    for _ in range(3):
        mac.key(123)
    for _ in range(5):
        mac.key(123, flags=SHIFT)
    native_input(log, text=DRAFT, selection=(10, 5))

    def capture(placement):
        assert mac.field(TITLE, COMPOSER, "AXTextField") == DRAFT
        native_input(log, text=DRAFT, selection=(10, 5))
        path = output / f"{width}-{placement}.png"
        screenshot(mac, path, title=TITLE)
        with Image.open(path) as image:
            assert image.width % width == 0
            scale = image.width // width
            # Window capture includes AppKit's native one-point frame edge.
            assert 0 <= image.height - height * scale <= scale, image.size
        print(f"REPL_PLACEMENT {width} {placement} backward=10:5 focus=composer", flush=True)

    capture("dock")
    if width == 570:
        expand_x, _, expand_width, _ = rectangle(mac, "Expand REPL", "AXButton")
        submit_x, _, submit_width, _ = rectangle(mac, "Submit", "AXButton")
        assert abs(expand_x + expand_width - (submit_x + submit_width)) <= 4, (
            "Wrapped dock actions did not align with the trailing composer edge"
        )
    press(mac, "Open REPL as tab")
    mac.release(mac.wait_find(TITLE, "Dock REPL", "AXButton"))
    capture("tab")
    press(mac, "Expand REPL")
    mac.release(mac.wait_find(TITLE, "Return to tab", "AXButton"))
    capture("expanded")
    if width <= 570:
        press(mac, "Return to tab")
    else:
        mac.key(53)  # Escape outside composition takes the saved return route.
    mac.release(mac.wait_find(TITLE, "Dock REPL", "AXButton"))
    capture("returned-tab")
    press(mac, "Dock REPL")
    mac.release(mac.wait_find(TITLE, "Open REPL as tab", "AXButton"))
    capture("returned-dock")
    returned = source_pixels(mac, output / "source-returned.png")
    assert scrolled == returned, "Source viewport changed during REPL placement moves"
    print("REPL_SOURCE_SCROLL_RETAINED", width, scrolled, flush=True)

    if width <= 570:
        verify_reset_identity(mac, width)
        return

    # This second pass uses enough real submissions to place a stable reading
    # anchor well beyond the viewport's clamped start and end.
    for number in range(101, 117):
        submit(mac, log, str(number))
    wait_for(lambda: latest(log, "viewport").get("at_end"), "REPL did not follow new output")
    for _ in range(5):
        scroll(mac, "REPL transcript", "AXGroup", 135)
        time.sleep(.15)
        if latest(log, "viewport").get("first", 100) <= 6:
            break
    anchor = wait_for(
        lambda: (p if (p := latest(log, "viewport")).get("anchor") and not p.get("at_end")
                 and p.get("first", 100) <= 6 else None),
        "Older output did not receive a reading anchor",
    )
    press(mac, "Open REPL as tab")
    mac.release(mac.wait_find(TITLE, "Dock REPL", "AXButton"))
    retained = wait_for(lambda: (p if (p := latest(log, "viewport")).get("anchor") == anchor["anchor"]
                                  and not p.get("at_end") else None),
                        "Opening a tab replaced the reading anchor")
    assert abs(retained["offset"] - anchor["offset"]) < 2, (anchor, retained)
    press(mac, "Latest output")
    wait_for(lambda: latest(log, "viewport").get("at_end"), "Latest output did not reveal the end")
    print("REPL_TRANSCRIPT_ANCHOR_RETAINED", anchor["anchor"], flush=True)

    # No direct-to-PID shortcuts during IME. The borrowed helper proves each
    # global key still belongs to this exact foreground child and restores TIS.
    draft(mac, DRAFT)
    press(mac, "Expand REPL")
    mac.release(mac.wait_find(TITLE, "Return to tab", "AXButton"))
    native_input(log, text=DRAFT)
    ime_output = output / "ime"
    ime_output.mkdir()
    expected_preedit = DRAFT + "に"

    def romaji_observation():
        state = latest(log, "composer")
        observed = state.get("text"), state.get("marked")
        if observed in ((expected_preedit, True), (DRAFT + "ni", False)):
            return state
        return None

    sources = Sources(mac)
    try:
        with japanese_source(sources, ime_output):
            window = mac.window(TITLE)
            try:
                mac.set(mac.app, "AXFrontmost", mac.true)
                mac.perform(window, "AXRaise")
            finally:
                mac.release(window)
            foreground_keys(mac)
            for attempt in range(2):
                # Focus the field through the real input context before
                # selecting Japanese. macOS can restore a remembered per-app
                # source when the newly raised window receives key focus.
                if attempt == 0:
                    node = mac.wait_find(TITLE, COMPOSER, "AXTextField")
                    try:
                        mac.set(node, "AXFocused", mac.true)
                    finally:
                        mac.release(node)
                else:
                    x, y, field_width, field_height = rectangle(mac, COMPOSER, "AXTextField")
                    point = x + field_width * .75, y + field_height / 2
                    mouse = GalleryMouse(mac)
                    for event in (5, 1, 2):
                        mouse.check_owner(point)
                        mouse.send(event, point)
                native_input(log, text=DRAFT)
                mac.key(124, flags=PRIMARY)
                sources.checked(sources.select, MODE)
                time.sleep(1.)
                assert sources.selected() == MODE
                for code in (45, 34):  # Actual Japanese Romaji “ni” under Hiragana.
                    mac.key(code)
                    time.sleep(.15)
                state = wait_for(
                    romaji_observation,
                    f"AppKit did not produce marked Japanese text {expected_preedit!r} "
                    "or deliver the literal Romaji keys",
                )
                if state["marked"]:
                    break
                draft(mac, DRAFT)
            else:
                raise AssertionError("Japanese input context did not activate")
            print("REPL_IME_PREEDIT", state["text"], flush=True)
            press(mac, "Return to tab")
            mac.wait_text(TITLE, "Finish composition or press Escape")
            assert visible(mac, "Return to tab", "AXButton")
            preedit = native_input(log, text=expected_preedit, marked=True)
            for _ in range(3):
                mac.key(53)
                time.sleep(.3)
                assert visible(mac, "Return to tab", "AXButton"), "IME Escape moved the REPL"
                if latest(log, "composer").get("marked") is False:
                    break
            settled = native_input(log)
            assert settled["text"] in (DRAFT, preedit["text"]), settled
            mac.key(53)
            mac.release(mac.wait_find(TITLE, "Dock REPL", "AXButton"))
            native_input(log, text=settled["text"])
            print("REPL_IME_SETTLED", repr(settled["text"]), flush=True)
    finally:
        sources.close()
    print("REPL_IME_ESCAPE_OK", flush=True)
    verify_reset_identity(mac, width)


def launch(args, width, height):
    from test_agent_chat import Mac

    output = args.output / str(width)
    output.mkdir()
    root = output / "host"
    root.mkdir()
    log_path = output / "native.log"
    with log_path.open("xb") as log:
        child = subprocess.Popen(
            [args.fixture, "--native", root, str(width), str(height), args.resources],
            cwd=output, stdout=log, stderr=subprocess.STDOUT, start_new_session=True,
        )
        mac = Mac(child.pid, child)
        try:
            exercise(mac, log_path, output, width, height)
            mac.close(TITLE)
            assert child.wait(timeout=15) == 0
        finally:
            mac.release(mac.app)
            if child.poll() is None:
                os.killpg(child.pid, signal.SIGKILL)
                child.wait(timeout=5)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--fixture", required=True, type=lambda path: Path(path).resolve(strict=True))
    parser.add_argument("--resources", required=True, type=lambda path: Path(path).resolve(strict=True))
    parser.add_argument("--gpuio-scripts", required=True, type=lambda path: Path(path).resolve(strict=True))
    parser.add_argument("--output", required=True, type=lambda path: Path(path).resolve())
    parser.add_argument("--size", choices=("regular", "compact", "both"), default="both")
    args = parser.parse_args()
    sys.path.insert(0, str(args.gpuio_scripts))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    args.output.mkdir()
    if args.size in ("compact", "both"):
        launch(args, 570, 700)
    if args.size in ("regular", "both"):
        launch(args, 1440, 900)


if __name__ == "__main__":
    main()
