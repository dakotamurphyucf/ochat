#!/usr/bin/env python3
"""Drive the scoped native Studio trace reader against its real Embedded host."""

import argparse
import ctypes as C
import os
from pathlib import Path
import signal
import subprocess
import sys

from repl_acceptance import wait_for

TITLE = "OChat Studio Traces"
DRAFT = "Studio source draft"


def find(mac, name, role=None, **kwargs):
    return mac.find(TITLE, name, role, **kwargs)


def press(mac, name, role="AXButton", **kwargs):
    node = mac.wait_find(TITLE, name, role, **kwargs)
    try:
        mac.perform(node, "AXPress")
    finally:
        mac.release(node)


def focused(mac, node):
    current = mac.attr(mac.app, "AXFocusedUIElement")
    if not current:
        return False
    try:
        equals = mac.cf.CFEqual
        equals.restype = C.c_bool
        equals.argtypes = [C.c_void_p, C.c_void_p]
        return equals(current, node)
    finally:
        mac.release(current)


def selected_text(mac, label):
    node = mac.wait_find(TITLE, label, "AXTextArea")
    try:
        return mac.text(node, "AXSelectedText")
    finally:
        mac.release(node)


def capture(mac, output, width, height, state):
    from PIL import Image
    from test_canvas import screenshot

    path = output / f"{state}.png"
    screenshot(mac, path, title=TITLE)
    with Image.open(path) as image:
        assert image.width % width == 0, image.size
        scale = image.width // width
        assert 0 <= image.height - height * scale <= scale, image.size
    print(f"TRACE_CAPTURE {width} {state}", flush=True)


def capture_excerpt(mac, output, width, height, exact):
    from PIL import Image
    from test_canvas import screenshot
    from test_gallery import element_rect

    text = mac.wait_find(TITLE, exact, "AXStaticText", contains=True)
    window = mac.window(TITLE)
    try:
        values = [mac.text(text, field) or "" for field in ("AXTitle", "AXValue")]
        excerpt = next(value for value in values if exact in value)
        assert "Unsaved native draft" not in excerpt and excerpt.count(exact) == 1
        x, y, text_width, text_height = element_rect(mac, text)
        wx, wy, ww, wh = element_rect(mac, window)
    finally:
        mac.release(text)
        mac.release(window)
    mac.wait_text(TITLE, "CRLF")
    path = output / "historical-excerpt.png"

    def painted_range():
        screenshot(mac, path, title=TITLE)
        with Image.open(path).convert("RGB") as image:
            assert image.width % width == 0, image.size
            scale = image.width // width
            assert 0 <= image.height - height * scale <= scale, image.size
            sx, sy = image.width / ww, image.height / wh
            bounds = (round((x - wx) * sx), round((y - wy) * sy),
                      round((x - wx + text_width) * sx), round((y - wy + text_height) * sy))
            assert bounds[2] > bounds[0] and bounds[3] > bounds[1], bounds
            pixels = image.crop(bounds).getdata()
            # The trace accent's translucent fill is substantially brighter
            # than the source base and distinguished from pale text ink.
            marked = sum(42 <= r <= 100 and 38 <= g <= 100 and b >= max(r, g) + 12
                         for r, g, b in pixels)
        return marked > 100 * scale * scale

    wait_for(painted_range, "The exact range was not visibly marked with Done focused")
    print(f"TRACE_CAPTURE {width} historical-excerpt", flush=True)


def first_source(mac):
    for index in range(1, 25):
        mac.wait_text(TITLE, f"Page {index}")
        event = find(mac, "main.chatml:", "AXButton", contains=True)
        if event:
            return event
        press(mac, "Next trace page")
    raise AssertionError("Real Fixture recording did not expose a captured source event")


def select_receipt(mac, kind):
    press(mac, "Execution receipt", "AXPopUpButton")
    press(mac, f" · {kind} · ", "AXStaticText", contains=True)
    popup = mac.wait_find(TITLE, "Execution receipt", "AXPopUpButton")
    try:
        wait_for(lambda: f" · {kind} · " in (mac.text(popup, "AXValue") or ""),
                 f"Selected receipt did not change to {kind}")
        wait_for(lambda: focused(mac, popup), "Selecting a receipt did not restore selector focus")
    finally:
        mac.release(popup)
    mac.wait_text(TITLE, "Page 1")


def exercise(mac, log, output, width, height):
    press(mac, "View trace")
    mac.wait_text(TITLE, "Page 1")
    capture(mac, output, width, height, "fixture-page-1")
    press(mac, "Next trace page")
    mac.wait_text(TITLE, "Page 2")
    press(mac, "Previous trace page")
    mac.wait_text(TITLE, "Page 1")

    source_event = first_source(mac)
    try:
        site = mac.text(source_event, "AXHelp") or mac.text(source_event, "AXDescription")
        assert site and "src/main.chatml:" in site and "UTF-8 bytes" in site, site
        capture(mac, output, width, height, "source-event")
        mac.perform(source_event, "AXPress")
        wait_for(lambda: "TRACE_EXACT_REVEAL " in log.read_text(), "Exact source was not revealed")
        exact = wait_for(lambda: selected_text(mac, DRAFT), "Native editor has no revealed selection")
        assert exact.strip(), repr(exact)
        print(f"TRACE_MATCHED_EDITOR {width} {exact!r}", flush=True)

        original = mac.field(TITLE, DRAFT, "AXTextArea")
        dirty = "(* Unsaved native draft *)\n" + original
        mac.field(TITLE, DRAFT, "AXTextArea", dirty)
        wait_for(lambda: mac.field(TITLE, DRAFT, "AXTextArea") == dirty, "Draft did not change")
        mac.set(source_event, "AXFocused", mac.true)
        mac.perform(source_event, "AXPress")
        mac.wait_text(TITLE, "Captured source")
        done = mac.wait_find(TITLE, "Done", "AXButton")
        try:
            wait_for(lambda: focused(mac, done), "The read-only excerpt did not open with Done focused")
        finally:
            mac.release(done)
        capture_excerpt(mac, output, width, height, exact)
        press(mac, "Done")
        wait_for(lambda: focused(mac, source_event), "Dismissing captured source did not restore source link focus")
        assert mac.field(TITLE, DRAFT, "AXTextArea") == dirty

        press(mac, "Release fixture source")
        wait_for(lambda: "TRACE_FIXTURE_SOURCE_RELEASED" in log.read_text(), "Saved source retained unexpectedly")
        mac.perform(source_event, "AXPress")
        mac.wait_text(TITLE, "Captured source expired")
        mac.release(mac.wait_find(TITLE, "main.chatml:", "AXButton", contains=True))
        capture(mac, output, width, height, "expired-source")
    finally:
        mac.release(source_event)

    select_receipt(mac, "Statement")
    mac.wait_text(TITLE, "Statement entered")
    select_receipt(mac, "Task")
    mac.wait_text(TITLE, "Evaluation")
    print(f"TRACE_REPL_STATEMENT_AND_TASK {width}", flush=True)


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
        except BaseException:
            if child.poll() is None:
                mac.dump(TITLE)
            raise
        finally:
            mac.release(mac.app)
            if child.poll() is None:
                os.killpg(child.pid, signal.SIGKILL)
                child.wait(timeout=5)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    existing = lambda path: Path(path).resolve(strict=True)
    parser.add_argument("--fixture", required=True, type=existing)
    parser.add_argument("--resources", required=True, type=existing)
    parser.add_argument("--gpuio-scripts", required=True, type=existing)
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
