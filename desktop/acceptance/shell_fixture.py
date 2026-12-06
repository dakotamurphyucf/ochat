#!/usr/bin/env python3
"""Qualify the shared route and confirmation behavior in a local native fixture."""

import argparse
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys

from smoke import COMMAND, KEY_ESCAPE, enabled, toolbar_glyphs_visible, verify_focus, wait


TITLE = "OChat shell qualification"
KEY_LEFT_BRACKET = 33
KEY_RIGHT_BRACKET = 30
KEY_SPACE = 49
KEY_TAB = 48
SHIFT = 1 << 17


def check_confirmation(mac, child, invoker, action, dismiss_key):
    button = mac.wait_find(TITLE, invoker, "AXButton")
    try:
        mac.set(button, "AXFocused", mac.true)
        wait(lambda: verify_focus(mac, button), f"initial focus on {invoker}", child)
        mac.key(KEY_SPACE)
        cancel = mac.wait_find(TITLE, "Cancel", "AXButton")
        confirm = mac.wait_find(TITLE, action, "AXButton")
        try:
            wait(lambda: verify_focus(mac, cancel), "safe initial Cancel focus", child)
            mac.key(KEY_TAB)
            wait(lambda: verify_focus(mac, confirm), "Tab to the confirmation action", child)
            mac.key(KEY_TAB, SHIFT)
            wait(lambda: verify_focus(mac, cancel), "Shift-Tab back to Cancel", child)
            mac.key(dismiss_key)
            wait(lambda: verify_focus(mac, button), "dismissal to restore the invoker focus", child)
        finally:
            mac.release(confirm)
            mac.release(cancel)
        mac.release(mac.wait_find(TITLE, "Draft unchanged", "AXStaticText"))
    finally:
        mac.release(button)


def check_routes(mac, child):
    def breadcrumb(label):
        mac.release(mac.wait_find(TITLE, f"OChat / {label}", "AXStaticText"))

    for host in ("Host A", "Host B"):
        opener = f"Open Agent Studio from {host}"
        mac.press(TITLE, f"Open {host} session")
        breadcrumb(f"{host} conversation")
        target = mac.wait_find(TITLE, opener, "AXButton")
        try:
            wait(lambda: verify_focus(mac, target), "route entry to focus the conversation", child)
        finally:
            mac.release(target)
        mac.press(TITLE, opener)
        breadcrumb(f"Agent Studio from {host}")
        mac.press(TITLE, "Return to session")
        breadcrumb(f"{host} conversation")
        mac.key(KEY_RIGHT_BRACKET, COMMAND)
        breadcrumb(f"Agent Studio from {host}")
        mac.key(KEY_LEFT_BRACKET, COMMAND)
        breadcrumb(f"{host} conversation")
        mac.key(KEY_LEFT_BRACKET, COMMAND)
        breadcrumb("Sessions")

    for other in ("other profile", "other incarnation"):
        mac.press(TITLE, f"Open {other}")
        breadcrumb(f"{other.capitalize()} conversation")
        mac.press(TITLE, "Reopen Host A workspace")
        breadcrumb("Agent Studio from Host A")
        mac.press(TITLE, "Return to session")
        breadcrumb("Host A conversation")
        for destination in ("Agent Studio from Host A", f"{other.capitalize()} conversation", "Sessions"):
            mac.key(KEY_LEFT_BRACKET, COMMAND)
            breadcrumb(destination)


def check_compact_routes(mac, child, width, output):
    from test_canvas import screenshot
    from test_gallery import GalleryMouse, element_rect

    window = wait(lambda: mac.window(TITLE), "the native pointer-test window", child)
    try:
        mac.set(mac.app, "AXFrontmost", mac.true)
        mac.perform(window, "AXRaise")
    finally:
        mac.release(window)
    mouse = GalleryMouse(mac)

    def click(node):
        x, y, w, h = element_rect(mac, node)
        if w <= 0 or h <= 0:
            raise RuntimeError("History button has no pointer bounds")
        center = (x + w / 2, y + h / 2)
        mouse.check_owner(center)
        for event in (5, 1, 2):
            mouse.send(event, center)

    def show_history():
        if width == 320:
            toggle = mac.wait_find(TITLE, "Toggle sidebar", "AXButton")
            try:
                mac.set(toggle, "AXFocused", mac.true)
                click(toggle)
            finally:
                mac.release(toggle)
            mac.release(mac.wait_find(TITLE, "Close", "AXButton"))

    def history(label, expected, *, press=False):
        node = mac.wait_find(TITLE, label, "AXButton")
        try:
            wait(lambda: enabled(mac, node) == expected, f"{label} enabled={expected}", child)
            if press:
                click(node)
        finally:
            mac.release(node)

    def focused(label):
        node = mac.wait_find(TITLE, label, "AXButton")
        try:
            wait(lambda: verify_focus(mac, node), f"native focus on {label}", child)
        finally:
            mac.release(node)

    show_history()
    history("Go back", False)
    history("Go forward", False)
    if width == 320:
        mac.key(KEY_ESCAPE)
        focused("Toggle sidebar")
    mac.press(TITLE, "Open Host A session")
    focused("Open Agent Studio from Host A")
    mac.release(mac.wait_find(TITLE, "Host A conversation", "AXStaticText"))

    show_history()
    history("Go forward", False)
    screenshot(mac, output / f"history-before-back-{width}.png", title=TITLE)
    history("Go back", True, press=True)
    focused("Open Host A session")
    mac.release(mac.wait_find(TITLE, "Sessions", "AXStaticText"))

    show_history()
    history("Go back", False)
    history("Go forward", True, press=True)
    focused("Open Agent Studio from Host A")
    print(f"Native {width}-point Back/Forward pointer clicks and route focus passed", flush=True)


def run_fixture(fixture, resources, output, width, height, exercise):
    from test_agent_chat import Mac

    with (output / f"shell-fixture-{width}.log").open("xb") as log:
        child = subprocess.Popen([fixture.resolve(strict=True), resources.resolve(strict=True),
                                  str(width), str(height)], cwd=output, stdout=log,
                                 stderr=subprocess.STDOUT, start_new_session=True)
        try:
            mac = Mac(child.pid, child)
            exercise(mac, child)
            mac.close(TITLE)
            if child.wait(timeout=15) != 0:
                raise RuntimeError(f"Native fixture exited {child.returncode}")
        finally:
            if child.poll() is None:
                os.killpg(child.pid, signal.SIGKILL)
                child.wait(timeout=5)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--fixture", required=True, type=Path)
    parser.add_argument("--resources", required=True, type=Path)
    parser.add_argument("--gpuio-scripts", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    args = parser.parse_args()
    sys.path.insert(0, str(args.gpuio_scripts.resolve(strict=True)))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    args.output.mkdir()

    def regular(mac, child):
        check_confirmation(mac, child, "Show save confirmation", "Save draft", KEY_SPACE)
        check_confirmation(mac, child, "Show delete confirmation", "Delete draft", KEY_ESCAPE)
        check_routes(mac, child)
        mac.press(TITLE, "Show delete confirmation")
        mac.press(TITLE, "Delete draft")
        mac.release(mac.wait_find(TITLE, "Delete draft accepted", "AXStaticText"))

    run_fixture(args.fixture, args.resources, args.output, 960, 700, regular)
    print("Native confirmations and host-qualified route history passed")
    for width, height in [(390, 760), (320, 640)]:
        run_fixture(args.fixture, args.resources, args.output, width, height,
                    lambda mac, child: check_compact_routes(mac, child, width, args.output))

    fallback_output = args.output / "without-toolbar-art"
    fallback_output.mkdir()
    fallback_resources = fallback_output / "resources"
    shutil.copytree(args.resources, fallback_resources,
                    ignore=shutil.ignore_patterns("sidebar.svg", "search.svg"))

    def without_toolbar_art(mac, child):
        from test_canvas import screenshot

        for label in ("Toggle sidebar", "Search or run a command"):
            mac.release(mac.wait_find(TITLE, label, "AXButton"))
        capture = fallback_output / "fallback-toolbar-320.png"
        screenshot(mac, capture, title=TITLE)
        if not toolbar_glyphs_visible(mac, capture, TITLE):
            raise RuntimeError("The native toolbar fallback is missing a visible glyph")
        if toolbar_glyphs_visible(mac, capture, TITLE, decoded=True):
            raise RuntimeError("The art-free fixture unexpectedly rendered toolbar artwork")
        mac.press(TITLE, "Search or run a command")
        mac.release(mac.wait_find(TITLE, "Search or run a command", "AXComboBox"))
        mac.key(KEY_ESCAPE)
        check_compact_routes(mac, child, 320, fallback_output)
        print("Visible and actionable toolbar fallback without SVG files passed", flush=True)

    run_fixture(args.fixture, fallback_resources, fallback_output, 320, 640, without_toolbar_art)


if __name__ == "__main__":
    main()
