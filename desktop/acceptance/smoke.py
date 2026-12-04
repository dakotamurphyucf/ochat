#!/usr/bin/env python3
"""Exercise the exact extracted workbench using native macOS events and AX."""

import argparse
from contextlib import contextmanager
from contextvars import ContextVar
import ctypes as C
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time


sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from qualification import BINARY, BUNDLE, REPO, check_host, digest, extract, run, write_json

TITLE = "OChat Desktop"
COMMAND = 1 << 20
KEY_K = 40
KEY_Q = 12
KEY_ESCAPE = 53


class AxEnabledUnavailable(RuntimeError):
    """An AX node could not provide its current enabled state."""


_retry_enabled_read = ContextVar("_retry_enabled_read", default=False)


@contextmanager
def retry_missing_ax_enabled():
    """Retry the whole polling predicate if an AX node disappears mid-read."""
    token = _retry_enabled_read.set(True)
    try:
        yield
    finally:
        _retry_enabled_read.reset(token)


def wait(condition, description, child, timeout=15):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if child.poll() is not None:
            raise RuntimeError(f"Desktop closed prematurely ({child.returncode}): {description}")
        try:
            result = condition()
        except AxEnabledUnavailable:
            if not _retry_enabled_read.get():
                raise
            result = None
        if result:
            return result
        time.sleep(0.05)
    raise RuntimeError(f"Timed out waiting for {description}")


def find(mac, label, role=None):
    node = mac.find(TITLE, label, role)
    if node:
        mac.release(node)
    return bool(node)


def verify_focus(mac, node):
    focused = mac.attr(mac.app, "AXFocusedUIElement")
    if not focused:
        return False
    try:
        equal = mac.cf.CFEqual
        equal.restype, equal.argtypes = C.c_bool, [C.c_void_p, C.c_void_p]
        return bool(equal(focused, node))
    finally:
        mac.release(focused)


def enabled(mac, node):
    value = mac.attr(node, "AXEnabled")
    if not value:
        raise AxEnabledUnavailable("Native button has no AXEnabled state")
    try:
        get_bool = mac.cf.CFBooleanGetValue
        get_bool.restype, get_bool.argtypes = C.c_bool, [C.c_void_p]
        return bool(get_bool(value))
    finally:
        mac.release(value)


def toolbar_glyphs_visible(mac, screenshot_path, title, *, decoded=False,
                           labels=("Toggle sidebar", "Search or run a command")):
    from test_gallery import element_rect
    from window_pixels import read_png

    pixels = read_png(mac, screenshot_path)
    window = mac.window(title)
    if not window:
        raise RuntimeError("Cannot check toolbar glyphs without a native window")
    try:
        window_x, window_y, width, _ = element_rect(mac, window)
    finally:
        mac.release(window)
    scale = pixels.width / width
    # The artwork's light stroke is brighter than the deliberate fallback tint.
    minimum = 145 if decoded else 105
    area = 1 if decoded else 7
    for label in labels:
        button = mac.wait_find(title, label, "AXButton")
        try:
            x, y, w, h = element_rect(mac, button)
        finally:
            mac.release(button)
        cx = x + w / 2 - window_x
        cy = y + h / 2 - window_y
        # The inner patch contains the mark and excludes the button border.
        ink = sum(min(pixels.rgb(px, py)) >= minimum
                  for px in range(int((cx - 9) * scale), int((cx + 9) * scale))
                  for py in range(int((cy - 9) * scale), int((cy + 9) * scale)))
        if ink < area * scale ** 2:
            return False
    return True


def brand_visible(mac, screenshot_path, title, *, compact):
    from test_gallery import element_rect
    from window_pixels import read_png

    window, name = mac.window(title), mac.find(title, "OChat", "AXStaticText")
    try:
        if not window or not name:
            return False
        wx, wy, width, _ = element_rect(mac, window)
        x, y, _, height = element_rect(mac, name)
    finally:
        for node in (window, name):
            if node:
                mac.release(node)
    pixels = read_png(mac, screenshot_path)
    scale = pixels.width / width
    size, gap = (21, 5) if compact else (26, 8)
    right = (x - wx - gap) * scale
    top = (y - wy + (height - size) / 2) * scale
    # Match the decoded cube's blue stroke inside the decorative logo slot.
    ink = 0
    for px in range(int(right - size * scale), int(right)):
        for py in range(int(top), int(top + size * scale)):
            r, g, b = pixels.rgb(px, py)
            ink += b >= 120 and b - r >= 42 and g - r >= 17
    return ink >= 8 * scale ** 2


def window_dimensions(mac):
    window = mac.window(TITLE)
    if not window:
        return None
    size = None
    try:
        size = mac.attr(window, "AXSize")
        read = mac.ax.AXValueGetValue
        read.restype, read.argtypes = C.c_bool, [C.c_void_p, C.c_int, C.c_void_p]
        dimensions = (C.c_double * 2)()
        if size and read(size, 2, dimensions):
            return tuple(dimensions)
        return None
    finally:
        if size:
            mac.release(size)
        mac.release(window)


def deny_profile(paths):
    return '(version 1)\n(allow default)\n' + ''.join(
        f'(deny file-read* file-write* (subpath {json.dumps(str(path))}))\n'
        for path in paths
    )


def exercise(binary, width, height, output, mac_class, screenshot, sandbox, svg_count):
    label = f"{width}x{height}"
    launch = output / f"launch-{label}"
    launch.mkdir(mode=0o700)
    for name in ("home", "tmp"):
        (launch / name).mkdir(mode=0o700)
    environment = {"HOME": str(launch / "home"), "TMPDIR": str(launch / "tmp"),
                   "PATH": "/usr/bin:/bin:/usr/sbin:/sbin", "LC_ALL": "C"}
    log_path = output / f"native-{label}.log"
    with log_path.open("xb") as log:
        child = subprocess.Popen([*sandbox, binary, "--content-width", str(width), "--content-height", str(height)],
                                 cwd=launch, env=environment, start_new_session=True,
                                 stdout=log, stderr=subprocess.STDOUT)
        try:
            mac = mac_class(child.pid, child)
            wait(lambda: find(mac, "Session overview"), "the Sessions heading", child)
            wait(lambda: find(mac, "No runtime connected"), "the empty catalog's status", child)
            wait(lambda: find(mac, "Connect a runtime"), "the unavailable catalog heading", child)
            wait(lambda: find(mac, "Session library"), "the Sessions library", child)
            actual = wait(lambda: window_dimensions(mac), "the native window size", child)
            if any(abs(observed - expected) > 2 for observed, expected in zip(actual, (width, height))):
                raise RuntimeError(f"Native window size {actual} did not match {label} logical points")
            if width >= 390:
                require_disabled_history(mac)
            capture = output / f"native-sessions-{label}.png"
            if width <= 660:
                def capture_toolbar():
                    screenshot(mac, capture, title=TITLE)
                    return toolbar_glyphs_visible(mac, capture, TITLE, decoded=True)

                wait(capture_toolbar, "both decoded compact toolbar glyphs to be visible", child)
            else:
                screenshot(mac, capture, title=TITLE)
            search = mac.wait_find(TITLE, "Search or run a command", "AXButton")
            try:
                mac.set(search, "AXFocused", mac.true)
                wait(lambda: verify_focus(mac, search), "the native Search button focus", child)
                mac.key(KEY_K, COMMAND)
                wait(lambda: find(mac, "Search or run a command", "AXComboBox"),
                     "the keyboard launcher", child)
                mac.key(KEY_ESCAPE)
                wait(lambda: verify_focus(mac, search), "Escape to restore launcher focus", child)
            finally:
                mac.release(search)

            sidebar = mac.wait_find(TITLE, "Toggle sidebar", "AXButton")
            try:
                if width <= 660:
                    if find(mac, "Sessions", "AXButton"):
                        raise RuntimeError("Compact sidebar was visible before opening the drawer")
                    mac.perform(sidebar, "AXPress")
                    wait(lambda: find(mac, "Close", "AXButton"), "the compact drawer", child)
                    if width == 320:
                        require_disabled_history(mac)
                    screenshot(mac, output / f"native-drawer-{label}.png", title=TITLE)
                    mac.key(KEY_ESCAPE)
                    wait(lambda: not find(mac, "Close", "AXButton"), "the drawer to close", child)
                else:
                    wait(lambda: find(mac, "Sessions", "AXButton"), "the regular sidebar", child)
                    mac.perform(sidebar, "AXPress")
                    wait(lambda: not find(mac, "Sessions", "AXButton"), "the sidebar to hide", child)
                    mac.perform(sidebar, "AXPress")
                    wait(lambda: find(mac, "Sessions", "AXButton"), "the sidebar to show again", child)
            finally:
                mac.release(sidebar)

            mac.close(TITLE)
            wait(lambda: not mac.has_window(TITLE), "native Close to retire the window", child)
            subprocess.run(["/usr/bin/open", "-a", binary.parents[2]], check=True, timeout=15)
            wait(lambda: find(mac, "Session overview"), "Dock reopen in the same process", child)
            mac.key(KEY_Q, COMMAND)
            if child.wait(timeout=15) != 0:
                raise RuntimeError(f"Desktop quit failed ({child.returncode})")
        finally:
            if child.poll() is None:
                os.killpg(child.pid, signal.SIGKILL)
                child.wait(timeout=5)
    log = log_path.read_text(errors="replace")
    for line in ("OChat Desktop fonts: IBM Plex Mono Regular and Medium",
                 f"OChat Desktop resources: {svg_count} SVGs published", "OChat Desktop brand: decoded"):
        if line not in log:
            raise RuntimeError(f"Missing bundle resource evidence: {line}")
    return {"requestedContentSize": [width, height], "observedWindowSize": list(actual)}


def require_disabled_history(mac):
    for label in ("Go back", "Go forward"):
        button = mac.wait_find(TITLE, label, "AXButton")
        try:
            if enabled(mac, button):
                raise RuntimeError(f"Unexpected {label} action in a new Sessions window")
        finally:
            mac.release(button)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    check_host()
    sys.path.insert(0, str(args.gpuio_scripts.resolve(strict=True)))
    from test_agent_chat import Mac
    from test_canvas import screenshot

    Mac.require_accessibility()
    output = args.output.resolve()
    output.mkdir()
    extracted = output / "extracted"
    extracted.mkdir()
    package_dir = args.package.resolve(strict=True)
    manifest = extract(package_dir, extracted)
    binary = extracted / BINARY
    source = args.gpuio_scripts.resolve(strict=True).parent
    prefix = args.gpuio_prefix.resolve(strict=True)
    stage = {source.parent} if source.parent == prefix.parent else {source, prefix}
    denied = sorted({REPO, package_dir, *stage})
    if any(path == Path("/") or binary.is_relative_to(path) for path in denied):
        raise ValueError("Extract the test package outside all development roots")
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(denied)]
    for path in denied:
        check = subprocess.run([*sandbox, "/usr/bin/stat", "-f", "%N", path], capture_output=True,
                               text=True, timeout=10)
        if check.returncode != 1 or "Operation not permitted" not in check.stderr:
            raise RuntimeError(f"Could not verify the development-root read denial: {path}")
    loaded = run("/usr/bin/otool", "-L", binary, capture=True).splitlines()[1:]
    if loaded != manifest["nativeDependencies"]:
        raise ValueError("Extracted loader dependencies differ from the package receipt")
    resource_files = [file for file in manifest["files"] if "/Resources/" in file]
    svg_count = sum(file.endswith(".svg") for file in resource_files)
    layouts = [exercise(binary, *dimensions, output, Mac, screenshot, sandbox, svg_count)
               for dimensions in [(1280, 800), (390, 760), (320, 640)]]
    if digest(binary) != manifest["files"][BINARY]:
        raise ValueError("The tested executable bytes changed")
    write_json(output / "smoke.json", {
        "artifactSha256": manifest["artifactSha256"],
        "bundle": BUNDLE,
        "loaderDependencies": loaded,
        "resourceFiles": resource_files,
        "deniedDevelopmentRoots": [str(path) for path in denied],
        "executableSha256": manifest["files"][BINARY],
        "layouts": layouts,
        "checks": ["sessions", "catalog-status", "native-launcher-keyboard", "escape-focus-return",
                   "native-sidebar", "disabled-history", "visible-compact-toolbar", "native-close", "reopen-same-process",
                   "native-quit", "bundled-fonts"],
        "outcome": "pass",
        "revision": manifest["revision"],
    })


if __name__ == "__main__":
    main()
