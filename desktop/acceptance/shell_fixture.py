#!/usr/bin/env python3
"""Qualify the shared route and confirmation behavior in a local native fixture."""

import argparse
import os
from pathlib import Path
import signal
import subprocess
import sys

from smoke import COMMAND, KEY_ESCAPE, verify_focus, wait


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
    with (args.output / "shell-fixture.log").open("xb") as log:
        child = subprocess.Popen([args.fixture.resolve(strict=True), args.resources.resolve(strict=True)],
                                 cwd=args.output, stdout=log, stderr=subprocess.STDOUT, start_new_session=True)
        try:
            mac = Mac(child.pid, child)
            check_confirmation(mac, child, "Show save confirmation", "Save draft", KEY_SPACE)
            check_confirmation(mac, child, "Show delete confirmation", "Delete draft", KEY_ESCAPE)
            check_routes(mac, child)
            mac.press(TITLE, "Show delete confirmation")
            mac.press(TITLE, "Delete draft")
            mac.release(mac.wait_find(TITLE, "Delete draft accepted", "AXStaticText"))
            mac.close(TITLE)
            if child.wait(timeout=15) != 0:
                raise RuntimeError(f"Native fixture exited {child.returncode}")
        finally:
            if child.poll() is None:
                os.killpg(child.pid, signal.SIGKILL)
                child.wait(timeout=5)
    print("Native confirmations and host-qualified route history passed")


if __name__ == "__main__":
    main()
