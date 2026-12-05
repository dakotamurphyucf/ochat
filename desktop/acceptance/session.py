#!/usr/bin/env python3
"""Qualify installed local and named sessions with isolated host fixtures."""

import argparse
from contextlib import contextmanager, suppress
import ctypes as C
import os
from pathlib import Path
import queue
import signal
import subprocess
import sys
import time

from session_provider import CANCEL_TEXT, FINAL_TEXT, LATE_TEXT, serving
from smoke import COMMAND, KEY_ESCAPE, KEY_K, KEY_Q, TITLE, deny_profile, enabled, find, verify_focus, wait

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from qualification import BINARY, REPO, check_host, digest, extract, run, write_json

DEFAULT_EMBEDDED_CLI = REPO / "_build/default/bin/main.exe"
NAME = "Review the editor changes"
FIRST_LINE = "Review cafés and emoji 🧪."
SECOND_LINE = "Keep this on the next line."
FIRST_MESSAGE = FIRST_LINE + "\n" + SECOND_LINE
LATER_DRAFT = "A later draft 🙂"
FAIL_MESSAGE = "Show the honest result of a failed response."
FAIL_PARTIAL = "This response is incomplete."
FAIL_DRAFT = "Keep this draft after the provider failure."
TOOL_MESSAGE = "Open the isolated workspace file."
HELD_MESSAGE = "Keep this turn open for the close and quit checks."
PAGED_MESSAGE = "Create a deterministic sequence of history receipts."
QUIT_MESSAGE = "Keep this turn open for a confirmed quit."
BLOCKED_NAME = "Creation must wait for a draft slot"
RETURN = 36


def set_value(mac, node, text):
    value = mac.string(text)
    try:
        mac.set(node, "AXValue", value)
    finally:
        mac.release(value)


def picker_element(mac, window, role, *, sheet_depth, label=None):
    """Find a control in the outer AppKit picker or its nested Go to Folder sheet."""
    def nested(node, depth):
        values, children = mac.node_values(node)
        node_role = values[0]
        try:
            if depth == sheet_depth and node_role == role and (label is None or label in values[1:]):
                return mac.retain(node)
            if node_role in ("AXBrowser", "AXOutline", "AXTable"):
                return None
            for child in children:
                result = nested(child, depth + (node_role == "AXSheet"))
                if result:
                    return result
        finally:
            for child in children:
                mac.release(child)
        return None

    return nested(window, 0)


def choose(mac, child, path, *, label, accept):
    from test_gallery_desktop_macos import panel_key

    def locate(role, *, sheet_depth, label=None):
        with retained(mac, mac.window(TITLE)) as window:
            return window and picker_element(mac, window, role, sheet_depth=sheet_depth, label=label)

    def accept_button(*, require_enabled=False):
        node = locate("AXButton", sheet_depth=1, label=accept)
        if node and require_enabled and not enabled(mac, node):
            mac.release(node)
            return None
        return node

    def go_to_field():
        return locate("AXTextField", sheet_depth=2)

    def picker_closed():
        with retained(mac, mac.window(TITLE)) as window:
            if window:
                with retained(mac, picker_element(mac, window, "AXSheet", sheet_depth=0)) as sheet:
                    return not sheet
        return False

    # Bring forward the actual OChat window before AppKit owns its modal sheet.
    mac.set(mac.app, "AXFrontmost", mac.true)
    mac.press(TITLE, label)
    mac.release(wait(accept_button, f"AppKit picker action {accept!r}", child))
    time.sleep(0.5)
    panel_key(mac, 5, COMMAND | (1 << 17))  # Command+Shift+G.
    entry = wait(go_to_field, "the native path chooser", child)
    try:
        set_value(mac, entry, str(path))
    finally:
        mac.release(entry)
    panel_key(mac, RETURN)
    def location_selected():
        node = go_to_field()
        if node:
            mac.release(node)
            return False
        return True
    wait(location_selected, "the chosen workspace or file", child)
    mac.release(mac.wait_find(TITLE, path.name, contains=True, search_files=True))
    # The workbench can expose a same-named action behind the native sheet.
    with retained(mac, wait(lambda: accept_button(require_enabled=True),
                            f"enabled AppKit picker action {accept!r}", child)) as button:
        mac.perform(button, "AXPress")
    wait(picker_closed, f"AppKit picker dismissal after {accept!r}", child)


def set_field(mac, label, role, text):
    field = mac.wait_find(TITLE, label, role)
    try:
        mac.set(field, "AXFocused", mac.true)
        set_value(mac, field, text)
    finally:
        mac.release(field)


def field_equals(mac, label, role, text):
    field = mac.find(TITLE, label, role)
    if not field:
        return False
    try:
        return (mac.text(field, "AXValue") or "") == text
    finally:
        mac.release(field)


def focused(mac, label, role):
    node = mac.find(TITLE, label, role)
    if node:
        try:
            return verify_focus(mac, node)
        finally:
            mac.release(node)
    return False


def enabled_button(mac, label):
    button = mac.find(TITLE, label, "AXButton")
    if button:
        try:
            return enabled(mac, button)
        finally:
            mac.release(button)
    return False


DISCARD_DRAFTS_AND_QUIT = "Discard drafts and quit"


def quit_without_keeping_button(mac):
    """Only for disposable fixtures that may offer either Quit review."""
    return next((label for label in (DISCARD_DRAFTS_AND_QUIT, "Quit OChat")
                 if enabled_button(mac, label)), None)


def await_request(arrivals, child):
    def take():
        try:
            return arrivals.get_nowait()
        except queue.Empty:
            return None
    return wait(take, "an actual Responses request from the embedded runtime", child, timeout=30)


def transcript_contains(mac, text):
    node = mac.find(TITLE, text, contains=True)
    if node:
        mac.release(node)
    return bool(node)


@contextmanager
def retained(mac, node):
    try:
        yield node
    finally:
        if node:
            mac.release(node)


def dock_quit(mac_class, binary, child):
    dock_pid = int(subprocess.check_output(["/usr/bin/pgrep", "-x", "Dock"], timeout=5))
    dock = mac_class(dock_pid)
    bundle_path = binary.parents[2].resolve()
    copy_path = dock.cf.CFURLCopyFileSystemPath
    copy_path.restype, copy_path.argtypes = C.c_void_p, [C.c_void_p, C.c_int]
    get_url_type = dock.cf.CFURLGetTypeID
    get_url_type.restype, get_url_type.argtypes = C.c_ulong, []

    def owned(item):
        with retained(dock, dock.attr(item, "AXURL")) as url:
            if not url or dock.type_id(url) != get_url_type():
                return False
            with retained(dock, copy_path(url, 0)) as path:
                buffer = C.create_string_buffer(16384)
                return (path and dock.get_string(path, buffer, len(buffer), 0x08000100)
                        and Path(os.fsdecode(buffer.value)).resolve() == bundle_path)

    def labeled(root, role, titles, depth, matches=lambda _: True):
        children = dock.children(root)
        try:
            for child in children:
                if (dock.text(child, "AXRole") == role
                        and dock.text(child, "AXTitle") in titles and matches(child)):
                    return dock.retain(child)
                if depth > 1 and (found := labeled(child, role, titles, depth - 1, matches)):
                    return found
            return None
        finally:
            for child in children:
                dock.release(child)

    with retained(dock, dock.app):
        with retained(dock, wait(lambda: labeled(dock.app, "AXDockItem", {"OChat", "OChat Desktop"}, 2, owned),
                                 "the owned app's Dock item", child)) as item:
            dock.perform(item, "AXShowMenu")
            with retained(dock, wait(lambda: labeled(item, "AXMenuItem", {"Quit"}, 2),
                                     "the native Dock Quit action", child)) as quit_button:
                dock.perform(quit_button, "AXPress")


def reopen(binary, mac, child):
    subprocess.run(["/usr/bin/open", "-a", binary.parents[2]], check=True, timeout=15)
    wait(lambda: find(mac, NAME), "the exact conversation after native reopen", child)
    wait(lambda: field_equals(mac, "Message", "AXTextArea", LATER_DRAFT),
         "the original session's unsent draft after reopen", child)
    wait(lambda: enabled_button(mac, "Cancel operation"), "the same owned operation after reopen", child)


def open_library(mac, child):
    if not enabled_button(mac, "Sessions"):
        mac.press(TITLE, "Toggle sidebar")
        wait(lambda: enabled_button(mac, "Sessions"), "the compact Sessions destination", child)
    mac.press(TITLE, "Sessions")
    wait(lambda: enabled_button(mac, "New session"), "the Sessions library", child)


def stop_owned(child):
    if child.poll() is None:
        os.killpg(child.pid, signal.SIGKILL)
        child.wait(timeout=5)


def send_message(mac, child, arrivals, text):
    set_field(mac, "Message", "AXTextArea", text)
    wait(lambda: enabled_button(mac, "Send"), "the exact available Send action", child)
    mac.press(TITLE, "Send")
    stream = await_request(arrivals, child)
    if list(stream.user_messages())[-1:] != [text]:
        raise RuntimeError("The provider received a request for a different draft")
    return stream


def scroll_owned(mac, point, delta):
    from test_gallery import GalleryMouse

    mouse = GalleryMouse(mac)
    create = mac.cg.CGEventCreateScrollWheelEvent
    create.restype, create.argtypes = C.c_void_p, [C.c_void_p, C.c_uint, C.c_uint, C.c_int]
    locate = mac.cg.CGEventSetLocation
    locate.restype, locate.argtypes = None, [C.c_void_p, GalleryMouse.Point]
    mouse.check_owner(point)
    mouse.send(5, point)
    event = create(None, 0, 1, delta)
    if not event:
        raise RuntimeError("Could not create an owned scroll event")
    with retained(mac, event):
        locate(event, GalleryMouse.Point(*point))
        mouse.post(0, event)


def reveal_in_timeline(mac, child, predicate, description, direction):
    from test_gallery import element_rect

    if predicate():
        return
    with retained(mac, mac.wait_find(TITLE, "", "AXList")) as timeline:
        x, y, width, height = element_rect(mac, timeline)
    point = (x + width / 2, y + height / 2)
    for _ in range(12):
        scroll_owned(mac, point, direction * round(height / 2))
        time.sleep(0.08)
        if predicate():
            return
    wait(predicate, description, child)


def scroll_to_history_controls(mac, child, label):
    from test_gallery import element_rect

    with retained(mac, mac.wait_find(TITLE, "", "AXList")) as timeline:
        x, y, width, height = element_rect(mac, timeline)
    point = (x + width / 2, y + height / 2)
    for _ in range(20):
        if enabled_button(mac, label):
            return
        scroll_owned(mac, point, round(height))
        time.sleep(0.08)
    wait(lambda: enabled_button(mac, label), f"{label} at the top of the native timeline", child)


def exercise_history(mac, child, arrivals):
    if enabled_button(mac, "Start"):
        mac.press(TITLE, "Start")
    paged = send_message(mac, child, arrivals, PAGED_MESSAGE)

    def many_items(stream):
        for index in range(1, 34):
            stream.message(f"History receipt {index:02}", finalize=True)
        stream.complete()

    paged.perform(many_items)
    paged.perform(None)
    wait(lambda: find(mac, "Turn completed") and transcript_contains(mac, "History receipt 33"),
         "the completed bounded tail showing the latest item", child, timeout=30)
    scroll_to_history_controls(mac, child, "Load older history")
    if transcript_contains(mac, FIRST_LINE):
        raise RuntimeError("The live tail showed history outside its bounded window")
    mac.press(TITLE, "Load older history")
    wait(lambda: enabled_button(mac, "Jump to latest"), "an independent earlier history window", child)
    wait(lambda: transcript_contains(mac, FIRST_LINE), "the original content in the earlier window", child)
    if transcript_contains(mac, "History receipt 33"):
        raise RuntimeError("The independent earlier page included an item from the live tail")
    mac.press(TITLE, "Jump to latest")
    wait(lambda: transcript_contains(mac, "History receipt 33"), "the live tail restored", child)


def exercise_draft_pressure(mac, child, arrivals):
    original = "Keep this draft through the draft capacity limit."
    set_field(mac, "Message", "AXTextArea", original)
    # A freshly restored conversation has no earlier Library visit in this process.
    open_library(mac, child)
    for index in range(1, 8):
        if index > 1:
            mac.press(TITLE, "Go back")
            wait(lambda: enabled_button(mac, "New session"), "the local Sessions library", child)
        mac.press(TITLE, "New session")
        wait(lambda: focused(mac, "Session name", "AXTextField"), "the new session name", child)
        name = f"Saved draft {index}"
        set_field(mac, "Session name", "AXTextField", name)
        mac.press(TITLE, "Create session")
        wait(lambda: find(mac, name) and find(mac, "Message", "AXTextArea"),
             "another authorized stopped conversation", child)
        set_field(mac, "Message", "AXTextArea", f"Unsent text {index} 🧪")

    mac.press(TITLE, "Go back")
    wait(lambda: enabled_button(mac, "New session"), "the Sessions library at draft capacity", child)
    mac.press(TITLE, "New session")
    wait(lambda: focused(mac, "Session name", "AXTextField"), "the blocked creation form", child)
    set_field(mac, "Session name", "AXTextField", BLOCKED_NAME)
    mac.press(TITLE, "Create session")
    wait(lambda: transcript_contains(mac, "Draft storage is full."), "the draft-pressure notice", child)
    mac.press(TITLE, "Close new session")
    wait(lambda: not find(mac, "Close new session"), "the creation form to dismiss", child)
    wait(lambda: enabled_button(mac, "Saved draft 7") and enabled_button(mac, NAME),
         "the original authorized catalog after the blocked creation", child)
    mac.press(TITLE, NAME)
    wait(lambda: field_equals(mac, "Message", "AXTextArea", original), "the original exact draft", child)
    if not arrivals.empty():
        raise RuntimeError("Draft pressure or navigation started inference")


def exercise_alternate_create_rejection(mac, child, run_dir):
    attempted = "An unavailable definition cannot create a session"
    open_library(mac, child)
    mac.press(TITLE, "New session")
    wait(lambda: focused(mac, "Session name", "AXTextField"), "the alternate creation form", child)
    set_field(mac, "Session name", "AXTextField", attempted)
    wait(lambda: transcript_contains(mac, "Choose a ChatMD agent definition for this workspace.")
         and field_equals(mac, "Agent definition", "AXPopUpButton", "")
         and not enabled_button(mac, "Create session"),
         "the catalog prevents submission without an authorized definition", child)
    from test_canvas import screenshot
    screenshot(mac, run_dir / "new-session-source-unavailable.png", title=TITLE)
    mac.press(TITLE, "Close new session")
    wait(lambda: enabled_button(mac, NAME), "the authorized saved session after rejection", child)
    if find(mac, attempted, "AXButton"):
        raise RuntimeError("The host catalog admitted the unavailable alternate definition")
    mac.press(TITLE, NAME)
    wait(lambda: transcript_contains(mac, "Pinned agent definition") and transcript_contains(mac, HELD_MESSAGE),
         "the original session after the alternate source rejection", child)


def launch(binary, launch_dir, environment, suffix, dimensions, sandbox, extra_args=()):
    width, height = dimensions
    log = (launch_dir / f"process-{suffix}.log").open("xb")
    try:
        return subprocess.Popen(
            [*sandbox, binary, "--content-width", str(width), "--content-height", str(height),
             *extra_args],
            cwd=launch_dir, env=environment, start_new_session=True,
            stdout=log, stderr=subprocess.STDOUT,
        )
    finally:
        log.close()


def configure_local(mac, child, workspace, definition):
    wait(lambda: find(mac, "Connect This Mac"), "the explicit fresh-process runtime connection", child)
    mac.set(mac.app, "AXFrontmost", mac.true)
    mac.press(TITLE, "Connect This Mac")
    choose(mac, child, workspace, label="Choose workspace…", accept="Choose workspace")
    choose(mac, child, definition, label="Choose agent definition…", accept="Choose definition")
    wait(lambda: enabled_button(mac, "Connect"), "the configured local runtime", child)
    mac.press(TITLE, "Connect")


def connect_local(mac, child, workspace, definition, *, expected=NAME):
    configure_local(mac, child, workspace, definition)
    wait(lambda: find(mac, "This Mac") and not find(mac, "Connect", "AXButton")
         and enabled_button(mac, expected), "the authorized runtime catalog", child, timeout=30)


def embedded_cli_path(value):
    path = Path(value).resolve()
    if not path.is_file() or not os.access(path, os.X_OK):
        raise argparse.ArgumentTypeError(f"expected an executable local CLI: {value}")
    return path


def resolve_embedded_cli(explicit_path):
    cli = explicit_path or DEFAULT_EMBEDDED_CLI
    if explicit_path is None and not cli.is_file():
        try:
            run("dune", "build", "--build-dir", "_build", "--no-config", "--cache=disabled",
                "-j", "2", "bin/main.exe", cwd=REPO, timeout=600)
        except FileNotFoundError as error:
            raise RuntimeError("The fixture needs --embedded-cli or Dune to build bin/main.exe") from error
    return cli


def setup_run(output, endpoint, dimensions, scenario, *, cli=None):
    width, height = dimensions
    run_dir = output / f"{scenario}-{width}x{height}"
    run_dir.mkdir(mode=0o700)
    for name in ("home", "tmp", "Fixture workspace", "Alternate workspace"):
        (run_dir / name).mkdir(mode=0o700)
    workspace = run_dir / "Fixture workspace"
    (workspace / "evidence.txt").write_text("workspace-ok\n")
    definition = workspace / "review.chatmd"
    definition.write_text(
        '<developer>Read only the isolated acceptance fixture.</developer>\n'
        '<tool name="read_file"><read id="workspace" path="${workspace}"/></tool>\n'
    )
    alternate_workspace = run_dir / "Alternate workspace"
    alternate_definition = alternate_workspace / "other.chatmd"
    alternate_definition.write_text("<developer>This is a different local definition.</developer>\n")
    environment = {
        "HOME": str(run_dir / "home"), "TMPDIR": str(run_dir / "tmp"),
        "PATH": "/usr/bin:/bin:/usr/sbin:/sbin", "LC_ALL": "C",
        "API_URL": endpoint, "OPENAI_API_KEY": "desktop-qualification-loopback-only",
    }
    if cli is None:
        cli = DEFAULT_EMBEDDED_CLI
    for operation in ("setup", "configure-environment"):
        run(cli, "provider", operation, "-key", f"desktop-{operation}",
            cwd=run_dir, env=environment, timeout=30)
    return run_dir, environment, workspace, definition, alternate_workspace, alternate_definition


def create_first_session(mac, child, workspace, definition, run_dir):
    from test_canvas import screenshot

    wait(lambda: find(mac, "No runtime connected"), "first-launch setup", child)
    mac.set(mac.app, "AXFrontmost", mac.true)
    mac.press(TITLE, "New session")
    wait(lambda: focused(mac, "Session name", "AXTextField"), "session-name initial focus", child)
    if enabled_button(mac, "Create session"):
        raise RuntimeError("Creation was enabled without an authorized selection")
    screenshot(mac, run_dir / "new-session-unconfigured.png", title=TITLE)
    set_field(mac, "Session name", "AXTextField", NAME)
    choose(mac, child, workspace, label="Choose workspace…", accept="Choose workspace")
    choose(mac, child, definition, label="Choose agent definition…", accept="Choose definition")
    wait(lambda: enabled_button(mac, "Create session"), "the configured creation form", child)
    screenshot(mac, run_dir / "new-session-configured.png", title=TITLE)
    mac.press(TITLE, "Create session")
    wait(lambda: find(mac, NAME), "the exact created conversation", child, timeout=30)
    wait(lambda: find(mac, "This Mac"), "the verified local host in the workbench", child)
    wait(lambda: find(mac, "Message", "AXTextArea"), "the mounted native composer", child)
    screenshot(mac, run_dir / "conversation-new.png", title=TITLE)


def drive(binary, output, endpoint, arrivals, dimensions, sandbox, *, cli=None):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    run_dir, environment, workspace, definition, alternate_workspace, alternate_definition = setup_run(
        output, endpoint, dimensions, "session", cli=cli
    )
    pressure = dimensions[0] >= 1000
    restore_workspace, restore_definition = (
        (workspace, definition) if pressure else (alternate_workspace, alternate_definition)
    )
    child = launch(binary, run_dir, environment, "initial", dimensions, sandbox)
    try:
        mac = Mac(child.pid, child)
        create_first_session(mac, child, workspace, definition, run_dir)
        # Set Unicode through the actual editor, then use native Return and Command+Return.
        set_field(mac, "Message", "AXTextArea", FIRST_LINE)
        wait(lambda: focused(mac, "Message", "AXTextArea"), "the composer focus", child)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", FIRST_LINE),
             "the exact assigned Unicode draft", child)
        panel_key(mac, 124, COMMAND)  # Move to the end of the current line.
        panel_key(mac, RETURN)
        try:
            wait(lambda: field_equals(mac, "Message", "AXTextArea", FIRST_LINE + "\n"),
                 "ordinary Return to add a newline without sending", child, timeout=8)
        except RuntimeError:
            print("Return diagnostic", repr(mac.field(TITLE, "Message", "AXTextArea")),
                  "provider arrivals", arrivals.qsize(), flush=True)
            screenshot(mac, run_dir / "return-diagnostic.png", title=TITLE)
            raise
        if not arrivals.empty():
            raise RuntimeError("Ordinary Return sent a provider request")
        set_field(mac, "Message", "AXTextArea", FIRST_MESSAGE)
        panel_key(mac, KEY_K, COMMAND)
        wait(lambda: find(mac, "Search or run a command", "AXComboBox"),
             "the foreground launcher with a background draft", child)
        panel_key(mac, RETURN, COMMAND)
        time.sleep(0.35)
        if not arrivals.empty():
            raise RuntimeError("Command+Return in the launcher sent the background draft")
        mac.key(KEY_ESCAPE)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", FIRST_MESSAGE),
             "the unchanged background draft after leaving the launcher", child)
        composer = mac.wait_find(TITLE, "Message", "AXTextArea")
        try:
            mac.set(composer, "AXFocused", mac.true)
        finally:
            mac.release(composer)
        wait(lambda: focused(mac, "Message", "AXTextArea"),
             "the precise composer focus before the send chord", child)
        panel_key(mac, RETURN, COMMAND)
        initial = await_request(arrivals, child)
        if list(initial.user_messages()) != [FIRST_MESSAGE]:
            raise RuntimeError("The host's first request did not contain the exact native Unicode draft")
        initial.perform(lambda stream: stream.message(FINAL_TEXT, finalize=False))
        wait(lambda: transcript_contains(mac, "workspace-ok"),
             "real streamed response while the request remains open", child)
        screenshot(mac, run_dir / "conversation-streaming.png", title=TITLE)
        initial.perform(lambda stream: stream.append_text("", finalize=True))
        initial.perform(lambda stream: stream.complete())
        initial.perform(None)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", ""),
             "the accepted lease/revision to clear", child)
        wait(lambda: find(mac, "Turn completed") and transcript_contains(mac, "workspace-ok"),
             "authorized transcript after tool-free turn", child, timeout=25)
        screenshot(mac, run_dir / "conversation-complete.png", title=TITLE)

        failed = send_message(mac, child, arrivals, FAIL_MESSAGE)
        failed.perform(lambda stream: stream.message(FAIL_PARTIAL, finalize=False))
        wait(lambda: transcript_contains(mac, FAIL_PARTIAL), "the live partial response", child)
        set_field(mac, "Message", "AXTextArea", FAIL_DRAFT)
        failed.perform(lambda stream: stream.fail())
        failed.perform(None)
        wait(lambda: find(mac, "Turn failed"), "the actual provider failure in the status shelf", child)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", FAIL_DRAFT),
             "the later draft to survive the failed stream", child)
        wait(lambda: transcript_contains(mac, "The host could not complete the operation."),
             "operator-facing explanation for an opaque worker failure", child)
        assert not transcript_contains(mac, "Inference_failed") and not transcript_contains(mac, "foreground worker failed")
        screenshot(mac, run_dir / "conversation-failed.png", title=TITLE)

        second = send_message(mac, child, arrivals, TOOL_MESSAGE)
        if not any(tool.get("name") == "read_file" for tool in second.body.get("tools", [])):
            raise RuntimeError("The admitted ChatMD did not install the declared workspace tool")
        second.perform(lambda stream: stream.message("I will read the isolated workspace.", finalize=True))
        second.perform(lambda stream: stream.read_workspace())
        second.perform(lambda stream: stream.complete())
        second.perform(None)
        wait(lambda: find(mac, "Tool activity") and transcript_contains(mac, "read_file"),
             "the actual published workspace tool activity", child)
        screenshot(mac, run_dir / "conversation-tool.png", title=TITLE)
        wait(lambda: enabled_button(mac, "Cancel operation"), "the live exact operation action", child)
        mac.press(TITLE, "Cancel operation")
        wait(lambda: find(mac, "Turn cancelled"), "the host's authoritative tool-turn cancellation", child)

        # Keep an actual HTTP response open across ordinary window close and three quit attempts.
        # The fixture defaults to asking for tool permission, so it uses a separate tool-free turn here.
        held = send_message(mac, child, arrivals, HELD_MESSAGE)
        held.perform(lambda stream: stream.message(CANCEL_TEXT, finalize=False))
        wait(lambda: transcript_contains(mac, CANCEL_TEXT), "the actual in-flight text", child)
        set_field(mac, "Message", "AXTextArea", LATER_DRAFT)
        mac.close(TITLE)
        wait(lambda: not mac.has_window(TITLE), "native close to retire the binding", child)
        dock_quit(Mac, binary, child)
        wait(lambda: focused(mac, "Keep OChat open", "AXButton"),
             "safe initial quit focus on a real reopened workbench", child)
        wait(lambda: transcript_contains(mac, "Quit with local work and unsaved drafts?"),
             "the contextual question for work and an unsent draft", child)
        wait(lambda: transcript_contains(mac, "Local work can be interrupted.")
             and enabled_button(mac, "Keep drafts and quit")
             and enabled_button(mac, DISCARD_DRAFTS_AND_QUIT),
             "the local runtime consequence and both explicit draft choices", child)
        screenshot(mac, run_dir / "quit-owned-work.png", title=TITLE)
        mac.close(TITLE)
        wait(lambda: not mac.has_window(TITLE), "close-box denial to retire only the window", child)
        reopen(binary, mac, child)
        dock_quit(Mac, binary, child)
        wait(lambda: focused(mac, "Keep OChat open", "AXButton"), "repeated Quit after close-box denial", child)
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not find(mac, "Keep OChat open"), "Escape to keep the app open", child)
        wait(lambda: enabled_button(mac, "Cancel operation"), "Escape preserved the original operation", child)
        if not find(mac, "Close inspector", "AXButton"):
            mac.press(TITLE, "Session inspector")
        wait(lambda: enabled_button(mac, "Stop session"), "graceful stop for the held operation", child)
        mac.press(TITLE, "Stop session")
        wait(lambda: focused(mac, "Cancel", "AXButton"), "safe default for the stop confirmation", child)
        mac.press(TITLE, "Cancel")
        wait(lambda: enabled_button(mac, "Stop session"), "dismissal leaves the session running", child)
        mac.press(TITLE, "Stop session")
        wait(lambda: enabled_button(mac, "Confirm stop"), "explicit stop confirmation", child)
        mac.press(TITLE, "Confirm stop")
        wait(lambda: not find(mac, "Confirm stop") and not find(mac, "Stop session")
             and enabled_button(mac, "Cancel current operation"),
             "stopping admission preserves the original running operation", child)
        screenshot(mac, run_dir / "stopped-with-active-operation.png", title=TITLE)
        mac.press(TITLE, "Cancel current operation")
        wait(lambda: enabled_button(mac, "Start stopped session"), "stopped runtime after cancellation", child)
        mac.press(TITLE, "Start stopped session")
        wait(lambda: enabled_button(mac, "Stop session"), "explicit start restored admission", child)
        assert arrivals.empty(), "Starting a stopped session unexpectedly invoked the provider"
        mac.press(TITLE, "Close inspector")
        wait(lambda: find(mac, "Turn cancelled"), "the host's authoritative cancel terminal", child)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", LATER_DRAFT),
             "later input to survive cancellation", child)
        held.perform(lambda stream: stream.append_text(" " + LATE_TEXT, finalize=True))
        held.perform(lambda stream: stream.complete())
        held.perform(None)
        if not held.finished.wait(timeout=5):
            raise RuntimeError("The provider did not attempt its late completion")
        if transcript_contains(mac, LATE_TEXT):
            raise RuntimeError("Cancelled provider text appeared as a new authoritative result")
        open_library(mac, child)
        mac.close(TITLE)
        wait(lambda: not mac.has_window(TITLE), "zero windows while a background draft remains", child)
        dock_quit(Mac, binary, child)
        wait(lambda: focused(mac, "Keep OChat open", "AXButton"),
             "safe quit focus with a background draft and no active operation", child)
        wait(lambda: transcript_contains(mac, "Keep saves unsent messages and unsaved file edits on this Mac.")
             and enabled_button(mac, "Keep drafts and quit")
             and enabled_button(mac, DISCARD_DRAFTS_AND_QUIT),
             "draft-only review and explicit draft choices", child)
        screenshot(mac, run_dir / "quit-unsent-draft.png", title=TITLE)
        mac.press(TITLE, "Keep OChat open")
        wait(lambda: not find(mac, "Keep OChat open"), "draft-only quit denial", child)
        mac.press(TITLE, NAME)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", LATER_DRAFT),
             "returning to the untouched background draft", child)
        dock_quit(Mac, binary, child)
        wait(lambda: focused(mac, "Keep OChat open", "AXButton"), "repeat draft-only quit", child)
        mac.press(TITLE, DISCARD_DRAFTS_AND_QUIT)
        if child.wait(timeout=20) != 0:
            raise RuntimeError("Embedded host did not close cleanly")
    finally:
        stop_owned(child)

    restored = launch(binary, run_dir, environment, "restored", dimensions, sandbox)
    try:
        mac = Mac(restored.pid, restored)
        wait(lambda: transcript_contains(mac, "Saved history")
             and transcript_contains(mac, HELD_MESSAGE)
             and enabled_button(mac, "Connect This Mac")
             and not find(mac, "Message", "AXTextArea")
             and not enabled_button(mac, "Send"),
             "automatic cold restoration of the exact read-only Embedded conversation", restored)
        if restored.pid == child.pid or not arrivals.empty():
            raise RuntimeError("Cold restoration needs a new process and must be free of provider work")
        screenshot(mac, run_dir / "conversation-cold-read-only.png", title=TITLE)
        configure_local(mac, restored, restore_workspace, restore_definition)
        wait(lambda: find(mac, "Message", "AXTextArea")
             and not transcript_contains(mac, "Saved history"),
             "explicit connection opens the same saved conversation", restored)
        # Native transcript rows outside the restored viewport need not be mounted.
        # This original authored message is in the visible, retained tail.
        wait(lambda: transcript_contains(mac, HELD_MESSAGE), "the restored same-session transcript", restored)
        wait(lambda: transcript_contains(mac, "Pinned agent definition"), "the retained definition identity", restored)
        if pressure:
            wait(lambda: transcript_contains(mac, "Workspace wsi_"), "the exact retained workspace identity", restored)
        if transcript_contains(mac, alternate_definition.name) or transcript_contains(mac, alternate_workspace.name):
            raise RuntimeError("Reattachment labelled the conversation with the new runtime selection")
        if not arrivals.empty() or transcript_contains(mac, LATE_TEXT):
            raise RuntimeError("Reattaching started inference or projected a cancelled late response")
        screenshot(mac, run_dir / "conversation-reattached.png", title=TITLE)
        if not pressure:
            exercise_alternate_create_rejection(mac, restored, run_dir)
        exercise_history(mac, restored, arrivals)
        screenshot(mac, run_dir / "conversation-bounded-tail.png", title=TITLE)
        if pressure:
            exercise_draft_pressure(mac, restored, arrivals)
        if enabled_button(mac, "Start"):
            mac.press(TITLE, "Start")
        active_at_quit = send_message(mac, restored, arrivals, QUIT_MESSAGE)
        active_at_quit.perform(lambda stream: stream.message(CANCEL_TEXT, finalize=False))
        wait(lambda: enabled_button(mac, "Cancel operation"), "an active operation before confirmed Quit", restored)
        with retained(mac, mac.wait_find(TITLE, "Message", "AXTextArea")) as composer:
            mac.set(composer, "AXFocused", mac.true)
        wait(lambda: focused(mac, "Message", "AXTextArea"), "the precise editor focus before quitting", restored)
        panel_key(mac, KEY_Q, COMMAND)
        wait(lambda: focused(mac, "Keep OChat open", "AXButton"), "keyboard Quit from the focused composer", restored)
        if not pressure:
            wait(lambda: transcript_contains(mac, "Quitting ends the runtime owned by this Mac app"),
                 "quit copy for active work with an empty draft store", restored)
        quit_label = (wait(lambda: quit_without_keeping_button(mac), "the explicit Quit action", restored)
                      if pressure else "Quit OChat")
        mac.press(TITLE, quit_label)
        if restored.wait(timeout=20) != 0:
            raise RuntimeError("The reattached Embedded host did not close cleanly")
        active_at_quit.perform(None)
    finally:
        stop_owned(restored)
    if pressure:
        catalog_check = launch(binary, run_dir, environment, "after-capacity", dimensions, sandbox)
        try:
            mac = Mac(catalog_check.pid, catalog_check)
            wait(lambda: transcript_contains(mac, "Saved history")
                 and transcript_contains(mac, QUIT_MESSAGE)
                 and enabled_button(mac, "Connect This Mac")
                 and not find(mac, "Message", "AXTextArea"),
                 "the saved conversation after quitting with an active turn", catalog_check)
            configure_local(mac, catalog_check, workspace, definition)
            wait(lambda: find(mac, "Message", "AXTextArea") and transcript_contains(mac, QUIT_MESSAGE),
                 "the reconnected original conversation before checking capacity", catalog_check)
            open_library(mac, catalog_check)
            wait(lambda: enabled_button(mac, "Saved draft 7"), "the retained host catalog", catalog_check)
            if find(mac, BLOCKED_NAME, "AXButton"):
                raise RuntimeError("Draft pressure admitted an extra session on the host")
            dock_quit(Mac, binary, catalog_check)
            if catalog_check.wait(timeout=20) != 0:
                raise RuntimeError("An idle runtime with no drafts did not quit immediately")
        finally:
            stop_owned(catalog_check)
    return {"contentSize": list(dimensions), "unicodeSubmit": True, "ownedWindowReopen": True,
            "streamFailurePreservesDraft": True, "gracefulStopPreservesActive": True,
            "explicitRestartWithoutInference": True,
            "scopedTool": True, "exactCancel": True, "lateCompletionRejected": True,
            "draftRetained": True, "windowlessSafeQuit": True, "unsentDraftQuit": True, "confirmedActiveQuit": True,
            "coldSavedHistory": True, "durableReattach": True, "distinctRuntimeSelection": not pressure,
            "alternateCreationRejected": not pressure, "boundedHistory": True,
            "draftPressure": pressure}


def create_saved(mac, child, name):
    mac.press(TITLE, "New session")
    wait(lambda: focused(mac, "Session name", "AXTextField"), "initial New Session focus", child)
    set_field(mac, "Session name", "AXTextField", name)
    wait(lambda: enabled_button(mac, "Create session"), "authorized New Session selection", child)
    mac.press(TITLE, "Create session")
    wait(lambda: transcript_contains(mac, name) and find(mac, "Message", "AXTextArea"),
         "the exact new conversation", child)


def open_saved(mac, child, name):
    open_library(mac, child)
    wait(lambda: enabled_button(mac, name), f"the authorized row for {name}", child)
    mac.press(TITLE, name)
    wait(lambda: transcript_contains(mac, name) and find(mac, "Message", "AXTextArea"),
         f"the exact conversation for {name}", child)


def background_reopen_controls(mac, child, second):
    assert mac.pid == child.pid
    deadline = time.monotonic() + 2
    headings = ("Session overview", "Session library", "Collection sessions")
    buttons = ("Connect This Mac", "New session", NAME, second,
               f"{NAME} · This Mac", f"{second} · This Mac")
    visible = {}
    for role, labels in (("AXHeading", headings), ("AXButton", buttons)):
        for label in labels:
            if time.monotonic() >= deadline:
                return {"pid": child.pid, "truncated": True, "controls": visible}
            with retained(mac, mac.find(TITLE, label, role, deadline=deadline)) as node:
                if node:
                    status = {"role": role}
                    if role == "AXButton":
                        with suppress(Exception):
                            status["enabled"] = enabled(mac, node)
                    visible[label] = status
    return {"pid": child.pid, "truncated": False, "controls": visible}


def drive_background(binary, output, endpoint, arrivals, dimensions, sandbox, *, cli=None):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    second = "Inspect the release checklist"
    first_draft = "A private draft for the editor review 🧪"
    second_draft = "B has its own release notes"
    first_message = "Run the editor review in the background."
    first_result = "Editor review finished while the checklist was open."
    partial = "Reviewing the editor changes now."
    next_message = "Hold the next editor review through window close."
    cancelled_name = "An uncommitted session name"
    run_dir, environment, workspace, definition, _, _ = setup_run(
        output, endpoint, dimensions, "background", cli=cli
    )
    child = launch(binary, run_dir, environment, "initial", dimensions, sandbox)
    try:
        mac = Mac(child.pid, child)
        connect_local(mac, child, workspace, definition, expected="New session")
        create_saved(mac, child, second)
        open_library(mac, child)
        create_saved(mac, child, NAME)
        held = send_message(mac, child, arrivals, first_message)
        held.perform(lambda stream: stream.message(partial, finalize=False))
        wait(lambda: transcript_contains(mac, partial) and enabled_button(mac, "Cancel operation"),
             "the first real session streaming", child)
        set_field(mac, "Message", "AXTextArea", first_draft)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", first_draft),
             "the original session's distinct unsent draft", child)

        open_library(mac, child)
        mac.press(TITLE, "New session")
        wait(lambda: focused(mac, "Session name", "AXTextField"), "opening a cancellable form", child)
        set_field(mac, "Session name", "AXTextField", cancelled_name)
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not find(mac, "Close new session"), "the discarded creation form", child)
        if enabled_button(mac, cancelled_name) or not arrivals.empty():
            raise RuntimeError("Dismissal admitted a session or dispatched a provider request")

        open_saved(mac, child, second)
        if not field_equals(mac, "Message", "AXTextArea", ""):
            raise RuntimeError("The second session inherited the original draft")
        set_field(mac, "Message", "AXTextArea", second_draft)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", second_draft),
             "the second session's draft", child)
        screenshot(mac, run_dir / "second-session.png", title=TITLE)
        wait(lambda: enabled_button(mac, "Send"), "an explicit second-session action", child)
        mac.press(TITLE, "Send")
        wait(lambda: transcript_contains(mac, "Message was not sent"),
             "the real host's refusal to start another session under the same quota", child)
        if not field_equals(mac, "Message", "AXTextArea", second_draft) or not arrivals.empty():
            raise RuntimeError("A refused start lost its draft or admitted another turn")
        held.perform(lambda stream: stream.append_text(" " + first_result, finalize=True))
        held.perform(lambda stream: stream.complete())
        held.perform(None)
        if not held.finished.wait(timeout=5) or held.error:
            raise RuntimeError("The first session's provider request did not complete after switching")
        if (transcript_contains(mac, partial) or transcript_contains(mac, first_result)
                or enabled_button(mac, "Cancel operation")
                or not field_equals(mac, "Message", "AXTextArea", second_draft)):
            raise RuntimeError("The first session's operation, result or draft appeared in the second")
        screenshot(mac, run_dir / "second-session-admission-refused.png", title=TITLE)

        mac.press(TITLE, "Go back")
        wait(lambda: enabled_button(mac, "New session"), "Back returns to the Sessions library", child)
        mac.press(TITLE, "Go back")
        wait(lambda: transcript_contains(mac, first_result) and find(mac, "Turn completed"),
             "the first session's authoritative late result", child)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", first_draft),
             "the exact first draft after remount", child)
        screenshot(mac, run_dir / "first-session-restored.png", title=TITLE)

        active = send_message(mac, child, arrivals, next_message)
        active.perform(lambda stream: stream.message(CANCEL_TEXT, finalize=False))
        wait(lambda: transcript_contains(mac, CANCEL_TEXT) and enabled_button(mac, "Cancel operation"),
             "another active operation on the first session", child)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", ""),
             "the first session's draft after accepted submission", child)
        open_saved(mac, child, second)
        wait(lambda: field_equals(mac, "Message", "AXTextArea", second_draft),
             "the second session's own draft after remount", child)
        if transcript_contains(mac, first_result) or enabled_button(mac, "Cancel operation"):
            raise RuntimeError("The second session received authoritative state from the first")
        set_field(mac, "Message", "AXTextArea", "")
        wait(lambda: field_equals(mac, "Message", "AXTextArea", ""),
             "an empty second draft before the work-only Quit", child)
        mac.close(TITLE)
        wait(lambda: not mac.has_window(TITLE), "last-window close while only background work remains", child)

        dock_quit(Mac, binary, child)
        wait(lambda: focused(mac, "Keep OChat open", "AXButton"),
             "safe initial Quit focus from the Dock", child)
        wait(lambda: transcript_contains(mac, "Quitting ends the runtime owned by this Mac app"),
             "the original background operation contributes to Quit", child)
        wait(lambda: transcript_contains(mac, "Quit while a local turn is running?"),
             "the contextual background turn question", child)
        screenshot(mac, run_dir / "quit-background-work.png", title=TITLE)
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not find(mac, "Keep OChat open"), "Escape keeps the application open", child)
        wait(lambda: transcript_contains(mac, second) and not enabled_button(mac, "Cancel operation"),
             "the same second conversation after denial", child)
        try:
            open_saved(mac, child, NAME)
            wait(lambda: transcript_contains(mac, CANCEL_TEXT) and enabled_button(mac, "Cancel operation"),
                 "the original background operation survived denial", child)
        except (AssertionError, RuntimeError, TimeoutError):
            if child.poll() is None and mac.pid == child.pid:
                with suppress(Exception):
                    screenshot(mac, run_dir / "background-reopen-failure.png", title=TITLE)
                with suppress(Exception):
                    write_json(run_dir / "background-reopen-failure.json",
                               background_reopen_controls(mac, child, second))
            raise
        open_saved(mac, child, second)
        dock_quit(Mac, binary, child)
        wait(lambda: focused(mac, "Keep OChat open", "AXButton"),
             "repeated real Quit while the background operation is still active", child)
        mac.press(TITLE, "Quit OChat")
        if child.wait(timeout=20) != 0:
            raise RuntimeError("Confirmed background Quit did not join the Embedded runtime")
        active.perform(None)
    finally:
        stop_owned(child)

    restored = launch(binary, run_dir, environment, "restored", dimensions, sandbox)
    try:
        mac = Mac(restored.pid, restored)
        open_library(mac, restored)
        connect_local(mac, restored, workspace, definition)
        if enabled_button(mac, cancelled_name):
            raise RuntimeError("The dismissed name survived in the durable catalog")
        mac.press(TITLE, NAME)
        wait(lambda: transcript_contains(mac, first_result),
             "the original session's committed late result after durable reopen", restored)
        open_saved(mac, restored, second)
        if transcript_contains(mac, first_result) or not arrivals.empty():
            raise RuntimeError("Browsing the reopened catalog replayed inference or leaked the other session")
        dock_quit(Mac, binary, restored)
        if restored.wait(timeout=20) != 0:
            raise RuntimeError("Idle Quit after reopen did not exit cleanly")
    finally:
        stop_owned(restored)
    return {"contentSize": list(dimensions), "realSessions": 2, "backgroundCompletion": True,
            "isolatedDrafts": True, "dismissedCreate": True, "hostAdmissionRefused": True,
            "zeroWindowBackgroundQuit": True,
            "safeEscape": True, "confirmedShutdown": True, "durableReopen": True}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=embedded_cli_path,
                        help="Use this already-built local OChat CLI to initialize the fixture")
    scenario = parser.add_mutually_exclusive_group()
    scenario.add_argument("--background", action="store_true",
                        help="Run the two-session background ownership workflow")
    scenario.add_argument("--draft-recovery", action="store_true",
                          help="Keep and cold-recover the original Embedded composer, then discard")
    scenario.add_argument("--inspector", action="store_true",
                          help="Run the local three-placement Conversation inspector workflow")
    scenario.add_argument("--context-windows", action="store_true",
                          help="Run the selected checkpoint/rollover with a loopback turn")
    scenario.add_argument("--find-conversation", action="store_true",
                          help="Find exact matches in the selected bounded conversation")
    scenario.add_argument("--session-commands", action="store_true",
                          help="Check the shared launcher and composer on a real selection")
    scenario.add_argument("--command-center", action="store_true",
                          help="Qualify the representative named command center")
    parser.add_argument("--runtime-fixture", type=embedded_cli_path,
                        help="Use the exact named runtime fixture in command-center mode")
    parser.add_argument("--size", action="append",
                        help="Capture one width x height for local review, e.g. 768x700")
    args = parser.parse_args()
    if args.command_center and (args.runtime_fixture is None or args.embedded_cli is None):
        parser.error("--command-center requires --runtime-fixture and --embedded-cli")
    if not args.command_center and args.runtime_fixture is not None:
        parser.error("--runtime-fixture requires --command-center")
    check_host()
    cli = resolve_embedded_cli(args.embedded_cli)
    fixture_digest = digest(cli) if args.embedded_cli is not None else None
    runtime_digest = digest(args.runtime_fixture) if args.command_center else None
    sys.path.insert(0, str(args.gpuio_scripts.resolve(strict=True)))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    output = args.output.resolve()
    output.mkdir()
    extracted = output / "extracted"
    extracted.mkdir()
    package = args.package.resolve(strict=True)
    manifest = extract(package, extracted)
    sources = args.gpuio_scripts.resolve(strict=True).parent
    prefix = args.gpuio_prefix.resolve(strict=True)
    denied = sorted({REPO, package, sources, prefix})
    binary = extracted / BINARY
    if any(root == Path("/") or binary.is_relative_to(root) for root in denied):
        raise ValueError("The native package must run outside the development roots")
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(denied)]
    dimensions = tuple(tuple(map(int, size.split("x"))) for size in args.size) if args.size else (
        (1440, 900), (390, 760)
    )
    cases = []
    if args.draft_recovery:
        from conversation_drafts import drive_embedded as exercise
    elif args.inspector or args.context_windows:
        from inspector import drive as exercise
        if args.inspector and not args.size:
            dimensions = ((1440, 900), (768, 760), (390, 760))
    elif args.find_conversation:
        from conversation_find import drive as exercise
    elif args.session_commands:
        from session_commands import drive as exercise
    elif args.command_center:
        from command_center import drive as exercise
        if not args.size:
            dimensions = ((1440, 900),)
    else:
        exercise = drive_background if args.background else drive
    for size in dimensions:
        with serving() as (endpoint, arrivals):
            options = {"context": True} if args.context_windows else {}
            if args.command_center:
                options["fixture"] = args.runtime_fixture
            cases.append(exercise(binary, output, endpoint, arrivals, size, sandbox, cli=cli, **options))
    receipt = {
        "outcome": "pass", "revision": manifest["revision"], "artifactSha256": manifest["artifactSha256"],
        "cases": cases,
    }
    if fixture_digest is not None:
        if digest(cli) != fixture_digest:
            raise ValueError("The supplied fixture CLI changed during the session scenario")
        receipt["fixtureCliSha256"] = fixture_digest
    if runtime_digest is not None:
        if digest(args.runtime_fixture) != runtime_digest:
            raise ValueError("The supplied runtime fixture changed during the command-center scenario")
        receipt.update(workflow="command-center", runtimeFixtureSha256=runtime_digest)
    write_json(output / "session.json", receipt)


if __name__ == "__main__":
    main()
