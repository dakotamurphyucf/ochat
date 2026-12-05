#!/usr/bin/env python3
"""Qualify native local Studio writes in an extracted, sealed app."""

import argparse
from contextlib import suppress
from math import isfinite
import os
from pathlib import Path
import stat
import subprocess
import sys
from time import monotonic

import library
import session
import studio_workspace as studio
from qualification import BINARY, REPO, check_host, digest, extract, run, write_json
from smoke import (
    COMMAND, KEY_ESCAPE, KEY_Q, TITLE, deny_profile, find, retry_missing_ax_enabled, wait,
    window_dimensions,
)

STARTER = "<developer>\n\n</developer>\n"
SAVED = "<developer>Review π.</developer>\n"
DRAFT = "<developer>Keep this exact draft.</developer>\n"
EXTERNAL = "<developer>Written by another editor.</developer>\n"
FORM_FIELD = "File name"
FILE_ACTIONS = "File actions"
RETURN, SAVE, CLOSE, SPACE, KEY_X, KEY_2 = 36, 1, 13, 49, 7, 19


def action(mac, child, label):
    with session.retained(mac, mac.wait_find(TITLE, FILE_ACTIONS)) as menu:
        mac.perform(menu, "AXPress")
    with session.retained(mac, mac.wait_find(TITLE, label)) as item:
        mac.perform(item, "AXPress")


def close_pane(mac, child, heading, opener):
    from test_gallery_desktop_macos import panel_key

    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not find(mac, f"Hide {heading}", "AXButton")
         and session.focused(mac, opener, "AXButton"),
         f"dismissed {heading} and restored its opener", child)


def open_local(mac, child, directory, *, compact=None):
    if compact is None:
        width, height = wait(lambda: window_dimensions(mac), "the Studio window size", child)
        if not all(isfinite(size) and size > 0 for size in (width, height)):
            raise ValueError(f"Invalid Studio window size: {width} × {height}")
        # At these widths, docking the 178-point workbench rail changes Studio's layout.
        if 660 < width <= 688:
            raise ValueError(f"Studio layout at {width} points requires an explicit compact mode")
        compact = width <= 510
    if compact:
        wait(lambda: find(mac, "Studio", "AXHeading"), "the mounted Studio workspace", child)
        studio.reopen_explorer(mac, child, compact=True)
    label = "Choose local folder…"
    wait(lambda: session.enabled_button(mac, label), "the local folder action in Explorer", child)
    session.choose(mac, child, directory, label=label, accept="Choose folder")


def expect_cold_draft_shell(mac, child):
    wait(lambda: find(mac, "Studio", "AXHeading")
         and session.enabled_button(mac, "Browse source roots"),
         "the Studio shell before authorizing its folder", child)
    assert not find(mac, studio.EDITOR, studio.ROLE), "Studio showed a source before folder selection"


def enter_fresh_draft_studio(mac, child, width):
    compact_rail = width <= 660
    first_action = "Toggle sidebar" if compact_rail else "Agent Studio"
    with retry_missing_ax_enabled():
        wait(lambda: find(mac, "Session overview", "AXHeading")
             and session.enabled_button(mac, "Connect This Mac")
             and session.enabled_button(mac, first_action),
             "the fresh Sessions page with its navigation available", child)
        if compact_rail:
            library.press(mac, child, "Toggle sidebar")
            wait(lambda: session.enabled_button(mac, "Close")
                 and session.enabled_button(mac, "Agent Studio"),
                 "the open compact navigation drawer", child)
        library.press(mac, child, "Agent Studio")
        expect_cold_draft_shell(mac, child)
        if compact_rail:
            wait(lambda: not find(mac, "Close", "AXButton"),
                 "the compact navigation drawer dismisses after entering Studio", child)


def open_file(mac, child, name, *, narrow):
    studio.reopen_explorer(mac, child, compact=narrow)
    library.press(mac, child, f"Open {name}")


def form_name(mac, name):
    session.set_field(mac, FORM_FIELD, "AXTextField", name)


def editor_text(mac, text):
    session.set_field(mac, studio.EDITOR, studio.ROLE, text)


FORMATS_DIRECTORY = "formats.chatml"


def prepare_source_kinds(workspace, policy):
    folder = workspace / FORMATS_DIRECTORY
    folder.mkdir()
    (folder / "policy.sexp").write_bytes(policy.read_bytes())
    (folder / "AGENTS.md").write_bytes(b"# Review workflow\r\n\r\nKeep exact `source`.\r\n")
    (folder / "records.jsonl").write_bytes(b'{"key":1,"tag":"try","ok":true}\r\n{"key":2}\r\n')
    (folder / "schema.sexp").write_bytes(b'{"format":"ochat.document","schema_version":2,'
                                       b'"kind":"store.schema","payload":{}}\n')
    (folder / "helpers.py").write_bytes(b'def review():\r\n    return "ready"\r\n')
    (folder / "instructions").write_text("Read the exact source.\n")
    outside = workspace.parent / "Unshared/private-instruction.md"
    outside.write_text("This instruction is outside the local working copy.\n")
    (folder / "unshared.md").symlink_to(outside)


def quit_fixture(mac, child):
    """A clean Studio may quit immediately. Unsent work opens a review first."""
    from test_gallery_desktop_macos import panel_key

    panel_key(mac, KEY_Q, COMMAND)
    deadline = monotonic() + 10
    while child.poll() is None:
        if label := session.quit_without_keeping_button(mac):
            library.press(mac, child, label)
            break
        if monotonic() >= deadline:
            raise TimeoutError("Studio neither exited nor offered its Quit review")
        try:
            child.wait(timeout=0.05)
        except subprocess.TimeoutExpired:
            pass
    assert child.wait(timeout=20) == 0


def exercise_source_kinds(mac, child, output, width, workspace):
    from studio_analysis import colored_pixels
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection, utf16

    key = (163, 196, 255)
    string = (182, 212, 155)
    number = (239, 187, 141)
    literal = (240, 173, 214)
    narrow = width <= 510

    def close_member(member):
        label = f"Close {member}"
        library.press(mac, child, label)
        wait(lambda: not find(mac, label, "AXButton"), f"closed {member}", child)

    def check_paint(name, contents, samples):
        capture = output / f"format-{name}.png"
        counts = {}

        def sample():
            screenshot(mac, capture, title=TITLE)
            counts.update({word: colored_pixels(mac, capture, contents, word, rgb, capture=False)
                           for word, rgb in samples})
            return all(count >= 3 for count in counts.values())

        wait(sample, f"actual {name} editor glyph colors", child)
        return counts

    studio.reopen_explorer(mac, child, compact=narrow)
    wait(lambda: session.enabled_button(mac, "Select Project chatml.project.json")
         and session.enabled_button(mac, "Edit chatml.project.json"),
         "the admitted local Project and its editor action", child)
    library.press(mac, child, "Edit chatml.project.json")
    project = (workspace / "chatml.project.json").read_text()
    studio.expect_editor(mac, child, project)
    wait(lambda: find(mac, "UTF-8 · Project JSON", "AXStaticText"), "Project JSON status", child)
    project_paint = check_paint("project", project, [('"schema_version"', key), ("1", number)])
    close_member("chatml.project.json")

    studio.reopen_explorer(mac, child, compact=narrow)
    assert not find(mac, f"Open {FORMATS_DIRECTORY}", "AXButton")
    library.press(mac, child, f"Browse folder {FORMATS_DIRECTORY}")
    evidence = {}
    for name, label, samples in (
        ("policy.sexp", "S-expression", [("project_sources", key), ("(", (147, 157, 177))]),
        ("AGENTS.md", "Markdown", [("Review workflow", (203, 181, 250)), ("`source`", string)]),
        ("records.jsonl", "JSON Lines", [('"key"', key), ('"try"', string), ("true", literal)]),
        ("schema.sexp", "JSON", [('"format"', key), ('"ochat.document"', string)]),
        ("helpers.py", "Python", [("return", (203, 181, 250)), ('"ready"', string)]),
        ("instructions", "Plain text", []),
    ):
        member = f"{FORMATS_DIRECTORY}/{name}"
        path = workspace / member
        original = path.read_bytes()
        contents = original.decode("utf-8")
        open_file(mac, child, member, narrow=narrow)
        studio.expect_editor(mac, child, contents)
        wait(lambda: find(mac, f"UTF-8 · {label}", "AXStaticText"), f"{label} status", child)
        paint = check_paint(name, contents, samples)
        evidence[name] = {"language": label, "sha256": digest(path), "glyphColorPixels": paint}
        if name in ("AGENTS.md", "helpers.py"):
            token = '"ready"' if name == "helpers.py" else ""
            offset = contents.index(token) if token else len(contents)
            replacement = "2" if token else "x"
            edited = contents[:offset] + replacement + contents[offset + len(token):]
            studio.focus(mac, child, studio.EDITOR, studio.ROLE)
            with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
                selector = Selection(mac)
                start, length = utf16(contents[:offset]), utf16(token)
                selector.set(editor, start, length)
                selector.expect(editor, token, start, length)
            panel_key(mac, KEY_2 if token else KEY_X)
            studio.expect_editor(mac, child, edited)
            if token:
                evidence[name]["editedNumberPixels"] = check_paint("python-edit", edited, [("2", number)])["2"]
            panel_key(mac, studio.UNDO, COMMAND)
            studio.expect_editor(mac, child, contents)
            wait(lambda: find(mac, "Opened source", "AXStaticText"), "clean source after Undo", child)
            close_member(member)
            open_file(mac, child, member, narrow=narrow)
            studio.expect_editor(mac, child, contents)
            if token:
                evidence[name]["restoredStringPixels"] = check_paint("python-reopen", contents, [(token, string)])[token]
            assert path.read_bytes() == original
            evidence[name]["editUndoReopen"] = True
        if name != "instructions":
            close_member(member)

    studio.reopen_explorer(mac, child, compact=narrow)
    blocked = f"Unavailable source {FORMATS_DIRECTORY}/unshared.md"
    wait(lambda: find(mac, blocked, "AXButton"), "unshared source unavailable in Explorer", child)
    assert not session.enabled_button(mac, blocked)
    assert not find(mac, f"Open {FORMATS_DIRECTORY}/unshared.md", "AXButton")
    if narrow:
        close_pane(mac, child, "Explorer", "Toggle Explorer")
    studio.expect_editor(mac, child, (workspace / FORMATS_DIRECTORY / "instructions").read_text())
    close_member(f"{FORMATS_DIRECTORY}/instructions")
    return {"project": digest(workspace / "chatml.project.json"), "projectGlyphColorPixels": project_paint,
            "files": evidence,
            "directory": FORMATS_DIRECTORY, "unsharedUnavailable": True}


def exercise_files(mac, child, folder, output, width):
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection

    narrow = width <= 510
    check_editor = lambda text: studio.expect_editor(mac, child, text)
    open_local(mac, child, folder, compact=narrow)
    studio.reopen_explorer(mac, child, compact=narrow)
    wait(lambda: find(mac, "Open existing.chatmd", "AXButton"), "the actual local files", child)
    if narrow:
        close_pane(mac, child, "Explorer", "Toggle Explorer")

    action(mac, child, "New ChatMD file…")
    wait(lambda: session.focused(mac, FORM_FIELD, "AXTextField"), "new file name focus", child)
    with session.retained(mac, mac.wait_find(TITLE, FORM_FIELD, "AXTextField")) as field:
        Selection(mac).expect(field, "Untitled", 0, len("Untitled"))
    panel_key(mac, KEY_X)
    wait(lambda: session.field_equals(mac, FORM_FIELD, "AXTextField", "x.chatmd"),
         "typing replaces the selected basename and keeps the suffix", child)
    form_name(mac, "existing.chatmd")
    library.press(mac, child, "Create and open")
    wait(lambda: session.transcript_contains(mac, "This name already exists")
         and not session.enabled_button(mac, "Create and open"),
         "disabled confirmation for the known no-clobber conflict", child)
    screenshot(mac, output / "create-collision.png", title=TITLE)
    assert (folder / "existing.chatmd").read_text() == "Existing member\n"

    form_name(mac, "draft.chatmd")
    library.press(mac, child, "Create and open")
    check_editor(STARTER)
    member = folder / "draft.chatmd"
    assert member.read_text() == STARTER
    member.chmod(0o640)

    # Reload the deliberate fixture mode change, then type and save physically.
    action(mac, child, "Reload from disk…")
    library.press(mac, child, "Reload file")
    wait(lambda: session.transcript_contains(mac, "Reloaded from disk."), "the refreshed backing", child)
    editor_text(mac, SAVED)
    check_editor(SAVED)
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    panel_key(mac, SAVE, COMMAND)
    wait(lambda: member.read_bytes() == SAVED.encode("utf-8"), "the persisted editor revision", child)
    wait(lambda: session.transcript_contains(mac, "Saved to disk."), "the exact save acknowledgement", child)
    assert stat.S_IMODE(member.stat().st_mode) == 0o640
    screenshot(mac, output / "saved.png", title=TITLE)

    editor_text(mac, DRAFT)
    check_editor(DRAFT)
    action(mac, child, "Rename…")
    wait(lambda: session.focused(mac, FORM_FIELD, "AXTextField"), "rename field focus", child)
    with session.retained(mac, mac.wait_find(TITLE, FORM_FIELD, "AXTextField")) as field:
        Selection(mac).expect(field, "draft", 0, len("draft"))
    screenshot(mac, output / "rename.png", title=TITLE)
    panel_key(mac, KEY_X)
    wait(lambda: session.field_equals(mac, FORM_FIELD, "AXTextField", "x.chatmd"),
         "the renamed basename draft", child)
    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not find(mac, FORM_FIELD, "AXTextField"), "the cancelled rename", child)
    check_editor(DRAFT)
    assert member.read_bytes() == SAVED.encode("utf-8")
    action(mac, child, "Rename…")
    wait(lambda: session.focused(mac, FORM_FIELD, "AXTextField"), "reopened rename focus", child)
    form_name(mac, "renamed.chatmd")
    library.press(mac, child, "Rename")
    wait(lambda: (folder / "renamed.chatmd").is_file(), "the committed renamed file", child)
    member = folder / "renamed.chatmd"
    assert member.read_bytes() == SAVED.encode("utf-8") and not (folder / "draft.chatmd").exists()
    check_editor(DRAFT)

    member.write_text(EXTERNAL)
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    panel_key(mac, SAVE, COMMAND)
    wait(lambda: find(mac, "File changed on disk"), "the real disk conflict", child)
    assert session.focused(mac, "Keep editing", "AXButton")
    screenshot(mac, output / "compare.png", title=TITLE)
    assert member.read_text() == EXTERNAL
    library.press(mac, child, "Back up and reload")
    check_editor(EXTERNAL)
    action(mac, child, "Restore backed-up draft")
    check_editor(DRAFT)
    assert member.read_text() == EXTERNAL

    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    panel_key(mac, CLOSE, COMMAND)
    wait(lambda: session.focused(mac, "Keep editing", "AXButton"), "safe dirty-close focus", child)
    screenshot(mac, output / "dirty-close.png", title=TITLE)
    panel_key(mac, KEY_ESCAPE)
    check_editor(DRAFT)
    wait(lambda: session.focused(mac, studio.EDITOR, studio.ROLE),
         "dirty-close Cancel restored the source editor", child)
    panel_key(mac, CLOSE, COMMAND)
    library.press(mac, child, "Keep draft and close")
    wait(lambda: not find(mac, studio.EDITOR, studio.ROLE), "the retained draft to detach", child)
    open_file(mac, child, "renamed.chatmd", narrow=narrow)
    check_editor(DRAFT)
    screenshot(mac, output / "restored.png", title=TITLE)
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    panel_key(mac, CLOSE, COMMAND)
    library.press(mac, child, "Discard draft…")
    wait(lambda: session.focused(mac, "Keep editing", "AXButton"), "safe discard focus", child)
    studio.focus(mac, child, "Discard draft", "AXButton")
    panel_key(mac, SPACE)
    wait(lambda: not find(mac, studio.EDITOR, studio.ROLE), "the discarded draft to detach", child)
    open_file(mac, child, "renamed.chatmd", narrow=narrow)
    check_editor(EXTERNAL)

    for unsupported in ("aliased.chatmd", "stream.chatmd"):
        studio.reopen_explorer(mac, child, compact=narrow)
        label = f"Unavailable source {unsupported}"
        wait(lambda: find(mac, label, "AXButton"), f"the unavailable entry {unsupported}", child)
        assert not session.enabled_button(mac, label)
        if narrow:
            close_pane(mac, child, "Explorer", "Toggle Explorer")
        check_editor(EXTERNAL)
    assert member.read_bytes() == EXTERNAL.encode("utf-8")
    assert not list(folder.glob(".ochat-save-*"))
    return {"native_create_rename": True, "kept_mode": "0640", "external_conflict": True,
            "guarded_keep_reload_restore_discard": True, "denied_link_fifo": True}


def exercise_capture(mac, child, project, width):
    narrow = width <= 510
    open_local(mac, child, project, compact=narrow)
    studio.reopen_explorer(mac, child, compact=narrow)
    library.press(mac, child, "Select Project chatml.project.json")
    if narrow:
        close_pane(mac, child, "Explorer", "Toggle Explorer")
        library.press(mac, child, "Toggle agent definition")
    library.choose(mac, child, "Project entry", "main")
    library.press(mac, child, "Capture saved sources")
    wait(lambda: session.transcript_contains(mac, "3 saved sources"),
         "the complete saved declaration, entry and helper", child)
    if narrow:
        close_pane(mac, child, "Agent definition", "Toggle agent definition")
    studio.choose_boundary(mac, child, "Studio runtime", studio.HOME, "This Mac")
    studio.reopen_explorer(mac, child, compact=narrow)
    library.choose(mac, child, "Source root", "Root 1")
    if narrow:
        close_pane(mac, child, "Explorer", "Toggle Explorer")
        library.press(mac, child, "Toggle agent definition")

    # A change to a non-entry source must prevent preparation for the host.
    helper = project / "src/helpers.chatml"
    saved_helper = helper.read_bytes()
    helper.write_bytes(saved_helper + b"let changed = 1\n")
    try:
        label = f"Verify saved Project · {project.name}"
        library.press(mac, child, label)
        wait(lambda: session.transcript_contains(mac, "differs from the saved working copy"),
             "the runtime refusal of a different member inventory", child)
        assert not find(mac, "Verified for Developer")
    finally:
        helper.write_bytes(saved_helper)
    library.press(mac, child, label)
    wait(lambda: find(mac, "Verified for Developer"), "the exact runtime capture", child)


def drive(binary, path, dimensions, endpoint, arrivals):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery import element_rect

    path.mkdir(mode=0o700)
    workspace, policy = studio.fixture(path)
    folder = path / "Local draft files"
    folder.mkdir()
    (folder / "existing.chatmd").write_text("Existing member\n")
    (folder / "aliased.chatmd").symlink_to(workspace / "review.chatmd")
    os.mkfifo(folder / "stream.chatmd")
    environment = {"HOME": str(path / "home"), "TMPDIR": str(path / "tmp"),
                   "PATH": "/usr/bin:/bin:/usr/sbin:/sbin", "LC_ALL": "C",
                   "API_URL": endpoint, "OPENAI_API_KEY": "studio-qualification-loopback-only"}
    for operation in ("setup", "configure-environment"):
        run(REPO / "_build/default/bin/main.exe", "provider", operation,
            "-key", f"studio-files-{operation}", cwd=path, env=environment, timeout=30)
    with (path / "process.log").open("xb") as log:
        child = subprocess.Popen([
            binary, "--content-width", str(dimensions[0]), "--content-height", str(dimensions[1]),
            "--developer-policy", policy,
        ], cwd=path, env=environment, start_new_session=True, stdout=log, stderr=subprocess.STDOUT)
    mac = None
    try:
        mac = Mac(child.pid, child)
        session.connect_local(mac, child, workspace, workspace / "review.chatmd",
                              expected="New session")
        with session.retained(mac, mac.window(TITLE)) as window:
            measured = element_rect(mac, window)[2:]
        assert all(abs(a - b) <= 2 for a, b in zip(measured, dimensions)), measured
        session.create_saved(mac, child, studio.NAME)
        studio.enter_studio(mac, child)
        result = exercise_files(mac, child, folder, path, dimensions[0])
        exercise_capture(mac, child, workspace, dimensions[0])
        screenshot(mac, path / "captured.png", title=TITLE)
        quit_fixture(mac, child)
        assert arrivals.empty()
        return {"requested": dimensions, "actual": measured, **result,
                "saved_capture_member_count": 3, "authorized_run_capture": True, "provider_calls": 0}
    except Exception:
        if mac and child.poll() is None:
            screenshot(mac, path / "failure.png", title=TITLE)
        raise
    finally:
        session.stop_owned(child)


def drive_draft_quit(binary, path, dimensions, denied):
    """Observe Keep and retirement of a local fixture draft across cold launches."""
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection, utf16

    assert len(dimensions) == 2, dimensions
    if any(root == Path("/") or binary.is_relative_to(root) for root in denied):
        raise ValueError("The native package must run outside the development roots")
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(denied) + "(deny network-outbound)\n"]
    path.mkdir(mode=0o700)
    home, temporary, folder = (path / name for name in ("home", "tmp", "Draft recovery fixture"))
    for directory in (home, temporary, folder):
        directory.mkdir(mode=0o700)
    member = folder / "restart-draft.chatmd"
    member.write_bytes(SAVED.encode("utf-8"))
    draft = "<developer>Keep π and 🎛 plus Qt across Quit.</developer>\n"
    offset = utf16(draft.split("Qt", 1)[0])
    environment = {"HOME": str(home), "TMPDIR": str(temporary),
                   "PATH": "/usr/bin:/bin:/usr/sbin:/sbin", "LC_ALL": "C"}
    compact = dimensions[0] <= 510
    processes = []
    sizes = []

    def backing():
        status = member.stat()
        return (status.st_dev, status.st_ino, status.st_mode, status.st_mtime_ns, member.read_bytes())

    original = backing()
    expected_backing = original

    def editor_status(mac, child, text, status):
        studio.expect_editor(mac, child, text)
        wait(lambda: find(mac, status, "AXStaticText")
             and find(mac, member.name, studio.TAB_ROLE),
             f"the exact open source and its {status.lower()} status", child)
        assert backing() == expected_backing, "Quit or reopening changed the fixture file on disk"

    def selection(mac, selected, start, length):
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            return Selection(mac).expect(node, selected, start, length)

    def review(mac, child, image=None):
        panel_key(mac, KEY_Q, COMMAND)
        wait(lambda: find(mac, "Quit with unsaved drafts?", "AXStaticText")
             and session.focused(mac, "Keep OChat open", "AXButton")
             and session.enabled_button(mac, "Keep drafts and quit")
             and session.enabled_button(mac, session.DISCARD_DRAFTS_AND_QUIT),
             "the complete draft Quit review with safe initial focus", child)
        if image is not None:
            screenshot(mac, path / image, title=TITLE)

    def open_working_copy(mac, child):
        if compact:
            action(mac, child, "Open working copy…")
        else:
            library.press(mac, child, "Open working copy…")
        wait(lambda: find(mac, "Open working copy", "AXStaticText")
             and session.enabled_button(mac, "Choose folder"),
             "the local working-copy review", child)
        session.choose(mac, child, folder, label="Choose folder", accept="Choose folder")

    def restore_changed_backing(mac, child):
        title = "Review retained Studio draft"
        labels = (title, "Retained draft", "On disk", draft.rstrip("\n"), EXTERNAL.rstrip("\n"))

        def comparison():
            wait(lambda: all(find(mac, label, "AXStaticText") for label in labels)
                 and session.focused(mac, "Keep for later", "AXButton")
                 and session.enabled_button(mac, "Restore unsaved draft")
                 and session.enabled_button(mac, "Discard retained draft"),
                 "the retained draft and separately observed disk version", child)
            assert backing() == expected_backing, "The comparison changed the working-copy file"

        comparison()
        screenshot(mac, path / "draft-quit-changed-backing.png", title=TITLE)
        library.press(mac, child, "Keep for later")
        wait(lambda: not find(mac, title, "AXStaticText"), "the deferred retained draft", child)
        editor_status(mac, child, EXTERNAL, "Opened source")
        screenshot(mac, path / "draft-quit-deferred.png", title=TITLE)
        library.press(mac, child, f"Close {member.name}")
        wait(lambda: not find(mac, member.name, studio.TAB_ROLE), "the clean source tab closed", child)
        open_file(mac, child, member.name, narrow=False)
        comparison()
        library.press(mac, child, "Restore unsaved draft")
        wait(lambda: not find(mac, title, "AXStaticText"), "the comparison dismissed after Restore", child)

    retire = "keep-after-undo" if compact else "discard"
    for phase in ("keep", retire, "verify-retired"):
        child = session.launch(binary, path, environment, phase, dimensions, sandbox)
        mac = None
        try:
            assert child.pid not in processes, "Cold draft recovery reused an app process"
            processes.append(child.pid)
            mac = Mac(child.pid, child)
            size = wait(lambda: window_dimensions(mac), "the actual desktop window size", child)
            assert all(abs(actual - expected) <= 2
                       for actual, expected in zip(size, dimensions)), size
            sizes.append(size)
            if phase == "keep":
                enter_fresh_draft_studio(mac, child, size[0])
                open_local(mac, child, folder, compact=compact)
                open_file(mac, child, member.name, narrow=compact)
                editor_status(mac, child, SAVED, "Opened source")
                editor_text(mac, draft)
                editor_status(mac, child, draft, "Unsaved draft")
                studio.focus(mac, child, studio.EDITOR, studio.ROLE)
                with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
                    native = Selection(mac)
                    native.set(node, offset + 2, 0)
                    wait(lambda: native.read(node) == [offset + 2, 0], "the initial source caret", child)
                    panel_key(mac, studio.LEFT, studio.SHIFT)
                    native.expect(node, "t", offset + 1, 1)
                    panel_key(mac, studio.LEFT, studio.SHIFT)
                    native.expect(node, "Qt", offset, 2)

                review(mac, child, "draft-quit-review.png")
                panel_key(mac, KEY_ESCAPE)
                wait(lambda: not find(mac, "Keep OChat open", "AXButton")
                     and session.focused(mac, studio.EDITOR, studio.ROLE),
                     "Escape keeps the app open and restores source focus", child)
                editor_status(mac, child, draft, "Unsaved draft")
                selection(mac, "Qt", offset, 2)
                review(mac, child)
                library.press(mac, child, "Keep drafts and quit")
            else:
                expect_cold_draft_shell(mac, child)
                open_working_copy(mac, child)
                if phase == retire:
                    if not compact:
                        restore_changed_backing(mac, child)
                    editor_status(mac, child, draft, "Unsaved draft")
                    selection(mac, "Qt", offset, 2)
                    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
                    panel_key(mac, studio.RIGHT, studio.SHIFT)
                    selection(mac, "t", offset + 1, 1)
                    panel_key(mac, studio.LEFT, studio.SHIFT)
                    selection(mac, "Qt", offset, 2)
                    screenshot(mac, path / "draft-quit-restored.png", title=TITLE)
                    if compact:
                        panel_key(mac, studio.UNDO, COMMAND)
                        editor_status(mac, child, SAVED, "Opened source")
                        studio.reopen_explorer(mac, child, compact=True)
                        wait(lambda: find(mac, "Hide Explorer", "AXButton"),
                             "the compact Explorer before reselecting the retained source", child)
                        library.press(mac, child, f"Open {member.name}")
                        wait(lambda: not find(mac, "Hide Explorer", "AXButton"),
                             "the retained source reselected from Explorer", child)
                        editor_status(mac, child, SAVED, "Opened source")
                        review(mac, child, "draft-quit-keep-after-undo.png")
                        library.press(mac, child, "Keep drafts and quit")
                    else:
                        review(mac, child, "draft-quit-discard.png")
                        library.press(mac, child, "Keep OChat open")
                        wait(lambda: not find(mac, "Quit with unsaved drafts?", "AXStaticText"),
                             "the canceled Discard review", child)
                        editor_status(mac, child, draft, "Unsaved draft")
                        selection(mac, "Qt", offset, 2)
                        review(mac, child)
                        library.press(mac, child, session.DISCARD_DRAFTS_AND_QUIT)
                else:
                    open_file(mac, child, member.name, narrow=compact)
                    editor_status(mac, child, SAVED if compact else EXTERNAL, "Opened source")
                    assert not find(mac, "Unsaved draft", "AXStaticText")
                    if not compact:
                        assert not find(mac, "Review retained Studio draft", "AXStaticText")
                    screenshot(mac, path / "draft-quit-saved-only.png", title=TITLE)
                    panel_key(mac, KEY_Q, COMMAND)
            assert child.wait(timeout=20) == 0, f"Studio did not exit normally during {phase}"
            assert backing() == expected_backing, f"Studio wrote the working copy during {phase}"
        except Exception:
            if mac is not None and child.poll() is None:
                with suppress(Exception):
                    screenshot(mac, path / f"draft-quit-{phase}-failure.png", title=TITLE)
            raise
        finally:
            session.stop_owned(child)
        if phase == "keep" and not compact:
            external = EXTERNAL.encode("utf-8")
            member.write_bytes(external)
            expected_backing = backing()
            assert expected_backing[:3] == original[:3] and expected_backing[-1] == external != original[-1], (
                "The fixture edit must change the bytes of the same backing file")
    result = {"requested": dimensions, "actual": sizes, "pids": processes,
              "safe_focus_and_escape": True, "kept_dirty_source": True,
              "reverse_selection_utf16": [offset, 2], "discarded_recovery": not compact,
              "undo_reselect_and_keep_retired_recovery": compact,
              "backing_unchanged": True, "local_working_copy_only": True}
    if not compact:
        result.update(changed_backing_compared=True, keep_for_later_preserved_draft=True,
                      restored_against_changed_backing=True, discard_canceled_once=True,
                      changed_backing_preserved=True)
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("package", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--size", action="append")
    parser.add_argument("--draft-quit", action="store_true",
                        help="Exercise local Studio draft Keep and Discard across cold launches")
    parser.add_argument("--gpuio-scripts", type=Path)
    parser.add_argument("--gpuio-prefix", type=Path)
    args = parser.parse_args()
    if args.draft_quit:
        if not args.gpuio_scripts or not args.gpuio_prefix:
            parser.error("--draft-quit requires --gpuio-scripts and --gpuio-prefix")
        check_host()
        scripts = args.gpuio_scripts.resolve(strict=True)
        prefix = args.gpuio_prefix.resolve(strict=True)
        sys.path.insert(0, str(scripts))
        from test_agent_chat import Mac
        Mac.require_accessibility()
    elif args.gpuio_scripts is not None or args.gpuio_prefix is not None:
        parser.error("--gpuio-scripts and --gpuio-prefix require --draft-quit")
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    package = args.package.resolve(strict=True)
    manifest = extract(package, output / "extracted")
    app = output / "extracted" / BINARY
    results = []
    if args.draft_quit:
        denied = sorted({REPO, package, scripts.parent, prefix})
        for size in args.size or ["1280x800", "390x760"]:
            dimensions = tuple(map(int, size.split("x")))
            results.append(drive_draft_quit(app, output / size, dimensions, denied))
    else:
        for size in args.size or ["1440x900", "390x780"]:
            dimensions = tuple(map(int, size.split("x")))
            with session.serving() as (endpoint, arrivals):
                results.append(drive(app, output / size, dimensions, endpoint, arrivals))
    write_json(output / "receipt.json",
               {"package": manifest, "binary_sha256": digest(app), "results": results})


if __name__ == "__main__":
    main()
