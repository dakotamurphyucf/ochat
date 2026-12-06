#!/usr/bin/env python3
"""Qualify Sessions organization, catalog selection and exact search in the installed app."""

import argparse
import ctypes
import json
from pathlib import Path
import subprocess
import sys
import time

import session

FIRST = "Review the editor changes"
SECOND = "Verify another workspace"
RENAMED_SECOND = "Review the writing checklist"
TAG = "library-review"
FIRST_DRAFT = "This unsent draft belongs to the original workspace."
SECOND_DRAFT = "This unsent draft belongs to another workspace."
SECOND_HISTORY = "This is a different local definition."
SEARCH = "library canonical phrase"
COLLECTION = "Editor work"
RENAMED_COLLECTION = "Editor review"


def activate(mac, label, role="AXButton"):
    with session.retained(mac, mac.wait_find(session.TITLE, label, role)) as node:
        mac.perform(node, "AXPress")


def pointer_press(mac, child, label):
    from test_gallery import GalleryMouse, element_rect

    session.wait(lambda: session.enabled_button(mac, label), label, child)
    with session.retained(mac, mac.wait_find(session.TITLE, label, "AXButton")) as node:
        x, y, width, height = element_rect(mac, node)
    assert width >= 24 and height >= 24, (label, x, y, width, height)
    button_point = (x + width / 2, y + height * .68)
    mouse = GalleryMouse(mac)
    mac.set(mac.app, "AXFrontmost", mac.true)
    session.wait(lambda: mouse.owner_at(button_point)["actual_pid"] == child.pid,
                 f"visible pointer target {label}", child)
    mouse.check_owner(button_point)
    mouse.send(5, button_point)
    mouse.send(1, button_point)
    mouse.send(2, button_point)


def choose(mac, child, label, value, *, excluded=()):
    def expanded(expected):
        node = mac.find(session.TITLE, label, "AXPopUpButton")
        if not node:
            return False
        with session.retained(mac, node):
            attribute = mac.attr(node, "AXExpanded")
            if not attribute:
                return False
            with session.retained(mac, attribute):
                get = mac.cf.CFBooleanGetValue
                get.restype, get.argtypes = ctypes.c_bool, [ctypes.c_void_p]
                return bool(get(attribute)) is expected

    activate(mac, label, "AXPopUpButton")
    session.wait(lambda: expanded(True), f"open {label} choices", child)
    def press_option():
        # The conversation behind a sheet can expose the same prompt name.
        with session.retained(mac, mac.find(session.TITLE, label, "AXList")) as menu:
            if not menu:
                return False
            children = mac.children(menu)
            try:
                for option in children:
                    name = mac.text(option, "AXTitle")
                    if name in excluded:
                        raise RuntimeError(f"Unsupported {label} option is visible: {name}")
                for option in children:
                    if mac.text(option, "AXTitle") == value:
                        mac.perform(option, "AXPress")
                        return True
                return False
            finally:
                for option in children:
                    mac.release(option)

    session.wait(press_option, f"choose {value} in {label}", child)
    session.wait(lambda: expanded(False), f"close {label} choices", child)


def press(mac, child, label):
    session.wait(lambda: session.enabled_button(mac, label), label, child)
    mac.press(session.TITLE, label)


def enter_library(mac, child):
    in_sidebar(mac, child, "Sessions")
    session.wait(
        lambda: (session.find(mac, "Session library") or session.find(mac, "Collection sessions"))
        and session.find(mac, "Search this runtime", "AXTextField"),
        "the current authorized catalog scope", child,
    )


def in_sidebar(mac, child, label):
    if not session.enabled_button(mac, label):
        press(mac, child, "Toggle sidebar")
    press(mac, child, label)


def open_shortcut(mac, child, label, width, capture=None):
    if width <= 660:
        press(mac, child, "Toggle sidebar")
    session.wait(lambda: session.enabled_button(mac, label), f"verified {label}", child)
    if capture:
        capture()
    press(mac, child, label)
    if width <= 660:
        session.wait(lambda: not session.find(mac, "Close", "AXButton"),
                     "the compact navigation drawer dismisses", child)


def add_group(mac, child, kind, name):
    in_sidebar(mac, child, f"New {kind}")
    session.set_field(mac, "Name", "AXTextField", name)
    press(mac, child, f"Create {kind}")
    session.wait(lambda: not session.find(mac, "Name", "AXTextField"), f"create {kind}", child)


def choose_session(mac, child, name, workspace=None, definition=None, *, capture=None):
    press(mac, child, "New session")
    session.set_field(mac, "Session name", "AXTextField", name)
    if workspace:
        choose(mac, child, "Workspace", workspace)
    if definition:
        choose(mac, child, "Agent definition", definition)
    if capture:
        capture()
    press(mac, child, "Create session")
    session.wait(lambda: session.transcript_contains(mac, name)
                 and session.find(mac, "Message", "AXTextArea"),
                 f"mounted conversation {name}", child)


def reveal_control(mac, child, label):
    from test_gallery import element_rect

    with session.retained(mac, mac.wait_find(session.TITLE, label, "AXButton")) as node:
        mac.perform(node, "AXScrollToVisible")
    session.wait(lambda: session.enabled_button(mac, label), label, child)
    modal = None
    for title in ("Manage session", "Archived session"):
        modal = mac.find(session.TITLE, title, "AXWindow")
        if modal:
            break
    if not modal:
        return
    with session.retained(mac, modal):
        x, y, width, height = element_rect(mac, modal)
    scroll_point = (x + width * .8, y + height * .65)
    visible_top, visible_bottom = y + 112, y + height - 18
    for _ in range(12):
        with session.retained(mac, mac.wait_find(session.TITLE, label, "AXButton")) as node:
            _, top, _, button_height = element_rect(mac, node)
        if top >= visible_top and top + button_height <= visible_bottom:
            return
        session.scroll_owned(mac, scroll_point, -170 if top >= visible_top else 170)
        time.sleep(.08)
    raise RuntimeError(f"{label} did not scroll into the Manage viewport")


def close_settings(mac, child, name):
    pointer_press(mac, child, "Close session settings")
    session.wait(lambda: not session.find(mac, "Manage session", "AXHeading")
                 and session.focused(mac, f"Manage {name}", "AXButton"),
                 "closing settings restores its invoking session row", child)


def membership(mac, child, name, project, collection, *, capture=None):
    press(mac, child, f"Manage {name}")
    session.wait(lambda: session.enabled_button(mac, "Save details")
                 or session.enabled_button(mac, "Attach to edit"),
                 "latest admitted editor state", child)
    if session.enabled_button(mac, "Attach to edit"):
        pointer_press(mac, child, "Attach to edit")
    session.wait(lambda: session.focused(mac, "Session name", "AXTextField"),
                 "the existing writer focuses the editable name", child)
    choose(mac, child, "Project", project)
    activate(mac, collection, "AXCheckBox")
    if capture:
        capture()
    reveal_control(mac, child, "Save details")
    pointer_press(mac, child, "Save details")
    session.wait(lambda: session.transcript_contains(mac, "Details saved."),
                 "authorized membership readback", child)
    close_settings(mac, child, name)


def attachment_events(run_dir):
    private_store = run_dir / "home" / ".ochat" / "agent-store" / "sessions"
    counts = [0, 0]
    for journal in private_store.glob("*/journal/*.log"):
        contents = journal.read_bytes()
        for index, event in enumerate((b'"attachment_added"', b'"attachment_removed"')):
            counts[index] += contents.count(event)
    return tuple(counts)


def qualify_managed_runtime(mac, child, run_dir, arrivals):
    from test_canvas import screenshot

    turn = session.send_message(mac, child, arrivals, "Hold this managed session open.")
    try:
        turn.perform(lambda stream: stream.message("Managed turn still running.", finalize=False))
        session.wait(lambda: session.transcript_contains(mac, "Managed turn still running."),
                     "controlled active turn", child)
        enter_library(mac, child)
        initial = attachment_events(run_dir)
        assert initial[0] > 0
        press(mac, child, f"Manage {FIRST}")
        session.wait(lambda: session.transcript_contains(mac, "Turn running"),
                     "authoritative background turn in Manage", child)
        assert not session.enabled_button(mac, "Stop session")
        assert not session.enabled_button(mac, "Start session")
        assert attachment_events(run_dir) == initial
        screenshot(mac, run_dir / "manage-active.png", title=session.TITLE)
        turn.perform(lambda stream: stream.append_text(" Turn finished.", finalize=True))
        turn.perform(lambda stream: stream.complete())
        turn.perform(None)
        session.wait(lambda: turn.finished.is_set() and session.enabled_button(mac, "Stop session"),
                     "the same sheet observes the background turn finishing", child)
        assert turn.error is None
        reveal_control(mac, child, "Stop session")
        pointer_press(mac, child, "Stop session")
        session.wait(lambda: session.enabled_button(mac, "Start session"),
                     "the authoritative stopped state offers Start", child)
        screenshot(mac, run_dir / "manage-stopped.png", title=session.TITLE)
        reveal_control(mac, child, "Start session")
        pointer_press(mac, child, "Start session")
        session.wait(lambda: session.enabled_button(mac, "Stop session"),
                     "explicit Start succeeds on the retained writer", child)
        reveal_control(mac, child, "Detach")
        pointer_press(mac, child, "Detach")
        session.wait(lambda: session.focused(mac, "Attach to edit", "AXButton"),
                     "explicit Detach focuses Attach after matching readback", child)
        detached = (initial[0], initial[1] + 1)
        assert attachment_events(run_dir) == detached
        screenshot(mac, run_dir / "manage-detached.png", title=session.TITLE)
        close_settings(mac, child, FIRST)
        press(mac, child, f"Manage {FIRST}")
        session.wait(lambda: session.focused(mac, "Attach to edit", "AXButton"),
                     "reopening actually detached settings leaves Attach focused", child)
        assert attachment_events(run_dir) == detached
        pointer_press(mac, child, "Attach to edit")
        session.wait(lambda: session.focused(mac, "Session name", "AXTextField"),
                     "explicit reattach focuses the name on the newly admitted writer", child)
        attached = (detached[0] + 1, detached[1])
        assert attachment_events(run_dir) == attached
        screenshot(mac, run_dir / "manage-attached.png", title=session.TITLE)
        reveal_control(mac, child, "Stop session")
        pointer_press(mac, child, "Stop session")
        session.wait(lambda: session.enabled_button(mac, "Start session"),
                     "the newly admitted guarded writer can Stop", child)
        reveal_control(mac, child, "Start session")
        pointer_press(mac, child, "Start session")
        session.wait(lambda: session.enabled_button(mac, "Stop session"),
                     "the same guarded writer can Start", child)
        assert attachment_events(run_dir) == attached
        close_settings(mac, child, FIRST)
    finally:
        if not turn.finished.is_set():
            turn.perform(None)


def qualify_organizer(mac, child, run_dir, first, *others):
    from test_canvas import screenshot

    pointer_press(mac, child, "Manage collection")
    session.wait(lambda: session.find(mac, "Organize sessions"), "Organizer opened", child)
    pointer_press(mac, child, "Close Organizer")
    session.wait(lambda: not session.find(mac, "Organize sessions")
                 and session.focused(mac, "Manage collection", "AXButton"),
                 "header Close restores focus to the collection action", child)
    screenshot(mac, run_dir / "collection.png", title=session.TITLE)
    press(mac, child, "Manage collection")
    session.wait(lambda: session.find(mac, "Organize sessions")
                 and all(session.transcript_contains(mac, name) for name in (first, *others)),
                 "the organizer independently read back the selected collection members", child)
    screenshot(mac, run_dir / "organization.png", title=session.TITLE)
    pointer_press(mac, child, "View in library")
    session.wait(lambda: not session.find(mac, "Organize sessions")
                 and session.find(mac, "Collection sessions")
                 and session.enabled_button(mac, first),
                 "visible Organizer primary action keeps the selected collection", child)
    press(mac, child, "Manage collection")
    pointer_press(mac, child, "Cancel")
    session.wait(lambda: not session.find(mac, "Organize sessions")
                 and session.focused(mac, "Manage collection", "AXButton"),
                 "visible Organizer Cancel restores focus to the collection action", child)


def qualify_route_history(mac, child, run_dir, search_shortcut):
    from test_canvas import screenshot

    search = "Search this runtime"
    other_query = "route history unmatched query"

    def current_filter(label):
        with session.retained(mac, mac.find(session.TITLE, label, "AXButton")) as control:
            return bool(control and mac.text(control, "AXHelp") == "Current filter")

    def restored_collection():
        return (session.find(mac, "Collection sessions")
                and session.field_equals(mac, search, "AXTextField", SEARCH)
                and session.focused(mac, search, "AXTextField")
                and current_filter("All"))

    def restored_workspace():
        return (session.find(mac, "Writing-workspace · This Mac")
                and session.field_equals(mac, search, "AXTextField", other_query)
                and current_filter("Archived")
                and session.find(mac, "No matches on this page."))

    def original_conversation():
        return (session.transcript_contains(mac, SEARCH)
                and session.field_equals(mac, "Message", "AXTextArea", ""))

    pointer_press(mac, child, "Go forward")
    session.wait(original_conversation, "Forward returns to the original conversation", child)
    enter_library(mac, child)
    in_sidebar(mac, child, "Writing-workspace")
    session.wait(lambda: session.find(mac, "Writing-workspace · This Mac")
                 and session.enabled_button(mac, SECOND)
                 and not session.enabled_button(mac, FIRST),
                 "the second Library entry is bound to the writing workspace", child)
    press(mac, child, "Archived")
    session.set_field(mac, search, "AXTextField", other_query)
    search_shortcut()
    session.wait(restored_workspace, "the separate workspace query is committed", child)

    def round_trip(direction, destination, description):
        pointer_press(mac, child, direction)
        session.wait(destination, description, child)

    # The workspace was chosen from a distinct Library entry reached from the
    # conversation. Traverse those actual intermediate entries in both directions.
    round_trip("Go back", restored_collection, "the Library entry before changing workspace")
    round_trip("Go back", original_conversation, "the intervening original conversation")
    round_trip("Go back", restored_collection, "Back restores the first Library search")
    screenshot(mac, run_dir / "library-history-back.png", title=session.TITLE)
    round_trip("Go forward", original_conversation, "Forward restores the intervening conversation")
    round_trip("Go forward", restored_collection, "Forward restores the original collection scope")
    round_trip("Go forward", restored_workspace, "Forward restores the second Library search")
    screenshot(mac, run_dir / "library-history-forward.png", title=session.TITLE)
    round_trip("Go back", restored_collection, "return to the collection for the remaining journey")


def qualify_lifecycle(mac, child, run_dir):
    from test_canvas import screenshot

    enter_library(mac, child)
    choose_session(mac, child, SECOND, "Writing-workspace", "Writing-agent")
    enter_library(mac, child)
    add_group(mac, child, "project", "Editor project")
    add_group(mac, child, "project", "Writing project")
    add_group(mac, child, "collection", COLLECTION)
    enter_library(mac, child)
    membership(mac, child, FIRST, "Editor project", COLLECTION,
               capture=lambda: screenshot(mac, run_dir / "membership.png", title=session.TITLE))
    membership(mac, child, SECOND, "Writing project", COLLECTION)
    in_sidebar(mac, child, COLLECTION)
    qualify_organizer(mac, child, run_dir, FIRST, SECOND)
    press(mac, child, f"Manage {FIRST}")
    if not session.enabled_button(mac, "Start session"):
        reveal_control(mac, child, "Stop session")
        press(mac, child, "Stop session")
    session.wait(lambda: session.enabled_button(mac, "Start session"),
                 "the loaded archive's real retained owner is stopped", child)
    close_settings(mac, child, FIRST)
    qualify_archive(mac, child, run_dir, FIRST)


def export_sandbox(sandbox, run_dir):
    # The system picker may remember a directory from another run.
    home = json.dumps(str(run_dir / "home"))
    exports = '(regex #"/(session[.]chatmd|[.]ochat-part-[^/]+)$")'
    return [*sandbox[:-1], sandbox[-1] +
            f'(deny file-write* (require-all {exports} (require-not (subpath {home}))))\n']


def save_transcript(mac, child, run_dir):
    destination = run_dir / "home" / "session.chatmd"
    assert not destination.exists()
    press(mac, child, "Export text")
    mac.release(mac.wait_find(session.TITLE, "session.chatmd", "AXTextField"))
    mac.press(session.TITLE, "Export")
    session.wait(lambda: session.transcript_contains(mac, "Transcript exported."),
                 "export published under the original authority", child)
    assert destination.is_file() and not list(destination.parent.glob(".ochat-part-*"))
    return destination.read_text(encoding="utf-8")


def export_transcript(mac, child, run_dir):
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    destination = run_dir / "home" / "session.chatmd"
    assert not destination.exists()
    press(mac, child, f"Manage {FIRST}")
    button = mac.wait_find(session.TITLE, "Export text", "AXButton")
    try:
        mac.perform(button, "AXScrollToVisible")
    finally:
        mac.release(button)
    screenshot(mac, run_dir / "manage-transcript.png", title=session.TITLE)
    press(mac, child, "Export text")
    mac.release(mac.wait_find(session.TITLE, "Export", "AXButton"))
    panel_key(mac, session.KEY_ESCAPE)
    session.wait(lambda: session.enabled_button(mac, "Export text"),
                 "cancelled Save returns to the same management form", child)
    assert not destination.exists() and not list(destination.parent.glob(".ochat-part-*"))
    text = save_transcript(mac, child, run_dir)
    for message in ("Hold the original session turn.", "Original partial response.", SEARCH):
        assert text.count(message) == 1, message
    assert FIRST_DRAFT not in text and SECOND_DRAFT not in text
    close_settings(mac, child, FIRST)


def qualify_archive(mac, child, run_dir, name):
    from test_canvas import screenshot

    def manage(action):
        press(mac, child, f"Manage {name}")
        reveal_control(mac, child, action)
        press(mac, child, action)

    def confirm(title):
        session.wait(
            lambda: session.find(mac, title, "AXStaticText")
            and not session.find(mac, "Manage session", "AXHeading")
            and session.enabled_button(mac, "Cancel"),
            f"{title} confirmation has replaced Manage session",
            child,
        )

    def archive_restore(path, *, exercise_cancel=False):
        manage("Archive session")
        confirm("Archive session")
        if exercise_cancel:
            session.wait(lambda: session.focused(mac, "Cancel", "AXButton"),
                         "Cancel is the safe initial archive action", child)
            screenshot(mac, run_dir / "archive-confirmation.png", title=session.TITLE)
            pointer_press(mac, child, "Cancel")
            session.wait(lambda: session.find(mac, "Manage session", "AXHeading"),
                         "cancelling Archive returns to these exact session settings", child)
            reveal_control(mac, child, "Archive session")
            press(mac, child, "Archive session")
            confirm("Archive session")
        pointer_press(mac, child, "Archive session")
        session.wait(lambda: not session.find(mac, f"Manage {name}"),
                     f"{path} archive removes the stopped session from All", child)
        press(mac, child, "Archived")
        session.wait(lambda: session.enabled_button(mac, f"Manage {name}"),
                     f"{path} archived session retains its identity", child)
        assert not session.enabled_button(mac, name)
        manage("Restore session")
        confirm("Restore session")
        pointer_press(mac, child, "Restore session")
        session.wait(lambda: not session.find(mac, f"Manage {name}"),
                     f"{path} restored identity leaves Archived", child)
        press(mac, child, "All")
        session.wait(lambda: session.enabled_button(mac, f"Manage {name}")
                     and session.transcript_contains(mac, "Resume required"),
                     "restored identity returns with the explicit resume gate", child)
        assert not session.enabled_button(mac, name)

    archive_restore("Loaded", exercise_cancel=True)
    archive_restore("Retained")
    press(mac, child, f"Review resume eligibility for {name}")
    press(mac, child, "Resume eligibility")
    confirm("Resume eligibility")
    pointer_press(mac, child, "Allow resume")
    session.wait(lambda: session.enabled_button(mac, name)
                 and not session.transcript_contains(mac, "Resume required"),
                 "intentional resume restores selection eligibility", child)
    screenshot(mac, run_dir / "resume-eligible.png", title=session.TITLE)


def drive(app, out, dimensions, endpoint, arrivals, sandbox, *, lifecycle_only, export_only,
          history_edit_only, cli=None):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery import element_rect
    from test_gallery_desktop_macos import panel_key

    run_dir, env, workspace, definition, other_workspace, other_definition = session.setup_run(
        out, endpoint, dimensions, "library", cli=cli
    )
    catalog = run_dir / "local-catalog.sexp"
    catalog.write_text(f'''
(workspaces (((id "Writing-workspace")
              (source (physical "{other_workspace.name}"))
              (access shared_write))))
(prompts (((id "Writing-agent")
           (path "{other_workspace.name}/{other_definition.name}")
           (allowed_workspaces ("Writing-workspace"))
           (permission_profile embedded.interactive))))
''', encoding="utf-8")
    if export_only:
        sandbox = export_sandbox(sandbox, run_dir)
    with (run_dir / "process.log").open("xb") as log:
        child = subprocess.Popen(
            [*sandbox, app, "--content-width", str(dimensions[0]), "--content-height",
             str(dimensions[1]), "--local-catalog", catalog],
            cwd=run_dir, env=env, start_new_session=True, stdout=log, stderr=subprocess.STDOUT,
        )
    active = None
    mac = None
    try:
        mac = Mac(child.pid, child)
        session.connect_local(mac, child, workspace, definition, expected="New session")
        with session.retained(mac, mac.window(session.TITLE)) as window:
            measured = element_rect(mac, window)[2:]
        assert all(abs(a - b) <= 1 for a, b in zip(measured, dimensions)), measured
        choose_session(mac, child, FIRST)
        if history_edit_only:
            from history_edit import qualify
            result = qualify(mac, child, arrivals, run_dir)
            session.dock_quit(Mac, app, child)
            assert child.wait(timeout=20) == 0
            return {"size": list(dimensions), "measuredWindow": measured, **result}
        if export_only:
            active = session.send_message(mac, child, arrivals, "Hold the original session turn.")
            def saved_reply(stream):
                stream.message("Original partial response. " + SEARCH, finalize=True)
                stream.complete()

            active.perform(saved_reply)
            active.perform(None)
            session.wait(lambda: active.finished.is_set() and session.transcript_contains(mac, SEARCH),
                         "the controlled saved conversation", child)
            assert active.error is None
            session.set_field(mac, "Message", "AXTextArea", FIRST_DRAFT)
            enter_library(mac, child)
            export_transcript(mac, child, run_dir)
            press(mac, child, FIRST)
            session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", FIRST_DRAFT),
                         "cancel and export preserve the unsent draft", child)
            session.set_field(mac, "Message", "AXTextArea", "")
            session.dock_quit(Mac, app, child)
            assert child.wait(timeout=20) == 0
            return {"size": list(dimensions), "measuredWindow": measured, "nativeTranscriptExport": True}
        if lifecycle_only:
            qualify_managed_runtime(mac, child, run_dir, arrivals)
            qualify_lifecycle(mac, child, run_dir)
            assert arrivals.empty()
            session.dock_quit(Mac, app, child)
            assert child.wait(timeout=20) == 0
            return {"size": list(dimensions), "measuredWindow": measured,
                    "loadedArchiveRestoreResume": True,
                    "retainedArchiveRestore": True,
                    "sheetPointerActionsAndFocus": True, "providerCalls": 1,
                    "passiveManageAndExplicitRetainedLease": True}
        active = session.send_message(mac, child, arrivals, "Hold the original session turn.")
        active.perform(lambda stream: stream.message("Original partial response.", finalize=False))
        session.wait(lambda: session.transcript_contains(mac, "Original partial response."),
                     "first provider is streaming", child)

        session.set_field(mac, "Message", "AXTextArea", FIRST_DRAFT)
        session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", FIRST_DRAFT),
                     "original conversation draft while its turn is active", child)
        enter_library(mac, child)
        choose_session(
            mac, child, SECOND, "Writing-workspace", "Writing-agent",
            capture=lambda: screenshot(mac, run_dir / "second-chooser.png", title=session.TITLE),
        )
        if not session.enabled_button(mac, "Close inspector"):
            press(mac, child, "Session inspector")
        session.wait(lambda: session.transcript_contains(mac, "Writing-workspace")
                     and session.transcript_contains(mac, "Writing-agent"),
                     "the newly admitted second workspace and definition", child)
        screenshot(mac, run_dir / "second-identity.png", title=session.TITLE)
        press(mac, child, "Close inspector")
        session.set_field(mac, "Message", "AXTextArea", SECOND_DRAFT)
        session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", SECOND_DRAFT),
                     "second conversation draft", child)
        assert not session.transcript_contains(mac, "Original partial response.")
        assert not session.enabled_button(mac, "Cancel operation")
        screenshot(mac, run_dir / "second-conversation.png", title=session.TITLE)

        enter_library(mac, child)
        add_group(mac, child, "project", "Editor project")
        add_group(mac, child, "project", "Writing project")
        add_group(mac, child, "collection", COLLECTION)
        enter_library(mac, child)
        membership(mac, child, FIRST, "Editor project", COLLECTION,
                   capture=lambda: screenshot(mac, run_dir / "membership.png",
                                              title=session.TITLE))
        membership(mac, child, SECOND, "Writing project", COLLECTION)
        open_shortcut(mac, child, f"Recent session: {FIRST}", dimensions[0])
        session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", FIRST_DRAFT),
                     "recent session restores the first draft", child)
        def check_recents():
            press(mac, child, "Recent sessions")
            session.wait(lambda: not session.enabled_button(mac, f"Recent session: {SECOND}"),
                         "collapsed recent sessions retire their actions", child)
            press(mac, child, "Recent sessions")
            session.wait(lambda: session.enabled_button(mac, f"Recent session: {SECOND}"),
                         "expanded recent sessions restore their actions", child)
            screenshot(mac, run_dir / "recent-sessions.png", title=session.TITLE)

        open_shortcut(mac, child, f"Recent session: {SECOND}", dimensions[0], capture=check_recents)
        session.wait(lambda: session.transcript_contains(mac, SECOND_HISTORY)
                     and session.field_equals(mac, "Message", "AXTextArea", SECOND_DRAFT),
                     "switching from Conversation restores the second draft", child)
        screenshot(mac, run_dir / "recent-second-conversation.png", title=session.TITLE)
        open_shortcut(mac, child, f"Collection: {COLLECTION}", dimensions[0])
        session.wait(lambda: session.find(mac, "Collection sessions")
                     and session.enabled_button(mac, FIRST)
                     and session.enabled_button(mac, SECOND),
                     "both project sessions in one independent collection", child)
        qualify_organizer(mac, child, run_dir, FIRST, SECOND)
        press(mac, child, "Manage collection")
        press(mac, child, "Rename")
        session.set_field(mac, "Name", "AXTextField", RENAMED_COLLECTION)
        press(mac, child, "Save name")
        session.wait(lambda: not session.find(mac, "Name", "AXTextField"),
                     "collection rename readback", child)
        in_sidebar(mac, child, RENAMED_COLLECTION)
        session.dock_quit(Mac, app, child)
        session.wait(lambda: session.focused(mac, "Keep OChat open", "AXButton")
                     and session.transcript_contains(mac, "Quit with local work and unsaved drafts?"),
                     "safe Quit while a different session owns the running turn", child)
        screenshot(mac, run_dir / "background-quit.png", title=session.TITLE)
        press(mac, child, "Keep OChat open")
        session.wait(lambda: not session.find(mac, "Keep OChat open"),
                     "keep the owned host and held turn active", child)

        active.perform(lambda stream:
                       (stream.append_text(" " + SEARCH, finalize=True), stream.complete()))
        active.perform(None)
        session.wait(lambda: active.finished.is_set(), "held original finished", child)
        assert active.error is None
        panel_key(mac, session.KEY_ESCAPE)
        session.set_field(mac, "Search this runtime", "AXTextField", SEARCH)
        panel_key(mac, session.RETURN)
        session.wait(lambda: session.transcript_contains(mac, SEARCH)
                     and session.find(mac, "Conversation matches"),
                     "authorized canonical search hit", child)
        with session.retained(mac, mac.wait_find(session.TITLE, "Preview match:", "AXButton", contains=True)) as result:
            mac.perform(result, "AXPress")
        screenshot(mac, run_dir / "search-preview.png", title=session.TITLE)
        press(mac, child, "Open in conversation")
        session.wait(lambda: session.transcript_contains(mac, FIRST)
                     and session.transcript_contains(mac, SEARCH)
                     and session.enabled_button(mac, "Jump to latest"),
                     "the anchored canonical history page in its original conversation", child)
        screenshot(mac, run_dir / "exact-search-anchor.png", title=session.TITLE)
        session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", FIRST_DRAFT),
                     "the original draft is restored with its own completed result", child)
        session.set_field(mac, "Message", "AXTextArea", "")
        session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", ""),
                     "intentional clear of the original validation draft", child)
        press(mac, child, "Go back")
        session.wait(lambda: session.field_equals(mac, "Search this runtime", "AXTextField", SEARCH)
                     and session.find(mac, "Collection sessions", "AXHeading")
                     and session.find(mac, RENAMED_COLLECTION, "AXHeading")
                     and session.enabled_button(mac, f"Preview match: Original partial response. {SEARCH}"),
                     "Back restores the collection and its authorized query result", child)
        try:
            session.wait(lambda: session.focused(mac, "Search this runtime", "AXTextField"),
                         "Back restores native search focus", child)
        except RuntimeError:
            with session.retained(mac, mac.attr(mac.app, "AXFocusedUIElement")) as focused:
                if focused:
                    print("Back focus owner:", mac.text(focused, "AXRole"), mac.text(focused, "AXTitle"))
            screenshot(mac, run_dir / "restored-search-focus-failure.png", title=session.TITLE)
            raise
        screenshot(mac, run_dir / "restored-search.png", title=session.TITLE)
        qualify_route_history(mac, child, run_dir, lambda: panel_key(mac, session.RETURN))
        session.set_field(mac, "Search this runtime", "AXTextField", "")
        panel_key(mac, session.RETURN)
        press(mac, child, SECOND)
        session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", SECOND_DRAFT),
                     "original second draft survives remount", child)
        session.set_field(mac, "Message", "AXTextArea", "")
        session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", ""),
                     "intentional clear of the validation draft", child)
        enter_library(mac, child)
        press(mac, child, f"Manage {SECOND}")
        session.wait(lambda: session.focused(mac, "Session name", "AXTextField"),
                     "existing editable settings", child)
        session.set_field(mac, "Session name", "AXTextField", RENAMED_SECOND)
        session.set_field(mac, "Tags", "AXTextField", TAG)
        reveal_control(mac, child, "Save details")
        press(mac, child, "Save details")
        session.wait(lambda: session.transcript_contains(mac, "Details saved."),
                     "accepted session details", child)
        close_settings(mac, child, RENAMED_SECOND)
        press(mac, child, f"Manage {RENAMED_SECOND}")
        session.wait(lambda: session.field_equals(mac, "Tags", "AXTextField", TAG),
                     "read back the revised tag", child)

        def wait_managed_lifecycle(state, action, unavailable):
            def observed():
                with session.retained(mac, mac.find(session.TITLE, "Manage session", "AXWindow")) as sheet:
                    if not sheet:
                        return False
                    nodes = mac.children(sheet)
                    try:
                        facts, actions = set(), set()
                        for node in nodes:
                            role = mac.text(node, "AXRole")
                            label = mac.text(node, "AXTitle")
                            if role == "AXStaticText":
                                facts.add(label)
                            elif role == "AXButton" and label in (action, unavailable) and session.enabled(mac, node):
                                actions.add(label)
                        return {RENAMED_SECOND, "Attached", state, "Idle"} <= facts and actions == {action}
                    finally:
                        for node in nodes:
                            mac.release(node)

            session.wait(observed, f"the renamed attached session is {state.lower()} with {action}", child)

        # This session was created for draft isolation and has never run a turn.
        wait_managed_lifecycle("Stopped", "Start session", "Stop session")
        reveal_control(mac, child, "Start session")
        pointer_press(mac, child, "Start session")
        wait_managed_lifecycle("Running", "Stop session", "Start session")
        reveal_control(mac, child, "Stop session")
        pointer_press(mac, child, "Stop session")
        wait_managed_lifecycle("Stopped", "Start session", "Stop session")
        screenshot(mac, run_dir / "renamed-session-stopped.png", title=session.TITLE)
        close_settings(mac, child, RENAMED_SECOND)
        qualify_archive(mac, child, run_dir, RENAMED_SECOND)
        assert arrivals.empty()
        session.dock_quit(Mac, app, child)
        assert child.wait(timeout=20) == 0
        return {"size": list(dimensions), "measuredWindow": measured, "crossWorkspaceCollection": True,
                "recentSessionDisclosure": True, "restoredQueryAndDraft": True, "exactCanonicalHit": True,
                "distinctLibraryHistoryEntries": True, "providerCalls": 1,
                "revisionedNameAndTag": True, "backgroundQuitGuard": True, "managedStartAndStop": True,
                "loadedArchiveRestoreResume": True, "retainedArchiveRestore": True,
                "sheetPointerActionsAndFocus": True}
    except Exception:
        if mac is not None and child.poll() is None:
            mac.dump(session.TITLE)
        raise
    finally:
        session.stop_owned(child)
        if active:
            if not active.finished.is_set():
                active.perform(None)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path,
                        help="Use this already-built local OChat CLI to initialize the fixture")
    parser.add_argument("--size", action="append", required=True)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--history-edit-only", action="store_true")
    mode.add_argument("--lifecycle-only", action="store_true")
    mode.add_argument("--export-only", action="store_true",
                      help="Exercise the native Save dialog and the saved transcript")
    mode.add_argument("--all-hosts", action="store_true",
                      help="Exercise two verified named hosts and global attention")
    parser.add_argument("--runtime-fixture", type=session.embedded_cli_path)
    args = parser.parse_args()
    if args.all_hosts and (args.runtime_fixture is None or args.embedded_cli is None):
        parser.error("--all-hosts requires --runtime-fixture and --embedded-cli")
    if not args.all_hosts and args.runtime_fixture is not None:
        parser.error("--runtime-fixture requires --all-hosts")
    if args.all_hosts:
        from qualification import digest
        from library_all_hosts import drive as drive_all_hosts
        fixture_digests = {path: digest(path) for path in (args.runtime_fixture, args.embedded_cli)}
    session.check_host()
    scripts = args.gpuio_scripts.resolve(strict=True)
    prefix = args.gpuio_prefix.resolve(strict=True)
    sys.path.insert(0, str(scripts))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    output = args.output.resolve()
    output.mkdir()
    extracted = output / "extracted"
    extracted.mkdir()
    pkg = args.package.resolve(strict=True)
    package = session.extract(pkg, extracted)
    app = extracted / session.BINARY
    denied = sorted({session.REPO, pkg, scripts.parent, prefix})
    assert all(root != Path("/") and not app.is_relative_to(root) for root in denied)
    sandbox = ["/usr/bin/sandbox-exec", "-p", session.deny_profile(denied)]
    outcomes = []
    for size in args.size:
        dimensions = tuple(map(int, size.split("x")))
        with session.serving() as (endpoint, arrivals):
            if args.all_hosts:
                outcomes.append(drive_all_hosts(app, output, dimensions, endpoint, arrivals, sandbox,
                                                fixture=args.runtime_fixture, cli=args.embedded_cli))
            else:
                outcomes.append(drive(app, output, dimensions, endpoint, arrivals, sandbox,
                                      lifecycle_only=args.lifecycle_only, export_only=args.export_only,
                                      history_edit_only=args.history_edit_only, cli=args.embedded_cli))
    receipt = {
        "revision": package["revision"], "artifactSha256": package["artifactSha256"],
        "journeys": outcomes,
    }
    if args.all_hosts:
        if any(digest(path) != value for path, value in fixture_digests.items()):
            raise RuntimeError("A supplied fixture changed during All hosts qualification")
        receipt.update(workflow="all-hosts", runtimeFixtureSha256=fixture_digests[args.runtime_fixture],
                       embeddedCliSha256=fixture_digests[args.embedded_cli])
    session.write_json(output / "library.json", receipt)


if __name__ == "__main__":
    main()
