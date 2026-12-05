#!/usr/bin/env python3
"""Exercise retained source tabs in the packaged app using an isolated real host."""

import argparse
from contextlib import nullcontext
import json
from pathlib import Path
import subprocess

import library
import runtime_hosts
import session
from qualification import BINARY, REPO, digest, extract, run, write_json
from smoke import COMMAND, KEY_ESCAPE, TITLE, find, wait

NAME = "Review the editor recovery flow"
EDITOR = "Source editor"
ROLE = "AXTextArea"
INPUT = "let total = 21 + 21\nlet main input = Task.pure(total)\n"
LOCAL_FILE_LIMIT = "This item exceeds the working copy's local file limits."
SAVED_EARLIER = "Saved the earlier revision. Newer edits remain unsaved."
LOCAL_DRAFT = INPUT + "(* local draft *)\n"
HELPERS = "let title = \"Studio workspace\"\n"
ROWS = "".join(f"<!-- source line {line:03d} -->\n" for line in range(160))
DEFINITION = "<developer>Review the exact working copy.</developer>\n" + ROWS
SHIFT, LEFT, RIGHT, HOME, BACKSPACE, UNDO = 1 << 17, 123, 124, 115, 51, 6
END, RETURN, SPACE = 119, 36, 49
TAB_ROLE = "AXRadioButton"
NAMED_HOST = "Build host"
NAMED_SESSION = "Review the borrowed working copy"
NAMED_DRAFT = "Keep this draft with the original named approval."
NAMED_SOURCE = 'let source = "Borrowed Studio document"\n'


def fixture(path, *, include_unshared_link=True):
    workspace = path / "Working copy"
    outside = path / "Unshared"
    for folder in (workspace, outside, path / "home", path / "tmp"):
        folder.mkdir(mode=0o700)
    (workspace / "src").mkdir(mode=0o700)
    (workspace / "review.chatmd").write_text(DEFINITION)
    (workspace / "src/review.chatml").write_text(INPUT)
    (workspace / "src/helpers.chatml").write_text(HELPERS)
    (workspace / "broken.chatml").write_bytes(b"\xff")
    (workspace / "binary.chatml").write_bytes(b"let x = 1\x00")
    (workspace / "oversized.chatml").write_bytes(b"x" * (256 * 1024 + 1))
    for index in range(1, 5):
        (workspace / f"extra-{index}.chatml").write_text(f"let extra = {index}\n")
    (outside / "secret.chatml").write_text("This ungranted source stays private.\n")
    if include_unshared_link:
        (workspace / "outside.chatml").symlink_to(outside / "secret.chatml")
    (workspace / "chatml.project.json").write_text(json.dumps({
        "schema_version": 1, "namespace": "review", "source_dirs": ["src"],
        "default_environment": "review", "environments": {"review": {"modules": {}}},
        "entries": {"main": {"source": "src/review.chatml", "target": "one_off_v1"}},
    }))
    root = json.dumps(str(workspace), ensure_ascii=False)
    policy = path / "developer.sexp"
    policy.write_text(f"""
(project_sources ((external_roots ({root}))))
(authoring_project_access
 ((read_grants (((root {root}) (principal_id Embedded_operator)
                (authentication_kind embedded.local))))
  (selections (((root {root}) (project chatml.project.json)
                (request (entry ((name main)))) (target one_off_v1))
               ((root {root}) (project chatml.project.json)
                (request (entry ((name main) (environment review)))) (target one_off_v1))))))
(developer
 ((selections
   (((source (Authoring_project (Host_project (root {root}) (project chatml.project.json)
                 (request (Entry (name main) (environment ()))))))
     (target One_off_v1)
     (principals (((principal_id Embedded_operator) (authentication_kind embedded.local)))))))
  (capacity ((max_runs 128) (max_active_commands 4) (max_active_agent_calls 8)
             (max_agent_sources 6) (max_native_bindings 32) (max_retained_tasks 8)
             (max_watches_per_connection 4) (max_pending_approvals 4)
             (max_repl_instances 8) (max_repl_keys_per_instance 128)
             (max_repl_submissions_per_epoch 64) (max_repl_source_bytes 65536)))
  (model Disabled) (approvals Disabled) (repl Disabled) (portable true)))
(developer_scopes (developer.check))
""")
    return workspace, policy


def expect_editor(mac, child, content):
    wait(lambda: session.field_equals(mac, EDITOR, ROLE, content),
         "the exact retained source document", child)


def focus(mac, child, label, role):
    with session.retained(mac, mac.wait_find(TITLE, label, role)) as node:
        mac.set(node, "AXFocused", mac.true)
    wait(lambda: session.focused(mac, label, role), f"focus on {label}", child)


def choose_boundary(mac, child, label, direction, value):
    from test_gallery_desktop_macos import panel_key

    role = "AXPopUpButton"
    focus(mac, child, label, role)
    panel_key(mac, SPACE)
    panel_key(mac, direction)
    panel_key(mac, RETURN)
    wait(lambda: session.field_equals(mac, label, role, value),
         f"the exact {label} value", child)


def reopen_explorer(mac, child, *, compact):
    if compact and not find(mac, "Hide Explorer", "AXButton"):
        library.press(mac, child, "Toggle Explorer")


def exercise_project_and_bounds(mac, child, workspace, output):
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection

    library.press(mac, child, "Up to parent folder")
    for filename, diagnosis in (
            ("broken.chatml", "valid UTF-8"),
            ("binary.chatml", "contains NUL"),
            ("oversized.chatml", LOCAL_FILE_LIMIT)):
        library.press(mac, child, "Open " + filename)
        wait(lambda: session.transcript_contains(mac, diagnosis),
             f"the source admission result for {filename}", child)
        expect_editor(mac, child, INPUT)
    wait(lambda: find(mac, "Unavailable source outside.chatml", "AXButton"),
         "the outside-root link is unavailable", child)
    assert not session.enabled_button(mac, "Unavailable source outside.chatml")
    assert not find(mac, "Open outside.chatml", "AXButton")
    expect_editor(mac, child, INPUT)

    for index in range(1, 4):
        library.press(mac, child, f"Open extra-{index}.chatml")
        expect_editor(mac, child, f"let extra = {index}\n")
    library.press(mac, child, "Open extra-4.chatml")
    wait(lambda: session.transcript_contains(mac, "Close an unused source tab"),
         "the six-document aggregate limit", child)
    expect_editor(mac, child, "let extra = 3\n")
    focus(mac, child, "extra-3.chatml", TAB_ROLE)
    panel_key(mac, HOME)
    expect_editor(mac, child, DEFINITION)
    library.press(mac, child, "Close review.chatmd")
    wait(lambda: not find(mac, "Close review.chatmd", "AXButton"), "the clean tab to detach", child)
    library.press(mac, child, "Open extra-4.chatml")
    expect_editor(mac, child, "let extra = 4\n")
    focus(mac, child, "extra-4.chatml", TAB_ROLE)
    panel_key(mac, HOME)
    expect_editor(mac, child, INPUT)
    panel_key(mac, RIGHT)
    expect_editor(mac, child, HELPERS)
    library.press(mac, child, "Close src/helpers.chatml")
    library.activate(mac, "src/review.chatml", TAB_ROLE)
    expect_editor(mac, child, INPUT)
    session.set_field(mac, EDITOR, ROLE, LOCAL_DRAFT)

    library.press(mac, child, "Select Project chatml.project.json")
    library.choose(mac, child, "Project entry", "main")
    choose_boundary(mac, child, "Project environment", END, "review")
    library.press(mac, child, "Open Project")
    wait(lambda: find(mac, "Captured sources") and find(mac, "Open captured src/review.chatml", "AXButton"),
         "the authorized read-only context inventory", child)
    library.press(mac, child, "Open captured src/review.chatml")
    expect_editor(mac, child, INPUT)
    wait(lambda: find(mac, "Captured src/review.chatml", TAB_ROLE)
         and find(mac, "src/review.chatml", TAB_ROLE),
         "separate captured and working-copy tabs for the same path", child)
    wait(lambda: session.focused(mac, EDITOR, ROLE)
         and session.transcript_contains(mac, "Read-only capture"),
         "the focused native read-only source", child)
    selection = Selection(mac)
    with session.retained(mac, mac.wait_find(TITLE, EDITOR, ROLE)) as node:
        selection.set(node, 0, 3)
        panel_key(mac, BACKSPACE)
        panel_key(mac, RIGHT)
        selection.expect(node, "", 3, 0)
    expect_editor(mac, child, INPUT)
    assert (workspace / "broken.chatml").read_bytes() == b"\xff"
    assert (workspace / "binary.chatml").read_bytes() == b"let x = 1\x00"
    assert (workspace / "oversized.chatml").stat().st_size == 256 * 1024 + 1
    assert (workspace / "src/review.chatml").read_text() == INPUT
    screenshot(mac, output / "project-and-capture.png", title=TITLE)
    library.press(mac, child, "Close Captured src/review.chatml")
    library.activate(mac, "src/review.chatml", TAB_ROLE)
    expect_editor(mac, child, LOCAL_DRAFT)


def enter_studio(mac, child, name=NAME, *, expect_pinned_fallback=True):
    from test_gallery import element_rect

    if not session.enabled_button(mac, "Close inspector"):
        library.press(mac, child, "Session inspector")
    library.press(mac, child, "Open Agent Studio")
    label = f"Back to {name}"
    wait(lambda: session.enabled_button(mac, label), "the exact Studio origin", child)
    if expect_pinned_fallback:
        wait(lambda: session.transcript_contains(mac, "Pinned source unavailable"),
             "the pinned-source fallback", child)
    assert not find(mac, "Return to session", "AXButton"), "Studio shows a second Return control"
    with session.retained(mac, mac.wait_find(TITLE, "Studio")) as title:
        _, heading_y, _, heading_height = element_rect(mac, title)
    with session.retained(mac, mac.wait_find(TITLE, label, "AXButton")) as link:
        _, link_y, _, link_height = element_rect(mac, link)
    assert link_height >= 24 and link_y >= heading_y + heading_height, (label, link_y, heading_y)


def exercise_named_source(mac, child, output, env, fixture_binary, endpoint):
    from borrowed_conversation import TOKEN_WRITER, write_credential
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection

    credential = output / "named-runtime.token"
    write_credential(credential, TOKEN_WRITER)
    runtime_hosts.activate(mac, child)
    runtime_hosts.pair_form(mac, child, credential, endpoint)
    session.set_field(mac, "Profile name", "AXTextField", NAMED_HOST)
    library.press(mac, child, "Review pairing")
    wait(lambda: session.focused(mac, "Cancel", "AXButton"), "verified Pair review", child)
    library.press(mac, child, "Confirm pairing")
    wait(lambda: session.transcript_contains(mac, f"{NAMED_HOST} paired"),
         "the named runtime approval", child)
    library.in_sidebar(mac, child, "Sessions")
    library.choose(mac, child, "Runtime host", NAMED_HOST)
    library.choose_session(mac, child, NAMED_SESSION, "restart.workspace", "restart.prompt")
    session.set_field(mac, "Message", "AXTextArea", NAMED_DRAFT)
    enter_studio(mac, child, NAMED_SESSION)
    library.choose(mac, child, "Source root", "Root 1")
    library.press(mac, child, "Open review.chatml")
    expect_editor(mac, child, NAMED_SOURCE)
    screenshot(mac, output / "named-working-copy.png", title=TITLE)
    choose_boundary(mac, child, "Studio runtime", HOME, "This Mac")
    wait(lambda: not find(mac, "review.chatml", TAB_ROLE)
         and find(mac, "src/review.chatml", TAB_ROLE),
         "the independent local source tabs after switching runtime", child)
    library.pointer_press(mac, child, f"Back to {NAMED_SESSION}")
    wait(lambda: session.field_equals(mac, "Message", "AXTextArea", NAMED_DRAFT),
         "the same named origin after browsing This Mac", child)
    enter_studio(mac, child, NAMED_SESSION)
    expect_editor(mac, child, NAMED_SOURCE)
    choose_boundary(mac, child, "Studio runtime", HOME, "This Mac")
    expect_editor(mac, child, LOCAL_DRAFT)
    focus(mac, child, EDITOR, ROLE)
    with session.retained(mac, mac.wait_find(TITLE, EDITOR, ROLE)) as node:
        Selection(mac).set(node, LOCAL_DRAFT.index("local "), len("local "))
    panel_key(mac, BACKSPACE)
    edited = LOCAL_DRAFT.replace("local draft", "draft")
    expect_editor(mac, child, edited)
    choose_boundary(mac, child, "Studio runtime", END, NAMED_HOST)
    expect_editor(mac, child, NAMED_SOURCE)
    result = run(fixture_binary, "--repair-approval", env["HOME"], NAMED_HOST,
                 cwd=output, env=env, timeout=10, capture=True)
    assert "approved replacement verified de novo" in result
    wait(lambda: not find(mac, EDITOR, ROLE)
         and not find(mac, "Open review.chatml", "AXButton")
         and not session.transcript_contains(mac, NAMED_SESSION)
         and session.enabled_button(mac, "Return to session"),
         "the old named source to be withheld after approval replacement", child)
    screenshot(mac, output / "named-approval-replaced.png", title=TITLE)
    choose_boundary(mac, child, "Studio runtime", HOME, "This Mac")
    expect_editor(mac, child, edited)
    focus(mac, child, EDITOR, ROLE)
    panel_key(mac, UNDO, COMMAND)
    expect_editor(mac, child, LOCAL_DRAFT)
    library.press(mac, child, "Return to session")
    wait(lambda: session.transcript_contains(mac, "saved approval changed")
         and not find(mac, "Message", "AXTextArea")
         and not find(mac, "Try again", "AXButton"),
         "expired named origin requires explicit reselection", child)
    screenshot(mac, output / "named-origin-reselect.png", title=TITLE)
    library.press(mac, child, "Select in Library")
    wait(lambda: find(mac, "Runtime host", "AXPopUpButton")
         and not find(mac, "Message", "AXTextArea"),
         "reselection navigates to Library without reopening the stale origin", child)


def drive(binary, output, dimensions, endpoint, arrivals, named):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery import element_rect
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Geometry, Selection

    width, height = dimensions
    compact = width <= 510
    path = output / f"{width}x{height}"
    path.mkdir(mode=0o700)
    workspace, policy = fixture(path)
    environment = {"HOME": str(path / "home"), "TMPDIR": str(path / "tmp"),
                   "PATH": "/usr/bin:/bin:/usr/sbin:/sbin", "LC_ALL": "C",
                   "API_URL": endpoint, "OPENAI_API_KEY": "studio-qualification-loopback-only"}
    for operation in ("setup", "configure-environment"):
        run(REPO / "_build/default/bin/main.exe", "provider", operation,
            "-key", f"studio-workspace-{operation}", cwd=path, env=environment, timeout=30)
    with (path / "process.log").open("xb") as log:
        child = subprocess.Popen([
            binary, "--content-width", str(width), "--content-height", str(height),
            "--developer-policy", policy,
        ], cwd=path, env=environment, start_new_session=True, stdout=log, stderr=subprocess.STDOUT)
    mac = None
    try:
        mac = Mac(child.pid, child)
        session.connect_local(mac, child, workspace, workspace / "review.chatmd", expected="New session")
        with session.retained(mac, mac.window(TITLE)) as window:
            measured = element_rect(mac, window)[2:]
        assert all(abs(a - b) <= 2 for a, b in zip(measured, dimensions)), measured
        session.create_saved(mac, child, NAME)
        session.set_field(mac, "Message", "AXTextArea", "Keep this exact Conversation draft.")
        enter_studio(mac, child)

        if compact:
            library.press(mac, child, "Toggle Explorer")
            wait(lambda: session.focused(mac, "Hide Explorer", "AXButton"), "initial Explorer focus", child)
            panel_key(mac, KEY_ESCAPE)
            wait(lambda: session.focused(mac, "Toggle Explorer", "AXButton"), "restored Explorer focus", child)
            library.press(mac, child, "Toggle Explorer")
        wait(lambda: find(mac, "Source root", "AXPopUpButton"), "the real grant-backed root selector", child)
        library.choose(mac, child, "Source root", "Root 1")
        if compact:
            library.press(mac, child, "Open broken.chatml")
            wait(lambda: session.transcript_contains(mac, "valid UTF-8")
                 and find(mac, "Hide Explorer", "AXButton")
                 and not find(mac, EDITOR, ROLE),
                 "the denied file diagnosis inside the still-open Explorer", child)
        library.press(mac, child, "Open review.chatmd")
        expect_editor(mac, child, DEFINITION)
        wait(lambda: session.focused(mac, EDITOR, ROLE), "focus in the exact opened source", child)
        selector = Selection(mac)
        with session.retained(mac, mac.wait_find(TITLE, EDITOR, ROLE)) as node:
            selector.set(node, DEFINITION.index("working"), len("working"))
            selector.expect(node, "working", DEFINITION.index("working"), len("working"))
        panel_key(mac, LEFT)
        panel_key(mac, LEFT, SHIFT)
        with session.retained(mac, mac.wait_find(TITLE, EDITOR, ROLE)) as node:
            selector.expect(node, " ", DEFINITION.index("working") - 1, 1)
        panel_key(mac, BACKSPACE)
        edited = DEFINITION.replace("exact working", "exactworking", 1)
        expect_editor(mac, child, edited)

        def visible_source_position():
            with session.retained(mac, mac.wait_find(TITLE, EDITOR, ROLE)) as node:
                x, y, w, h = element_rect(mac, node)
                return Geometry(mac, node).at_point(x + min(55, w / 3), y + min(55, h / 3))["location"]

        before_scroll = visible_source_position()
        with session.retained(mac, mac.wait_find(TITLE, EDITOR, ROLE)) as node:
            x, y, w, h = element_rect(mac, node)
        session.scroll_owned(mac, (x + w / 2, y + min(80, h / 2)), -270)
        scrolled_position = wait(
            lambda: (position if (position := visible_source_position()) > before_scroll + 180 else None),
            "the source viewport's real scroll position", child)
        print(f"SOURCE_SCROLL before={before_scroll} after={scrolled_position}", flush=True)

        reopen_explorer(mac, child, compact=compact)
        library.press(mac, child, "Browse folder src")
        library.press(mac, child, "Open src/review.chatml")
        expect_editor(mac, child, INPUT)
        reopen_explorer(mac, child, compact=compact)
        library.press(mac, child, "Open src/helpers.chatml")
        expect_editor(mac, child, HELPERS)
        library.activate(mac, "review.chatmd", TAB_ROLE)
        expect_editor(mac, child, edited)
        assert abs(visible_source_position() - scrolled_position) < 20, "Switching tabs lost the source viewport"
        focus(mac, child, EDITOR, ROLE)
        panel_key(mac, UNDO, COMMAND)
        expect_editor(mac, child, DEFINITION)
        with session.retained(mac, mac.wait_find(TITLE, EDITOR, ROLE)) as node:
            selector.expect(node, " ", DEFINITION.index("working") - 1, 1)
        panel_key(mac, RIGHT, SHIFT)
        with session.retained(mac, mac.wait_find(TITLE, EDITOR, ROLE)) as node:
            selector.expect(node, "", DEFINITION.index("working"), 0)
        screenshot(mac, path / "retained-chatmd.png", title=TITLE)
        library.activate(mac, "src/review.chatml", TAB_ROLE)
        expect_editor(mac, child, INPUT)
        screenshot(mac, path / "retained-chatml.png", title=TITLE)

        if compact:
            reopen_explorer(mac, child, compact=True)
            screenshot(mac, path / "explorer.png", title=TITLE)
            panel_key(mac, KEY_ESCAPE)
            wait(lambda: not find(mac, "Hide Explorer", "AXButton")
                 and session.focused(mac, "Toggle Explorer", "AXButton"),
                 "Explorer dismissed and focus returned to the tab strip", child)
            focus(mac, child, f"Back to {NAME}", "AXButton")
            panel_key(mac, SPACE)
            wait(lambda: session.enabled_button(mac, "Close inspector"),
                 "the originating Conversation with its retained Details section", child)
            library.press(mac, child, "Close inspector")
        else:
            library.pointer_press(mac, child, f"Back to {NAME}")
        wait(lambda: session.field_equals(mac, "Message", "AXTextArea", "Keep this exact Conversation draft."),
             "the originating Conversation draft", child)
        library.in_sidebar(mac, child, "Agent Studio")
        expect_editor(mac, child, INPUT)
        assert not find(mac, "Return to session", "AXButton")
        assert not find(mac, f"Back to {NAME}", "AXButton")
        assert not session.transcript_contains(mac, "Pinned source unavailable")
        screenshot(mac, path / "direct-chatml.png", title=TITLE)
        if not compact:
            exercise_project_and_bounds(mac, child, workspace, path)
        if named:
            fixture_binary, daemon_endpoint = named
            exercise_named_source(mac, child, path, environment, fixture_binary, daemon_endpoint)
        assert (workspace / "review.chatmd").read_text() == DEFINITION
        panel_key(mac, 12, COMMAND)
        wait(lambda: session.enabled_button(mac, "Keep OChat open"), "safe application Quit", child)
        library.press(mac, child, session.DISCARD_DRAFTS_AND_QUIT)
        assert child.wait(timeout=20) == 0
        assert arrivals.empty(), "Opening a working copy unexpectedly called a provider"
        return {"requested": dimensions, "actual": measured, "sources": 3,
                "exact_origin_and_direct_entry": True,
                "single_origin_below_title": True, "native_undo": True,
                "retained_scroll_and_directed_selection": True,
                "original_source_unchanged": True, "explorer_focus": compact, "provider_calls": 0,
                "authorized_project_and_bounds": not compact,
                "borrowed_source_and_replaced_approval": bool(named)}
    except Exception:
        if mac and child.poll() is None:
            screenshot(mac, path / "failure.png", title=TITLE)
        raise
    finally:
        session.stop_owned(child)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("package", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--size", action="append", dest="sizes")
    parser.add_argument("--runtime-fixture", type=Path,
                        default=REPO / "_build/default/desktop/hosts/test/runtime_hosts_test.exe")
    args = parser.parse_args()
    package, output = args.package.resolve(), args.output.resolve()
    output.mkdir(mode=0o700)
    manifest = extract(package, output / "extracted")
    app = output / "extracted" / BINARY
    results = []
    for size in args.sizes or ["1440x900", "390x780"]:
        dimensions = tuple(map(int, size.split("x")))
        if dimensions[0] > 510:
            fixture_binary = args.runtime_fixture.resolve(strict=True)
            daemon = runtime_hosts.daemon(fixture_binary, output / f"daemon-{size}", mode="--serve-studio")
        else:
            daemon = nullcontext(None)
        with daemon as host, session.serving() as (endpoint, arrivals):
            named = (fixture_binary, host[0]) if host else None
            results.append(drive(app, output, dimensions, endpoint, arrivals, named))
    write_json(output / "receipt.json",
               {"package": manifest, "binary_sha256": digest(app), "results": results})


if __name__ == "__main__":
    main()
