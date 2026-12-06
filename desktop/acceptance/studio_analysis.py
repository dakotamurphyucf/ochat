#!/usr/bin/env python3
"""Exercise real latest Studio analysis from a verified native app package."""

import argparse
from contextlib import nullcontext
import json
from pathlib import Path
import subprocess
from time import monotonic

import library
import session
import session_commands as launcher
import studio_files
import studio_workspace as studio
from qualification import BINARY, REPO, digest, extract, run, write_json
from smoke import COMMAND, KEY_ESCAPE, TITLE, find, verify_focus, wait

ENTRY = "src/review.chatml"
ORIGINAL = ("(* é 😀 *)\r\nlet result = Review_policy.normalize\r\n"
            "let main input = Task.pure(`String(result))\r\n")
TYPO = ORIGINAL.replace("normalize", "normaliz")
NEWER = ORIGINAL.replace("normalize", "unknown_name")
UNFINISHED = ORIGINAL + "let unfinished ="
CHECKED_EMPTY = "No matching diagnostics in this draft"
HELPERS = "src/helpers.chatml"
IMPORTED = 'let normalize = "ready"\n'
INVALID_IMPORT = IMPORTED + 'let invalid = missing_imported_name\n'
ALTERNATE_ENVIRONMENT = "review-strict"
DOCUMENT = "projected.chatmd"
EXACT_DOCUMENT = ('<user>é 😀 before the declaration</user>\r\n'
                  '<script id="review-source" language="chatml" kind="tool" '
                  'project="chatml.project.json">\r\n'
                  'let main input = Task.pure(missing)\r\n</script>\r\n')
APPROXIMATE_DOCUMENT = EXACT_DOCUMENT.replace("missing", "misRAW|sing|RAW")


def dense_document(count):
    body = "let dense = " + "+".join("1" for _ in range(count))
    return '<script language="chatml" kind="tool">\n' + body + "\n</script>"


# Each authored ChatMD span carries its full view owner. The embedded host's
# 1 MiB reply cap is reached before the advertised logical scanner span cap.
DENSE_AUTHORED = dense_document(750)
DENSE_ABOVE_HOST_REPLY = dense_document(1900)
# The short Project member has a smaller span owner, allowing roughly 3,500
# colored ranges through the same host cap in one unwrapped source line.
DENSE_PROJECT_TERMS = 1750
DENSE_PROJECT = ("let dense = " + "+".join("1" for _ in range(DENSE_PROJECT_TERMS))
                 + "\nlet unfinished =")


def fixture(path, *, include_unshared_link=True):
    working, policy = studio.fixture(path, include_unshared_link=include_unshared_link)
    project_file = working / "chatml.project.json"
    project = json.loads(project_file.read_text())
    project["environments"] = {
        name: {"modules": {"Review_policy": "self.Helpers"}}
        for name in ("review", ALTERNATE_ENVIRONMENT)
    }
    project_file.write_text(json.dumps(project))
    (working / ENTRY).write_bytes(ORIGINAL.encode("utf-8"))
    (working / HELPERS).write_text(IMPORTED)
    (working / DOCUMENT).write_bytes(EXACT_DOCUMENT.encode("utf-8"))
    root = json.dumps(str(working), ensure_ascii=False)
    original_policy = policy.read_text()
    entry_permission = f"""(selections (((root {root}) (project chatml.project.json)
                (request (entry ((name main)))) (target one_off_v1))"""
    additional_selections = f"""((root {root}) (project chatml.project.json)
                (request (library ())) (target one_off_v1))
               ((root {root}) (project chatml.project.json)
                (request (entry ((name main) (environment {ALTERNATE_ENVIRONMENT}))))
                (target one_off_v1))"""
    assert original_policy.count(entry_permission) == 1
    original_policy = original_policy.replace(entry_permission,
                                              entry_permission + "\n" + additional_selections)
    document_grant = f"""
    ((source (Document_project
       (origin (Host_document (root {root}) (member {DOCUMENT})))
       (script_id review-source)
       (authored_project ((project chatml.project.json) (environment ())))))
     (target One_off_v1)
     (principals (((principal_id Embedded_operator) (authentication_kind embedded.local)))))
    """
    existing_tail = "(authentication_kind embedded.local)))))))"
    assert original_policy.count(existing_tail) == 1
    policy.write_text(original_policy.replace(existing_tail,
                                              existing_tail[:-2] + document_grant + "))"))
    return working, policy


def colored_pixels(mac, file, text, word, rgb, *, extra_height=0, capture=True):
    from test_canvas import screenshot
    from test_gallery import element_rect
    from test_macos_text_selection import Geometry, utf16
    from window_pixels import read_png

    offset = utf16(text[:text.index(word)])
    with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
        rect = Geometry(mac, editor).bounds(offset, utf16(word))
    with session.retained(mac, mac.window(TITLE)) as window:
        x, y, width, height = element_rect(mac, window)
    if capture:
        screenshot(mac, file, title=TITLE)
    pixels = read_png(mac, file)
    sx, sy = pixels.width / width, pixels.height / height
    left = max(0, int((rect["x"] - x) * sx))
    top = max(0, int((rect["y"] - y) * sy))
    right = min(pixels.width, int((rect["x"] + rect["width"] - x) * sx))
    bottom = min(pixels.height,
                 int((rect["y"] + rect["height"] + extra_height - y) * sy))
    assert left < right and top < bottom, (rect, width, height)
    return sum(max(abs(c - target) for c, target in zip(pixels.rgb(px, py), rgb)) <= 28
               for py in range(top, bottom) for px in range(left, right))


def verify_launcher_escape(mac, child, output, workspace, draft, selected_text):
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection, utf16

    selection = Selection(mac)
    start = utf16(draft[:draft.index(selected_text)])
    length = utf16(selected_text)

    def selected():
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
            return selection.expect(editor, selected_text, start, length)

    before = selected()
    assert session.focused(mac, studio.EDITOR, studio.ROLE)
    launcher.open_launcher(mac, child)
    session.set_field(mac, launcher.LAUNCHER, "AXComboBox", studio.NAME)
    caption = f"{workspace.name} · This Mac"
    result_label = f"Open session {studio.NAME} · {caption}"
    wait(lambda: session.field_equals(mac, launcher.LAUNCHER, "AXComboBox", studio.NAME)
         and find(mac, result_label, "AXStaticText"),
         "the launcher result for the exact Studio session, workspace and host", child)
    screenshot(mac, output / "launcher-from-studio.png", title=TITLE)
    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not find(mac, launcher.LAUNCHER, "AXComboBox")
         and session.focused(mac, studio.EDITOR, studio.ROLE)
         and session.field_equals(mac, studio.EDITOR, studio.ROLE, draft),
         "Escape to the original Studio draft and editor focus", child)
    restored = selected()
    assert restored == before
    screenshot(mac, output / "launcher-studio-restored.png", title=TITLE)
    evidence = {"session": studio.NAME, "workspaceHost": caption, "draftRetained": True,
                "focusRestored": True, "selection": restored, "resultLabel": result_label}
    write_json(output / "launcher-studio-escape.json", evidence)
    return evidence


def exercise(mac, child, path, width, working):
    from test_canvas import screenshot
    from test_gallery import GalleryMouse, element_rect
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection

    def utf16_offset(text, word):
        return len(text[:text.index(word)].encode("utf-16-le")) // 2

    def selection(text, word):
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
            return Selection(mac).expect(editor, word, utf16_offset(text, word), len(word))

    def show_dense_start(text):
        studio.expect_editor(mac, child, text)
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
            caret = Selection(mac)
            start = utf16_offset(text, "let dense")
            caret.set(editor, start, 0)
            wait(lambda: caret.read(editor) == [start, 0], "the start of the dense line", child)

    def reveal_node(name="Reveal Error"):
        return mac.wait_find(TITLE, name, "AXButton", contains=True)

    def click(node):
        with session.retained(mac, node):
            x, y, width, height = element_rect(mac, node)
            center = x + width / 2, y + height / 2
            mouse = GalleryMouse(mac)
            mac.set(mac.app, "AXFrontmost", mac.true)
            wait(lambda: mouse.owner_at(center)["actual_pid"] == child.pid,
                 "the visible Problems control", child)
            mouse.check_owner(center)
            mouse.send(5, center)
            mouse.send(1, center)
            mouse.send(2, center)

    def evidence(text):
        return session.transcript_contains(mac, text)

    def accessible_button(text):
        with session.retained(mac, mac.find(TITLE, text, "AXButton", contains=True)) as node:
            return bool(node)

    narrow = width <= 510
    studio.enter_studio(mac, child)
    studio.reopen_explorer(mac, child, compact=narrow)
    library.choose(mac, child, "Source root", "Root 1")
    if narrow:
        studio_files.close_pane(mac, child, "Explorer", "Toggle Explorer")
    studio_files.open_local(mac, child, working)
    studio.reopen_explorer(mac, child, compact=narrow)
    library.press(mac, child, "Select Project chatml.project.json")
    if narrow:
        studio_files.close_pane(mac, child, "Explorer", "Toggle Explorer")
    studio.reopen_explorer(mac, child, compact=narrow)
    library.press(mac, child, "Browse folder src")
    library.press(mac, child, "Open src/review.chatml")
    studio.expect_editor(mac, child, ORIGINAL)
    library.press(mac, child, "Open developer panel")
    wait(lambda: evidence(CHECKED_EMPTY), "the clean real Project", child)
    started = monotonic()
    studio_files.editor_text(mac, TYPO)
    wait(lambda: accessible_button("Reveal Error"), "the unsaved typing diagnostic", child)
    diagnostic_seconds = monotonic() - started
    wait(lambda: session.transcript_contains(mac, "normaliz")
         and session.transcript_contains(mac, "src/review.chatml · 2:"),
         "the real checker message and CRLF editor location", child)
    with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
        editor_x, editor_y, editor_width, editor_height = element_rect(mac, editor)
    with session.retained(mac, reveal_node()) as diagnostic:
        row_x, row_y, row_width, _ = element_rect(mac, diagnostic)
    assert row_y >= editor_y + editor_height - 2, (row_y, editor_y, editor_height)
    # The native text accessibility frame may exclude its own line gutter.
    assert row_x >= editor_x - 50, (row_x, editor_x)
    assert row_x + row_width <= editor_x + editor_width + 2, (row_x, row_width, editor_width)
    screenshot(mac, path / "diagnostic.png", title=TITLE)

    click(reveal_node())
    pointer = selection(TYPO, "normaliz")
    diagnostic_paint = wait(
        lambda: colored_pixels(mac, path / "diagnostic-selected.png",
                               TYPO, "normaliz", (255, 149, 156), extra_height=4),
        "native diagnostic underline at the revealed range", child)
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    panel_key(mac, studio.HOME)
    with session.retained(mac, reveal_node()) as diagnostic:
        mac.set(diagnostic, "AXFocused", mac.true)
        wait(lambda: verify_focus(mac, diagnostic), "keyboard focus on the diagnostic", child)
        panel_key(mac, studio.RETURN)
    keyboard = selection(TYPO, "normaliz")
    wait(lambda: session.focused(mac, studio.EDITOR, studio.ROLE),
         "navigation returned focus to the editor", child)

    launcher_escape = verify_launcher_escape(mac, child, path, working, TYPO, "normaliz")
    assert launcher_escape["selection"] == keyboard

    started = monotonic()
    click(mac.wait_find(TITLE, "Quick fix ·", "AXButton", contains=True))
    studio.expect_editor(mac, child, ORIGINAL)
    repaired = selection(ORIGINAL, "normalize")
    wait(lambda: evidence(CHECKED_EMPTY),
         "the exact compiler repair to clear the result", child)
    fix_seconds = monotonic() - started
    clear_pixels = colored_pixels(mac, path / "repair-cleared.png", ORIGINAL,
                                 "normalize", (255, 149, 156), extra_height=4)
    assert clear_pixels == 0, clear_pixels
    certified_paint = wait(
        lambda: colored_pixels(mac, path / "certified-module.png",
                               ORIGINAL, "Review_policy", (139, 220, 204)),
        "certified module foreground at the authored identifier", child)
    assert (working / ENTRY).read_bytes() == ORIGINAL.encode("utf-8")
    wait(lambda: session.focused(mac, studio.EDITOR, studio.ROLE),
         "the repaired editor to retain focus", child)
    panel_key(mac, studio.UNDO, COMMAND)
    studio.expect_editor(mac, child, TYPO)
    undone = selection(TYPO, "normaliz")
    wait(lambda: accessible_button("Reveal Error ·") and evidence("normaliz"),
         "one Undo restored the offending draft and diagnostic", child)
    with session.retained(mac, mac.wait_find(TITLE, "Quick fix ·", "AXButton",
                                             contains=True)) as fix_button:
        assert element_rect(mac, fix_button)[3] >= 44
        mac.set(fix_button, "AXFocused", mac.true)
        wait(lambda: verify_focus(mac, fix_button), "keyboard focus on Quick fix", child)
        screenshot(mac, path / "quick-fix-focused.png", title=TITLE)
        panel_key(mac, studio.RETURN)
    studio.expect_editor(mac, child, ORIGINAL)
    repaired_with_keyboard = selection(ORIGINAL, "normalize")
    wait(lambda: session.focused(mac, studio.EDITOR, studio.ROLE),
         "the keyboard repair returned focus to the editor", child)
    panel_key(mac, studio.UNDO, COMMAND)
    studio.expect_editor(mac, child, TYPO)
    assert selection(TYPO, "normaliz") == undone

    if narrow:
        library.press(mac, child, "Toggle agent definition")
    studio.choose_boundary(mac, child, "Project environment", studio.END, ALTERNATE_ENVIRONMENT)
    if narrow:
        studio_files.close_pane(mac, child, "Agent definition", "Toggle agent definition")
    wait(lambda: evidence(ALTERNATE_ENVIRONMENT) and evidence("normaliz")
         and accessible_button("Reveal Error ·"),
         "the reauthorized explicit environment", child)
    studio_files.editor_text(mac, NEWER)
    studio_files.editor_text(mac, ORIGINAL)
    wait(lambda: evidence(CHECKED_EMPTY) and not evidence("unknown_name")
         and not evidence("src/review.chatml · 2:"),
         "only the latest corrected editor revision is reported", child)
    screenshot(mac, path / "cleared.png", title=TITLE)

    studio_files.editor_text(mac, UNFINISHED)
    wait(lambda: evidence("Provisional prefix") and not evidence(CHECKED_EMPTY),
         "a real checked prefix remains distinct from a clean draft", child)
    screenshot(mac, path / "provisional.png", title=TITLE)
    studio_files.editor_text(mac, ORIGINAL)
    wait(lambda: evidence(CHECKED_EMPTY), "the complete draft after the prefix", child)

    studio_files.open_file(mac, child, HELPERS, narrow=narrow)
    studio.expect_editor(mac, child, IMPORTED)
    studio_files.editor_text(mac, INVALID_IMPORT)
    library.activate(mac, ENTRY, studio.TAB_ROLE)
    wait(lambda: evidence("missing_imported_name") and evidence(f"{HELPERS} · 2:"),
         "the imported error in another open source", child)
    click(reveal_node("missing_imported_name"))
    studio.expect_editor(mac, child, INVALID_IMPORT)
    imported = selection(INVALID_IMPORT, "missing_imported_name")
    studio_files.editor_text(mac, IMPORTED)
    wait(lambda: evidence(CHECKED_EMPTY), "the imported draft to settle", child)
    library.press(mac, child, f"Close {HELPERS}")

    studio.reopen_explorer(mac, child, compact=narrow)
    library.press(mac, child, "Up to parent folder")
    library.press(mac, child, f"Open {DOCUMENT}")
    studio.expect_editor(mac, child, EXACT_DOCUMENT)
    wait(lambda: evidence(f"{DOCUMENT} · 3:") and evidence("missing"),
         "the exact authored ChatMD projection", child)
    click(reveal_node("missing"))
    projected = selection(EXACT_DOCUMENT, "missing")
    screenshot(mac, path / "projected.png", title=TITLE)

    studio_files.editor_text(mac, APPROXIMATE_DOCUMENT)
    wait(lambda: evidence("Approximate declaration")
         and not accessible_button("Reveal Error"),
         "the discontinuous script diagnostic has no exact reveal", child)
    screenshot(mac, path / "approximate.png", title=TITLE)

    studio_files.editor_text(mac, DENSE_AUTHORED)
    show_dense_start(DENSE_AUTHORED)
    wait(lambda: evidence("Lexical scan only"), "the eligible authored lexical result", child)
    paint_authored = wait(
        lambda: colored_pixels(mac, path / "dense-authored.png", DENSE_AUTHORED, "1", (239, 187, 141)),
        "native lexical foreground in the dense ChatMD line", child)
    studio_files.editor_text(mac, EXACT_DOCUMENT)
    wait(lambda: accessible_button("Reveal Error") and evidence(f"{DOCUMENT} · 3:"),
         "the projected diagnostic to replace lexical evidence", child)
    click(reveal_node("missing"))
    selection(EXACT_DOCUMENT, "missing")
    started = monotonic()
    studio_files.editor_text(mac, DENSE_ABOVE_HOST_REPLY)
    show_dense_start(DENSE_ABOVE_HOST_REPLY)
    wait(lambda: evidence("Analysis limit reached")
         and evidence("No current host diagnostics or full-file highlighting")
         and not accessible_button("Reveal Error") and not accessible_button("Quick fix ·"),
         "the explicit host-limit status and withdrawal of Problems actions", child)
    dense_seconds = monotonic() - started
    local_pixels = wait(
        lambda: colored_pixels(mac, path / "dense-host-limit.png", DENSE_ABOVE_HOST_REPLY,
                               "1", (239, 187, 141)),
        "the locally colored prefix after the host rejects the oversized reply", child)
    assert colored_pixels(mac, path / "dense-host-limit.png", DENSE_ABOVE_HOST_REPLY,
                          "1", (255, 149, 156), extra_height=4) == 0
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
        Selection(mac).set(editor, utf16_offset(DENSE_ABOVE_HOST_REPLY, "1"), 1)
    panel_key(mac, studio.BACKSPACE)
    studio.expect_editor(mac, child, DENSE_ABOVE_HOST_REPLY.replace("1", "", 1))
    panel_key(mac, studio.UNDO, COMMAND)
    studio.expect_editor(mac, child, DENSE_ABOVE_HOST_REPLY)
    assert (working / DOCUMENT).read_bytes() == EXACT_DOCUMENT.encode("utf-8")
    assert (working / HELPERS).read_text() == IMPORTED
    studio_files.editor_text(mac, EXACT_DOCUMENT)
    studio.expect_editor(mac, child, EXACT_DOCUMENT)
    library.press(mac, child, f"Close {DOCUMENT}")
    wait(lambda: not find(mac, f"Close {DOCUMENT}", "AXButton"),
         "retirement of the projected editor before editing the Project", child)
    studio.expect_editor(mac, child, ORIGINAL)
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    assert (working / ENTRY).read_bytes() == ORIGINAL.encode("utf-8")
    studio_files.editor_text(mac, DENSE_PROJECT)
    show_dense_start(DENSE_PROJECT)
    paint_project = wait(
        lambda: colored_pixels(mac, path / "dense-project.png", DENSE_PROJECT, "1", (239, 187, 141)),
        "native foreground in the dense Project line near the layer cap", child)
    studio_files.editor_text(mac, TYPO)
    library.press(mac, child, "Close src/review.chatml")
    wait(lambda: session.enabled_button(mac, "Keep draft and close"), "the pending tab close", child)
    library.press(mac, child, "Keep draft and close")
    wait(lambda: not find(mac, "Open developer panel", "AXButton")
         and not find(mac, "Hide developer panel", "AXButton"),
         "closed source withdraws its analysis", child)
    return {"pointer": pointer, "keyboard": keyboard, "repaired": repaired, "single_undo": undone,
            "launcher_escape_selection": launcher_escape["selection"],
            "repaired_with_keyboard": repaired_with_keyboard,
            "project_environment": ALTERNATE_ENVIRONMENT, "imported": imported,
            "projected": projected, "provisional_prefix": True,
            "approximate_navigation": False,
            "dense_authored_bytes": len(DENSE_ABOVE_HOST_REPLY.encode("utf-8")),
            "dense_project_arithmetic_tokens": 2 * DENSE_PROJECT_TERMS - 1,
            "native_matching_pixels": {"diagnostic": diagnostic_paint, "cleared": clear_pixels,
                                       "certified_module": certified_paint,
                                       "dense_authored": paint_authored,
                                       "dense_project": paint_project, "dense_local_prefix": local_pixels},
            "seconds": {"type_to_problem": diagnostic_seconds, "fix_to_clear": fix_seconds,
                        "dense_line_to_fallback": dense_seconds}}


def drive(binary, output, dimensions, endpoint, arrivals, *, cli,
          prepare_fixture=fixture, exercise_studio=exercise, finish=None,
          capture_evidence=True, cleanup=nullcontext):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery import element_rect

    output.mkdir(mode=0o700)
    working, policy = prepare_fixture(output)
    environment = {"HOME": str(output / "home"), "TMPDIR": str(output / "tmp"),
                   "PATH": "/usr/bin:/bin:/usr/sbin:/sbin", "LC_ALL": "C",
                   "API_URL": endpoint, "OPENAI_API_KEY": "studio-analysis-loopback-only"}
    cli_output = {} if capture_evidence else {"stdout": subprocess.DEVNULL, "stderr": subprocess.DEVNULL}
    for operation in ("setup", "configure-environment"):
        run(cli, "provider", operation,
            "-key", f"studio-analysis-{operation}", cwd=output, env=environment, timeout=30, **cli_output)
    process_output = ((output / "process.log").open("xb") if capture_evidence
                      else nullcontext(subprocess.DEVNULL))
    with process_output as log:
        child = subprocess.Popen([
            binary, "--content-width", str(dimensions[0]), "--content-height", str(dimensions[1]),
            "--developer-policy", policy,
        ], cwd=output, env=environment, start_new_session=True, stdout=log, stderr=subprocess.STDOUT)
    mac = None
    try:
        mac = Mac(child.pid, child)
        session.connect_local(mac, child, working, working / "review.chatmd", expected="New session")
        with session.retained(mac, mac.window(TITLE)) as window:
            measured = element_rect(mac, window)[2:]
        assert all(abs(a - b) <= 2 for a, b in zip(measured, dimensions)), measured
        session.create_saved(mac, child, studio.NAME)
        interactions = exercise_studio(mac, child, output, dimensions[0], working)
        if finish is None:
            studio_files.quit_fixture(mac, child)
        else:
            finish(mac, child, output)
        assert child.wait(timeout=20) == 0
        assert arrivals.empty()
        return {"requested": dimensions, "actual": measured, "provider_calls": 0,
                "native_interactions": interactions}
    except Exception:
        if capture_evidence and mac and child.poll() is None:
            screenshot(mac, output / "failure.png", title=TITLE)
        raise
    finally:
        with cleanup():
            session.stop_owned(child)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("package", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path,
                        help="Use this already-built local OChat CLI to initialize the fixture")
    parser.add_argument("--size", action="append")
    args = parser.parse_args()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    manifest = extract(args.package.resolve(), output / "extracted")
    app = output / "extracted" / BINARY
    cli = args.embedded_cli or REPO / "_build/default/bin/main.exe"
    results = []
    for size in args.size or ["1440x900", "390x760"]:
        dimensions = tuple(map(int, size.split("x")))
        with session.serving() as (endpoint, arrivals):
            result = drive(app, output / size, dimensions, endpoint, arrivals, cli=cli)
            results.append({**result, "project": "review", "replaced_draft": True,
                            "closed_tab_withdrew_analysis": True, "source_unchanged": True})
    write_json(output / "receipt.json",
               {"package": manifest, "binary_sha256": digest(app), "results": results})


if __name__ == "__main__":
    main()
