#!/usr/bin/env python3
"""Exercise checked Studio assistance from the packaged retained source editor."""

import argparse
from pathlib import Path
from time import sleep

import library
import session
import studio_analysis as analysis
import studio_files as files
import studio_workspace as studio
from qualification import BINARY, REPO, digest, extract, write_json
from smoke import COMMAND, KEY_ESCAPE, TITLE, wait

CONTROL, TAB, F12, DOWN = 1 << 18, 48, 111, 125
ENTRY = ("(* é 😀 *)\r\n"
         'let marker = "review"\r\n'
         "let first = Review_policy.normalize(`String(marker))\r\n"
         "let second = Review_policy.normalize(`String(first))\r\n"
         "let main input = Task.pure(`String(second))\r\n")
PREFIX = ENTRY.replace("Review_policy.normalize", "Review_policy.", 1)
HELPERS = ("let fallback : json -> string = fun input -> Json.stringify(input)\n"
           "let normalize : json -> string = fun input -> Json.stringify(input)\n")
DEPENDENCY = analysis.EXACT_DOCUMENT.replace(
    "let main input = Task.pure(missing)",
    'let decode thing = thing\r\nlet main input = Task.pure(`String(decode("ready")))')
APPROXIMATE = DEPENDENCY.replace('decode("ready")', 'deRAW|code|RAW("ready")')


def fixture(output):
    workspace, policy = analysis.fixture(output)
    for member, contents in (
            (analysis.ENTRY, ENTRY), (analysis.HELPERS, HELPERS),
            (analysis.DOCUMENT, DEPENDENCY)):
        (workspace / member).write_bytes(contents.encode("utf-8"))
    return workspace, policy


def exercise(mac, child, output, width, workspace):
    from mac_input_source import Sources, foreground_keys, japanese_source
    from test_canvas import screenshot
    from test_gallery import GalleryMouse, element_rect
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Geometry, Selection, utf16

    compact = width <= 510
    selection = Selection(mac)
    mouse = GalleryMouse(mac)

    def belongs(label, role=None, *, contains=False):
        with session.retained(mac, mac.find(TITLE, label, role, contains=contains)) as node:
            return bool(node)

    def geometry(label, role=None, *, contains=False):
        with session.retained(mac, mac.wait_find(TITLE, label, role, contains=contains)) as node:
            return element_rect(mac, node)

    def click(point):
        mouse.check_owner(point)
        mouse.send(5, point)
        mouse.send(1, point)
        mouse.send(2, point)

    def caret(index, length=0):
        studio.focus(mac, child, studio.EDITOR, studio.ROLE)
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            selection.set(node, index, length)
            wait(lambda: selection.read(node) == [index, length], "native source selection", child)

    def selected(text, index, length):
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            selection.expect(node, text, index, length)

    def point_at(index):
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            bounds = Geometry(mac, node).bounds(index, 1)
        return bounds["x"] + bounds["width"] / 2, bounds["y"] + bounds["height"] / 2

    def menu(label):
        with session.retained(mac, mac.wait_find(TITLE, "Assistance")) as node:
            mac.perform(node, "AXPress")
        with session.retained(mac, mac.wait_find(TITLE, label)) as node:
            mac.perform(node, "AXPress")

    def expect_editor(text):
        studio.expect_editor(mac, child, text)

    def expect_editor_focus():
        wait(lambda: session.focused(mac, studio.EDITOR, studio.ROLE), "native editor focus", child)

    studio.enter_studio(mac, child)
    studio.reopen_explorer(mac, child, compact=compact)
    library.choose(mac, child, "Source root", "Root 1")
    if compact:
        files.close_pane(mac, child, "Explorer", "Toggle Explorer")
    files.open_local(mac, child, workspace)
    studio.reopen_explorer(mac, child, compact=compact)
    library.press(mac, child, "Select Project chatml.project.json")
    if compact and belongs("Hide Explorer", "AXButton"):
        files.close_pane(mac, child, "Explorer", "Toggle Explorer")
    studio.reopen_explorer(mac, child, compact=compact)
    library.press(mac, child, "Browse folder src")
    library.press(mac, child, f"Open {analysis.ENTRY}")
    expect_editor(ENTRY)
    library.press(mac, child, "Open developer panel")
    wait(lambda: belongs(analysis.CHECKED_EMPTY), "clean selected Project", child)

    start = utf16(ENTRY[:ENTRY.index("normalize")])
    caret(start, len("normalize"))
    panel_key(mac, studio.BACKSPACE)
    expect_editor(PREFIX)
    panel_key(mac, studio.SPACE, CONTROL)
    wait(lambda: belongs("Completions") and belongs("normalize"),
         "first-use configured member completions", child)
    screenshot(mac, output / "completion.png", title=TITLE)
    panel_key(mac, DOWN)
    panel_key(mac, TAB)
    expect_editor(ENTRY)
    expect_editor_focus()
    panel_key(mac, studio.UNDO, COMMAND)
    expect_editor(PREFIX)
    selected("", start, 0)

    menu("Show completions")
    wait(lambda: belongs("Completions"), "menu-triggered native completions", child)
    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not belongs("Completions"), "dismissed completion offer", child)
    expect_editor_focus()
    selected("", start, 0)
    menu("Show completions")
    wait(lambda: belongs("Completions"), "reopened completion offer", child)
    x, y, row_width, row_height = geometry("normalize")
    click((x + row_width / 2, y + row_height / 2))
    expect_editor(ENTRY)
    expect_editor_focus()
    assert (workspace / analysis.ENTRY).read_bytes() == ENTRY.encode("utf-8")

    caret(start + 3)
    symbol_point = point_at(start + 3)
    mouse.check_owner(symbol_point)
    mouse.send(5, symbol_point)
    wait(lambda: belongs("json -> string", contains=True), "checked pointer hover", child)
    screenshot(mac, output / "hover.png", title=TITLE)
    x, y, card_width, card_height = geometry("json -> string", contains=True)
    panel_point = x + min(12, card_width / 2), y + card_height / 2
    for step in range(1, 7):
        target = tuple(a + (b - a) * step / 6 for a, b in zip(symbol_point, panel_point))
        mouse.send(5, target)
        sleep(.038)
    assert belongs("json -> string", contains=True), "hover disappeared entering its panel"
    expect_editor_focus()
    selected("", start + 3, 0)
    panel_key(mac, KEY_ESCAPE)
    wait(lambda: not belongs("json -> string", contains=True), "dismissed hover", child)

    menu("Show symbol info")
    wait(lambda: belongs("Definition", "AXButton") and belongs("References", "AXButton"),
         "explicit checked symbol actions", child)
    wait(lambda: session.focused(mac, "Definition", "AXButton"),
         "symbol actions enter keyboard focus", child)
    panel_key(mac, TAB)
    wait(lambda: session.focused(mac, "References", "AXButton"),
         "keyboard access to References", child)
    screenshot(mac, output / "symbol-focus.png", title=TITLE)
    panel_key(mac, KEY_ESCAPE)
    expect_editor_focus()
    selected("", start + 3, 0)

    panel_key(mac, F12, studio.SHIFT)
    declaration = f"Declaration {analysis.HELPERS}:2:5"
    wait(lambda: belongs("2 references") and belongs(declaration, "AXButton"),
         "checked declaration and reference rows", child)
    wait(lambda: session.focused(mac, declaration, "AXButton"), "first reference row focus", child)
    screenshot(mac, output / "references.png", title=TITLE)
    panel_key(mac, studio.RETURN)
    expect_editor(HELPERS)
    expect_editor_focus()
    selected("normalize", utf16(HELPERS[:HELPERS.index("normalize")]), len("normalize"))
    screenshot(mac, output / "definition.png", title=TITLE)
    library.press(mac, child, f"Close {analysis.HELPERS}")
    expect_editor(ENTRY)
    caret(start + 3)
    panel_key(mac, F12)
    expect_editor(HELPERS)
    expect_editor_focus()
    selected("normalize", utf16(HELPERS[:HELPERS.index("normalize")]), len("normalize"))
    library.press(mac, child, f"Close {analysis.HELPERS}")
    expect_editor(ENTRY)

    samples = Sources(mac)
    (output / "ime").mkdir(mode=0o700)
    try:
        with japanese_source(samples, output / "ime"):
            sleep(.5)
            foreground_keys(mac)
            caret(start + 3)
            for key in (45, 34):
                mac.key(key)
                sleep(.14)
            wait(lambda: belongs("Composing text") and session.transcript_contains(mac, "に"),
                 "genuine native Japanese marked text", child)
            panel_key(mac, studio.SPACE, CONTROL)
            assert not belongs("Completions")
            screenshot(mac, output / "marked.png", title=TITLE)
            for _ in range(3):
                panel_key(mac, KEY_ESCAPE)
                sleep(.13)
            expect_editor(ENTRY)
    finally:
        samples.close()

    helper = workspace / analysis.HELPERS
    saved_helper = helper.with_suffix(".fixture")
    outside = output / "Unshared" / "secret.chatml"
    helper.rename(saved_helper)
    try:
        helper.symlink_to(outside)
        caret(start + 3)
        panel_key(mac, F12)
        wait(lambda: any(belongs(message) for message in (
            "This source has no current checked evidence.",
            "The selected runtime denied assistance.",
            "Assistance is unavailable for this source.",
            "The destination changed. Look up the binding again.",
            "The checked destination is unavailable in this working copy.",
        )), "the revoked source destination", child)
        expect_editor(ENTRY)
        selected("", start + 3, 0)
        assert not belongs("This ungranted source stays private.", contains=True)
    finally:
        helper.unlink(missing_ok=True)
        saved_helper.rename(helper)

    studio.reopen_explorer(mac, child, compact=compact)
    library.press(mac, child, "Up to parent folder")
    library.press(mac, child, f"Open {analysis.DOCUMENT}")
    expect_editor(DEPENDENCY)
    authored_call = utf16(DEPENDENCY[:DEPENDENCY.index('decode("ready")')])
    authored_declaration = utf16(DEPENDENCY[:DEPENDENCY.index("decode thing")])
    caret(authored_call + 2)
    panel_key(mac, F12)
    wait(lambda: session.focused(mac, studio.EDITOR, studio.ROLE), "projected source focus", child)
    with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
        wait(lambda: selection.read(node) == [authored_declaration, len("decode")],
             "exact authored declaration projection", child)
    screenshot(mac, output / "projected-definition.png", title=TITLE)
    files.editor_text(mac, APPROXIMATE)
    expect_editor(APPROXIMATE)
    approximate_caret = utf16(APPROXIMATE[:APPROXIMATE.index("code|RAW")]) + 2
    caret(approximate_caret)
    panel_key(mac, F12)
    wait(lambda: belongs("This position has no exact authored script mapping."),
         "honest approximate projection without navigation", child)
    selected("", approximate_caret, 0)
    assert (workspace / analysis.DOCUMENT).read_bytes() == DEPENDENCY.encode("utf-8")
    assert (workspace / analysis.HELPERS).read_bytes() == HELPERS.encode("utf-8")
    return {"completion": "first-use Tab and pointer, one Undo", "hover": "pointer travel and Escape",
            "symbol": "checked details and both focused actions", "references": "focused admitted rows",
            "definition": "imported and ChatMD exact projection", "projection_refused": "RAW source",
            "destination_refused": "captured module replaced with an outside-root symlink",
            "ime": "marked text retains native ownership", "source_unchanged": True}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("package", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path)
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
            result = analysis.drive(app, output / size, dimensions, endpoint, arrivals, cli=cli,
                                    prepare_fixture=fixture, exercise_studio=exercise)
            results.append({name: result[name] for name in (
                "requested", "actual", "provider_calls", "native_interactions")})
    write_json(output / "receipt.json",
               {"package": manifest, "binary_sha256": digest(app), "results": results})


if __name__ == "__main__":
    main()
