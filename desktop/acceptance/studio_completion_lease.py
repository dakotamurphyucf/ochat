"""Exercise native completion custody and path authority in the installed fixture."""

import library
import session
import studio_files as files
import studio_workspace as studio
from smoke import COMMAND, KEY_ESCAPE, TITLE, find, wait


CONTROL = 1 << 18
PATH_DIRECTORY = "path-scope"
SHARED = f"{PATH_DIRECTORY}/candidate-shared.chatml"
WITHHELD = f"{PATH_DIRECTORY}/candidate-withheld.chatml"
PREFIX = f"{PATH_DIRECTORY}/candidate-"


def prepare(workspace):
    (workspace / PATH_DIRECTORY).mkdir()
    (workspace / SHARED).write_text("let available = 1\n")
    external = workspace.parent / "Unshared/private-completion.chatml"
    external.write_text("let unshared = 2\n")
    (workspace / WITHHELD).symlink_to(external)


def path_draft(original, prefix):
    from test_macos_text_selection import utf16

    attribute = f'<script id="path-preview" language="chatml" kind="tool" src="{prefix}"/>'
    draft = original + "\r\n" + attribute + "\r\n"
    position = len(original) + 2 + attribute.index('src="') + 5 + len(prefix)
    return draft, utf16(draft[:position])


class Probe:
    def __init__(self, mac, child):
        from test_macos_text_selection import Selection

        self.mac = mac
        self.child = child
        self.selection = Selection(mac)

    def settle(self, text, offset, *, focus=False):
        studio.expect_editor(self.mac, self.child, text)
        if focus:
            studio.focus(self.mac, self.child, studio.EDITOR, studio.ROLE)
        with session.retained(self.mac, self.mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as node:
            if focus:
                self.selection.set(node, offset, 0)
            wait(lambda: self.selection.read(node) == [offset, 0],
                 "the current exact source caret", self.child)
            return self.selection.expect(node, "", offset, 0)["range_utf16"]

    def present(self, label, *, detail=None, menu=False):
        from test_gallery_desktop_macos import panel_key
        from studio_sensitive_input import _completion_option

        def offered():
            with (session.retained(self.mac, self.mac.find(TITLE, "Completions", "AXList")) as popup,
                  session.retained(self.mac, self.mac.find(TITLE, label, "AXStaticText")) as option):
                return (_completion_option(self.mac, option, popup)
                        and (detail is None or self.mac.text(option, "AXHelp") == detail))

        if menu:
            for control in ("Assistance", "Show completions"):
                with session.retained(self.mac, self.mac.wait_find(TITLE, control)) as node:
                    self.mac.perform(node, "AXPress")
        else:
            panel_key(self.mac, studio.SPACE, CONTROL)
        wait(offered, f"the actual {label} option in the native completion list", self.child)

    def dismissed(self):
        wait(lambda: not find(self.mac, "Completions", "AXList"), "the previous offer to retire", self.child)

    def refocus_without_offer(self):
        studio.focus(self.mac, self.child, studio.EDITOR, studio.ROLE)
        assert not find(self.mac, "Completions", "AXList"), "The retired offer returned on editor focus"


def current_edit(mac, probe, draft, offset, label):
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import utf16

    # The insertion point follows a Unicode-bearing CRLF source. Find its
    # actual character boundary without treating UTF-16 code units as bytes.
    split = len(draft.encode("utf-16-le")[:offset * 2].decode("utf-16-le"))
    probe.present(label, detail="Authorized path")
    panel_key(mac, files.KEY_X)
    edited = probe.settle(draft[:split] + "x" + draft[split:], offset + utf16("x"))
    probe.dismissed()
    panel_key(mac, studio.UNDO, COMMAND)
    undone = probe.settle(draft, offset)
    probe.dismissed()
    return {"typedRangeUtf16": edited, "undoRangeUtf16": undone}


def retained_remount(mac, child, probe, draft, offset, label, member, *, compact):
    from test_gallery_desktop_macos import panel_key

    probe.present(label, detail="Authorized path")
    library.press(mac, child, f"Close {member}")
    wait(lambda: session.focused(mac, "Keep editing", "AXButton"),
         "the dirty source close sheet took focus", child)
    library.press(mac, child, "Keep draft and close")
    wait(lambda: not find(mac, f"Close {member}", "AXButton"),
         "the dirty source actually detached", child)
    probe.dismissed()
    files.open_file(mac, child, member, narrow=compact)
    restored = probe.settle(draft, offset)
    probe.dismissed()
    probe.refocus_without_offer()
    probe.present(label, detail="Authorized path")
    panel_key(mac, KEY_ESCAPE)
    probe.dismissed()
    return {"retainedRangeUtf16": restored, "freshOffer": label}


def paths(mac, child, output, original):
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    probe = Probe(mac, child)
    same_prefix, offset = path_draft(original, PREFIX)
    files.editor_text(mac, same_prefix)
    probe.settle(same_prefix, offset, focus=True)
    probe.present(SHARED, detail="Authorized path")
    assert not find(mac, WITHHELD), "An escape link appeared beside an authorized source"
    screenshot(mac, output / "completion-authority.png", title=TITLE)
    panel_key(mac, KEY_ESCAPE)
    probe.dismissed()

    excluded, offset = path_draft(original, WITHHELD.removesuffix(".chatml"))
    files.editor_text(mac, excluded)
    probe.settle(excluded, offset, focus=True)
    panel_key(mac, studio.SPACE, CONTROL)
    wait(lambda: find(mac, "No completions at this position."),
         "the explicit scoped assistance result for the withheld target", child)
    probe.dismissed()
    return {"permitted": SHARED, "withheld": WITHHELD,
            "withheldRangeUtf16": probe.settle(excluded, offset)}


def environment(mac, child, probe, draft, offset, name, *, compact, original, alternate):
    from test_gallery_desktop_macos import panel_key

    def choose(value):
        if compact and not find(mac, "Project environment", "AXPopUpButton"):
            library.press(mac, child, "Toggle agent definition")
        library.choose(mac, child, "Project environment", value)
        wait(lambda: session.field_equals(mac, "Project environment", "AXPopUpButton", value),
             "the chosen Project environment", child)
        if compact and find(mac, "Hide Agent definition", "AXButton"):
            files.close_pane(mac, child, "Agent definition", "Toggle agent definition")

    probe.present(name)
    choose(alternate)
    retained = probe.settle(draft, offset)
    probe.dismissed()
    probe.refocus_without_offer()
    probe.present(name)
    panel_key(mac, KEY_ESCAPE)
    probe.dismissed()
    choose(original)
    probe.settle(draft, offset)
    return {"alternate": alternate, "restored": original, "retainedRangeUtf16": retained}


def runtime(mac, child, probe, original, partial, member, *, host, document):
    from test_gallery_desktop_macos import panel_key

    draft, offset = path_draft(original, partial)
    files.editor_text(mac, draft)
    probe.settle(draft, offset, focus=True)
    probe.present(member, detail="Authorized path")
    library.choose(mac, child, "Studio runtime", "This Mac")
    wait(lambda: session.field_equals(mac, "Studio runtime", "AXPopUpButton", "This Mac")
         and not find(mac, document, studio.TAB_ROLE), "the distinct This Mac source scope", child)
    probe.dismissed()
    library.choose(mac, child, "Studio runtime", host)
    wait(lambda: session.field_equals(mac, "Studio runtime", "AXPopUpButton", host),
         "the original verified named Studio scope", child)
    retained = probe.settle(draft, offset)
    probe.dismissed()
    probe.refocus_without_offer()
    probe.present(member, detail="Authorized path")
    panel_key(mac, KEY_ESCAPE)
    probe.dismissed()
    files.editor_text(mac, original)
    studio.expect_editor(mac, child, original)
    return {"named": host, "visited": "This Mac", "retainedRangeUtf16": retained, "freshOffer": member}
