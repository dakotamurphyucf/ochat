"""Private, bounded signed-in desktop input for installed Studio acceptance."""

from contextlib import ExitStack, contextmanager, redirect_stdout
import ctypes
import io
import json
from pathlib import Path
import secrets
import signal
from tempfile import TemporaryDirectory
from time import monotonic, sleep


class Interrupts:
    def __init__(self):
        self.pending = None
        self.deferred = 0

    def handler(self, signum, _frame):
        if self.pending is None:
            self.pending = signum
            if not self.deferred:
                self.check()

    def check(self):
        if self.pending is not None:
            raise SystemExit(128 + self.pending)

    @contextmanager
    def defer(self):
        self.deferred += 1
        try:
            yield
        finally:
            self.deferred -= 1


@contextmanager
def controlled_interrupts():
    guard = Interrupts()
    previous = {}
    try:
        for signum in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP):
            previous[signum] = signal.signal(signum, guard.handler)
        yield guard
        guard.check()
    finally:
        with guard.defer():
            for signum, handler in previous.items():
                signal.signal(signum, handler)


class Clipboard:
    def __init__(self, board, marker):
        self.board = board
        self.marker = marker
        self.original = self.count()
        self.saved = board.snapshot()
        if self.count() != self.original:
            raise RuntimeError("Clipboard changed while checking preservation.")
        self.owned = None

    def count(self):
        return self.board.call(self.board.board, "changeCount", result=ctypes.c_long)

    def copy(self, dispatch, await_copy):
        if self.count() != self.original:
            raise RuntimeError("Clipboard changed before the fixture Copy.")
        try:
            dispatch()
            await_copy(self.observe_copy)
        except BaseException:
            # A dispatched key can write before the event sender reports failure.
            # Claim only the stable fixture revision before editor cleanup starts.
            if self.owned is None:
                self.observe_copy()
            raise

    def observe_copy(self):
        revision = self.count()
        if revision == self.original:
            return False
        if self.board.text() != self.marker or self.count() != revision:
            return False
        self.owned = revision
        return True

    def expect_owned(self):
        if (self.owned is None or self.count() != self.owned
                or self.board.text() != self.marker or self.count() != self.owned):
            raise RuntimeError("Clipboard changed outside the fixture.")

    def restore(self):
        if self.owned is None:
            if self.count() != self.original:
                raise RuntimeError("Clipboard custody was not established; no restoration performed.")
            return
        self.expect_owned()
        self.board.restore(self.saved)


@contextmanager
def clipboard_custody(factory, marker, guard):
    board = factory()
    try:
        clipboard = Clipboard(board, marker)
        try:
            yield clipboard
        finally:
            with guard.defer():
                clipboard.restore()
    finally:
        with guard.defer():
            board.close()


@contextmanager
def japanese_session(sources, output, guard, parent, mode):
    original = {"selected": sources.selected(), "enabled": sources.enabled()}
    if parent not in original["enabled"] or mode not in original["enabled"]:
        raise RuntimeError("Installed Japanese Romaji/Hiragana input source is required.")
    # A recovery file is private and exists before any settings change. Delete
    # it after exact readback; a failed recovery retains only its private files.
    output.mkdir(mode=0o700)
    recovery = output / "original.json"
    with recovery.open("x") as handle:
        json.dump(original, handle)
    try:
        for source in (parent, mode):
            if not original["enabled"][source]:
                sources.checked(sources.enable, source)
        sources.checked(sources.select, mode)
        if sources.selected() != mode:
            raise RuntimeError("Japanese input-source selection did not take effect.")
        yield
    finally:
        with guard.defer():
            try:
                # The pinned helper verifies an independently re-enumerated readback.
                # Its stdout and exception can contain personal source identifiers.
                with redirect_stdout(io.StringIO()):
                    sources.restore(original, output)
            except Exception:
                raise RuntimeError("Input-source restoration failed; inspect the private recovery record.") from None
            (output / "restored.json").unlink()
            recovery.unlink()
            output.rmdir()


def clipboard_round_trip(mac, child, member, seed, marker, guard):
    import library
    from mac_clipboard import Pasteboard
    import session
    from smoke import COMMAND, TITLE, verify_focus, wait
    import studio_files as files
    import studio_workspace as studio
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection, utf16

    def expect(text, *, previous=None, restoring=False):
        def matches():
            if not restoring:
                guard.check()
            if previous is not None:
                with session.retained(mac, mac.find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
                    value = mac.text(editor, "AXValue") if editor else None
                if value is not None and value not in (previous, text):
                    raise RuntimeError("Disposable editor received unexpected text.")
                return value == text
            return session.field_equals(mac, studio.EDITOR, studio.ROLE, text)

        wait(matches, "the exact disposable editor text", child, timeout=4)

    def discard():
        if child.poll() is None:
            files.editor_text(mac, seed)
            expect(seed, restoring=True)
            library.press(mac, child, f"Close {member.name}")

    offset = utf16(seed[:seed.index(marker)])
    units = utf16(marker)
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    # Poll known checkpoints during the private phase. Do not allow a signal
    # exception to land between an arbitrary cleanup instruction and its guard.
    with guard.defer(), clipboard_custody(Pasteboard, marker, guard) as clipboard:
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
            selection = Selection(mac)
            selection.set(editor, offset, units)
            selection.expect(editor, marker, offset, units)
            try:
                guard.check()
                clipboard.copy(
                    lambda: panel_key(mac, 8, COMMAND),
                    lambda observed: wait(observed, "the fixture Copy", child, timeout=5),
                )
                guard.check()
                # Paste once at an empty caret. Observe only exact expected text.
                end = utf16(seed)
                selection.set(editor, end, 0)
                selection.expect(editor, "", end, 0)
                if not verify_focus(mac, editor):
                    raise RuntimeError("Disposable editor lost focus.")
                clipboard.expect_owned()
                panel_key(mac, 9, COMMAND)
                expect(seed + marker, previous=seed)
                clipboard.expect_owned()
                panel_key(mac, studio.UNDO, COMMAND)
                expect(seed)
                panel_key(mac, studio.UNDO, COMMAND | studio.SHIFT)
                expect(seed + marker)
            finally:
                discard()
    if member.read_bytes() != seed.encode("utf-8"):
        raise RuntimeError("Disposable editor unexpectedly persisted a draft.")
    return {"clipboardRestored": True, "pasteUndoRedo": True}


def clipboard_phase(binary, dimensions, candidate, parent):
    import studio_files as files
    import studio_workspace as studio

    marker = "é 😀 " + secrets.token_hex(16)
    seed = json.dumps({"fixture": marker}, ensure_ascii=False) + "\n"
    name = "clipboard-fixture.json"

    def prepare(output):
        workspace, policy = studio.fixture(output, include_unshared_link=False)
        (workspace / name).write_text(seed, encoding="utf-8")
        return workspace, policy

    def edit(mac, child, _output, width, workspace, guard):
        studio.enter_studio(mac, child)
        files.open_local(mac, child, workspace)
        files.open_file(mac, child, name, narrow=width <= 510)
        studio.expect_editor(mac, child, seed)
        return clipboard_round_trip(mac, child, workspace / name, seed, marker, guard)

    return _quiet_phase(binary, dimensions, candidate.cli, parent, "clipboard", prepare, edit)


def ime_phase(binary, dimensions, cli, parent):
    """Check that native marked text retires a visible offer in an unrecorded app."""
    from mac_input_source import MODE, PARENT, Sources, foreground_keys
    import session
    from smoke import COMMAND, KEY_ESCAPE, TITLE, find, wait
    import studio_analysis as analysis
    import studio_assistance as assistance
    import studio_completion_lease as lease
    import studio_files as files
    import studio_workspace as studio
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import utf16

    def edit(mac, child, _output, width, workspace, guard):
        assistance.open_project(mac, child, width, workspace)
        wait(lambda: find(mac, analysis.CHECKED_EMPTY), "the disposable checked project", child)
        prefix = assistance.PREFIX
        start = assistance.ENTRY.index("normalize")
        offset = utf16(prefix[:start])
        files.editor_text(mac, prefix)
        probe = lease.Probe(mac, child)
        probe.settle(prefix, offset, focus=True)
        samples = Sources(mac)
        post_key = mac.post_key

        def marked():
            return (find(mac, "Composing text", "AXStaticText")
                    and session.transcript_contains(mac, "に"))

        def source_equals(text):
            return session.field_equals(mac, studio.EDITOR, studio.ROLE, text)

        try:
            name = "x".join(map(str, dimensions))
            with japanese_session(samples, parent / f".ime-recovery-{name}", guard, PARENT, MODE):
                foreground_keys(mac)
                probe.present("normalize", menu=True)
                try:
                    for key in (45, 34):
                        guard.check()
                        mac.key(key)
                    wait(marked, "genuine native Japanese marked text", child, timeout=6)
                    probe.dismissed()
                    panel_key(mac, studio.SPACE, lease.CONTROL)
                    assert marked() and samples.selected() == MODE
                    probe.dismissed()
                    panel_key(mac, studio.RETURN)
                finally:
                    with guard.defer():
                        for _ in range(3):
                            panel_key(mac, KEY_ESCAPE)
                committed = prefix[:start] + "に" + prefix[start:]
                wait(lambda: source_equals(prefix) or source_equals(committed),
                     "only an expected disposition of the synthetic marked text", child, timeout=5)
                if source_equals(committed):
                    panel_key(mac, studio.UNDO, COMMAND)
                wait(lambda: source_equals(prefix), "the restored synthetic editor bytes", child)
                probe.dismissed()
        finally:
            with guard.defer():
                mac.post_key = post_key
                samples.close()
        assert (workspace / analysis.ENTRY).read_bytes() == assistance.ENTRY.encode()
        return {"status": "marked text retained native ownership", "sourceRestored": True,
                "visibleOfferRetired": True, "acceptedCompletionWhileMarked": False}

    return _quiet_phase(binary, dimensions, cli, parent, "IME", assistance.fixture, edit)


def _quiet_phase(binary, dimensions, cli, parent, name, prepare, edit):
    import library
    import session
    from smoke import COMMAND, KEY_Q
    import studio_analysis as analysis
    from test_gallery_desktop_macos import panel_key

    def finish(mac, child, _output):
        panel_key(mac, KEY_Q, COMMAND)
        deadline = monotonic() + 8
        while child.poll() is None:
            if session.enabled_button(mac, "Quit OChat"):
                library.press(mac, child, "Quit OChat")
                break
            if monotonic() >= deadline:
                raise RuntimeError("Disposable input app did not acknowledge Quit.")
            sleep(.05)

    with controlled_interrupts() as guard, ExitStack() as resources:
        try:
            temporary = resources.enter_context(TemporaryDirectory(dir=parent, prefix=".input-"))
            endpoint, arrivals = resources.enter_context(session.serving())
            result = analysis.drive(binary, Path(temporary) / "native", dimensions,
                                    endpoint, arrivals, cli=cli, prepare_fixture=prepare,
                                    exercise_studio=lambda *args: edit(*args, guard),
                                    finish=finish, capture_evidence=False, cleanup=guard.defer)
        except Exception:
            raise RuntimeError(f"Disposable {name} exercise failed.") from None
        finally:
            with guard.defer():
                resources.close()
        return result["native_interactions"]
