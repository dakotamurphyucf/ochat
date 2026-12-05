"""Private, bounded signed-in desktop input for installed Studio acceptance."""

from contextlib import ExitStack, contextmanager, redirect_stderr, redirect_stdout
import ctypes
import io
import json
from os import devnull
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


class PrivateInputFailure(RuntimeError):
    """Only fixed fixture messages may leave a private input phase."""


@contextmanager
def private_step(message):
    try:
        yield
    except PrivateInputFailure:
        raise
    except Exception:
        raise PrivateInputFailure(message) from None


@contextmanager
def japanese_session(sources, output, guard, parent, mode):
    with private_step("Could not prepare private input-source recovery."):
        original = {"selected": sources.selected(), "enabled": sources.enabled()}
        if parent not in original["enabled"] or mode not in original["enabled"]:
            raise PrivateInputFailure("The Japanese Romaji/Hiragana input source is required.")
        # Keep recovery private and write it before the first settings mutation.
        output.mkdir(mode=0o700)
        recovery = output / "original.json"
        with recovery.open("x") as handle:
            json.dump(original, handle)
    try:
        with private_step("Could not select the Japanese fixture input source."):
            for source in (parent, mode):
                if not original["enabled"][source]:
                    sources.checked(sources.enable, source)
            sources.checked(sources.select, mode)
            if sources.selected() != mode:
                raise RuntimeError("Japanese input-source selection did not take effect.")
        yield
    finally:
        with guard.defer():
            with private_step("Input-source restoration failed. Inspect the private recovery record."):
                # The pinned helper independently verifies both selected and enabled sources.
                with redirect_stdout(io.StringIO()):
                    sources.restore(original, output)
            with private_step("Could not remove the verified private input-source recovery record."):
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


def _ime_editor_caret(mac, child, probe, prefix, offset):
    import session
    from smoke import TITLE, verify_focus, wait
    import studio_workspace as studio

    node = wait(lambda: mac.find(TITLE, studio.EDITOR, studio.ROLE),
                "the fixture source editor", child, timeout=5)
    with session.retained(mac, node) as editor:
        wait(lambda: mac.text(editor, "AXValue") == prefix,
             "the exact fixture working draft", child, timeout=5)
        if not verify_focus(mac, editor):
            mac.set(editor, "AXFocused", mac.true)
        wait(lambda: verify_focus(mac, editor), "the fixture editor owns focus", child, timeout=5)
        if probe.selection.read(editor) != [offset, 0]:
            probe.selection.set(editor, offset, 0)
        probe.selection.expect(editor, "", offset, 0)


def _completion_option(mac, node, popup):
    """Recognize a real list option, including a focused but unselected row."""
    import session

    if not node or not popup or mac.text(node, "AXRole") != "AXStaticText":
        return False
    boolean_type = mac.cf.CFBooleanGetTypeID
    boolean_type.restype, boolean_type.argtypes = ctypes.c_ulong, []
    with session.retained(mac, mac.attr(node, "AXSelected")) as selected:
        if not selected or mac.type_id(selected) != boolean_type():
            return False
    equal = mac.cf.CFEqual
    equal.restype, equal.argtypes = ctypes.c_bool, [ctypes.c_void_p, ctypes.c_void_p]
    with ExitStack() as parents:
        for _ in range(8):
            node = parents.enter_context(session.retained(mac, mac.attr(node, "AXParent")))
            if not node or mac.text(node, "AXRole") in ("AXWindow", "AXApplication"):
                return False
            if equal(node, popup):
                return True
    return False


def _completion_input_owner(mac, editor, popup, *, allow_editor=False):
    import session

    equal = mac.cf.CFEqual
    equal.restype, equal.argtypes = ctypes.c_bool, [ctypes.c_void_p, ctypes.c_void_p]
    with session.retained(mac, mac.attr(mac.app, "AXFocusedUIElement")) as focused:
        # GPUIO only exposes this active option as AX focus while the exact
        # source editor owns native keyboard focus. The list must be this offer.
        return bool(focused and editor and (
            (allow_editor and equal(focused, editor)) or _completion_option(mac, focused, popup)
        ))


def ime_phase(binary, dimensions, cli, parent):
    """Check that native marked text retires a visible offer in an unrecorded app."""
    from mac_input_source import MODE, PARENT, Sources
    import session
    from smoke import COMMAND, KEY_ESCAPE, KEY_Q, TITLE, find, wait
    import studio_analysis as analysis
    import studio_assistance as assistance
    import studio_completion_lease as lease
    import studio_files as files
    from studio_fixture_foreground import OwnedFixtureForeground
    import studio_workspace as studio
    from test_macos_text_selection import utf16

    def edit(mac, child, _output, width, workspace, guard):
        with private_step("Could not prepare the checked Studio IME source."):
            assistance.open_project(mac, child, width, workspace)
            wait(lambda: find(mac, analysis.CHECKED_EMPTY), "the disposable checked project", child)
            prefix = assistance.PREFIX
            start = assistance.ENTRY.index("normalize")
            offset = utf16(prefix[:start])
            marked_value = prefix[:start] + "に" + prefix[start:]
            files.editor_text(mac, prefix)
            probe = lease.Probe(mac, child)
            _ime_editor_caret(mac, child, probe, prefix, offset)

        def source_equals(text):
            return session.field_equals(mac, studio.EDITOR, studio.ROLE, text)

        def editor_focused():
            return session.focused(mac, studio.EDITOR, studio.ROLE)

        def marked():
            return find(mac, "Composing text", "AXStaticText") and source_equals(marked_value)

        def completion_owner(*, allow_editor=False):
            with (session.retained(mac, mac.find(TITLE, studio.EDITOR, studio.ROLE)) as editor,
                  session.retained(mac, mac.find(TITLE, "Completions", "AXList")) as popup):
                return _completion_input_owner(mac, editor, popup, allow_editor=allow_editor)

        with private_step("Could not acquire the exact Studio fixture before switching input sources."):
            foreground = OwnedFixtureForeground(mac, child, binary, TITLE)
            foreground.acquire()
            samples = Sources(mac)
        try:
            name = "x".join(map(str, dimensions))
            with japanese_session(samples, parent / f".ime-recovery-{name}", guard, PARENT, MODE):
                with private_step("Could not restore the fixture editor and caret after switching input sources."):
                    foreground.acquire()
                    _ime_editor_caret(mac, child, probe, prefix, offset)
                with foreground.key_route():
                    with private_step("Could not verify the visible completion and its source input owner."):
                        probe.present("normalize", menu=True)
                        wait(completion_owner, "the checked native completion option owns accessibility focus",
                             child, timeout=5)
                        with (session.retained(mac, mac.find(TITLE, studio.EDITOR, studio.ROLE)) as editor,
                              session.retained(mac, mac.find(TITLE, "Completions", "AXList")) as popup,
                              session.retained(mac, mac.find(TITLE, "normalize", "AXStaticText")) as member):
                            assert editor and _completion_option(mac, member, popup)
                            probe.selection.expect(editor, "", offset, 0)
                            assert mac.text(editor, "AXValue") == prefix
                        assert samples.selected() == MODE and completion_owner()
                    with private_step("Native marked text did not retire the completion while retaining editor input."):
                        try:
                            guard.check()
                            mac.key(45)
                            # The first key can already retire the list.
                            assert completion_owner(allow_editor=True)
                            guard.check()
                            mac.key(34)
                            wait(marked, "genuine native Japanese marked text", child, timeout=6)
                            probe.dismissed()
                            assert editor_focused()
                            mac.key(studio.SPACE, lease.CONTROL)
                            assert marked() and samples.selected() == MODE and editor_focused()
                            probe.dismissed()
                            mac.key(studio.RETURN)
                        finally:
                            with guard.defer():
                                for _ in range(3):
                                    if child.poll() is not None or not foreground.owns_foreground() or not editor_focused():
                                        break
                                    mac.key(KEY_ESCAPE)
                    with private_step("Could not restore the exact synthetic editor draft."):
                        wait(lambda: source_equals(prefix) or source_equals(marked_value),
                             "only an expected disposition of the synthetic marked text", child, timeout=5)
                        if source_equals(marked_value):
                            assert editor_focused()
                            mac.key(studio.UNDO, COMMAND)
                        wait(lambda: source_equals(prefix), "the restored synthetic editor bytes", child)
                        probe.dismissed()
            with private_step("Could not reacquire the Studio fixture after restoring input sources."):
                foreground.acquire()
        finally:
            with guard.defer():
                samples.close()
        with private_step("The fixture did not preserve its saved source bytes."):
            assert (workspace / analysis.ENTRY).read_bytes() == assistance.ENTRY.encode()
        return {"status": "marked text retained native ownership", "sourceRestored": True,
                "visibleOfferRetired": True, "acceptedCompletionWhileMarked": False}

    def quit_key(mac, child):
        foreground = OwnedFixtureForeground(mac, child, binary, TITLE)
        with foreground.key_route():
            mac.key(KEY_Q, COMMAND)

    return _quiet_phase(binary, dimensions, cli, parent, "IME", assistance.fixture, edit, quit_key=quit_key)


def _quiet_phase(binary, dimensions, cli, parent, name, prepare, edit, *, quit_key=None):
    import library
    import session
    from smoke import AxEnabledUnavailable, retry_missing_ax_enabled
    import studio_analysis as analysis
    from test_agent_chat import Mac

    def finish(mac, child, _output):
        with private_step("Could not request Quit for the disposable Studio input fixture."):
            if quit_key is None:
                # Resolve the exact fixture bundle without depending on keyboard focus.
                session.dock_quit(Mac, binary, child)
            else:
                quit_key(mac, child)

        with private_step("Could not read the disposable Studio Quit review."):
            deadline = monotonic() + 8
            while child.poll() is None:
                try:
                    label = session.quit_without_keeping_button(mac)
                except AxEnabledUnavailable:
                    label = None
                if label:
                    with (
                        private_step("Could not confirm the disposable Studio Quit review."),
                        retry_missing_ax_enabled(),
                    ):
                        library.press(mac, child, label)
                    return
                if monotonic() >= deadline:
                    raise PrivateInputFailure(
                        "The disposable Studio input fixture did not exit or offer an available Quit decision."
                    )
                sleep(.05)

    with (
        private_step(f"Disposable {name} exercise failed."),
        open(devnull, "w") as silent,
        redirect_stdout(silent),
        redirect_stderr(silent),
        controlled_interrupts() as guard,
        ExitStack() as resources,
    ):
        try:
            temporary = resources.enter_context(TemporaryDirectory(dir=parent, prefix=".input-"))
            endpoint, arrivals = resources.enter_context(session.serving())
            result = analysis.drive(binary, Path(temporary) / "native", dimensions,
                                    endpoint, arrivals, cli=cli, prepare_fixture=prepare,
                                    exercise_studio=lambda *args: edit(*args, guard),
                                    finish=finish, capture_evidence=False, cleanup=guard.defer)
        finally:
            with guard.defer():
                resources.close()
        return result["native_interactions"]
