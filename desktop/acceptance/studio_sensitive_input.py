"""Private, bounded signed-in desktop input for installed Studio acceptance."""

from contextlib import ExitStack, contextmanager, nullcontext, redirect_stderr, redirect_stdout
import ctypes
from enum import Enum
import io
import json
from os import devnull
from pathlib import Path
import secrets
import signal
import sys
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


class ImeStage(Enum):
    FIXTURE_RUN = "fixture-run"
    PROJECT_OPEN = "project-open"
    PROJECT_CHECK = "project-check"
    EDITOR_READY = "editor-ready"
    SOURCE_READ = "source-read"
    RECOVERY_PREPARE = "recovery-prepare"
    SOURCE_SELECT = "source-select"
    EDITOR_OWNER = "editor-fixture-owner"
    FOREGROUND_BEFORE_SWITCH = "editor-foreground-before-source-select"
    ACTIVATE_BEFORE_SWITCH = "editor-activate-before-source-select"
    ACTIVATE_AFTER_SWITCH = "editor-activate-after-source-select"
    FOREGROUND_AFTER_RESTORE = "editor-foreground-after-source-restore"
    ACTIVATE_AFTER_RESTORE = "editor-activate-after-source-restore"
    INPUT_ROUTE = "input-route"
    EDITOR_FOREGROUND = "editor-foreground-after-source-select"
    EDITOR_ACQUIRE = "editor-acquire-after-source-select"
    EDITOR_VALUE = "editor-value-after-source-select"
    EDITOR_FOCUS_REQUEST = "editor-focus-request"
    EDITOR_FOCUS_STATE = "editor-focus-state"
    EDITOR_FOCUS_OWNER = "editor-focus-owner"
    EDITOR_RANGE_READ = "editor-range-read"
    EDITOR_RANGE_REQUEST = "editor-range-request"
    EDITOR_RANGE_APPLIED = "editor-range-applied"
    EDITOR_SELECTION = "editor-selection"
    COMPLETION_MENU = "completion-menu"
    COMPLETION_COMMAND = "completion-command"
    COMPLETION_LIST = "completion-list"
    COMPLETION_CARET_NOT_VISIBLE = "completion-caret-not-visible"
    COMPLETION_UNAVAILABLE = "completion-unavailable"
    COMPLETION_MEMBER = "completion-member"
    COMPLETION_EDITOR = "completion-editor-before-mark"
    COMPLETION_FOREGROUND = "completion-foreground-before-mark"
    COMPLETION_FOCUS = "completion-focus-before-mark"
    COMPLETION_RANGE = "completion-range-before-mark"
    SOURCE_BEFORE_MARK = "source-before-mark"
    MARKED_TEXT = "marked-text"
    MARKED_OWNERSHIP = "marked-ownership"
    SOURCE_WHILE_MARKED = "source-while-marked"
    COMPOSITION_FINISH = "composition-finish"
    COMPOSITION_DISMISS = "composition-dismiss"
    EDITOR_RESTORE = "editor-restore"
    SOURCE_RESTORE = "source-restore"
    RECOVERY_CLEANUP = "recovery-cleanup"
    SOURCE_CLOSE = "source-close"
    SAVED_BYTES = "saved-bytes"
    FIXTURE_QUIT = "fixture-quit"
    FIXTURE_TEARDOWN = "fixture-teardown"


class SourceRestoration(Enum):
    NOT_NEEDED = "not-needed"
    UNVERIFIED = "unverified"
    VERIFIED = "verified"
    FAILED = "failed"


class CompletionFocus(Enum):
    OPTION = "completion-option"
    EDITOR = "editor"
    LIST = "completion-list"
    MENU = "assistance-menu"
    OTHER = "unrelated"
    MISSING = "missing"


class ImeProgress:
    def __init__(self):
        self.failure = None
        self.restoration = SourceRestoration.NOT_NEEDED
        self.foreground = None
        self.foreground_checks = {}
        self.completion_focus = None
        self.mark_target = None

    @contextmanager
    def at(self, stage):
        try:
            yield
        except BaseException:
            if self.failure is None:
                self.failure = stage
            raise

    def failure_message(self):
        stage = self.failure or ImeStage.FIXTURE_RUN
        message = f"IME_FAILED stage={stage.value} source-restoration={self.restoration.value}"
        if self.foreground is not None:
            message += f" foreground={self.foreground}"
        if self.completion_focus is not None:
            message += f" focus={self.completion_focus.value}"
        return message

    def observe_foreground(self, foreground):
        observation = foreground.read()
        self.foreground = "/".join(value.value for value in observation)
        return foreground.owned(observation)


@contextmanager
def japanese_session(sources, output, guard, parent, mode, *, progress=None):
    if progress is None:
        progress = ImeProgress()
    with progress.at(ImeStage.SOURCE_READ):
        original = {"selected": sources.selected(), "enabled": sources.enabled()}
        if parent not in original["enabled"] or mode not in original["enabled"]:
            raise RuntimeError("Installed Japanese Romaji/Hiragana input source is required.")
    # A recovery file is private and exists before any settings change. Delete
    # it after exact readback; a failed recovery retains only its private files.
    with progress.at(ImeStage.RECOVERY_PREPARE):
        output.mkdir(mode=0o700)
        recovery = output / "original.json"
        with recovery.open("x") as handle:
            json.dump(original, handle)
    try:
        with progress.at(ImeStage.SOURCE_SELECT):
            progress.restoration = SourceRestoration.UNVERIFIED
            for source in (parent, mode):
                if not original["enabled"][source]:
                    sources.checked(sources.enable, source)
            sources.checked(sources.select, mode)
            if sources.selected() != mode:
                raise RuntimeError("Japanese input-source selection did not take effect.")
        yield
    finally:
        with guard.defer():
            with progress.at(ImeStage.SOURCE_RESTORE):
                try:
                    # The pinned helper independently re-enumerates both selected and enabled sources.
                    # Its stdout and exception can contain personal source identifiers.
                    with redirect_stdout(io.StringIO()):
                        sources.restore(original, output)
                except Exception:
                    progress.restoration = SourceRestoration.FAILED
                    raise RuntimeError("Input-source restoration failed; inspect the private recovery record.") from None
                progress.restoration = SourceRestoration.VERIFIED
            with progress.at(ImeStage.RECOVERY_CLEANUP):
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


def _ax_true(mac, node, name):
    import session

    boolean = mac.cf.CFBooleanGetValue
    boolean.restype, boolean.argtypes = ctypes.c_bool, [ctypes.c_void_p]
    with session.retained(mac, mac.attr(node, name)) as value:
        return bool(value and boolean(value))


def _fixture_foreground(foreground, child, progress, observed_stage, activate_stage, guard):
    from smoke import wait

    progress.foreground = None
    with progress.at(observed_stage):
        owned = progress.observe_foreground(foreground)
        initial = progress.foreground
    if not owned:
        with progress.at(activate_stage):
            guard.check()
            foreground.activate()
        with progress.at(observed_stage):
            wait(lambda: progress.observe_foreground(foreground),
                 "the exact app owns foreground in AppKit and AX", child, timeout=5)
    progress.foreground_checks[observed_stage.value] = {
        "initial": initial, "verified": progress.foreground, "requestedActivation": not owned,
    }


def _fixture_event_route(mac, child, progress, foreground):
    from mac_input_source import foreground_keys

    foreground_keys(mac)
    post = mac.post_key

    def checked_post(pid, event):
        if pid != child.pid or not progress.observe_foreground(foreground):
            raise RuntimeError("Disposable Studio app lost foreground before a key")
        post(pid, event)

    mac.post_key = checked_post


def _ime_editor_caret(mac, child, progress, selection, prefix, offset):
    """Observe the post-switch editor before requesting changes to its focus or caret."""
    import session
    from smoke import TITLE, verify_focus, wait
    import studio_workspace as studio

    with progress.at(ImeStage.EDITOR_ACQUIRE):
        node = wait(lambda: mac.find(TITLE, studio.EDITOR, studio.ROLE),
                    "the source editor in the fixture window", child, timeout=5)
    with session.retained(mac, node) as editor:
        with progress.at(ImeStage.EDITOR_VALUE):
            wait(lambda: mac.text(editor, "AXValue") == prefix, "the fixture working draft", child, timeout=5)
        with progress.at(ImeStage.EDITOR_FOCUS_REQUEST):
            if not _ax_true(mac, editor, "AXFocused"):
                mac.set(editor, "AXFocused", mac.true)
        with progress.at(ImeStage.EDITOR_FOCUS_STATE):
            wait(lambda: _ax_true(mac, editor, "AXFocused"), "the focused source node", child, timeout=5)
        with progress.at(ImeStage.EDITOR_FOCUS_OWNER):
            wait(lambda: verify_focus(mac, editor), "the application focus owner", child, timeout=5)
        with progress.at(ImeStage.EDITOR_RANGE_READ):
            current = selection.read(editor)
        if current != [offset, 0]:
            with progress.at(ImeStage.EDITOR_RANGE_REQUEST):
                selection.set(editor, offset, 0)
            with progress.at(ImeStage.EDITOR_RANGE_APPLIED):
                wait(lambda: selection.read(editor) == [offset, 0], "the restored source caret", child, timeout=5)
        with progress.at(ImeStage.EDITOR_SELECTION):
            selection.expect(editor, "", offset, 0)


def _ime_completion(mac, child, progress):
    """Open one real Assistance offer with content-free failure stages."""
    import session
    from smoke import TITLE, find, wait

    for stage, label in ((ImeStage.COMPLETION_MENU, "Assistance"),
                         (ImeStage.COMPLETION_COMMAND, "Show completions")):
        with progress.at(stage):
            with session.retained(mac, wait(lambda: mac.find(TITLE, label), label, child)) as item:
                mac.perform(item, "AXPress")

    with progress.at(ImeStage.COMPLETION_LIST):
        try:
            wait(lambda: find(mac, "Completions"), "the native completion list", child)
        except RuntimeError:
            if child.poll() is None:
                refusals = (
                    (ImeStage.COMPLETION_CARET_NOT_VISIBLE,
                     ("Place the caret in the visible source to open completions.",)),
                    (ImeStage.COMPLETION_UNAVAILABLE,
                     ("Completions are unavailable at this position.",
                      "No completions at this position.",
                      "The source editor is unavailable.")),
                )
                for stage, messages in refusals:
                    if any(find(mac, message, "AXStaticText") for message in messages):
                        with progress.at(stage):
                            raise
            raise
    with progress.at(ImeStage.COMPLETION_MEMBER):
        wait(lambda: find(mac, "Completions") and find(mac, "normalize"),
             "the visible normalize completion", child)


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


def _completion_focus(mac, editor, popup):
    import session
    from smoke import TITLE

    equal = mac.cf.CFEqual
    equal.restype, equal.argtypes = ctypes.c_bool, [ctypes.c_void_p, ctypes.c_void_p]
    with session.retained(mac, mac.attr(mac.app, "AXFocusedUIElement")) as focused:
        if not focused:
            return CompletionFocus.MISSING
        if editor and equal(focused, editor):
            return CompletionFocus.EDITOR
        if popup and equal(focused, popup):
            return CompletionFocus.LIST
        # The pinned GPUI editor's popup only publishes its active option as
        # AX focus when the exact source editor still owns native keyboard focus.
        if _completion_option(mac, focused, popup):
            return CompletionFocus.OPTION
        if mac.text(focused, "AXRole") in ("AXMenu", "AXMenuItem"):
            return CompletionFocus.MENU
        with session.retained(mac, mac.find(TITLE, "Assistance")) as toolbar:
            if toolbar and equal(focused, toolbar):
                return CompletionFocus.MENU
        return CompletionFocus.OTHER


def ime_phase(binary, dimensions, cli, parent, *, progress=None):
    """Check that native marked text retires a visible offer in an unrecorded app."""
    from mac_input_source import MODE, PARENT, Sources
    import session
    from smoke import COMMAND, KEY_ESCAPE, TITLE, find, wait
    import studio_analysis as analysis
    import studio_assistance as assistance
    import studio_completion_lease as lease
    import studio_files as files
    import studio_workspace as studio
    from studio_fixture_foreground import OwnedFixtureForeground
    from test_macos_text_selection import utf16

    if progress is None:
        progress = ImeProgress()

    def edit(mac, child, _output, width, workspace, guard):
        with progress.at(ImeStage.PROJECT_OPEN):
            assistance.open_project(mac, child, width, workspace)
        with progress.at(ImeStage.PROJECT_CHECK):
            wait(lambda: find(mac, analysis.CHECKED_EMPTY), "the disposable checked project", child)
        with progress.at(ImeStage.EDITOR_READY):
            prefix = assistance.PREFIX
            start = assistance.ENTRY.index("normalize")
            offset = utf16(prefix[:start])
            files.editor_text(mac, prefix)
            probe = lease.Probe(mac, child)
            probe.settle(prefix, offset, focus=True)
        with progress.at(ImeStage.EDITOR_OWNER):
            foreground = OwnedFixtureForeground(mac, child, binary, TITLE)
        _fixture_foreground(foreground, child, progress, ImeStage.FOREGROUND_BEFORE_SWITCH,
                            ImeStage.ACTIVATE_BEFORE_SWITCH, guard)
        with progress.at(ImeStage.SOURCE_READ):
            samples = Sources(mac)
        post_key = mac.post_key
        marked_value = prefix[:start] + "に" + prefix[start:]

        def marked():
            return find(mac, "Composing text", "AXStaticText") and source_equals(marked_value)

        def source_equals(text):
            return session.field_equals(mac, studio.EDITOR, studio.ROLE, text)

        def owns_foreground():
            return progress.observe_foreground(foreground)

        def completion_focus(editor):
            with session.retained(mac, mac.find(TITLE, "Completions", "AXList")) as popup:
                progress.completion_focus = _completion_focus(mac, editor, popup)
            return progress.completion_focus

        try:
            name = "x".join(map(str, dimensions))
            with japanese_session(samples, parent / f".ime-recovery-{name}", guard, PARENT, MODE,
                                  progress=progress):
                _fixture_foreground(foreground, child, progress, ImeStage.EDITOR_FOREGROUND,
                                    ImeStage.ACTIVATE_AFTER_SWITCH, guard)
                with progress.at(ImeStage.INPUT_ROUTE):
                    _fixture_event_route(mac, child, progress, foreground)
                _ime_editor_caret(mac, child, progress, probe.selection, prefix, offset)
                _ime_completion(mac, child, progress)
                with progress.at(ImeStage.COMPLETION_EDITOR):
                    node = wait(lambda: mac.find(TITLE, studio.EDITOR, studio.ROLE),
                                "the current source editor after the visible offer", child, timeout=5)
                with session.retained(mac, node) as editor:
                    with progress.at(ImeStage.COMPLETION_FOREGROUND):
                        assert owns_foreground()
                    with progress.at(ImeStage.COMPLETION_FOCUS):
                        wait(lambda: completion_focus(editor) is CompletionFocus.OPTION,
                             "the checked native completion option owns accessibility focus", child, timeout=5)
                    with progress.at(ImeStage.COMPLETION_RANGE):
                        probe.selection.expect(editor, "", offset, 0)
                        assert mac.text(editor, "AXValue") == prefix
                    with progress.at(ImeStage.COMPLETION_MEMBER):
                        with (session.retained(mac, mac.find(TITLE, "Completions", "AXList")) as popup,
                              session.retained(mac, mac.find(TITLE, "normalize", "AXStaticText")) as member):
                            assert _completion_option(mac, member, popup)
                    with progress.at(ImeStage.SOURCE_BEFORE_MARK):
                        assert samples.selected() == MODE
                    with progress.at(ImeStage.COMPLETION_FOCUS):
                        assert completion_focus(editor) is CompletionFocus.OPTION
                        progress.mark_target = progress.completion_focus
                try:
                    with progress.at(ImeStage.MARKED_TEXT):
                        guard.check()
                        mac.key(45)
                        # The first key may already retire the popup; either
                        # the checked option or the same editor must own input.
                        with session.retained(mac, mac.find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
                            assert editor and completion_focus(editor) in (
                                CompletionFocus.OPTION, CompletionFocus.EDITOR,
                            )
                        guard.check()
                        mac.key(34)
                        wait(marked, "genuine native Japanese marked text", child, timeout=6)
                    with progress.at(ImeStage.MARKED_OWNERSHIP):
                        probe.dismissed()
                        assert session.focused(mac, studio.EDITOR, studio.ROLE)
                        mac.key(studio.SPACE, lease.CONTROL)
                    with progress.at(ImeStage.SOURCE_WHILE_MARKED):
                        assert samples.selected() == MODE
                    with progress.at(ImeStage.MARKED_OWNERSHIP):
                        assert marked() and session.focused(mac, studio.EDITOR, studio.ROLE)
                        probe.dismissed()
                    with progress.at(ImeStage.COMPOSITION_FINISH):
                        assert session.focused(mac, studio.EDITOR, studio.ROLE)
                        mac.key(studio.RETURN)
                finally:
                    with guard.defer(), progress.at(ImeStage.COMPOSITION_DISMISS):
                        for _ in range(3):
                            if (child.poll() is not None or not owns_foreground()
                                    or not session.focused(mac, studio.EDITOR, studio.ROLE)):
                                break
                            mac.key(KEY_ESCAPE)
                with progress.at(ImeStage.EDITOR_RESTORE):
                    wait(lambda: source_equals(prefix) or source_equals(marked_value),
                         "only an expected disposition of the synthetic marked text", child, timeout=5)
                    if source_equals(marked_value):
                        assert session.focused(mac, studio.EDITOR, studio.ROLE)
                        mac.key(studio.UNDO, COMMAND)
                    wait(lambda: source_equals(prefix), "the restored synthetic editor bytes", child)
                    probe.dismissed()
            _fixture_foreground(foreground, child, progress, ImeStage.FOREGROUND_AFTER_RESTORE,
                                ImeStage.ACTIVATE_AFTER_RESTORE, guard)
        finally:
            with guard.defer(), progress.at(ImeStage.SOURCE_CLOSE):
                mac.post_key = post_key
                samples.close()
        with progress.at(ImeStage.SAVED_BYTES):
            assert (workspace / analysis.ENTRY).read_bytes() == assistance.ENTRY.encode()
        return {"status": "marked text retained native ownership", "sourceRestored": True,
                "visibleOfferRetired": True, "acceptedCompletionWhileMarked": False}

    return _quiet_phase(binary, dimensions, cli, parent, "IME", assistance.fixture, edit, progress=progress)


def _quiet_phase(binary, dimensions, cli, parent, name, prepare, edit, *, progress=None):
    import library
    import session
    from smoke import COMMAND, KEY_Q, TITLE
    import studio_analysis as analysis
    from test_gallery_desktop_macos import panel_key

    def at(stage):
        return progress.at(stage) if progress is not None else nullcontext()

    def finish(mac, child, _output):
        with at(ImeStage.FIXTURE_QUIT):
            if progress is None:
                panel_key(mac, KEY_Q, COMMAND)
            else:
                from studio_fixture_foreground import OwnedFixtureForeground

                foreground = OwnedFixtureForeground(mac, child, binary, TITLE)
                initial_post = mac.post_key
                try:
                    _fixture_event_route(mac, child, progress, foreground)
                    mac.key(KEY_Q, COMMAND)
                finally:
                    mac.post_key = initial_post
            deadline = monotonic() + 8
            while child.poll() is None:
                if session.enabled_button(mac, "Quit OChat"):
                    library.press(mac, child, "Quit OChat")
                    break
                if monotonic() >= deadline:
                    raise RuntimeError("Disposable input app did not acknowledge Quit.")
                sleep(.05)

    try:
        with (
            open(devnull, "w") as silent,
            redirect_stdout(silent),
            redirect_stderr(silent),
            controlled_interrupts() as guard,
            ExitStack() as resources,
        ):
            try:
                with at(ImeStage.FIXTURE_RUN):
                    temporary = resources.enter_context(TemporaryDirectory(dir=parent, prefix=".input-"))
                    endpoint, arrivals = resources.enter_context(session.serving())
                    result = analysis.drive(binary, Path(temporary) / "native", dimensions,
                                            endpoint, arrivals, cli=cli, prepare_fixture=prepare,
                                            exercise_studio=lambda *args: edit(*args, guard),
                                            finish=finish, capture_evidence=False, cleanup=guard.defer)
            finally:
                with guard.defer(), at(ImeStage.FIXTURE_TEARDOWN):
                    resources.close()
            return result["native_interactions"]
    except BaseException as error:
        if progress is not None:
            message = progress.failure_message()
            if isinstance(error, SystemExit) and error.code in (129, 130, 143):
                print(message, file=sys.stderr, flush=True)
                raise SystemExit(error.code) from None
            raise SystemExit(message) from None
        if isinstance(error, Exception):
            raise RuntimeError(f"Disposable {name} exercise failed.") from None
        raise
