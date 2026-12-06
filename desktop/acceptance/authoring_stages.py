"""Checked source and working-copy steps for a single installed Studio run."""

from __future__ import annotations

from contextlib import suppress
from dataclasses import dataclass
from hashlib import sha256
import json
from pathlib import Path
from time import monotonic

from authoring_fixture import (
    EXTERNAL_SCRIPT, HOST, SOURCE_READ, TASK_RECEIPTS, TESTING_SUBMIT, read_session_state, terminal,
)
from conversation_input import provider_requests, request_users
from qualification import digest, write_json

from inspector import press_tab, selected as selected_tab
import library
import session
import studio_analysis as analysis
import studio_assistance as assistance
import studio_completion_lease as leases
import studio_files as files
import studio_publication as publication
import studio_repl
import studio_testing_dock as testing
import studio_workspace as studio
from smoke import COMMAND, KEY_ESCAPE, TITLE, find, verify_focus, wait


HISTORY = "Show the exact retained authoring history."
CANCEL = "Hold this authoring turn for cancellation."
DRAFT = "Retain this conversation draft through Studio and reconnect."
LATEST = "Authoring history receipt 33."
OLDEST = "Authoring history receipt 01."
SOURCE_TAB_LIMIT = "Close an unused source tab before opening another file."


@dataclass(frozen=True)
class NamedTurns:
    recovered_send: dict | None
    stream_seconds: float
    holding_since: float


def prepare_fixture(output):
    workspace, policy = assistance.fixture(output, lease_checks=True)
    files.prepare_source_kinds(workspace, policy)
    return workspace, policy


def source_tabs(mac, child, *labels):
    wait(lambda: all(find(mac, label, studio.TAB_ROLE) for label in labels),
         f"the open source tabs {', '.join(labels)}", child)
    return list(labels)


def local_source(mac, child, output, width, workspace):
    from test_macos_text_selection import Selection, utf16

    assistance.open_project(mac, child, width, workspace)
    wait(lambda: find(mac, analysis.CHECKED_EMPTY), "the exact clean Project diagnostics", child)
    pixels = wait(
        lambda: analysis.colored_pixels(mac, output / "local-certified-module.png",
                                        assistance.ENTRY, "Review_policy", (139, 220, 204)),
        "the checked module paint at its actual native source geometry", child)
    evidence = assistance.exercise_assistance(mac, child, output, width, workspace, lease_checks=True)
    evidence["matchingModulePixels"] = pixels
    draft, text = assistance.APPROXIMATE, "é 😀"
    studio.expect_editor(mac, child, draft)
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    start, length = utf16(draft[:draft.index(text)]), utf16(text)
    selection = Selection(mac)
    with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
        selection.set(editor, start, length)
        wait(lambda: selection.read(editor) == [start, length], "the Unicode Studio selection", child)
    evidence["launcherEscape"] = analysis.verify_launcher_escape(
        mac, child, output, workspace, draft, text)
    document = workspace / analysis.DOCUMENT
    expected = assistance.DEPENDENCY.encode("utf-8")
    if document.read_bytes() != expected:
        raise RuntimeError("The local ChatMD source changed during analysis")
    evidence["savedChatmdBytes"] = document.stat().st_size
    return evidence


def local_conflict(mac, child, output, member, *, width, saved, draft, replaced):
    """Observe a real external write without overwriting the retained draft."""
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    wait(lambda: find(mac, studio.SAVED_EARLIER, "AXStaticText")
         and not find(mac, "Saved to disk.", "AXStaticText")
         and session.field_equals(mac, studio.EDITOR, studio.ROLE, draft),
         "the earlier disk save and exact newer draft", child)
    if member.is_symlink() or member.read_bytes() != saved.encode("utf-8"):
        raise RuntimeError("The selected local file differs from its saved checkpoint")
    member.write_bytes(replaced.encode("utf-8"))
    if member.read_bytes() != replaced.encode("utf-8"):
        raise RuntimeError("The isolated external edit did not reach disk")
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    panel_key(mac, files.SAVE, COMMAND)
    wait(lambda: find(mac, "File changed on disk")
         and session.focused(mac, "Keep editing", "AXButton"),
         "safe focus in the real external-save conflict", child)
    screenshot(mac, output / "external-save-conflict.png", title=TITLE)
    library.press(mac, child, "Back up and reload")
    studio.expect_editor(mac, child, replaced)
    files.action(mac, child, "Restore backed-up draft")
    studio.expect_editor(mac, child, draft)
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    started = monotonic()
    panel_key(mac, files.CLOSE, COMMAND)
    wait(lambda: session.focused(mac, "Keep editing", "AXButton"),
         "safe focus in the real dirty-close review", child)
    screenshot(mac, output / "dirty-close.png", title=TITLE)
    library.press(mac, child, "Keep draft and close")
    wait(lambda: not find(mac, f"Close {member.name}", "AXButton"),
         "detached the selected dirty tab", child)
    close_seconds = monotonic() - started
    started = monotonic()
    files.open_file(mac, child, member.name, narrow=width <= 510)
    studio.expect_editor(mac, child, draft)
    if member.read_bytes() != replaced.encode("utf-8"):
        raise RuntimeError("Closing the draft changed its newer disk backing")
    return {"member": member.name, "diskBytes": member.stat().st_size,
            "closeSeconds": round(close_seconds, 3), "reopenSeconds": round(monotonic() - started, 3)}


def assert_known_pin(mac, child, pin):
    """Match the host's full authorized revision in Conversation Details."""
    if not session.enabled_button(mac, "Close inspector"):
        library.press(mac, child, "Session inspector")
    with session.retained(mac, wait(
            lambda: mac.find(TITLE, f"Pinned revision {pin.revision}", "AXGroup"),
            "the exact authorized Conversation pin", child)):
        pass


def conversation_ready(mac):
    return (session.field_equals(mac, "Message", "AXTextArea", DRAFT)
            and session.transcript_contains(mac, LATEST))


def wait_for_conversation(mac, child, width, ready, description, *, timeout=15):
    """Wait for the expected track, dismissing an actual compact inspector if presented."""
    closing = False

    def track_ready():
        nonlocal closing
        if width <= 540 and session.enabled_button(mac, "Close inspector"):
            if not closing:
                library.press(mac, child, "Close inspector")
                closing = True
            return False
        closing = False
        return ready()

    wait(track_ready, description, child, timeout=timeout)


def selected_scripts(mac, child, output, contents, external, wire, *, admitted_document, server):
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection, utf16

    def caret(text, prefix):
        start = text.index(prefix) + 2
        studio.focus(mac, child, studio.EDITOR, studio.ROLE)
        location = utf16(text[:start])
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
            selector.set(editor, location, 0)
            selector.expect(editor, "", location, 0)
        return len(text[:start].encode("utf-8"))

    def assistance_action(label):
        with session.retained(mac, mac.wait_find(TITLE, "Assistance")) as node:
            mac.perform(node, "AXPress")
        with session.retained(mac, mac.wait_find(TITLE, label)) as node:
            mac.perform(node, "AXPress")

    selector = Selection(mac)
    embedded_call = caret(contents, "decode(Embedded.value)")
    embedded_start = wire.mark()
    assistance_action("Show symbol info")
    wait(lambda: session.transcript_contains(mac, "Checked · embedded · embedded-review"),
         "checked embedded script from the active ChatMD caret", child)
    embedded, embedded_type = wire.embedded_type(
        server=server, document=admitted_document, after=embedded_start, call=embedded_call)
    wait(lambda: session.transcript_contains(mac, embedded_type["display"]["text"]),
         "the exact checked type retained in the symbol menu", child)
    screenshot(mac, output / "named-embedded-symbol.png", title=TITLE)
    panel_key(mac, KEY_ESCAPE)

    caret(contents, f'src="{EXTERNAL_SCRIPT}"')
    external_start = wire.mark()
    assistance_action("Open external script")
    external_bytes = external.read_bytes()
    external_text = external_bytes.decode("utf-8")
    studio.expect_editor(mac, child, external_text)
    tab_label = f"External script {EXTERNAL_SCRIPT}"
    wait(lambda: selected_tab(mac, tab_label)
         and session.transcript_contains(mac, "Read-only script · external · external-review"),
         "the exact verified external source tab", child)
    compiled = wire.selected_script("external", server=server, document=admitted_document,
                                    after=external_start)
    external_sha = sha256(external_bytes).hexdigest()
    assert compiled["sourceDigest"] == external_sha
    read = wire.host_read(member=EXTERNAL_SCRIPT, digest=external_sha, byte_count=len(external_bytes),
                          root=admitted_document["root"], after=external_start)

    call = caret(external_text, "decode(External.value)")
    before = external_text[:external_text.index("decode value")]
    declaration = len(before.encode("utf-8"))
    end = declaration + len(b"decode")
    expected_selection = [utf16(before), utf16("decode")]

    def picked_definition():
        if not selected_tab(mac, tab_label):
            return None
        with session.retained(mac, mac.find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
            if (not editor or not verify_focus(mac, editor) or mac.text(editor, "AXValue") != external_text
                    or mac.text(editor, "AXSelectedText") != "decode"):
                return None
            try:
                selection = selector.read(editor)
            except AssertionError:
                return None
            return selection if selection == expected_selection else None

    definition_start = wire.mark()
    panel_key(mac, assistance.F12)
    picked = wait(picked_definition, "external declaration text, exact selection and focus", child)
    query = wire.external_definition(compiled, server=server, document=admitted_document,
                                     opened_after=external_start,
                                     after=definition_start, call=call, start=declaration, end=end)
    screenshot(mac, output / "named-external-definition.png", title=TITLE)
    library.press(mac, child, f"Close {tab_label}")
    studio.expect_editor(mac, child, contents)
    return {"scriptSelections": {"embedded": embedded, "external": compiled},
            "embeddedSymbol": embedded_type,
            "externalNavigation": {"member": external.name, "sourceDigest": external_sha,
                                   "sourceRead": read, "callByte": call,
                                   "startByte": declaration, "endByte": end,
                                   "utf16Selection": picked, "query": query}}


def named_sources(mac, child, output, width, daemon_root, pin, wire, *, server):
    """Read the granted authored ChatMD and its selected Project closure."""
    from test_canvas import screenshot

    compact = width <= 510
    assert_known_pin(mac, child, pin)
    studio.enter_studio(mac, child, "Review the authoring fixture", expect_pinned_fallback=False)
    library.choose(mac, child, "Studio runtime", HOST)
    wait(lambda: session.field_equals(mac, "Studio runtime", "AXPopUpButton", HOST)
         and find(mac, HOST, "AXGroup"), "authorized named Studio runtime", child)
    studio.reopen_explorer(mac, child, compact=compact)
    library.choose(mac, child, "Source root", "Root 1")
    wait(lambda: session.enabled_button(mac, f"Edit {publication.PROJECT}")
         and session.enabled_button(mac, f"Select Project {publication.PROJECT}"),
         "separate named project edit and selection actions", child)
    document = Path(daemon_root) / "project/authoring.chatmd"
    read_start = wire.mark()
    library.press(mac, child, f"Open {document.name}")
    content = document.read_bytes()
    contents = content.decode("utf-8")
    studio.expect_editor(mac, child, contents)
    admitted_document = wire.host_read(member=document.name, digest=sha256(content).hexdigest(),
                                       byte_count=len(content), after=read_start)
    screenshot(mac, output / "named-chatmd.png", title=TITLE)
    external = document.with_name(EXTERNAL_SCRIPT)
    if not external.is_file():
        raise RuntimeError("The named fixture lacks the authorized external script.")
    scripts = selected_scripts(mac, child, output, contents, external, wire,
                               admitted_document=admitted_document, server=server)
    lease = leases.runtime(mac, child, leases.Probe(mac, child), contents, external.stem,
                            external.name, host=HOST, document=document.name)
    assert sha256(document.read_bytes()).hexdigest() == admitted_document["digest"]
    project_start = wire.mark()
    publication.open_capture(mac, child, compact)
    wait(lambda: find(mac, "Read-only capture", "AXStaticText"),
         "the authorized captured source is read-only", child)
    retained = [] if compact else source_tabs(
        mac, child, document.name, f"Captured {publication.ROOT}")
    if compact and not find(mac, "Project environment", "AXPopUpButton"):
        if find(mac, "Hide Explorer", "AXButton"):
            files.close_pane(mac, child, "Explorer", "Toggle Explorer")
        library.press(mac, child, "Toggle agent definition")
    wait(lambda: session.field_equals(mac, "Project environment", "AXPopUpButton", "Project default"),
         "the selected captured Project environment", child)
    screenshot(mac, output / "named-capture.png", title=TITLE)
    if compact and find(mac, "Hide Agent definition", "AXButton"):
        files.close_pane(mac, child, "Agent definition", "Toggle agent definition")
    return {"hostDocument": document.name, "hostDocumentSha256": admitted_document["digest"],
            "host": HOST, "projectEnvironment": "default", "capturedMember": publication.ROOT,
            "capturedReadOnly": True, "runtimeCompletionLease": lease, "sourceTabs": retained,
            "hostRead": wire.named_source(server=server, document=admitted_document, after=project_start), **scripts}


def save_named_copy(mac, child, output, width, daemon_root):
    """Use the real copy review and reobserve both saved members."""
    from test_canvas import screenshot

    compact = width <= 510
    parent = output / "local-copy-parent"
    parent.mkdir(mode=0o700)
    publication.copy_review(mac, child)
    screenshot(mac, output / "copy-review.png", title=TITLE)
    publication.install_copy(mac, child, parent)
    studio.expect_editor(mac, child, publication.UTILITY_BYTES.decode("utf-8"))
    local = parent / publication.PACKAGE
    remote = Path(daemon_root) / "project"
    expected = {publication.PROJECT, publication.ROOT, publication.UTILITY,
                "packages/utility/utility.project.json"}
    actual = {str(path.relative_to(local)) for path in local.rglob("*") if path.is_file()}
    if actual != expected:
        raise RuntimeError(f"Working copy did not preserve the exact project closure: {actual}")
    before = {member: digest(remote / member) for member in sorted(expected)}
    if any(digest(local / member) != sha for member, sha in before.items()):
        raise RuntimeError("Working copy bytes differ from the captured Project closure")
    publication.save(mac, child, local / publication.UTILITY, publication.EDITED_UTILITY)
    publication.local_root(mac, child, compact)
    studio.expect_editor(mac, child, publication.ROOT_BYTES.decode("utf-8"))
    publication.save(mac, child, local / publication.ROOT, publication.EDITED_ROOT)
    retained = [] if compact else source_tabs(mac, child, publication.UTILITY, publication.ROOT)
    if any(digest(remote / member) != sha for member, sha in before.items()):
        raise RuntimeError("Saving the working copy changed the remote captured project")
    screenshot(mac, output / "named-working-copy-saved.png", title=TITLE)
    return local, {"originalMembers": before, "sourceTabs": retained,
                   "savedMembers": {member: digest(local / member) for member in sorted(expected)}}


def recover_original_send(mac, child, output, path, pin, control, send_fault):
    from test_canvas import screenshot

    original, = send_fault.sends()
    assert original["replyLost"] and original["session"] == pin.session and original["text"] == HISTORY
    assert original["key"] and original["historyId"] and original["operationId"]
    inspector_open = session.enabled_button(mac, "Close inspector")
    if not inspector_open:
        library.press(mac, child, "Session inspector")
    press_tab(mac, "Recovery")

    def original_card(title):
        return selected_tab(mac, "Recovery") and all(
            find(mac, label, "AXStaticText") for label in (title, "Host", HOST, "Request", original["key"]))

    wait(lambda: original_card("Send outcome unknown")
         and session.enabled_button(mac, "Check receipt"), "the exact Send remains pending in Recovery", child)
    screenshot(mac, output / "named-send-uncertain.png", title=TITLE)
    library.press(mac, child, "Check receipt")
    wait(lambda: send_fault.receipts() and original_card("Message accepted")
         and find(mac, "The host recorded the original message in this conversation.", "AXStaticText")
         and not find(mac, "Check receipt", "AXButton"), "the original committed Send receipt", child)
    recovered, = send_fault.receipts()
    assert recovered == {"key": original["key"], "historyId": original["historyId"],
                         "hostStatus": "committed", "deliveredStatus": "committed"}
    # The first Send is older than all 33 streamed responses. Show message needs
    # the exact occurrence in the current authorized projection.
    assert not find(mac, "Show message", "AXButton"), "Recovery offered a message outside the live window"
    completed = terminal(path, pin, control, child, name="authoring-original-send-terminal.json")
    assert [(event["kind"], event["payload"]["id"]) for event in completed["events"]] == [
        ("operation.started", original["operationId"]), ("operation.completed", original["operationId"])
    ], "The original Send did not complete exactly one operation"
    assert set(provider_requests(path)) == {"provider-request-1"}
    assert send_fault.sends() == [original], "Receipt recovery retried Send"
    screenshot(mac, output / "named-send-recovered.png", title=TITLE)
    if inspector_open:
        press_tab(mac, "Details")
        wait(lambda: selected_tab(mac, "Details"), "the original Conversation Details", child)
    else:
        library.press(mac, child, "Close inspector")
    return {**recovered, "session": original["session"], "operationId": original["operationId"],
            "completionSequence": completed["events"][-1]["sequence"]}


def named_turns(mac, child, output, path, pin, control, *, send_fault=None):
    from test_canvas import screenshot

    def submit(number, text):
        name = f"provider-request-{number}"
        admission = path / name
        assert not admission.exists()
        session.set_field(mac, "Message", "AXTextArea", text)
        library.press(mac, child, "Send")
        wait(admission.is_file, f"the named provider admitted turn {number}", child)
        assert list(request_users(provider_requests(path)[name]))[-1] == text

    started = monotonic()
    submit(1, HISTORY)
    if send_fault is not None:
        wait(lambda: send_fault.sends() and (find(mac, "Message outcome unknown")
             or find(mac, "Send outcome unknown") or session.enabled_button(mac, "Reconnect")),
             "the committed Send lost its reply", child)
        if session.enabled_button(mac, "Reconnect"):
            library.press(mac, child, "Reconnect")
    wait(lambda: session.transcript_contains(mac, LATEST)
         and session.transcript_contains(mac, "Turn completed"),
         "numbered output from the actual named streaming turn", child)
    stream_seconds = monotonic() - started
    recovered = (recover_original_send(mac, child, output, path, pin, control, send_fault)
                 if send_fault is not None else None)
    screenshot(mac, output / "named-history-tail.png", title=TITLE)
    session.scroll_to_history_controls(mac, child, "Load older history")
    assert not session.transcript_contains(mac, OLDEST)
    library.press(mac, child, "Load older history")
    wait(lambda: session.enabled_button(mac, "Jump to latest")
         and session.transcript_contains(mac, OLDEST),
         "an independent, bounded page of earlier authoring output", child)
    assert not session.transcript_contains(mac, LATEST)
    screenshot(mac, output / "named-history-older.png", title=TITLE)
    library.press(mac, child, "Jump to latest")
    wait(lambda: session.transcript_contains(mac, LATEST)
         and not session.enabled_button(mac, "Jump to latest"), "the restored tail", child)
    holding_since = monotonic()
    submit(2, CANCEL)
    return NamedTurns(recovered, stream_seconds, holding_since)


def running_named_capture(path, pin, control, child, *, name):
    data = read_session_state(path, pin, control, child, name=name)
    summary = data["session"]
    events = data["events"]
    assert [event["kind"] for event in events] == [
        "operation.started", "operation.completed", "operation.started"
    ], events
    first, completed, held = [event["payload"]["id"] for event in events]
    assert first == completed and first != held
    operation = summary["active_operation"]
    assert summary["observed_state"] == {"type": "running_turn", "operation_id": held}
    assert operation["id"] == held and operation["state"]["type"] == "running"
    assert operation["generation"] == summary["generation"] == events[2]["payload"]["generation"]
    assert operation["kind"] == {"type": "turn", "reason": "user_submit"}
    requests = provider_requests(path)
    assert set(requests) == {"provider-request-1", "provider-request-2"}
    assert list(request_users(requests["provider-request-2"]))[-1] == CANCEL
    assert not (path / "release-2").exists(), "The original provider request was released early"
    return {"session": pin.session, "principal": pin.principal, "revision": pin.revision,
            "operation": held, "generation": operation["generation"],
            "completedOperation": first, "startedSequence": events[2]["sequence"],
            "providerRequestSha256": digest(path / "provider-request-2")}


def cancel_named_turn(mac, child, output, path, pin, control, turns, *, send_fault=None, capture=None):
    from test_canvas import screenshot

    library.press(mac, child, "Cancel operation")
    wait(lambda: session.transcript_contains(mac, "Turn cancelled")
         and not session.enabled_button(mac, "Cancel operation"),
         "the exact held Conversation operation cancelled", child)
    held_seconds = monotonic() - turns.holding_since
    screenshot(mac, output / "named-turn-cancelled.png", title=TITLE)
    (path / "release-2").touch(exist_ok=False)
    observed = terminal(path, pin, control, child, name="authoring-terminal-before.json")
    events = observed["events"]
    assert [event["kind"] for event in events] == [
        "operation.started", "operation.completed", "operation.started", "operation.cancelled"
    ], events
    first, completed, second, cancelled = [event["payload"]["id"] for event in events]
    assert first == completed and second == cancelled and first != second
    assert set(provider_requests(path)) == {"provider-request-1", "provider-request-2"}
    if capture is not None:
        assert (first, second, events[2]["sequence"]) == (
            capture["completedOperation"], capture["operation"], capture["startedSequence"])
        assert observed["session"]["generation"] == capture["generation"]
        assert events[3]["payload"]["generation"] == capture["generation"]
        assert digest(path / "provider-request-2") == capture["providerRequestSha256"]
    recovered = turns.recovered_send
    if recovered is not None:
        wait(lambda: len(send_fault.sends()) == 2, "the two exact named Send responses", child)
        sent, cancelled_send = send_fault.sends()
        assert recovered["operationId"] == first and cancelled_send["operationId"] == second
        assert recovered["completionSequence"] == events[1]["sequence"]
        assert not cancelled_send["replyLost"] and cancelled_send["session"] == pin.session
        assert cancelled_send["text"] == CANCEL and cancelled_send["key"] != sent["key"]
    return observed, {"completedOperation": first, "cancelledOperation": second,
                      "recoveredSend": recovered,
                      "older": OLDEST, "latest": LATEST, "providerCalls": 2,
                      "streamSeconds": round(turns.stream_seconds, 3),
                      "heldSecondsThroughCancel": round(held_seconds, 3)}


def set_named_draft(mac, child):
    session.set_field(mac, "Message", "AXTextArea", DRAFT)
    wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT),
         "the private Conversation draft", child)


def local_edits(mac, child, output, width, workspace):
    from test_canvas import screenshot

    started = monotonic()
    local = local_source(mac, child, output, width, workspace)
    local["openAndAssistanceSeconds"] = round(monotonic() - started, 3)
    if width > 510:
        bounded = workspace / "oversized.chatml"
        count = bounded.stat().st_size
        assert count == 256 * 1024 + 1
        before = digest(bounded)
        assert not find(mac, studio.LOCAL_FILE_LIMIT, "AXStaticText")
        library.press(mac, child, f"Open {bounded.name}")
        wait(lambda: find(mac, studio.LOCAL_FILE_LIMIT, "AXStaticText"),
             "the working copy refused the oversized source", child)
        studio.expect_editor(mac, child, assistance.APPROXIMATE)
        assert not find(mac, bounded.name, studio.TAB_ROLE)
        assert digest(bounded) == before
        screenshot(mac, output / "local-document-bound.png", title=TITLE)
        local["documentBound"] = {"bytes": count, "unchanged": before}
    member = workspace / analysis.DOCUMENT
    saved = assistance.DEPENDENCY + "<!-- authoring save -->\r\n"
    publication.save(mac, child, member, saved)
    assert member.read_bytes() == saved.encode("utf-8")
    local["reobserved"] = digest(member)
    screenshot(mac, output / "local-reobserved.png", title=TITLE)
    draft = saved + "<!-- newer retained draft é 😀 -->\r\n"
    files.editor_text(mac, draft)
    local["conflict"] = local_conflict(
        mac, child, output, member, width=width, saved=saved, draft=draft,
        replaced=saved + "<!-- actual external overwrite -->\r\n"
    )
    local["sourceKinds"] = files.exercise_source_kinds(mac, child, output, width, workspace)
    if width > 510:
        local["sourceTabs"] = source_tabs(mac, child, analysis.ENTRY, analysis.DOCUMENT)
    return local


def reveal_dock_action(mac, child, panel, label, *, locate=None):
    from test_gallery import element_rect

    with session.retained(mac, mac.wait_find(TITLE, panel, "AXGroup")) as node:
        left, top, width, height = viewport = element_rect(mac, node)
    with session.retained(mac, mac.wait_find(TITLE, HOST, "AXGroup")) as status:
        _, footer_top, _, _ = element_rect(mac, status)
    if not (width > 0 and height > 0 and top + height <= footer_top + 1):
        raise RuntimeError(f"{panel} viewport {viewport} exceeds the Studio footer at {footer_top}")

    if locate is None:
        def locate():
            return mac.find(TITLE, label, "AXButton")

    def action_rect():
        with session.retained(mac, locate()) as node:
            return element_rect(mac, node) if node else None

    def visible(rect):
        x, y, w, h = rect
        return (w > 0 and h > 0 and left - 1 <= x and x + w <= left + width + 1
                and top - 1 <= y and y + h <= top + height + 1)

    with session.retained(mac, wait(locate, f"the {panel} action {label}", child)) as action:
        with suppress(RuntimeError):
            mac.perform(action, "AXScrollToVisible")
    before = wait(action_rect, f"the {panel} action {label}", child)
    wheel_delta = None
    if not visible(before):
        _, y, _, h = before
        point = (left + width / 2, top + height / 2)
        wheel_delta = round(point[1] - (y + h / 2))
        session.scroll_owned(mac, point, wheel_delta)

    def revealed():
        rect = action_rect()
        return rect if rect and visible(rect) else None

    try:
        action = wait(revealed, f"the fully visible {label} in {panel}", child)
    except RuntimeError as error:
        raise RuntimeError(
            f"{label} bounds {action_rect()} after {before}, {panel} viewport {viewport}, "
            f"Studio footer starts at {footer_top}"
        ) from error
    return {"viewport": viewport, "footerTop": footer_top, "before": before, "action": action,
            "wheelDelta": wheel_delta}


def trace_source_link(mac, label, location):
    def matching(node):
        values, children = mac.node_values(node)
        try:
            if (values[0] == "AXButton" and label in values[1:]
                    and (location in values[1:] or mac.text(node, "AXHelp") == location)):
                return [mac.retain(node)]
            return [target for child in children for target in matching(child)]
        finally:
            for child in children:
                mac.release(child)

    with session.retained(mac, mac.find(TITLE, "Trace events and controls", "AXGroup")) as panel:
        if not panel:
            return None
        links = matching(panel)
    if len(links) > 1:
        for link in links:
            mac.release(link)
        raise RuntimeError(f"Multiple trace events expose the full location {location}")
    return links[0] if links else None


def open_trace_source_by_pointer(mac, child, link, viewport):
    from test_gallery import GalleryMouse, element_rect

    rect = element_rect(mac, link)
    with session.retained(mac, mac.window(TITLE)) as window:
        assert window and assistance.contains_rect(element_rect(mac, window), rect), rect
    assert assistance.contains_rect(viewport, rect), rect
    x, y, width, height = rect
    center = x + width / 2, y + height / 2
    mouse = GalleryMouse(mac)
    assistance.require_pointer_owner(mac, child.pid, center)
    mouse.send(5, center)
    mouse.send(1, center)
    try:
        wait(lambda: verify_focus(mac, link), "physical focus on the exact trace link", child, timeout=2)
    finally:
        mouse.send(2, center)


def verify_published_runs(mac, child, output, local, wire):
    from test_canvas import screenshot
    from test_macos_text_selection import Selection, utf16

    word = "Imported"
    start = utf16(publication.NEWER[:publication.NEWER.index(word)])
    selector = Selection(mac)
    with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
        selector.set(editor, start, utf16(word))
        selector.expect(editor, word, start, utf16(word))
    library.press(mac, child, "Run & test")
    wait(lambda: session.enabled_button(mac, "Run check")
         and find(mac, "Draft edits excluded"), "published capture Check with a newer draft", child)
    before_check = wire.mark()
    library.press(mac, child, "Run check")
    wait(lambda: session.enabled_button(mac, "View receipt") and find(mac, "Passed"),
         "the real compiler receipt", child)
    library.press(mac, child, "View receipt")
    check, basis = wait(lambda: testing.receipt_sheet(mac), "the exact Check receipt and revision", child)
    checked = wait(lambda: wire.testing_receipt("check", basis, after=before_check),
                   "the terminal Check for the verified publication", child)
    assert checked["command"] == check
    assert find(mac, "Check receipt") and not session.enabled_button(mac, "View trace")
    screenshot(mac, output / "check.png", title=TITLE)
    library.press(mac, child, "Done")
    wait(lambda: find(mac, f"Published {basis[:12]} · verified"),
         "verified authoring revision retained in Testing", child)
    library.activate(mac, "Fixture", testing.RADIO)
    library.press(mac, child, "Configure fixture…")
    session.set_field(mac, testing.INPUT, "AXTextArea", testing.FIXTURE_INPUT)
    wait(lambda: session.field_equals(mac, testing.INPUT, "AXTextArea", testing.FIXTURE_INPUT),
         "the deterministic fixture input", child)
    library.press(mac, child, "Apply input")
    before_fixture = wire.mark()
    library.press(mac, child, "Run fixture")
    fixture_input = json.loads(testing.FIXTURE_INPUT)
    execution = wait(lambda: wire.testing_receipt("fixture_run", basis, after=before_fixture,
                                                 fixture_input=fixture_input),
                     "the terminal Fixture for the verified publication", child)
    fixture = execution["command"]
    assert fixture != check and execution["route"] == checked["route"]

    wait(lambda: session.enabled_button(mac, "View trace"), "the Fixture result action", child)
    fixture_action = reveal_dock_action(mac, child, "Testing results and controls", "View trace")
    wait(lambda: testing.receipt_row(mac, basis, command=fixture) == fixture and find(mac, "Passed"),
         "the separate matching native Fixture result", child)
    screenshot(mac, output / "fixture-result.png", title=TITLE)
    library.pointer_press(mac, child, "View trace")
    badge = sha256(fixture.encode("utf-8")).hexdigest()[:8]
    label = f"{badge} · Fixture · {basis[:8]}"

    def trace_selected(page_number):
        with session.retained(mac, mac.find(TITLE, "Execution receipt", "AXPopUpButton")) as node:
            return node and mac.text(node, "AXValue") == label and find(mac, f"Page {page_number}")

    wait(lambda: trace_selected(1), "the exact Fixture trace selected by its receipt", child)
    screenshot(mac, output / "fixture-trace.png", title=TITLE)
    for page_number in range(1, 9):
        wait(lambda: find(mac, f"Page {page_number}"), "the mounted Fixture trace page", child)
        wire_trace = wire.trace("Fixture", label, fixture=execution)
        sites = [site for site in wire_trace["sites"] if site["source"]["member"] == publication.ROOT]
        if sites:
            break
        if page_number == 8 or not session.enabled_button(mac, "Next trace page"):
            raise RuntimeError("The actual Fixture trace did not expose an authored Project site")
        reveal_dock_action(mac, child, "Trace events and controls", "Next trace page")
        library.press(mac, child, "Next trace page")
    site = sites[0]
    saved_file = local / publication.ROOT
    saved = saved_file.read_bytes()
    assert digest(saved_file) == site["digest"]
    assert 0 <= site["start_byte"] < site["end_byte"] <= len(saved)
    source_label = f"{saved_file.name}:{site['start_line']}:{site['start_column'] + 1}"
    location = (f"{publication.ROOT}:{site['start_line']}:{site['start_column'] + 1} · UTF-8 bytes "
              f"{site['start_byte']}–{site['end_byte']}")

    def locate():
        return trace_source_link(mac, source_label, location)

    source_action = reveal_dock_action(mac, child, "Trace events and controls", source_label, locate=locate)
    focus_return = []
    with session.retained(mac, wait(locate, "the exact Fixture source event", child)) as source_link:
        for activation, capture in (("pointer", "exact-captured-source.png"),
                                    ("focused-ax", "exact-captured-source-ax.png")):
            start_read = wire.mark()
            if activation == "pointer":
                open_trace_source_by_pointer(mac, child, source_link, source_action["viewport"])
            else:
                # The previous dismissal must have left native focus on this exact node.
                assert verify_focus(mac, source_link)
                mac.perform(source_link, "AXPress")
            wait(lambda: find(mac, "Captured source") and session.focused(mac, "Done", "AXButton"),
                 "the authorized excerpt opens with Done focused", child)
            assert session.transcript_contains(mac, location)
            reads = wire.reports(SOURCE_READ, after=start_read)
            assert any(read["context"] == execution["route"]["expected"]
                       and read["source"] == site["source"] and read["digest"] == site["digest"]
                       and read["bytes"] == len(saved) for read in reads)
            screenshot(mac, output / capture, title=TITLE)
            library.press(mac, child, "Done")
            wait(lambda: not find(mac, "Captured source") and verify_focus(mac, source_link),
                 f"{activation} excerpt returns focus to trace event {site['sequence']}", child)
            assert trace_selected(page_number)
            focus_return.append(activation)
    studio.expect_editor(mac, child, publication.NEWER)
    with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
        overlay_selection = selector.expect(editor, word, start, utf16(word))
        overlay = sha256(mac.text(editor, "AXValue").encode("utf-8")).hexdigest()
    assert saved_file.read_bytes() == saved
    assert overlay != site["digest"]
    return {"check": check, "fixture": fixture, "basis": basis, "overlaySha256": overlay,
            "overlaySelection": overlay_selection, "fixtureTrace": wire_trace, "exactSource": site,
            "fixtureActionGeometry": fixture_action, "sourceActionGeometry": source_action,
            "sourceFocusReturn": focus_return}


def verify_post_repl_fixture(mac, child, output, local, daemon_root, wire, runs, repl, tabs):
    from test_canvas import screenshot
    from test_gallery import element_rect
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Geometry, Selection, utf16

    composer = studio_repl.COMPOSER
    draft = studio_repl.DRAFT
    location, length = studio_repl.DRAFT_RANGE
    selector = Selection(mac)
    opener = "Configure fixture…"
    seventh = f"Edit {publication.PROJECT}"
    saved = local / publication.ROOT
    saved_digest = digest(saved)
    assert len(set(tabs)) == 6

    overlay = runs["overlaySelection"]

    def select_source(location, length, text):
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as source:
            selector.set(source, location, length)
            selector.expect(source, text, location, length)

    def source_viewport():
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as source:
            x, y, width, height = bounds = element_rect(mac, source)
            position = Geometry(mac, source).at_point(x + min(55, width / 3), y + min(55, height / 3))
        return {"bounds": bounds, "topSampleUtf16": position["location"]}

    def retained(source_text):
        wait(lambda: studio_repl.instance(mac) == repl["identity"]
             and session.field_equals(mac, composer, "AXTextField", draft)
             and session.transcript_contains(mac, "Task succeeded 8"),
             "the same REPL, unsent draft and settled Task", child)
        assert studio_repl.composer_count(mac) == 1
        studio.expect_editor(mac, child, source_text)
        with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as source:
            source_selection = selector.expect(source, overlay["text"], *overlay["range_utf16"])
        with session.retained(mac, mac.wait_find(TITLE, composer, "AXTextField")) as field:
            repl_selection = selector.expect(field, draft[location:location + length], location, length)
        assert digest(saved) == saved_digest
        return {"identity": studio_repl.instance(mac), "draftSelection": repl_selection,
                "sourceSelection": source_selection, "savedSourceSha256": saved_digest,
                "completedTask": "Task succeeded 8"}

    def at_capacity():
        assert not find(mac, SOURCE_TAB_LIMIT, "AXStaticText")
        assert not find(mac, publication.PROJECT, studio.TAB_ROLE)
        library.press(mac, child, seventh)
        wait(lambda: find(mac, SOURCE_TAB_LIMIT, "AXStaticText"),
             "the source tab limit refuses a seventh document with the real REPL active", child)
        assert not find(mac, publication.PROJECT, studio.TAB_ROLE)
        source_tabs(mac, child, publication.UTILITY, publication.ROOT)
        library.activate(mac, publication.UTILITY, studio.TAB_ROLE)
        wait(lambda: selected_tab(mac, publication.UTILITY), "the retained utility tab", child)
        library.activate(mac, publication.ROOT, studio.TAB_ROLE)
        wait(lambda: selected_tab(mac, publication.ROOT) and not find(mac, SOURCE_TAB_LIMIT, "AXStaticText"),
             "the retained source tab clears the admission message", child)

    provider_admissions = set(provider_requests(daemon_root))
    checkpoint = wire.mark()
    assert selected_tab(mac, "REPL")
    if not find(mac, "Hide Explorer", "AXButton"):
        library.press(mac, child, "Toggle Explorer")
    if not session.enabled_button(mac, seventh):
        library.press(mac, child, "Up to parent folder")
    at_capacity()
    original = retained(publication.NEWER)
    # Long enough to move the viewport without touching the saved or published source.
    scrollable_draft = publication.NEWER + "(*\n" + "".join(
        f"   retained viewport line {line:02d}\n" for line in range(48)) + "*)\n"
    files.editor_text(mac, scrollable_draft)
    studio.expect_editor(mac, child, scrollable_draft)
    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    marker = scrollable_draft.index("newer local draft")
    select_source(utf16(scrollable_draft[:marker]), 0, "")
    panel_key(mac, files.KEY_X)
    edited = scrollable_draft[:marker] + "x" + scrollable_draft[marker:]
    studio.expect_editor(mac, child, edited)
    select_source(*overlay["range_utf16"], overlay["text"])
    unscrolled = source_viewport()
    x, y, width, height = unscrolled["bounds"]
    session.scroll_owned(mac, (x + width / 2, y + min(80, height / 2)), -270)
    viewport = wait(
        lambda: (sample if (sample := source_viewport())["topSampleUtf16"]
                 > unscrolled["topSampleUtf16"] + 180 else None),
        "the source viewport moves before opening Fixture Setup", child)
    before = retained(edited)
    assert before == original
    evidence = {"sourceTabs": tabs, "seventhRejected": publication.PROJECT,
                "before": before, "basis": runs["basis"], "unscrolledViewport": unscrolled,
                "beforeViewport": viewport}
    write_json(output / "post-repl-fixture-before.json", evidence)

    library.activate(mac, "Testing", testing.RADIO)
    wait(lambda: selected_tab(mac, "Testing") and find(mac, f'Published {runs["basis"][:12]} · verified')
         and not find(mac, composer, "AXTextField"), "Testing with the retained REPL hidden", child)
    if not selected_tab(mac, "Fixture"):
        library.activate(mac, "Fixture", testing.RADIO)
    studio.focus(mac, child, opener, "AXButton")
    library.press(mac, child, opener)
    wait(lambda: find(mac, "Configure fixture") and session.enabled_button(mac, "Cancel")
         and session.field_equals(mac, testing.INPUT, "AXTextArea", testing.FIXTURE_INPUT),
         "the configured Fixture sheet above all retained editors", child)
    screenshot(mac, output / "post-repl-fixture-sheet.png", title=TITLE)
    library.press(mac, child, "Cancel")
    wait(lambda: not find(mac, testing.INPUT, "AXTextArea") and session.focused(mac, opener, "AXButton")
         and session.enabled_button(mac, "Run fixture"), "Cancel returns to configured Fixture", child)

    library.activate(mac, "REPL", studio_repl.RADIO)
    wait(lambda: selected_tab(mac, "REPL") and find(mac, "Open REPL as tab", "AXButton"),
         "the original docked REPL after dismissing Fixture Setup", child)
    after = retained(edited)
    assert before == after
    after_viewport = source_viewport()
    assert all(abs(a - b) <= 2 for a, b in zip(viewport["bounds"], after_viewport["bounds"])), (
        viewport, after_viewport)
    assert abs(viewport["topSampleUtf16"] - after_viewport["topSampleUtf16"]) < 20, (viewport, after_viewport)
    at_capacity()
    assert after == retained(edited)

    studio.focus(mac, child, studio.EDITOR, studio.ROLE)
    panel_key(mac, studio.UNDO, COMMAND)
    studio.expect_editor(mac, child, scrollable_draft)
    files.editor_text(mac, publication.NEWER)
    studio.expect_editor(mac, child, publication.NEWER)
    select_source(*overlay["range_utf16"], overlay["text"])
    assert retained(publication.NEWER) == original
    assert not any(wire.reports(method, after=checkpoint) for method in (TESTING_SUBMIT, *TASK_RECEIPTS))
    assert set(provider_requests(daemon_root)) == provider_admissions
    screenshot(mac, output / "post-repl-fixture-return.png", title=TITLE)
    return {**evidence, "after": after, "afterViewport": after_viewport, "nativeUndo": True,
            "fixtureInputRetained": True,
            "focusReturned": True, "testingTaskAndProviderAdmissionsUnchanged": True}


def reconnect(mac, child, output, set_online, pins, pin, *, cut_link, width):
    from test_canvas import screenshot

    def fenced():
        return (session.enabled_button(mac, "Reconnect")
                and not find(mac, "Message", "AXTextArea")
                and not session.transcript_contains(mac, LATEST))

    def ready():
        return conversation_ready(mac)

    checkpoint = pins.checkpoint()
    if cut_link:
        set_online(False)
    wait_for_conversation(mac, child, width, fenced,
                          "real connection loss fences the exact named Conversation", timeout=30)
    library.press(mac, child, "Manage connection")
    wait(lambda: session.transcript_contains(mac, HOST)
         and session.enabled_button(mac, "Forget profile"),
         "the original saved runtime in Manage connection", child)
    image = "manage-named-connection.png" if cut_link else "manage-publish-grant.png"
    screenshot(mac, output / image, title=TITLE)
    library.in_sidebar(mac, child, "Go back")
    wait_for_conversation(mac, child, width, fenced, "return to the original fenced route")
    set_online(True)
    library.press(mac, child, "Reconnect")
    wait_for_conversation(mac, child, width, ready,
                          "same named Conversation and draft after reconnect", timeout=30)
    assert_known_pin(mac, child, pin)
    pins.unchanged_after(checkpoint)
    image = "named-reconnected.png" if cut_link else "publish-grant-reconnected.png"
    screenshot(mac, output / image, title=TITLE)
    wait_for_conversation(mac, child, width, ready, "the original Conversation after reading its pin")


def quit_confirmed(mac, child, output):
    from test_canvas import screenshot
    from test_agent_chat import Mac

    assert session.field_equals(mac, "Message", "AXTextArea", DRAFT)
    session.dock_quit(Mac, Path(child.args[0]), child)
    wait(lambda: session.transcript_contains(mac, "Quit with unsaved drafts?")
         and session.focused(mac, "Keep OChat open", "AXButton"),
         "the fixture-owned quit review and safe focus", child)
    screenshot(mac, output / "quit-draft-review.png", title=TITLE)
    library.press(mac, child, session.DISCARD_DRAFTS_AND_QUIT)
