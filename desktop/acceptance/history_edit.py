"""Exercise save-only history editing and explicit continuation in the packaged app."""

import session


def qualify(mac, child, arrivals, run_dir):
    from library import press
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection, utf16

    prefix = "Keep the earlier user message."
    target = "Replace this saved instruction for cafés 🧪."
    updated = "Revised instruction for cafés 🧪.\nUse the saved text."
    suffix = "The reply that should leave the active history."
    draft = "👋 Keep this unsent café draft."
    edit = "Edit saved message: " + target

    def complete(stream, text):
        try:
            stream.perform(lambda s: (s.message(text, finalize=True), s.complete()))
        finally:
            stream.perform(None)
        session.wait(stream.finished.is_set, "the provider finished the assistant reply", child)
        assert stream.error is None
        session.reveal_in_timeline(mac, child, lambda: session.transcript_contains(mac, text),
                                   "the completed canonical assistant reply", -1)

    complete(session.send_message(mac, child, arrivals, prefix), "Earlier answer stays.")
    complete(session.send_message(mac, child, arrivals, target), suffix)
    copy = "Copy message to draft: " + target
    selection = Selection(mac)

    def copied(expected):
        press(mac, child, copy)
        session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", expected)
                     and session.focused(mac, "Message", "AXTextArea"),
                     "the exact saved text in the focused draft", child)
        with session.retained(mac, mac.wait_find(session.TITLE, "Message", "AXTextArea")) as editor:
            assert selection.read(editor) == [utf16(expected), 0]

    def undo(expected):
        panel_key(mac, 6, session.COMMAND)  # Cmd-Z.
        session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", expected),
                     "one Undo restores the original draft", child)

    session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", ""),
                 "the second admitted send has cleared its composer", child)
    copied(target)
    undo("")
    selected = "café"
    start = utf16(draft[:draft.index(selected)])
    length = utf16(selected)
    session.set_field(mac, "Message", "AXTextArea", draft)
    # AX resolves the UTF-16 range against its current text snapshot.
    session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", draft)
                 and session.focused(mac, "Message", "AXTextArea"),
                 "the exact seeded draft in the focused composer before selecting", child)
    with session.retained(mac, mac.wait_find(session.TITLE, "Message", "AXTextArea")) as editor:
        selection.set(editor, start, length)
        selection.expect(editor, selected, start, length)
    copied(draft + "\n\n" + target)
    screenshot(mac, run_dir / "copied-message-to-draft.png", title=session.TITLE)
    undo(draft)
    with session.retained(mac, mac.wait_find(session.TITLE, "Message", "AXTextArea")) as editor:
        selection.expect(editor, selected, start, length)
    assert session.transcript_contains(mac, target) and session.transcript_contains(mac, suffix)
    assert arrivals.empty()
    press(mac, child, edit)
    session.wait(lambda: session.field_equals(mac, "Saved message text", "AXTextArea", target)
                 and session.transcript_contains(mac, "1 later entry"), "edit basis and consequence", child)
    screenshot(mac, run_dir / "edit-sheet.png", title=session.TITLE)
    press(mac, child, "Cancel")
    session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", draft)
                 and session.transcript_contains(mac, suffix), "cancel preserves draft and history", child)
    press(mac, child, edit)
    session.set_field(mac, "Saved message text", "AXTextArea", updated)
    press(mac, child, "Save edit")
    session.wait(lambda: session.transcript_contains(mac, "Revised instruction")
                 and session.transcript_contains(mac, "Earlier answer stays.")
                 and not session.transcript_contains(mac, suffix)
                 and not session.transcript_contains(mac, target)
                 and session.find(mac, "Edited")
                 and session.field_equals(mac, "Message", "AXTextArea", draft),
                 "save-only canonical readback with the earlier prefix and original draft", child)
    assert arrivals.empty()
    screenshot(mac, run_dir / "saved-history.png", title=session.TITLE)
    session.scroll_to_history_controls(mac, child, "Continue saved history")
    press(mac, child, "Continue saved history")
    stream = session.await_request(arrivals, child)
    try:
        assert stream.number == 3, stream.number
        assert list(stream.user_messages()) == [prefix, updated], list(stream.user_messages())
        assert suffix not in str(stream.body) and draft not in str(stream.body)
    except Exception:
        stream.perform(None)
        raise
    complete(stream, "Continued from the saved revision.")
    assert arrivals.empty()
    assert session.field_equals(mac, "Message", "AXTextArea", draft)
    session.set_field(mac, "Message", "AXTextArea", "")
    return {"copyEmptyDraft": True, "copyRestoresDraftAndSelectionWithOneUndo": True,
            "providerCallsDuringCopy": 0,
            "saveOnlyPreservesPrefix": True, "providerCallsDuringSave": 0,
            "explicitContinuationRequests": 1, "draftAndCancelPreserved": True}
