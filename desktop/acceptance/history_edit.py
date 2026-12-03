"""Exercise save-only history editing and explicit continuation in the packaged app."""

import session


def qualify(mac, child, arrivals, run_dir):
    from library import press
    from test_canvas import screenshot

    prefix = "Keep the earlier user message."
    target = "Replace this saved instruction."
    updated = "Revised instruction for cafés 🧪.\nUse the saved text."
    suffix = "The reply that should leave the active history."
    draft = "Keep this unsent composer draft."
    edit = "Edit saved message: " + target

    def complete(stream, text):
        try:
            stream.perform(lambda s: (s.message(text, finalize=True), s.complete()))
        finally:
            stream.perform(None)
        session.wait(lambda: stream.finished.is_set() and session.transcript_contains(mac, text),
                     "completed canonical assistant reply", child)
        assert stream.error is None

    complete(session.send_message(mac, child, arrivals, prefix), "Earlier answer stays.")
    complete(session.send_message(mac, child, arrivals, target), suffix)
    session.set_field(mac, "Message", "AXTextArea", draft)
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
    session.wait(lambda: session.enabled_button(mac, "Continue saved history")
                 and session.transcript_contains(mac, "Revised instruction")
                 and session.transcript_contains(mac, "Earlier answer stays.")
                 and not session.transcript_contains(mac, suffix)
                 and not session.transcript_contains(mac, target)
                 and session.find(mac, "Edited")
                 and session.field_equals(mac, "Message", "AXTextArea", draft),
                 "save-only canonical readback with the earlier prefix and original draft", child)
    assert arrivals.empty()
    screenshot(mac, run_dir / "saved-history.png", title=session.TITLE)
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
    return {"saveOnlyPreservesPrefix": True, "providerCallsDuringSave": 0,
            "explicitContinuationRequests": 1, "draftAndCancelPreserved": True}
