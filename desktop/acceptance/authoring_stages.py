"""Checked source and working-copy steps for a single installed Studio run."""

from pathlib import Path

import library
import session
import studio_assistance as assistance
import studio_files as files
import studio_publication as publication
import studio_workspace as studio
from smoke import COMMAND, TITLE, find, wait


def local_source(mac, child, output, width, workspace, *, ime):
    from studio_analysis import DOCUMENT

    assistance.open_project(mac, child, width, workspace)
    evidence = assistance.exercise_assistance(mac, child, output, width, workspace, ime=ime)
    document = workspace / DOCUMENT
    expected = assistance.DEPENDENCY.encode("utf-8")
    if document.read_bytes() != expected:
        raise RuntimeError("The local ChatMD source changed during analysis")
    evidence["savedChatmdBytes"] = document.stat().st_size
    return evidence


def local_conflict(mac, child, output, member, *, width, saved, draft, replaced):
    """Observe a real external write without overwriting the retained draft."""
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    if member.is_symlink() or member.read_bytes() != saved.encode("utf-8"):
        raise RuntimeError("The selected local file differs from its saved checkpoint")
    studio.expect_editor(mac, child, draft)
    wait(lambda: find(mac, "Unsaved draft", "AXStaticText"),
         "the document observer's exact unsaved revision", child)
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
    panel_key(mac, files.CLOSE, COMMAND)
    wait(lambda: session.focused(mac, "Keep editing", "AXButton"),
         "safe focus in the real dirty-close review", child)
    screenshot(mac, output / "dirty-close.png", title=TITLE)
    library.press(mac, child, "Keep draft and close")
    wait(lambda: not find(mac, f"Close {member.name}", "AXButton"),
         "detached the selected dirty tab", child)
    files.open_file(mac, child, member.name, narrow=width <= 510)
    studio.expect_editor(mac, child, draft)
    if member.read_bytes() != replaced.encode("utf-8"):
        raise RuntimeError("Closing the draft changed its newer disk backing")
    return {"member": member.name, "diskBytes": member.stat().st_size}


def assert_known_pin(mac, child, pin):
    """Match the host's full authorized revision in Conversation Details."""
    if not session.enabled_button(mac, "Close inspector"):
        library.press(mac, child, "Session inspector")
    with session.retained(mac, wait(
            lambda: mac.find(TITLE, f"Pinned revision {pin.revision}", "AXGroup"),
            "the exact authorized Conversation pin", child)):
        pass


def named_sources(mac, child, output, width, daemon_root, pin):
    """Read the granted authored ChatMD and its selected Project closure."""
    from test_canvas import screenshot
    from qualification import digest

    compact = width <= 510
    assert_known_pin(mac, child, pin)
    studio.enter_studio(mac, child, "Review the authoring fixture", expect_pinned_fallback=False)
    studio.reopen_explorer(mac, child, compact=compact)
    library.choose(mac, child, "Source root", "Root 1")
    document = Path(daemon_root) / "project/authoring.chatmd"
    library.press(mac, child, f"Open {document.name}")
    studio.expect_editor(mac, child, document.read_bytes().decode("utf-8"))
    screenshot(mac, output / "named-chatmd.png", title=TITLE)
    publication.open_capture(mac, child, compact)
    screenshot(mac, output / "named-capture.png", title=TITLE)
    return {"hostDocument": document.name, "hostDocumentSha256": digest(document),
            "capturedMember": publication.ROOT}


def save_named_copy(mac, child, output, width, daemon_root):
    """Use the real copy review and reobserve both saved members."""
    from test_canvas import screenshot
    from qualification import digest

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
    if any(digest(remote / member) != sha for member, sha in before.items()):
        raise RuntimeError("Saving the working copy changed the remote captured project")
    screenshot(mac, output / "named-working-copy-saved.png", title=TITLE)
    return local, {"originalMembers": before,
                   "savedMembers": {member: digest(local / member) for member in sorted(expected)}}
