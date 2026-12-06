#!/usr/bin/env python3
"""Qualify the installed local and authenticated named Studio workflow."""

import argparse
from contextlib import ExitStack
from dataclasses import asdict
from functools import partial
from pathlib import Path
import platform
import re
import sys

from authoring_fixture import (
    AuthoringWire, Candidate, EXTERNAL_SCRIPT, HOST, NAME, PRINCIPAL, SCRIPT_ENVIRONMENTS,
    profile_identity, saved_manifest_members, terminal,
)
import authoring_stages as stages
from borrowed_conversation import write_credential
from conversation_input import provider_requests, request_users
from inspector import resize
import library
from loopback_link import interruptible_link
from qualification import BINARY, PINS, check_host, digest, extract, write_json
import runtime_hosts
from send_receipt_relay import fault_link
import session
from smoke import TITLE, retry_missing_ax_enabled, wait, window_dimensions
import studio_analysis as analysis
import studio_completion_lease as lease
import studio_files as files
import studio_publication as publication
import studio_repl
from studio_sensitive_input import clipboard_phase, controlled_interrupts, ime_phase
import studio_workspace as studio

SIZES = ((1280, 800), (390, 760))
NAMED_ORIGIN = f"Back to {NAME}"
UNAVAILABLE_ORIGIN = "Return to session"


def return_to_origin(mac, child, *, unavailable=False):
    """Press the exact origin button in the fixture window after its route state settles."""
    label = UNAVAILABLE_ORIGIN if unavailable else NAMED_ORIGIN

    def press():
        if unavailable and not session.find(mac, "Runtime unavailable", "AXStaticText"):
            return False
        with session.retained(mac, mac.find(TITLE, label, "AXButton")) as button:
            if not button or not session.enabled(mac, button):
                return False
            mac.perform(button, "AXPress")
            return True

    with retry_missing_ax_enabled():
        wait(press, f"the Studio origin button {label}", child, timeout=30)
    return label


def restore_publication_copy(mac, child, output, screenshot, wire, denied):
    """Select the retained local draft from the reverified named origin."""
    before_selection = wire.mark()
    studio.enter_studio(mac, child, NAME, expect_pinned_fallback=False)
    assert not session.field_equals(mac, studio.EDITOR, studio.ROLE, publication.NEWER)
    assert not session.enabled_button(mac, "Check status")

    studio.reopen_explorer(mac, child, compact=True)
    library.choose(mac, child, "Local working copy", publication.PACKAGE)
    wait(lambda: session.field_equals(mac, "Local working copy", "AXPopUpButton", publication.PACKAGE),
         "the previously imported local working copy", child)
    files.close_pane(mac, child, "Explorer", "Toggle Explorer")
    studio.expect_editor(mac, child, publication.NEWER)
    wait(lambda: session.enabled_button(mac, "Check status")
         and session.transcript_contains(mac, denied["key"]),
         "the original publication on the restored local draft", child)
    assert not session.enabled_button(mac, "Review new publication…")
    assert all(not wire.reports(method, after=before_selection) for method in (
        publication.BEGIN, publication.READ_BEGIN, publication.CHUNK, publication.COMMIT, publication.STATUS))
    screenshot(mac, output / "publication-copy-restored.png", title=TITLE)


def publish_after_denial(mac, child, output, screenshot, wire, denied):
    prior_key = denied["key"]
    before_check = wire.mark()
    library.press(mac, child, "Check status")
    wait(lambda: session.enabled_button(mac, "Review new publication…")
         and session.transcript_contains(mac, "Studio sent no Commit"),
         "the exact pre-Commit lookup and independent review option", child)
    wire.original_lookup(denied, after=before_check)
    assert not session.enabled_button(mac, "Resume publication")

    def review_ready():
        return (session.focused(mac, "Cancel", "AXButton")
                and session.transcript_contains(mac, "without the original session context")
                and session.transcript_contains(mac, prior_key)
                and session.enabled_button(mac, "Publish standalone revision"))

    def review_new():
        label = "Review new publication…"
        with session.retained(mac, mac.wait_find(TITLE, label, "AXButton")) as invoker:
            mac.set(invoker, "AXFocused", mac.true)
        wait(lambda: session.focused(mac, label, "AXButton"),
             "the focused independent-review opener", child)
        library.press(mac, child, label)
        wait(review_ready, "the explicit separate saved-publication review and earlier key", child)

    review_new()
    screenshot(mac, output / "publication-standalone-review.png", title=TITLE)
    compact = window_dimensions(mac)
    assert compact and all(abs(actual - requested) <= 2 for actual, requested in zip(compact, SIZES[1]))
    try:
        resize(mac, child, *SIZES[0])
        wait(review_ready, "the same safely focused wide publication review", child)
        screenshot(mac, output / "publication-standalone-review-wide.png", title=TITLE)
    finally:
        resize(mac, child, *compact)
    wait(review_ready, "the original compact publication review", child)
    library.press(mac, child, "Cancel")
    wait(lambda: session.focused(mac, "Review new publication…", "AXButton"),
         "Cancel returned to the independent review opener", child)
    assert wire.rejected_upload() == denied
    review_new()
    library.press(mac, child, "Publish standalone revision")

    wait(lambda: wire.publication.counts()[publication.BEGIN] == 1
         and session.transcript_contains(mac, "Earlier publication · Outcome unknown")
         and session.transcript_contains(mac, "Publish outcome unknown")
         and session.enabled_button(mac, "Check status"),
         "one new Begin, its lost reply and still-visible original custody", child)
    screenshot(mac, output / "publication-two-attempts.png", title=TITLE)
    assert not session.enabled_button(mac, "Review new publication…")
    library.press(mac, child, "Check status")
    wait(lambda: session.transcript_contains(mac, "Upload staged")
         and session.enabled_button(mac, "Resume publication"),
         "the exact standalone Begin and its resumable upload", child)
    assert wire.publication.counts()[publication.COMMIT] == 0
    assert not session.enabled_button(mac, "Review new publication…")
    library.press(mac, child, "Resume publication")
    publication.finish_publish(mac, child, output, screenshot, wire.publication, 1, host=HOST)

    library.press(mac, child, "Dismiss")
    wait(lambda: not session.transcript_contains(mac, "Bundle ready")
         and session.enabled_button(mac, "Check original status")
         and session.transcript_contains(mac, prior_key),
         "earlier status remains after dismissing the current bundle notice", child)
    earlier_check = wire.mark()
    library.press(mac, child, "Check original status")
    wait(lambda: len(wire.reports(publication.READ_BEGIN, after=earlier_check)) == 1
         and session.enabled_button(mac, "Check original status")
         and session.transcript_contains(mac, "Earlier publication · Outcome unknown"),
         "the read-only original is still checked by exact key", child)
    wire.original_lookup(denied, after=earlier_check)
    studio.expect_editor(mac, child, publication.NEWER)
    screenshot(mac, output / "publication-retained-original.png", title=TITLE)


def scenario(mac, child, output, width, workspace, *, runtime, online, wire, endpoint):
    from test_canvas import screenshot

    daemon_root, server, control, allow_upload = runtime
    wide = width > 510
    local = stages.local_edits(mac, child, output, width, workspace)
    write_json(output / "local-source.json", local)
    credential = output / "authoring.token"
    write_credential(credential, "fixture-daemon-authoring")
    try:
        publication.create_named_session(mac, child, credential, endpoint, host=HOST, name=NAME)
        approval = wait(lambda: profile_identity(output / "home", server, endpoint),
                        "the saved named Studio authority", child)
        pin = wire.pins.initial()
        assert pin.principal == PRINCIPAL
        pending = stages.named_turns(mac, child, output, daemon_root, pin, control, send_fault=wire.send_fault)
        running_capture = None
        if wide:
            admitted = stages.running_named_capture(
                daemon_root, pin, control, child, name="authoring-running-admitted.json")
        else:
            before_turns, turns = stages.cancel_named_turn(
                mac, child, output, daemon_root, pin, control, pending, send_fault=wire.send_fault)
        stages.set_named_draft(mac, child)
        checkpoint = wire.pins.checkpoint()
        source = stages.named_sources(mac, child, output, width, daemon_root, pin, wire, server=server)
        copy, saved = stages.save_named_copy(mac, child, output, width, daemon_root)
        saved_upload = saved_manifest_members(copy, saved["savedMembers"])
        write_json(output / "named-source.json", {"source": source, "copy": saved, "pin": asdict(pin)})

        denied = None
        if not wide:
            files.editor_text(mac, publication.NEWER)
            studio.expect_editor(mac, child, publication.NEWER)
            publication.review_publish(mac, child)
            library.press(mac, child, "Publish revision")
            wait(lambda: session.transcript_contains(mac, "Publish outcome unknown")
                 and session.transcript_contains(mac, "did not authorize this publication step")
                 and session.enabled_button(mac, "Check status"),
                 "the actual narrow named grant refuses upload", child)
            denied = wire.rejected_upload()
            assert not any((daemon_root / "data" / "authoring-uploads").iterdir())
            studio.expect_editor(mac, child, publication.NEWER)
            assert (copy / publication.ROOT).read_text() == publication.EDITED_ROOT
            assert all(not session.enabled_button(mac, label) for label in (
                "Open published bundle", "Resume publication", "Review new publication…", "Publish…"))
            screenshot(mac, output / "upload-denied.png", title=TITLE)
            wait(lambda: session.enabled_button(mac, NAMED_ORIGIN),
                 "the admitted Studio origin before disconnect", child)
            online(False)
            returned = return_to_origin(mac, child, unavailable=True)
            control = allow_upload()
            stages.reconnect(mac, child, output, online, wire.pins, pin, cut_link=False, width=width)
            assert profile_identity(output / "home", server, endpoint) == approval
            readback = terminal(daemon_root, pin, control, child, name="authoring-terminal-after-origin-return.json")
            before, after = before_turns["session"], readback["session"]
            assert after["generation"] == before["generation"]
            assert before["desired_state"] == after["desired_state"] == "running"
            assert readback["events"] == before_turns["events"]
            write_json(output / "studio-origin-return.json", {
                "admittedLabel": NAMED_ORIGIN, "unavailableLabel": returned,
                "pin": asdict(pin), "generation": after["generation"],
                "desiredState": after["desired_state"], "approval": approval,
            })
            restore_publication_copy(mac, child, output, screenshot, wire, denied)

        if wide:
            publication.publish(mac, child, output, screenshot, wire.publication,
                                lose_begin=False, allow_rebind=None, host=HOST)
        else:
            publish_after_denial(mac, child, output, screenshot, wire, denied)
        published = wire.verified_publication(server=server, members=saved_upload, denied=denied)
        assert {upload.name for upload in (daemon_root / "data" / "authoring-uploads").iterdir()} == {
            published["upload"]
        }
        if wide:
            rebound = stages.running_named_capture(
                daemon_root, pin, control, child, name="authoring-running-rebound.json")
            assert admitted == rebound, "Publication changed the running agent's original capture"
            assert saved["originalMembers"][publication.ROOT] != saved["savedMembers"][publication.ROOT]
            running_capture = {"admitted": admitted, "afterRebind": rebound, "bundle": published["bundle"]}
            write_json(output / "running-capture.json", running_capture)
        assert all(digest(daemon_root / "project" / member) == sha
                   for member, sha in saved["originalMembers"].items())
        assert all(digest(copy / member) == sha for member, sha in saved["savedMembers"].items())
        studio.expect_editor(mac, child, publication.NEWER)
        write_json(output / "publication.json", {"published": published, "denied": denied})
        runs = stages.verify_published_runs(mac, child, output, copy, wire)
        write_json(output / "testing.json", runs)
        repl = studio_repl.exercise(
            mac, child, output, width, source=publication.NEWER, trace_receipt=wire.trace)
        assert all(trace["capturePrefix"] == runs["basis"][:8] for trace in repl["traces"].values())
        statement = repl["traces"]["Statement"]["hostReceipt"]["locator"]
        assert {key: statement[key] for key in ("instance", "epoch")} == repl["identity"]
        fixture_overlap = None
        if wide:
            fixture_overlap = stages.verify_post_repl_fixture(
                mac, child, output, copy, daemon_root, wire, runs, repl,
                local["sourceTabs"] + source["sourceTabs"] + saved["sourceTabs"])
            write_json(output / "post-repl-fixture.json", fixture_overlap)
        library.press(mac, child, "Close REPL")
        wait(lambda: session.enabled_button(mac, "Create REPL")
             and not studio_repl.instance(mac), "the original REPL closed", child)

        return_to_origin(mac, child)
        stages.wait_for_conversation(mac, child, width, lambda: stages.conversation_ready(mac),
                                     "the original Conversation and its unsubmitted draft")
        stages.assert_known_pin(mac, child, pin)
        if wide:
            before_turns, turns = stages.cancel_named_turn(
                mac, child, output, daemon_root, pin, control, pending,
                send_fault=wire.send_fault, capture=running_capture["afterRebind"])
            assert session.field_equals(mac, "Message", "AXTextArea", stages.DRAFT)
        stages.reconnect(mac, child, output, online, wire.pins, pin, cut_link=True, width=width)
        wire.pins.unchanged_after(checkpoint)
        assert profile_identity(output / "home", server, endpoint) == approval
        after_turns = terminal(daemon_root, pin, control, child, name="authoring-terminal-after.json")
        assert after_turns["events"] == before_turns["events"], "Authoring altered the original operations"
        assert set(provider_requests(daemon_root)) == {"provider-request-1", "provider-request-2"}
        for provider in provider_requests(daemon_root).values():
            assert stages.DRAFT not in list(request_users(provider)), "The private draft reached inference"
        return {"local": local, "namedSource": source, "workingCopy": saved,
                "uploadDenied": denied, "publication": published, "testing": runs, "repl": repl,
                "postReplFixture": fixture_overlap,
                "sessionPin": asdict(pin), "server": server, "approval": approval,
                "originalTurns": turns, "reconnected": asdict(pin),
                "runningCapture": running_capture,
                "terminalCursor": after_turns["session"]["latest_event_sequence"]}
    finally:
        credential.unlink(missing_ok=True)


def drive(binary, output, dimensions, candidate, guard):
    name = "x".join(map(str, dimensions))
    compact = dimensions[0] <= 510
    daemon_root = output / f"daemon-{name}"
    allowed_mode = "--serve-studio-authoring"
    first_mode = "--serve-studio-authoring-denied-upload" if compact else allowed_mode
    wire = AuthoringWire(lose_begin=compact, lose_send=not compact)
    with ExitStack() as resources:
        endpoint, server, control = resources.enter_context(
            runtime_hosts.daemon(candidate.runtime, daemon_root, mode=first_mode))

        def allow_upload():
            nonlocal endpoint
            control()
            endpoint, next_server, next_control = resources.enter_context(
                runtime_hosts.daemon(candidate.runtime, daemon_root, mode=allowed_mode, resume=True))
            assert next_server == server, "The original named runtime changed identity"
            return next_control

        relay, _ = resources.enter_context(fault_link(lambda: endpoint, faults=wire))
        named_endpoint, online = resources.enter_context(interruptible_link(relay))
        local_endpoint, arrivals = resources.enter_context(session.serving())
        perform = partial(scenario, runtime=(daemon_root, server, control, allow_upload),
                          online=online, wire=wire, endpoint=named_endpoint)
        try:
            result = analysis.drive(
                binary, output / name, dimensions, local_endpoint, arrivals, cli=candidate.cli,
                prepare_fixture=stages.prepare_fixture, exercise_studio=perform,
                finish=stages.quit_confirmed, cleanup=guard.defer)
        finally:
            if (output / name).is_dir():
                write_json(output / name / "named-wire.json", wire.checkpoints())
        result["normalExit"] = True
        return result


def validate_journeys(results):
    assert [row["requested"] for row in results] == list(SIZES)
    for row in results:
        wide = row["requested"][0] > 510
        assert row["normalExit"] and row["provider_calls"] == 0
        assert all(abs(a - b) <= 2 for a, b in zip(row["requested"], row["actual"]))
        seen = row["native_interactions"]
        assert seen["local"]["reobserved"] and seen["local"]["conflict"]["member"] == analysis.DOCUMENT
        assert seen["local"]["definition"] and seen["local"]["hover"] and seen["local"]["completion"]
        launcher_escape = seen["local"]["launcherEscape"]
        assert launcher_escape["draftRetained"] and launcher_escape["focusRestored"]
        assert launcher_escape["selection"]["text"] == "é 😀"
        leases = seen["local"]["completionLeases"]
        assert leases["typingUndo"]["undoRangeUtf16"] == leases["hideRemount"]["retainedRangeUtf16"]
        assert leases["hideRemount"]["freshOffer"] == analysis.HELPERS
        assert leases["environment"]["alternate"] == analysis.ALTERNATE_ENVIRONMENT
        assert leases["environment"]["restored"] == "Project default"
        assert leases["pathAuthority"]["permitted"] == lease.SHARED
        assert leases["pathAuthority"]["withheld"] == lease.WITHHELD
        assert row["clipboard"] == {"clipboardRestored": True, "pasteUndoRedo": True}
        assert seen["local"]["matchingModulePixels"] > 0
        formats = seen["local"]["sourceKinds"]
        assert formats["unsharedUnavailable"] and formats["files"]["AGENTS.md"]["editUndoReopen"]
        assert len(formats["projectGlyphColorPixels"]) == 2
        for name, count in (("policy.sexp", 2), ("AGENTS.md", 2), ("records.jsonl", 3), ("schema.sexp", 2)):
            paint = formats["files"][name]["glyphColorPixels"]
            assert len(paint) == count and min(paint.values()) >= 3
        if wide:
            assert row["ime"] == {"status": "marked text retained native ownership", "sourceRestored": True,
                                  "visibleOfferRetired": True, "acceptedCompletionWhileMarked": False}
            assert seen["local"]["documentBound"]["bytes"] == 256 * 1024 + 1
            overlap = seen["postReplFixture"]
            assert len(set(overlap["sourceTabs"])) == 6 and overlap["seventhRejected"] == publication.PROJECT
            assert overlap["before"] == overlap["after"]
            assert overlap["after"]["identity"] == seen["repl"]["identity"]
            assert overlap["basis"] == seen["testing"]["basis"]
            assert overlap["fixtureInputRetained"] and overlap["focusReturned"]
            assert overlap["nativeUndo"]
            start = overlap["unscrolledViewport"]["topSampleUtf16"]
            before = overlap["beforeViewport"]["topSampleUtf16"]
            after = overlap["afterViewport"]["topSampleUtf16"]
            assert before > start + 180 and abs(after - before) < 20
            assert overlap["testingTaskAndProviderAdmissionsUnchanged"]
        assert seen["namedSource"]["hostDocumentSha256"] and len(seen["workingCopy"]["savedMembers"]) == 4
        assert seen["namedSource"]["host"] == HOST
        assert seen["namedSource"]["runtimeCompletionLease"]["named"] == HOST
        assert seen["namedSource"]["runtimeCompletionLease"]["visited"] == "This Mac"
        assert seen["namedSource"]["runtimeCompletionLease"]["freshOffer"] == EXTERNAL_SCRIPT
        assert seen["namedSource"]["projectEnvironment"] == "default"
        assert seen["namedSource"]["capturedReadOnly"]
        assert bool(seen["uploadDenied"]) != wide
        assert seen["publication"]["bundle"] and seen["publication"]["originalKey"]
        assert seen["publication"]["lostMethod"] == (publication.COMMIT if wide else publication.BEGIN)
        assert seen["sessionPin"] == seen["reconnected"]
        assert seen["originalTurns"]["providerCalls"] == 2 and seen["terminalCursor"]
        assert 0 <= seen["originalTurns"]["heldSecondsThroughCancel"] < 120
        recovered = seen["originalTurns"]["recoveredSend"]
        running = seen["runningCapture"]
        if wide:
            assert recovered["session"] == seen["sessionPin"]["session"]
            assert recovered["operationId"] == seen["originalTurns"]["completedOperation"]
            assert recovered["key"] and recovered["historyId"] and recovered["hostStatus"] == "committed"
            assert recovered["deliveredStatus"] == "committed" and int(recovered["completionSequence"]) > 0
            assert running["bundle"] == seen["publication"]["bundle"]
            retained = running["admitted"]
            assert retained == running["afterRebind"]
            assert all(retained[key] == value for key, value in seen["sessionPin"].items())
            assert retained["operation"] == seen["originalTurns"]["cancelledOperation"]
            assert retained["completedOperation"] == recovered["operationId"]
            assert int(retained["startedSequence"]) > 0
            assert re.fullmatch(r"[0-9a-f]{64}", retained["providerRequestSha256"])
        else:
            assert seen["postReplFixture"] is None
            assert recovered is None and running is None
            earlier = seen["publication"]["retainedOriginal"]
            assert earlier == {"key": seen["uploadDenied"]["key"], "checks": 3}
            assert earlier["key"] != seen["publication"]["originalKey"]
        assert seen["testing"]["check"] != seen["testing"]["fixture"]
        assert seen["testing"]["exactSource"]["end_byte"] > seen["testing"]["exactSource"]["start_byte"]
        assert int(seen["testing"]["exactSource"]["sequence"]) > 0
        assert seen["testing"]["sourceFocusReturn"] == ["pointer", "focused-ax"]
        assert seen["testing"]["overlaySha256"] != seen["testing"]["exactSource"]["digest"]
        assert set(seen["repl"]["traces"]) == {"Statement", "Task"}
        assert set(seen["repl"]["placements"]) == {
            "dock", "tab", "expanded", "returned-tab", "returned-dock"
        }
    for row in results:
        seen = row["native_interactions"]
        named = seen["namedSource"]
        selections = named.get("scriptSelections")
        external = named.get("externalNavigation")
        if not selections or not external:
            raise RuntimeError(
                "The named Studio journey requires observed per-script selection and exact "
                "external source navigation (OCH-876). Only stage evidence is available."
            )
        assert set(selections) == {"embedded", "external"}
        embedded = selections["embedded"]
        symbol = named["embeddedSymbol"]
        assert (symbol["context"], symbol["environment"], symbol["fingerprint"], symbol["source"]) == (
            embedded["context"], embedded["environment"], embedded["fingerprint"], embedded["document"])
        assert symbol["captureSha256"] == embedded["captureSha256"]
        assert symbol["display"]["kind"] == "type" and symbol["display"]["text"]
        host_read = named["hostRead"]
        root = host_read["document"]["root"]
        server = host_read["project"]["host"]
        assert root == host_read["project"]["origin"]["root"] and server
        for script, selection in selections.items():
            assert selection["script"] == script and selection["environment"] == SCRIPT_ENVIRONMENTS[script]
            assert selection["documentDigest"] == named["hostDocumentSha256"]
            assert selection["root"] == root and selection["context"]["host"] == server
            assert re.fullmatch(r"[0-9a-f]{64}", selection["sourceDigest"])
        assert external["member"] == external["sourceRead"]["member"] == EXTERNAL_SCRIPT
        assert external["sourceRead"]["root"] == external["query"]["root"] == root
        assert external["query"]["context"]["host"] == server
        assert selections["embedded"]["sourceDigest"] != selections["external"]["sourceDigest"]
        assert (external["sourceDigest"] == selections["external"]["sourceDigest"]
                == external["sourceRead"]["digest"])
        assert 0 <= external["startByte"] < external["endByte"]
        anchor, length = external["utf16Selection"]
        assert anchor >= 0 and length > 0


def main():
    if not __debug__:
        raise RuntimeError("Authoring qualification requires enabled assertions")
    parser = argparse.ArgumentParser(description=__doc__)
    for option in ("package", "output", "gpuio-scripts", "gpuio-prefix", "embedded-cli", "runtime-fixture"):
        parser.add_argument("--" + option, type=Path, required=True)
    args = parser.parse_args()
    check_host()
    candidate = Candidate.read(args.package, args.gpuio_prefix, args.embedded_cli, args.runtime_fixture)
    sys.path.insert(0, str(args.gpuio_scripts.resolve(strict=True)))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    extract(candidate.package, output / "extracted")
    binary = output / "extracted" / BINARY
    binary_sha = digest(binary)
    results = []
    with controlled_interrupts() as guard:
        for dimensions in SIZES:
            name = "x".join(map(str, dimensions))
            clipboard = clipboard_phase(binary, dimensions, candidate, output)
            write_json(output / f"clipboard-{name}.json", clipboard)
            ime = ime_phase(binary, dimensions, candidate.cli, output) if dimensions[0] > 510 else None
            if ime:
                write_json(output / f"ime-{name}.json", ime)
            result = drive(binary, output, dimensions, candidate, guard)
            result["clipboard"] = clipboard
            result["ime"] = ime
            results.append(result)
            write_json(output / f"authoring-{name}.json", result)
    validate_journeys(results)
    candidate.recheck()
    assert digest(binary) == binary_sha
    write_json(output / "authoring.json", {
        **candidate.receipt_identity(), "outcome": "pass", "binarySha256": binary_sha,
        "gpuio": PINS["gpuio"]["commit"], "macOS": platform.mac_ver()[0],
        "architecture": platform.machine(), "results": results,
    })


if __name__ == "__main__":
    main()
