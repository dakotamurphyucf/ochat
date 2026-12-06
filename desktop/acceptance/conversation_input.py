#!/usr/bin/env python3
"""Qualify native approval and pending input against an owned real daemon."""

import argparse
from contextlib import redirect_stdout
from datetime import datetime
import json
from pathlib import Path
import re
import sys
from time import monotonic, sleep
import traceback

import runtime_hosts
from borrowed_conversation import write_credential
from qualification import BINARY, REPO, check_host, extract, write_json
import session
from session_provider import serving
from smoke import KEY_ESCAPE, TITLE, deny_profile, window_dimensions


HOST = "Build host"
NAME = "Prepare the preview release notes"
HELD = "Hold this approval workflow."
EXPIRE = "Expire the held approval."
QUEUED = "Review the previews."
EDITED = "Review the previews from cafés 🧪.\nThen verify the exact receipt."
CORRECTED = "Review the published previews from cafés 🧪.\nUse the corrected source."
REMOVED = "Remove this queued instruction before admission."
DRAFT = "Keep this unsent composer text."
CONTINUED = "Borrowed host completed operation 4."
READING_MARKERS = ("Cold reading receipt 04.", "Cold reading receipt 05.")


def parse_host_timestamp(value):
    timestamp = re.fullmatch(
        r"(\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2})(?:\.(\d{1,9}))?(Z|[+-]\d{2}:\d{2})",
        value,
    )
    if timestamp is None:
        raise ValueError(f"Expected a host RFC 3339 timestamp, got {value!r}")
    second, fraction, zone = timestamp.groups()
    zone = "+00:00" if zone == "Z" else zone
    return datetime.fromisoformat(second + zone), int((fraction or "").ljust(9, "0"))


def provider_requests(daemon_dir):
    return {
        path.name: json.loads(path.read_text())
        for path in sorted(daemon_dir.glob("provider-request-*"))
        if path.suffix != ".next"
    }


def request_users(items):
    for item in items:
        if item.get("role") == "user":
            content = item["content"]
            yield content if isinstance(content, str) else "".join(
                part.get("text", "") for part in content
            )


def model_users(daemon_dir):
    return [text for items in provider_requests(daemon_dir).values()
            for text in request_users(items)]


def reselect(mac, child):
    from library import in_sidebar, press

    in_sidebar(mac, child, "Sessions")
    session.wait(lambda: not session.find(mac, "Message", "AXTextArea"),
                 "separate Library mount", child)
    press(mac, child, NAME)
    session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT),
                 "same approved session restores only its own composer draft", child)


def qualify_adopted_history(mac, child, daemon_dir, capture, *, cold_reading=False):
    from library import press

    wait = session.wait
    before = provider_requests(daemon_dir)
    adopted = before["provider-request-3"]
    assert len(before) == 3 and list(request_users(adopted)) == [HELD, EDITED], before
    assert adopted[-1].get("role") == "user"
    prefix_reply = "Borrowed host completed operation 2."
    suffix_reply = "Borrowed host completed operation 3."
    continuation = "Continue saved history"

    def contains(text):
        return session.transcript_contains(mac, text)

    def reveal(predicate, description, direction):
        session.reveal_in_timeline(mac, child, predicate, description, direction)

    wait(lambda: contains(suffix_reply) and session.enabled_button(mac, "Send"),
         "adopted operation finishes and its exact assistant reply is saved", child)
    if session.enabled_button(mac, "Hide scope and request details"):
        press(mac, child, "Hide scope and request details")

    def edit_label():
        excerpt = f"Edit saved message: {EDITED.splitlines()[0]}"
        with session.retained(mac, mac.find(TITLE, excerpt, "AXButton", contains=True)) as node:
            return mac.text(node, "AXTitle") if node and session.enabled(mac, node) else None

    press(mac, child, wait(edit_label, "saved edit action on the adopted occurrence", child))
    wait(lambda: session.focused(mac, "Saved message text", "AXTextArea")
         and session.field_equals(mac, "Saved message text", "AXTextArea", EDITED)
         and contains("1 later entry")
         and contains("Continue saved history starts a separate turn."),
         "exact adopted text, initial focus and saved edit consequence", child)
    capture("adopted-history-edit")
    session.set_field(mac, "Saved message text", "AXTextArea", CORRECTED)
    press(mac, child, "Save edit")

    def corrected_history():
        return (all(contains(line) for line in CORRECTED.splitlines())
                and session.find(mac, "Edited", "AXStaticText")
                and not contains(EDITED.splitlines()[0])
                and not contains(suffix_reply)
                and session.field_equals(mac, "Message", "AXTextArea", DRAFT))

    wait(corrected_history, "saved correction and retired suffix before inference", child)
    reveal(lambda: contains(prefix_reply), "retained earlier reply after Save", 1)
    assert provider_requests(daemon_dir) == before, "Save edit admitted inference"
    reselect(mac, child)
    reveal(corrected_history, "fresh selection reads the saved correction and private draft", -1)
    capture("adopted-history-saved")
    reveal(lambda: contains(prefix_reply), "retained earlier reply after reselection", 1)
    session.scroll_to_history_controls(mac, child, continuation)
    assert provider_requests(daemon_dir) == before, "Reselect admitted inference"
    capture("adopted-history-continue-action")

    press(mac, child, continuation)
    wait(lambda: session.enabled_button(mac, "Send")
         and (daemon_dir / "provider-request-4").is_file(),
         "explicit continuation settles and the composer returns to Send", child)
    reveal(lambda: contains(CONTINUED), "the separate continuation's saved reply", -1)
    capture("adopted-history-continued")
    if cold_reading:
        session.scroll_to_history_controls(mac, child, "Load older history")
        assert not contains(READING_MARKERS[0]), "The earlier marker was in the bounded live tail"
        press(mac, child, "Load older history")
        wait(lambda: session.enabled_button(mac, "Jump to latest")
             and contains("Turn completed")
             and session.field_equals(mac, "Message", "AXTextArea", DRAFT),
             "the completed Named turn and unchanged draft on the earlier page", child)
    else:
        reveal(corrected_history, "continued transcript keeps the correction and private draft", 1)
    # Dense history can move the corrected row outside the mounted native rows.
    # The actual continuation input still proves the exact canonical correction.
    after = provider_requests(daemon_dir)
    continued = after.pop("provider-request-4")
    assert after == before, "Continue did not admit exactly one additional provider request"
    assert continued[:-1] == adopted[:-1], "The provider prefix changed after the saved edit"
    assert list(request_users(continued[-1:])) == [CORRECTED], continued
    return {"adoptedProviderRequest": 3, "providerCallsDuringSaveAndReselect": 0,
            "continuationProviderRequest": 4, "exactCanonicalPrefixAndCorrection": True,
            "retiredSuffixAbsent": True, "privateDraftAcrossReselectAndContinue": True}


def earlier_reading_position(mac, child, expected=None):
    from test_gallery import element_rect

    def measure():
        with session.retained(mac, mac.find(TITLE, "", "AXList")) as timeline:
            if not timeline:
                return None
            x, y, width, height = element_rect(mac, timeline)
        offsets = []
        for label in READING_MARKERS:
            with session.retained(mac, mac.find(TITLE, label, "AXStaticText")) as marker:
                if not marker:
                    return None
                left, top, w, h = element_rect(mac, marker)
            if not (w > 0 and h > 0 and x <= left < x + width
                    and y + 16 <= top < top + h <= y + height - 16):
                return None
            offsets.append(round(top - y, 2))
        return offsets

    if expected is None:
        with session.retained(mac, mac.wait_find(TITLE, "", "AXList")) as timeline:
            x, y, width, height = element_rect(mac, timeline)
        assert width > 0 and height > 0
        point = (x + width / 2, y + height / 2)
        for _ in range(12):
            offsets = measure()
            if offsets and not session.transcript_contains(mac, "Conversation history"):
                assert not session.transcript_contains(mac, CONTINUED)
                return offsets
            session.scroll_owned(mac, point, -96)
            sleep(0.08)
        raise RuntimeError("Could not position two earlier receipts in the scrolled reading area")

    def restored():
        offsets = measure()
        return offsets if offsets and all(abs(x - y) <= 5 for x, y in zip(offsets, expected)) else None

    result = session.wait(restored, "the exact earlier receipts at the saved viewport offset", child)
    assert not session.transcript_contains(mac, CONTINUED), "Restoration returned the latest page"
    return result


def terminal_checkpoint(control, daemon_dir, run_dir, phase):
    path = daemon_dir / "terminal.json"
    assert not path.exists()
    control("read-terminal")
    deadline = monotonic() + 5
    while not path.is_file():
        if monotonic() >= deadline:
            raise RuntimeError(f"Named terminal read did not finish for {phase}")
        sleep(0.02)
    retained = run_dir / f"checkpoint-host-{phase}.json"
    path.rename(retained)
    [row] = json.loads(retained.read_text())["sessions"]
    summary, events = row["session"], row["events"]
    assert summary["spec"]["display_name"] == NAME
    assert summary["observed_state"]["type"] == "idle" and "active_operation" not in summary
    assert {"operation.started", "operation.completed"} <= {event["kind"] for event in events}
    return summary["id"], summary["generation"], events


def qualify_named_header(mac, child, host, capture):
    from inspector import painted_label_width, rect
    from library import pointer_press, press

    find_label, inspector_label = "Find in conversation", "Session inspector"
    pointer_press(mac, child, find_label)
    session.wait(lambda: session.focused(mac, find_label, "AXTextField"),
                 "physical Find opens the local transcript search", child)
    if session.enabled_button(mac, "Close inspector"):
        pointer_press(mac, child, inspector_label)
        session.wait(lambda: not session.enabled_button(mac, "Close inspector"),
                     "physical Inspector toggle closes the panel", child)
    pointer_press(mac, child, inspector_label)
    session.wait(lambda: session.enabled_button(mac, "Close inspector"),
                 "physical Inspector toggle reopens the panel", child)
    press(mac, child, "Scope and request details")
    session.wait(lambda: session.transcript_contains(mac, "Allow once applies to this invocation."),
                 "the real held approval scope", child)
    path = capture("named-header-approval")
    host_frame = rect(mac, host, "AXStaticText")
    status_frame = rect(mac, "Needs approval", "AXStaticText")
    find_frame = rect(mac, find_label, "AXButton")
    inspector_frame = rect(mac, inspector_label, "AXButton")
    assert abs(host_frame[1] - status_frame[1]) <= 2, (host_frame, status_frame)
    for left, right in ((host_frame, status_frame), (status_frame, find_frame),
                        (find_frame, inspector_frame)):
        assert left[0] + left[2] + 6 <= right[0], (left, right)
    host_ink = painted_label_width(mac, path, host_frame)
    assert host_ink >= 40, (host_frame, host_ink)
    assert painted_label_width(mac, path, status_frame) >= 75, status_frame
    return {"exactHost": host, "exactStatus": "Needs approval", "hostPaintedWidth": host_ink,
            "host": host_frame, "status": status_frame, "find": find_frame, "inspector": inspector_frame}


def drive(binary, output, size, sandbox, endpoint, daemon_dir, provider_endpoint, *,
          cli=None, joined_history=False, header_layout=False, draft_recovery=False,
          daemon_control=None):
    from library import choose, in_sidebar, press
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    run_dir, env, workspace, definition, *_ = session.setup_run(
        output, provider_endpoint, size, "inputs", cli=cli
    )
    credential = run_dir / "input-fixture.token"
    write_credential(credential, "fixture-daemon-inputs")
    child = session.launch(binary, run_dir, env, "inputs", size, sandbox)
    wait = session.wait
    dimensions = {}
    host = "Command center fixture" if header_layout else HOST
    cold_reading = draft_recovery and size[0] > 510

    def capture(name):
        bounds = window_dimensions(mac)
        if bounds:
            dimensions[name] = list(bounds)
        path = run_dir / f"{name}.png"
        screenshot(mac, path, title=TITLE)
        return path

    def contains(text):
        return session.transcript_contains(mac, text)

    def focused(label, role="AXButton"):
        return session.focused(mac, label, role)

    def send(label, text):
        session.set_field(mac, "Message", "AXTextArea", text)
        press(mac, child, label)

    def queue(text, timing):
        choose(mac, child, "Pending input timing", timing)
        send("Queue", text)
        expected_binding = ("After current operation" if timing == "After current"
                            else "At the next safe boundary")
        wait(lambda: contains(expected_binding) and contains(text)
             and session.field_equals(mac, "Message", "AXTextArea", ""),
             "the exact deferred item and timing with cleared composer", child)

    def open_queued_row(label):
        wait(lambda: session.enabled_button(mac, label), label, child)
        with session.retained(mac, mac.wait_find(TITLE, label, "AXButton")) as button:
            mac.set(button, "AXFocused", mac.true)
            mac.perform(button, "AXPress")

    def removal_subject():
        with session.retained(mac, mac.find(TITLE, "Queued message to remove", "AXGroup")) as group:
            return bool(group and contains_descendant(mac, group, REMOVED))

    def host_timestamp(prefix):
        with session.retained(mac, mac.find(TITLE, prefix, "AXStaticText", contains=True)) as node:
            if node:
                text = mac.text(node, "AXValue") or mac.text(node, "AXTitle")
                if text and text.startswith(prefix):
                    return parse_host_timestamp(text.partition(" ")[2])

    def arm():
        wait(lambda: contains("Tool permission requested") and contains("append_to_file")
             and session.enabled_button(mac, "Deny"),
             "the real host-held permission request", child)

    pairing = False
    try:
        mac = Mac(child.pid, child)
        session.connect_local(mac, child, workspace, definition, expected="New session")
        runtime_hosts.activate(mac, child)
        pairing = True
        runtime_hosts.pair_form(mac, child, credential, endpoint)
        session.set_field(mac, "Profile name", "AXTextField", host)
        press(mac, child, "Review pairing")
        wait(lambda: focused("Cancel"), "safe focus on verified Pair review", child)
        press(mac, child, "Confirm pairing")
        wait(lambda: contains(f"{host} paired"), "paired daemon authority", child)
        pairing = False

        in_sidebar(mac, child, "Sessions")
        choose(mac, child, "Runtime host", host)
        press(mac, child, "New session")
        session.set_field(mac, "Session name", "AXTextField", NAME)
        choose(mac, child, "Workspace", "restart.workspace")
        choose(mac, child, "Agent definition", "restart.prompt")
        press(mac, child, "Create session")
        wait(lambda: contains(NAME) and session.find(mac, "Message", "AXTextArea"),
             "the exact verified host composer", child)

        send("Send", HELD)
        wait(lambda: model_users(daemon_dir) == [HELD], "first actual model admission", child)
        if header_layout:
            (daemon_dir / "release-1").touch()
            arm()
            header = qualify_named_header(mac, child, host, capture)
            press(mac, child, "Cancel operation")
            wait(lambda: contains("Turn cancelled"), "authoritative cancellation", child)
            session.dock_quit(Mac, binary, child)
            assert child.wait(timeout=20) == 0
            return {"requestedContentSize": list(size), "windowDimensions": dimensions,
                    "namedHeader": header}
        queue(QUEUED, "After current")
        queue(REMOVED, "At safe boundary")
        assert model_users(daemon_dir) == [HELD], "Deferred text reached the provider too soon"
        session.set_field(mac, "Message", "AXTextArea", DRAFT)
        capture("queued")

        open_queued_row("Edit pending input 1")
        wait(lambda: focused("Queued message", "AXTextArea")
             and session.field_equals(mac, "Queued message", "AXTextArea", QUEUED),
             "native edit initial focus and exact original text", child)
        session.set_field(mac, "Queued message", "AXTextArea", EDITED)
        wait(lambda: session.field_equals(mac, "Queued message", "AXTextArea", EDITED),
             "amended native editor content", child)
        capture("edit")
        press(mac, child, "Save queued message")
        wait(lambda: not session.find(mac, "Queued message", "AXTextArea")
             and contains("Review the previews from cafés 🧪.")
             and session.field_equals(mac, "Message", "AXTextArea", DRAFT),
             "real edit readback without overwriting composer draft", child)

        open_queued_row("Remove pending input 2")
        wait(lambda: focused("Cancel") and removal_subject(),
             "safe Cancel and the exact message to withdraw", child)
        capture("remove")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not session.enabled_button(mac, "Remove message") and contains(REMOVED)
             and focused("Remove pending input 2"), "Escape restores the exact remove control", child)
        open_queued_row("Remove pending input 2")
        wait(removal_subject, "the same exact message is still selected for withdrawal", child)
        press(mac, child, "Remove message")
        wait(lambda: not contains(REMOVED) and not session.enabled_button(mac, "Remove message")
             and contains("Review the previews from cafés 🧪."),
             "host removed exact deferred item", child)

        (daemon_dir / "release-1").touch()
        arm()
        capture("approval")
        press(mac, child, "Scope and request details")
        wait(lambda: contains("Allow once applies to this invocation."),
             "actual exact approval scope disclosure", child)
        capture("approval-scope")
        press(mac, child, "Deny")
        wait(lambda: contains("Tool permission denied") and not session.enabled_button(mac, "Deny"),
             "authoritative terminal denied offer", child)
        capture("approval-denied")
        wait(lambda: EDITED in model_users(daemon_dir)
             and contains("Then verify the exact receipt.")
             and not contains("Message queued")
             and not contains("After current operation"),
             "actual adopted edit in daemon inference and canonical native history", child, timeout=30)
        assert REMOVED not in model_users(daemon_dir)
        assert QUEUED not in model_users(daemon_dir)
        assert not (daemon_dir / "denied-marker.txt").exists()
        assert session.field_equals(mac, "Message", "AXTextArea", DRAFT)
        capture("adopted")

        if joined_history:
            outcome = {"joinedSavedHistory": qualify_adopted_history(
                mac, child, daemon_dir, capture, cold_reading=cold_reading)}
        else:
            reselect(mac, child)
            send("Send", EXPIRE)
            arm()
            press(mac, child, "Scope and request details")
            deadline = wait(lambda: host_timestamp("Expires 20"),
                            "the second offer's host deadline", child)
            wait(lambda: contains("Tool permission denied")
                 and contains("Resolved without an operator")
                 and contains("no permission responder is available")
                 and not session.enabled_button(mac, "Deny"),
                 "host deadline fallback denies and removes authority to answer", child, timeout=25)
            settled = wait(lambda: host_timestamp("Resolved 20"),
                           "the second offer's authoritative resolution time", child)
            assert settled >= deadline, "The unattended decision predates the offered host deadline"
            capture("approval-timeout-fallback")
            assert not (daemon_dir / "expired-marker.txt").exists()
            outcome = {"offeredDenialAndHostDeadlineFallback": True}
        if draft_recovery:
            from conversation_drafts import round_trip

            previous = provider_requests(daemon_dir)
            reading = {}

            def before_keep(app, process):
                reading["before"] = earlier_reading_position(app, process)
                reading["terminal"] = terminal_checkpoint(daemon_control, daemon_dir, run_dir, "before")

            def after_restore(app, process):
                reading["restored"] = earlier_reading_position(app, process, reading["before"])

            def reconnect(app, process):
                wait(lambda: session.transcript_contains(app, "Previous conversation")
                     and session.enabled_button(app, "Reconnect")
                     and not session.find(app, "Message", "AXTextArea"),
                     "cold Named conversation fenced before verifying the original pairing", process)
                press(app, process, "Reconnect")
                wait(lambda: session.transcript_contains(app, NAME)
                     and session.transcript_contains(app, HOST)
                     and session.find(app, "Message", "AXTextArea"),
                     "the original verified Named writable conversation", process, timeout=25)

            def assert_no_send():
                assert provider_requests(daemon_dir) == previous, "Draft recovery admitted inference"

            outcome["draftCheckpoint"] = round_trip(
                binary, run_dir, env, size, sandbox, child, mac, origin="named",
                reconnect=reconnect, assert_no_send=assert_no_send,
                before_keep=before_keep if cold_reading else None,
                after_restore=after_restore if cold_reading else None)
            if cold_reading:
                assert terminal_checkpoint(daemon_control, daemon_dir, run_dir, "after") == reading["terminal"], (
                    "Cold reading recovery changed the original named operation history")
                outcome["draftCheckpoint"]["readingPlace"] = {
                    "markers": list(READING_MARKERS), "beforeOffsets": reading["before"],
                    "restoredOffsets": reading["restored"], "hostOperationsUnchanged": True,
                }
        else:
            session.dock_quit(Mac, binary, child)
            if joined_history:
                wait(lambda: contains("Quit with unsaved drafts?")
                     and focused("Keep OChat open")
                     and session.enabled_button(mac, "Discard drafts and quit"),
                     "safe Quit confirmation for the retained composer draft", child)
                press(mac, child, "Discard drafts and quit")
            assert child.wait(timeout=20) == 0
    except Exception:
        if child.poll() is None and not pairing:
            try:
                capture("failed-drive")
                with (run_dir / "failed-accessibility.txt").open("w") as report:
                    with redirect_stdout(report):
                        mac.dump(TITLE)
            except Exception as diagnostic_error:
                print("Could not capture native diagnostic:", file=sys.stderr)
                traceback.print_exception(
                    type(diagnostic_error), diagnostic_error, diagnostic_error.__traceback__,
                    file=sys.stderr, chain=False,
                )
        raise
    finally:
        session.stop_owned(child)

    return {
        "requestedContentSize": list(size), "windowDimensions": dimensions,
        "scopedSheetFocus": True,
        "actualBothTimingChoicesAndDeferredReceipts": True,
        "exactEditedTextAdoptedAndRemovedTextAbsent": True,
        "sameOriginComposerDraft": True,
        **outcome,
    }


def contains_descendant(mac, root, value):
    children = mac.children(root)
    try:
        return any(value in (mac.text(child, "AXValue") or mac.text(child, "AXTitle") or "")
                   or contains_descendant(mac, child, value) for child in children)
    finally:
        for child in children:
            mac.release(child)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path)
    scenario = parser.add_mutually_exclusive_group()
    scenario.add_argument("--joined-history", action="store_true",
                          help="Exercise saved edit and explicit continuation after real adoption")
    scenario.add_argument("--header-layout", action="store_true",
                          help="Qualify the wide named approval header and both physical controls")
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--size", action="append")
    parser.add_argument("--draft-recovery", action="store_true",
                        help="Keep and cold-recover the original named composer, then discard")
    args = parser.parse_args()
    if args.draft_recovery and not args.joined_history:
        parser.error("--draft-recovery requires --joined-history")
    check_host()
    sys.path.insert(0, str(args.gpuio_scripts.resolve(strict=True)))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    extracted = output / "extracted"
    extracted.mkdir()
    package = args.package.resolve(strict=True)
    manifest = extract(package, extracted)
    binary = extracted / BINARY
    roots = [REPO, package, args.gpuio_scripts.resolve().parent, args.gpuio_prefix.resolve()]
    if any(binary.is_relative_to(root) for root in roots):
        raise ValueError("Extract the package outside development roots")
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(roots)]
    defaults = ["1440x900"] if args.header_layout else ["1280x800", "390x760"]
    sizes = [tuple(map(int, raw.split("x"))) for raw in (args.size or defaults)]
    fixture = args.runtime_fixture.resolve(strict=True)
    cases = []
    for size in sizes:
        daemon_dir = output / f"daemon-{size[0]}x{size[1]}"
        arguments = ("--cold-reading",) if args.draft_recovery and size[0] > 510 else ()
        with (runtime_hosts.daemon(fixture, daemon_dir, mode="--serve-input-workflow", arguments=arguments) as
              (daemon_endpoint, _server_id, control),
              serving() as (provider_endpoint, _arrivals)):
            cases.append(drive(binary, output, size, sandbox, daemon_endpoint,
                               daemon_dir, provider_endpoint, cli=args.embedded_cli,
                               joined_history=args.joined_history, header_layout=args.header_layout,
                               draft_recovery=args.draft_recovery, daemon_control=control))
    write_json(output / "conversation-input.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
