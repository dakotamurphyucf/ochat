#!/usr/bin/env python3
"""Qualify a guarded pinned-source upgrade in the packaged native app."""

import argparse
from contextlib import suppress
import json
from pathlib import Path
import sys

from borrowed_conversation import write_credential
from library import choose, in_sidebar, press
from qualification import BINARY, REPO, check_host, extract, write_json
import runtime_hosts
import session
from smoke import KEY_ESCAPE, TITLE, deny_profile, window_dimensions


HOST = "Build host"
NAME = "Review the pinned prompt"
HISTORY = "Keep the previously authored conversation."
DRAFT = "Keep this same-session draft through the prompt upgrade."
CONSENT = "Approve moderator replacement"
REVIEW = "Review prompt upgrade"
CONFIRM = "Upgrade prompt"


def drive(binary, directory, size, sandbox, endpoint, revisions, next_revision):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    directory.mkdir(mode=0o700)
    home, tmp = directory / "home", directory / "tmp"
    home.mkdir(mode=0o700)
    tmp.mkdir(mode=0o700)
    credential = directory / "runtime.token"
    write_credential(credential, "fixture-daemon-prompt-upgrade")
    env = {"HOME": str(home), "TMPDIR": str(tmp), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}
    child = session.launch(binary, directory, env, "prompt-upgrade", size, sandbox)
    dimensions = {}

    def capture(name):
        actual = window_dimensions(mac)
        if actual is None or any(abs(measured - wanted) > 2 for measured, wanted in zip(actual, size)):
            raise RuntimeError(f"Window dimensions {actual} do not match the requested {size}")
        dimensions[name] = list(actual)
        screenshot(mac, directory / (name + ".png"), title=TITLE)

    def seen(text):
        return session.transcript_contains(mac, text)

    def exact(label, role):
        return session.find(mac, label, role)

    def settings_observed():
        return (seen("Next request") and seen("synthetic")
                and not seen("Reading host configuration…")
                and not seen("Model configuration is unavailable from this host."))

    paired = False
    try:
        mac = Mac(child.pid, child)
        session.wait(lambda: session.enabled_button(mac, "New session"),
                     "initial native workbench", child)
        mac.set(mac.app, "AXFrontmost", mac.true)
        runtime_hosts.activate(mac, child)
        runtime_hosts.pair_form(mac, child, credential, endpoint)
        session.set_field(mac, "Profile name", "AXTextField", HOST)
        press(mac, child, "Review pairing")
        session.wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe Pair review", child)
        press(mac, child, "Confirm pairing")
        session.wait(lambda: seen(f"{HOST} paired"), "verified paired owner", child)
        paired = True

        in_sidebar(mac, child, "Sessions")
        choose(mac, child, "Runtime host", HOST)
        press(mac, child, NAME)
        session.wait(lambda: seen(HOST) and seen(HISTORY), "the original stopped conversation", child)
        if exact("Close inspector", "AXButton"):
            press(mac, child, "Close inspector")
        session.set_field(mac, "Message", "AXTextArea", DRAFT)
        press(mac, child, "Session inspector")
        session.wait(lambda: session.enabled_button(mac, REVIEW)
                     and exact("Pinned revision " + revisions["installed"], "AXGroup")
                     and exact("Pinned agent source " + revisions["agentName"], "AXGroup")
                     and settings_observed(),
                     "stopped owner and verified original pin", child)
        capture("review-available")

        runtime_hosts.invoke_from_focus(mac, child, REVIEW)
        session.wait(lambda: session.focused(mac, "Cancel", "AXButton")
                     and exact("Reviewed target " + revisions["target"], "AXGroup"),
                     "exact catalog target and initial safe focus", child)
        capture("review-open")
        panel_key(mac, KEY_ESCAPE)
        session.wait(lambda: session.focused(mac, REVIEW, "AXButton"),
                     "Cancel restores the initiating review control", child)

        press(mac, child, REVIEW)
        press(mac, child, CONFIRM)
        session.wait(lambda: exact(CONSENT, "AXCheckBox")
                     and not session.enabled_button(mac, CONFIRM),
                     "typed moderator consent is needed and unchecked", child)
        capture("moderator-consent")
        checkbox = mac.wait_find(TITLE, CONSENT, "AXCheckBox")
        try:
            mac.perform(checkbox, "AXPress")
        finally:
            mac.release(checkbox)
        press(mac, child, CONFIRM)
        session.wait(lambda: seen("Upgrade committed. History preserved.")
                     and exact("Pinned revision " + revisions["target"], "AXGroup")
                     and exact("Pinned agent source " + revisions["agentName"], "AXGroup")
                     and seen("Stopped"), "stopped committed pin and source readback", child)
        session.wait(settings_observed, "settled next-request configuration after upgrade", child)
        capture("upgrade-committed")

        press(mac, child, "Close inspector")
        session.wait(lambda: seen(HISTORY) and session.field_equals(mac, "Message", "AXTextArea", DRAFT),
                     "exact canonical text and original composer draft", child)
        capture("preserved-conversation")

        subsequent_pin = next_revision(child)
        press(mac, child, "Session inspector")
        session.wait(lambda: session.enabled_button(mac, REVIEW)
                     and exact("Pinned revision " + revisions["target"], "AXGroup")
                     and exact("Catalog target " + subsequent_pin, "AXGroup")
                     and exact("Pinned agent source " + revisions["agentName"], "AXGroup")
                     and settings_observed(),
                     "a subsequent catalog update becomes reviewable after the receipt", child)
        capture("next-review-available")
        press(mac, child, "Close inspector")
        session.dock_quit(Mac, binary, child)
        session.wait(lambda: session.focused(mac, "Keep OChat open", "AXButton"),
                     "ordinary Quit preserves the draft until consent", child)
        press(mac, child, session.DISCARD_DRAFTS_AND_QUIT)
        if child.wait(timeout=20) != 0:
            raise RuntimeError("The packaged app did not quit cleanly")
    except Exception:
        if paired and child.poll() is None:
            with suppress(Exception):
                capture("failed-drive")
        raise
    finally:
        session.stop_owned(child)

    return {"requestedContentSize": list(size), "windowDimensions": dimensions,
            "initialSafeFocus": True, "cancelRestoredFocus": True, "typedModeratorConsent": True,
            "newStoppedPin": True, "originalHistoryAndDraft": True,
            "sameAuthorizedSource": True, "subsequentRevisionReviewable": True}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--size", action="append")
    args = parser.parse_args()
    check_host()
    sys.path.insert(0, str(args.gpuio_scripts.resolve(strict=True)))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    output, package = args.output.resolve(), args.package.resolve(strict=True)
    output.mkdir()
    extracted = output / "extracted"
    extracted.mkdir()
    manifest = extract(package, extracted)
    binary = extracted / BINARY
    roots = [REPO, package, args.gpuio_scripts.resolve().parent, args.gpuio_prefix.resolve()]
    if any(binary.is_relative_to(root) for root in roots):
        raise ValueError("Extract the package outside development roots")
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(roots)]
    sizes = [tuple(map(int, raw.split("x"))) for raw in (args.size or ["1280x800", "390x760"])]
    fixture = args.runtime_fixture.resolve(strict=True)
    cases = []
    for size in sizes:
        width, height = size
        daemon_dir = output / f"daemon-{width}x{height}"
        with runtime_hosts.daemon(fixture, daemon_dir, mode="--serve-prompt-upgrade") as (endpoint, _, control):
            revisions = json.loads((daemon_dir / "reviewed-revisions.json").read_text())

            def next_revision(child):
                published = daemon_dir / "next-revision"
                control("publish-next")
                session.wait(published.is_file, "subsequent runtime catalog publication", child)
                return published.read_text().strip()

            case = drive(binary, output / f"upgrade-{width}x{height}", size, sandbox,
                         endpoint, revisions, next_revision)
        case["host"] = json.loads((daemon_dir / "verified-upgrade.json").read_text())
        cases.append(case)
        write_json(output / f"prompt-upgrade-{width}x{height}.json", case)
    write_json(output / "prompt-upgrade.json", {
        "outcome": "pass",
        "revision": manifest["revision"], "artifactSha256": manifest["artifactSha256"],
        "cases": cases,
    })


if __name__ == "__main__":
    main()
