#!/usr/bin/env python3
"""Qualify native Skills against server-owned instruction sources."""

import argparse
from contextlib import redirect_stdout
from hashlib import sha256
from pathlib import Path
import sys
import time

import inspector
import library
from loopback_link import interruptible_link
from qualification import BINARY, REPO, check_host, extract, run, write_json
import runtime_hosts
import session
from session_provider import serving
from smoke import TITLE, deny_profile, enabled, window_dimensions


HOST = "Skills host"
SESSION = "Review instruction packages"
REPOSITORY = "Repository review"
RELEASE = "Release review"
PROJECT = "Project guidance"
REPLACEMENT_TEXT = "Review the revised fixture checklist."
REPOSITORY_TEXT = "Inspect the checked source and cite the concrete evidence."
RELEASE_TEXT = "Confirm the packaging inputs and receipts."
PROJECT_TEXT = "Project guidance is separate from selected skills."
SOURCE = "Inspect source instructions"
CAPTURE = "Capture snapshot"
READ = "Read captured snapshot"
ACTIVATE = "Activate capture"
REMOVE = "Remove selection"
SELECTED = "Selected by this session"
REFRESH = "Refresh discovery"


def descendant(mac, group, label):
    values, children = mac.node_values(group)
    try:
        if label in values[1:]:
            return mac.retain(group)
        for child in children:
            found = descendant(mac, child, label)
            if found:
                return found
        return None
    finally:
        for child in children:
            mac.release(child)


def card_has(mac, card, label):
    with session.retained(mac, mac.find(TITLE, card, "AXGroup")) as group:
        with session.retained(mac, descendant(mac, group, label) if group else None) as item:
            return item is not None


def inspector_scroll(mac, child, available, description):
    from test_gallery import element_rect

    for direction, steps in ((-1, 10), (1, 20)):
        for _ in range(steps):
            if available():
                return
            with session.retained(mac, mac.find(TITLE, "Skills panel", "AXGroup")) as panel:
                if not panel:
                    break
                x, y, width, height = element_rect(mac, panel)
            session.scroll_owned(mac, (x + width * .7, y + height * .65), direction * 230)
            time.sleep(.1)
    session.wait(available, description, child)


def card_press(mac, child, card, label):
    def press_when_enabled():
        with session.retained(mac, mac.find(TITLE, card, "AXGroup")) as group:
            with session.retained(mac, descendant(mac, group, label) if group else None) as item:
                if not item or not enabled(mac, item):
                    return False
                mac.perform(item, "AXScrollToVisible")
                mac.perform(item, "AXPress")
                return True

    inspector_scroll(mac, child, press_when_enabled, f"enabled {label} for {card}")


def panel_press(mac, child, label):
    def available():
        return session.enabled_button(mac, label)

    inspector_scroll(mac, child, available, label)
    library.press(mac, child, label)


def select_host(mac, child):
    library.in_sidebar(mac, child, "Sessions")
    with session.retained(mac, mac.wait_find(TITLE, "Runtime host", "AXPopUpButton")) as popup:
        mac.perform(popup, "AXPress")

    def choose_exact_option():
        with session.retained(mac, mac.find(TITLE, "Runtime host", "AXList")) as options:
            with session.retained(mac, descendant(mac, options, HOST) if options else None) as item:
                if not item:
                    return False
                mac.perform(item, "AXPress")
                return True

    session.wait(choose_exact_option, "the named Skills host", child)
    session.wait(lambda: session.field_equals(mac, "Runtime host", "AXPopUpButton", HOST)
                 and not session.find(mac, "Runtime host", "AXList")
                 and session.find(mac, "Search this runtime", "AXTextField"),
                 "the verified Skills host catalog", child)


def drive(binary, fixture, output, dimensions, sandbox, endpoint, set_online, provider_endpoint,
          daemon_dir, *, cli=None):
    from test_agent_chat import Mac
    from test_canvas import screenshot

    run_dir, env, *_ = session.setup_run(output, provider_endpoint, dimensions, "skills", cli=cli)
    credential = run_dir / "skills-daemon.token"
    credential.write_text("fixture-daemon-conversation")
    credential.chmod(0o600)
    child = session.launch(binary, run_dir, env, "skills", dimensions, sandbox)
    mac = Mac(child.pid, child)
    wait = session.wait
    contains = lambda text: session.transcript_contains(mac, text)
    body_names = (REPOSITORY_TEXT, RELEASE_TEXT, PROJECT_TEXT, REPLACEMENT_TEXT)
    captures = {}

    def capture(name):
        captures[name] = list(window_dimensions(mac))
        screenshot(mac, run_dir / f"{name}.png", title=TITLE)

    def open_skills():
        if not session.find(mac, "Skills", "AXRadioButton"):
            library.press(mac, child, "Session inspector")
        inspector.press_tab(mac, "Skills")
        wait(lambda: contains("Instruction packages"), "the mounted Skills inspector", child)
        wait(lambda: session.enabled_button(mac, REFRESH), "authorized instruction inspection", child)

    def selected(card):
        return card_has(mac, card, SELECTED)

    def require_selected(*cards):
        for card in cards:
            inspector_scroll(mac, child, lambda: selected(card), f"host confirmed {card}")

    def activate(card):
        card_press(mac, child, card, CAPTURE)
        card_press(mac, child, card, ACTIVATE)
        require_selected(card)

    def workbench_ready():
        actual = window_dimensions(mac)
        return (actual and all(abs(a - b) <= 1 for a, b in zip(actual, dimensions))
                and contains("Session overview"))

    try:
        wait(workbench_ready, "the settled initial workbench geometry", child)
        if dimensions[0] > 660:
            wait(lambda: session.enabled_button(mac, "Runtime hosts"),
                 "the regular-width sidebar has settled", child)
        runtime_hosts.activate(mac, child)
        runtime_hosts.pair_form(mac, child, credential, endpoint)
        session.set_field(mac, "Profile name", "AXTextField", HOST)
        library.press(mac, child, "Review pairing")
        wait(lambda: session.focused(mac, "Cancel", "AXButton"), "the pairing review", child)
        library.press(mac, child, "Confirm pairing")
        wait(lambda: contains(f"{HOST} paired")
             and not session.find(mac, "Profile name", "AXTextField"), "the durable Skills approval", child)
        select_host(mac, child)
        library.choose_session(mac, child, SESSION, "restart.workspace", "restart.prompt")
        open_skills()
        assert not any(map(contains, body_names))
        panel_press(mac, child, REFRESH)
        wait(lambda: contains(RELEASE) and contains(REPOSITORY),
             "both authorized skill manifests", child)
        assert not any(map(contains, body_names))
        card_press(mac, child, REPOSITORY, SOURCE)
        wait(lambda: contains(REPOSITORY_TEXT), "the explicitly opened source member", child)
        assert not contains(RELEASE_TEXT)
        capture("skills-source-preview")
        card_press(mac, child, REPOSITORY, SOURCE)
        wait(lambda: not contains(REPOSITORY_TEXT), "collapse releases the source body", child)

        card_press(mac, child, REPOSITORY, CAPTURE)
        wait(lambda: card_has(mac, REPOSITORY, READ), "the exact reviewed snapshot", child)
        assert not any(map(contains, body_names))
        card_press(mac, child, REPOSITORY, READ)
        wait(lambda: contains(REPOSITORY_TEXT), "the exact captured member preview", child)
        capture("skills-captured-preview")
        library.press(mac, child, "Close inspector")
        wait(lambda: not contains("Instruction packages") and not contains(REPOSITORY_TEXT),
             "closing the inspector removes the captured disclosure", child)
        open_skills()
        panel_press(mac, child, REFRESH)
        wait(lambda: card_has(mac, REPOSITORY, CAPTURE) and not card_has(mac, REPOSITORY, READ),
             "reopening requires a new capture", child)
        card_press(mac, child, REPOSITORY, CAPTURE)
        card_press(mac, child, REPOSITORY, ACTIVATE)
        wait(lambda: selected(REPOSITORY) and not contains(REPOSITORY_TEXT),
             "verified selection without an implicit preview", child)
        card_press(mac, child, REPOSITORY, CAPTURE)
        card_press(mac, child, REPOSITORY, READ)
        wait(lambda: contains(REPOSITORY_TEXT), "the selected package and its expanded capture", child)
        capture("skills-selected-capture")
        panel_press(mac, child, REFRESH)
        wait(lambda: card_has(mac, RELEASE, CAPTURE), "rediscovery before adding another skill", child)
        activate(RELEASE)
        require_selected(RELEASE, REPOSITORY)

        card_press(mac, child, REPOSITORY, CAPTURE)
        card_press(mac, child, REPOSITORY, READ)
        wait(lambda: contains(REPOSITORY_TEXT), "original source material", child)
        skill = daemon_dir / "working-copy" / "repository-review" / "SKILL.md"
        original_digest = sha256(skill.read_bytes()).hexdigest()
        with skill.open("a") as updated:
            updated.write(REPLACEMENT_TEXT + "\n")
        replacement_digest = sha256(skill.read_bytes()).hexdigest()
        card_press(mac, child, REPOSITORY, "Replace with capture")
        inspector_scroll(mac, child, lambda: contains("Instructions changed."),
                         "stale capture refused with recovery guidance")
        require_selected(RELEASE, REPOSITORY)
        assert card_has(mac, REPOSITORY, f"Effective selection · r2 · SHA-256 {original_digest}")
        assert not any(map(contains, body_names))
        panel_press(mac, child, REFRESH)
        inspector_scroll(mac, child,
                         lambda: card_has(mac, REPOSITORY, f"Source changed · SHA-256 {replacement_digest}"),
                         "the rediscovered source differs from the effective pin")
        card_press(mac, child, REPOSITORY, CAPTURE)
        card_press(mac, child, REPOSITORY, READ)
        wait(lambda: contains(REPLACEMENT_TEXT), "explicitly reviewed replacement bytes", child)
        card_press(mac, child, REPOSITORY, "Replace with capture")
        inspector_scroll(mac, child,
                         lambda: card_has(mac, REPOSITORY,
                                          f"Effective selection · r3 · SHA-256 {replacement_digest}"),
                         "the host confirms replacement revision and exact digest")
        require_selected(RELEASE, REPOSITORY)
        assert not any(map(contains, body_names))

        panel_press(mac, child, REFRESH)
        panel_press(mac, child, "Discover project guidance")
        inspector_scroll(mac, child, lambda: card_has(mac, PROJECT, CAPTURE),
                         "the separate project manifest")
        activate(PROJECT)
        require_selected(PROJECT, RELEASE, REPOSITORY)

        card_press(mac, child, RELEASE, SOURCE)
        wait(lambda: contains(RELEASE_TEXT), "explicit selected skill disclosure", child)
        set_online(False)
        wait(lambda: contains("Disconnected") and not contains("Instruction packages")
             and not any(map(contains, body_names)),
             "real link failure retires inspector bodies and access", child, timeout=30)
        capture("skills-disconnected")
        if session.enabled_button(mac, "Close inspector"):
            library.press(mac, child, "Close inspector")
        wait(lambda: session.enabled_button(mac, "Reconnect"),
             "the conversation offers explicit reconnect", child)
        set_online(True)
        library.press(mac, child, "Reconnect")
        wait(lambda: session.find(mac, "Message", "AXTextArea"),
             "the verified same-approval conversation", child)
        open_skills()
        require_selected(REPOSITORY, RELEASE, PROJECT)
        assert not any(map(contains, body_names))
        card_press(mac, child, RELEASE, REMOVE)
        panel_press(mac, child, REFRESH)
        inspector_scroll(mac, child, lambda: card_has(mac, RELEASE, "Available on this host"),
                         "removed skill remains discoverable without its pin")
        require_selected(REPOSITORY, PROJECT)
        capture("skills-effective-selection")
        card_press(mac, child, REPOSITORY, SOURCE)
        wait(lambda: contains(REPOSITORY_TEXT), "fresh disclosure before quiet revocation", child)
        runtime_hosts.replace_credential(credential, "read")
        replacement = run(fixture, "--repair-approval", env["HOME"], HOST,
                          cwd=run_dir, env=env, timeout=10, capture=True)
        assert "approved replacement verified de novo" in replacement
        wait(lambda: contains("This saved approval changed")
             and not contains("Instruction packages") and not any(map(contains, body_names)),
             "quiet approval replacement discards expanded instruction bytes", child, timeout=6)
        capture("skills-revoked")
        select_host(mac, child)
        library.press(mac, child, SESSION)
        wait(lambda: session.enabled_button(mac, "Session inspector")
             and not session.find(mac, "Message", "AXTextArea"),
             "the newly authorized read-only conversation", child)
        open_skills()
        require_selected(REPOSITORY, PROJECT)
        assert not any(map(contains, body_names))
        card_press(mac, child, REPOSITORY, CAPTURE)
        inspector_scroll(mac, child,
                         lambda: card_has(mac, REPOSITORY, "Replace with capture"),
                         "the read-only capture is offered")
        with session.retained(mac, mac.find(TITLE, REPOSITORY, "AXGroup")) as group:
            for action in ("Replace with capture", REMOVE):
                with session.retained(mac, descendant(mac, group, action)) as control:
                    assert control and not session.enabled(mac, control), action
        card_press(mac, child, REPOSITORY, READ)
        wait(lambda: contains(REPLACEMENT_TEXT), "explicit preview under new read-only grant", child)
        capture("skills-read-only")
        session.dock_quit(Mac, binary, child)
        assert child.wait(timeout=20) == 0
    except Exception:
        if child.poll() is None:
            try:
                capture("failed-skills")
                with (run_dir / "failed-accessibility.txt").open("w") as report:
                    with redirect_stdout(report):
                        mac.dump(TITLE)
            except Exception as error:
                print(f"Could not capture failed Skills: {error}", file=sys.stderr)
        raise
    finally:
        session.stop_owned(child)

    return {
        "requestedContentSize": dimensions, "windowDimensions": captures,
        "namedDiscoveryAndExplicitMemberPreview": True, "captureAndActivation": True,
        "closeInspectorRetiresCapture": True,
        "otherSelectionsPreserved": True, "separateProjectGuidance": True,
        "staleCaptureRejectedAndExplicitReplacement": True,
        "physicalLinkLossAndExplicitReconnect": True,
        "selectedRemovalAndApprovalFence": True, "reauthorizedReaderCannotMutate": True,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path,
                        help="Use this already-built local OChat CLI to initialize the fixture")
    parser.add_argument("--size", action="append", default=None)
    args = parser.parse_args()
    check_host()
    scripts = args.gpuio_scripts.resolve(strict=True)
    prefix = args.gpuio_prefix.resolve(strict=True)
    sys.path.insert(0, str(scripts))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    package = args.package.resolve(strict=True)
    extracted = output / "extracted"
    extracted.mkdir(mode=0o700)
    manifest = extract(package, extracted)
    binary = extracted / BINARY
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile([REPO, package, scripts.parent, prefix])]
    fixture = args.runtime_fixture.resolve(strict=True)
    dimensions = [tuple(map(int, size.split("x"))) for size in (args.size or ["1280x800", "390x760"])]
    cases = []
    for width, height in dimensions:
        daemon_dir = output / f"daemon-{width}x{height}"
        with (runtime_hosts.daemon(fixture, daemon_dir, mode="--serve-skills") as
              (daemon_endpoint, _, _),
              interruptible_link(daemon_endpoint) as (endpoint, set_online),
              serving() as (provider_endpoint, arrivals)):
            cases.append(drive(binary, fixture, output, (width, height), sandbox,
                               endpoint, set_online, provider_endpoint, daemon_dir,
                               cli=args.embedded_cli))
            assert arrivals.empty()
    write_json(output / "skills.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
