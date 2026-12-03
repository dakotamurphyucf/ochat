#!/usr/bin/env python3
"""Verify native next-request settings against a held real Responses request."""

import argparse
from contextlib import redirect_stdout
from pathlib import Path
import sys
import traceback

from conversation_input import contains_descendant
from library import choose, choose_session, in_sidebar, press
from qualification import BINARY, REPO, check_host, extract, write_json
import session
from session_provider import serving
from smoke import TITLE, deny_profile, window_dimensions


MODEL_A = "gpt-5.6-sol"
MODEL_B = "gpt-6-luna"
INITIAL = MODEL_A + " · Low reasoning"
NEXT = MODEL_A + " · High reasoning"
PORTABLE = MODEL_B + " · High reasoning"
NAME = "Review the settings change"
PORTABLE_NAME = "Review the portable model change"
PORTABLE_INPUT = "Keep this authored input in the next request."
HELD = "Keep the first provider request open."
DRAFT = "Review the next request from cafés 🧪."
SAVED = "Saved for the next request."


def finish(stream, text):
    def complete(request):
        request.message(text, finalize=True)
        request.complete()

    stream.perform(complete)
    stream.perform(None)


def drive(binary, output, dimensions, sandbox, endpoint, arrivals):
    from test_agent_chat import Mac
    from test_canvas import screenshot

    root, env, workspace, definition, alternate_workspace, alternate_definition = session.setup_run(
        output, endpoint, dimensions, "configuration"
    )
    initial = f'<config model="{MODEL_A}" reasoning_effort="low"/>\n'
    for source in (definition, alternate_definition):
        source.write_text(initial + source.read_text())
    catalog = root / "configuration.sexp"
    catalog.write_text(f"""(workspaces
      (((id "Portable-workspace")
        (source (physical "./{alternate_workspace.name}"))
        (access shared_write))))
    (prompts
      (((id "Portable-agent")
        (path "./{alternate_workspace.name}/{alternate_definition.name}")
        (allowed_workspaces ("Portable-workspace"))
        (permission_profile embedded.interactive))))
    (configuration_choices
      (((adapter openai.responses) (profile first-party-openai-responses)
        (choices (((model {MODEL_A}) (reasoning_effort low))
                  ((model {MODEL_A}) (reasoning_effort high))
                  ((model {MODEL_B}) (reasoning_effort high)))))))
    """)
    child = session.launch(binary, root, env, "configuration", dimensions, sandbox,
                           ("--local-catalog", str(catalog)))
    mac = Mac(child.pid, child)
    captures = {}
    wide = dimensions[0] > 440

    def capture(label):
        bounds = window_dimensions(mac)
        if bounds:
            captures[label] = list(bounds)
        screenshot(mac, root / f"{label}.png", title=TITLE)

    def wait_for(text):
        return session.wait(lambda: session.find(mac, text), text, child)

    def save_choice(label, *, excluded=()):
        choose(mac, child, "Next request model", label, excluded=excluded)
        session.wait(
            lambda: session.find(mac, SAVED)
            and session.field_equals(mac, "Next request model", "AXPopUpButton", label),
            f"the host acknowledged and reread {label}", child,
        )

    def effective_is(label):
        with session.retained(mac, mac.find(TITLE, "Effective", "AXGroup")) as node:
            return node and contains_descendant(mac, node, label)

    def body_is(stream, model, effort):
        assert stream.body["model"] == model, "Unexpected wire model"
        assert stream.body["reasoning"]["effort"] == effort, "Unexpected wire reasoning effort"

    def complete_empty(stream):
        stream.perform(lambda request: request.complete())
        stream.perform(None)
        wait_for("Turn completed")

    def open_details():
        if wide:
            press(mac, child, "Open model configuration")
        elif not session.find(mac, "Model configuration"):
            press(mac, child, "Session inspector")
        wait_for("Model configuration")

    try:
        session.connect_local(mac, child, workspace, definition, expected="New session")
        choose_session(mac, child, NAME)
        if session.enabled_button(mac, "Start"):
            press(mac, child, "Start")
        first = session.send_message(mac, child, arrivals, HELD)
        body_is(first, MODEL_A, "low")
        session.set_field(mac, "Message", "AXTextArea", DRAFT)
        open_details()
        if wide:
            session.wait(lambda: session.focused(mac, "Next request model", "AXPopUpButton"),
                         "the actual Details picker focus after the composer shortcut", child)
        else:
            assert not session.find(mac, "Open model configuration", "AXButton")
        session.wait(lambda: effective_is(INITIAL), "the actual effective held settings", child)
        capture("effective-before-save")

        save_choice(NEXT, excluded=(PORTABLE,))
        assert effective_is(INITIAL)
        assert arrivals.empty() and not first.finished.is_set(), "Saving started a provider request"
        capture("saved-for-next-request")

        press(mac, child, "Close inspector")
        opener = "Open model configuration" if wide else "Session inspector"
        session.wait(lambda: session.focused(mac, opener, "AXButton"),
                     f"focus restored to {opener}", child)
        assert session.field_equals(mac, "Message", "AXTextArea", DRAFT)
        finish(first, "The held request used its original model.")
        session.wait(lambda: session.transcript_contains(mac, "The held request used its original model."),
                     "the original request result", child)
        in_sidebar(mac, child, "Sessions")
        press(mac, child, NAME)
        session.wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT),
                     "exact composer draft after leaving and reopening the session", child)
        second = session.send_message(mac, child, arrivals, DRAFT)
        body_is(second, MODEL_A, "high")
        open_details()
        session.wait(lambda: effective_is(NEXT), "the next effective settings", child)
        capture("next-request-effective")
        second_result = "The next request used the saved reasoning effort."
        finish(second, second_result)
        if not wide:
            press(mac, child, "Close inspector")
        session.wait(lambda: session.transcript_contains(mac, second_result),
                     "the next request result", child)
        wait_for("Turn completed")
        if not wide:
            open_details()
        save_choice(INITIAL, excluded=(PORTABLE,))
        press(mac, child, "Close inspector")

        in_sidebar(mac, child, "Sessions")
        choose_session(mac, child, PORTABLE_NAME,
                       workspace="Portable-workspace", definition="Portable-agent")
        if session.enabled_button(mac, "Start"):
            press(mac, child, "Start")
        portable_source = session.send_message(mac, child, arrivals, PORTABLE_INPUT)
        body_is(portable_source, MODEL_A, "low")
        complete_empty(portable_source)
        open_details()
        save_choice(PORTABLE)
        capture("portable-model-selected")
        press(mac, child, "Close inspector")
        portable_next = session.send_message(mac, child, arrivals, DRAFT)
        body_is(portable_next, MODEL_B, "high")
        assert list(portable_next.user_messages())[-2:] == [PORTABLE_INPUT, DRAFT]
        finish(portable_next, "The new model received the retained authored input.")
        wait_for("The new model received the retained authored input.")
        wait_for("Turn completed")

        in_sidebar(mac, child, "Runtime hosts")
        press(mac, child, "Manage provider")
        press(mac, child, "Sign out…")
        press(mac, child, "Sign out on host")
        wait_for("Signed out on this runtime.")
        press(mac, child, "Done")
        in_sidebar(mac, child, "Sessions")
        press(mac, child, PORTABLE_NAME)
        open_details()
        wait_for("Host provider · Unavailable")
        assert effective_is(PORTABLE)
        capture("host-provider-unavailable")
        session.dock_quit(Mac, binary, child)
        assert child.wait(timeout=20) == 0
    except Exception:
        if child.poll() is None:
            try:
                capture("failed-drive")
                with (root / "failed-accessibility.txt").open("w") as report:
                    with redirect_stdout(report):
                        mac.dump(TITLE)
            except Exception as diagnostic_error:
                traceback.print_exception(type(diagnostic_error), diagnostic_error,
                                          diagnostic_error.__traceback__, file=sys.stderr,
                                          chain=False)
        raise
    finally:
        session.stop_owned(child)

    return {
        "requestedContentSize": list(dimensions), "windowDimensions": captures,
        "heldModel": MODEL_A, "heldReasoningEffort": "low",
        "nextWireModel": MODEL_A, "nextWireReasoningEffort": "high",
        "portableHistoryWireModel": MODEL_B, "portableHistoryRetainedAuthoredInput": True,
        "incompatibleModelFiltered": True, "sameOriginDraftAndFocus": True,
        "observedProviderUnavailable": True,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--size", action="append")
    args = parser.parse_args()
    check_host()
    scripts = args.gpuio_scripts.resolve(strict=True)
    sys.path.insert(0, str(scripts))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    extracted = output / "extracted"
    extracted.mkdir()
    package = args.package.resolve(strict=True)
    manifest = extract(package, extracted)
    binary = extracted / BINARY
    roots = [REPO, package, scripts.parent, args.gpuio_prefix.resolve(strict=True)]
    if any(binary.is_relative_to(root) for root in roots):
        raise ValueError("Extract the package outside development roots")
    sandbox = ["/usr/bin/sandbox-exec", "-p", deny_profile(roots)]
    dimensions = [tuple(map(int, size.split("x"))) for size in (args.size or ["1280x800", "390x760"])]
    cases = []
    artifact = {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"],
    }
    for size in dimensions:
        with serving() as (endpoint, arrivals):
            case = drive(binary, output, size, sandbox, endpoint, arrivals)
        width, height = size
        write_json(output / f"configuration-{width}x{height}" / "receipt.json",
                   {**artifact, "case": case})
        cases.append(case)
    write_json(output / "conversation-configuration.json", {**artifact, "cases": cases})


if __name__ == "__main__":
    main()
