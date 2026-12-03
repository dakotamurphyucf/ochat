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


MODEL_A = "gpt-4.5-preview"
MODEL_B = "gpt-6-luna"
OPTION_B = MODEL_B + " · High reasoning"
NAME = "Review the model change"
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

    root, env, workspace, definition, *_ = session.setup_run(
        output, endpoint, dimensions, "configuration"
    )
    catalog = root / "configuration.sexp"
    catalog.write_text(f"""(configuration_choices
      (((adapter openai.responses) (profile first-party-openai-responses)
        (choices (((model {MODEL_A})) ((model {MODEL_B}) (reasoning_effort high)))))))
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

    def effective_is(model):
        with session.retained(mac, mac.find(TITLE, "Effective", "AXGroup")) as node:
            return node and contains_descendant(mac, node, model)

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
        assert first.body["model"] == MODEL_A, "Unexpected first wire model"
        session.set_field(mac, "Message", "AXTextArea", DRAFT)
        open_details()
        if wide:
            session.wait(lambda: session.focused(mac, "Next request model", "AXPopUpButton"),
                         "the actual Details picker focus after the composer shortcut", child)
        else:
            assert not session.enabled_button(mac, "Open model configuration")
        session.wait(lambda: effective_is(MODEL_A), "the actual effective held model", child)
        capture("effective-before-save")

        choose(mac, child, "Next request model", OPTION_B)
        wait_for(SAVED)
        assert effective_is(MODEL_A)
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
        assert second.body["model"] == MODEL_B, "Updated model did not reach the next wire request"
        assert second.body["reasoning"]["effort"] == "high", "Explicit reasoning override missing"
        open_details()
        session.wait(lambda: effective_is(MODEL_B), "the next effective model", child)
        capture("next-request-effective")
        finish(second, "The next request used the saved model and effort.")
        session.wait(lambda: session.transcript_contains(mac, "The next request used the saved model and effort."),
                     "the next request result", child)
        wait_for("Turn completed")
        press(mac, child, "Close inspector")
        in_sidebar(mac, child, "Runtime hosts")
        press(mac, child, "Manage provider")
        press(mac, child, "Sign out…")
        press(mac, child, "Sign out on host")
        wait_for("Signed out on this runtime.")
        press(mac, child, "Done")
        in_sidebar(mac, child, "Sessions")
        press(mac, child, NAME)
        open_details()
        wait_for("Host provider · Unavailable")
        assert effective_is(MODEL_B)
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
        "heldModel": MODEL_A, "nextWireModel": MODEL_B, "nextWireReasoningEffort": "high",
        "sameOriginDraftAndFocus": True, "observedProviderUnavailable": True,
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
    for size in dimensions:
        with serving() as (endpoint, arrivals):
            cases.append(drive(binary, output, size, sandbox, endpoint, arrivals))
    write_json(output / "conversation-configuration.json", {
        "outcome": "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases,
    })


if __name__ == "__main__":
    main()
