#!/usr/bin/env python3
"""Exercise real latest Studio analysis from a verified native app package."""

import argparse
import json
from pathlib import Path
import subprocess

import library
import session
import studio_files
import studio_workspace as studio
from qualification import BINARY, REPO, digest, extract, run, write_json
from smoke import COMMAND, KEY_Q, TITLE, find, wait

ENTRY = "src/review.chatml"
ORIGINAL = "(* é 😀 *)\r\nlet main input = Task.pure(`String(Review_policy.normalize))\r\n"
TYPO = ORIGINAL.replace("normalize", "normaliz")
NEWER = ORIGINAL.replace("normalize", "unknown_name")


def fixture(path):
    working, policy = studio.fixture(path)
    project_file = working / "chatml.project.json"
    project = json.loads(project_file.read_text())
    project["environments"] = {"review": {"modules": {"Review_policy": "self.Helpers"}}}
    project_file.write_text(json.dumps(project))
    (working / ENTRY).write_bytes(ORIGINAL.encode("utf-8"))
    (working / "src/helpers.chatml").write_text('let normalize = "ready"\n')
    return working, policy


def exercise(mac, child, path, width, working):
    from test_canvas import screenshot

    narrow = width <= 510
    studio.enter_studio(mac, child)
    studio.reopen_explorer(mac, child, compact=narrow)
    library.choose(mac, child, "Source root", "Root 1")
    if narrow:
        studio_files.close_pane(mac, child, "Explorer", "Toggle Explorer")
    studio_files.open_local(mac, child, working)
    studio.reopen_explorer(mac, child, compact=narrow)
    library.press(mac, child, "Select Project chatml.project.json")
    if narrow:
        studio_files.close_pane(mac, child, "Explorer", "Toggle Explorer")
    studio.reopen_explorer(mac, child, compact=narrow)
    library.press(mac, child, "Browse folder src")
    library.press(mac, child, "Open src/review.chatml")
    studio.expect_editor(mac, child, ORIGINAL)
    wait(lambda: session.transcript_contains(mac, "No diagnostics"), "the clean real Project", child)
    studio_files.editor_text(mac, TYPO)
    wait(lambda: session.transcript_contains(mac, "1 diagnostic"), "the unsaved typing diagnostic", child)
    library.press(mac, child, "Open Problems")
    wait(lambda: session.transcript_contains(mac, "normaliz")
         and session.transcript_contains(mac, "src/review.chatml · 2:"),
         "the real checker message and CRLF editor location", child)
    screenshot(mac, path / "diagnostic.png", title=TITLE)

    if narrow:
        library.press(mac, child, "Toggle agent definition")
    studio.choose_boundary(mac, child, "Project environment", studio.END, "review")
    if narrow:
        studio_files.close_pane(mac, child, "Agent definition", "Toggle agent definition")
    wait(lambda: session.transcript_contains(mac, "1 diagnostic"),
         "the reauthorized explicit environment", child)
    studio_files.editor_text(mac, NEWER)
    studio_files.editor_text(mac, ORIGINAL)
    wait(lambda: session.transcript_contains(mac, "No diagnostics")
         and not session.transcript_contains(mac, "unknown_name")
         and not session.transcript_contains(mac, "src/review.chatml · 2:"),
         "only the latest corrected editor revision is reported", child)
    screenshot(mac, path / "cleared.png", title=TITLE)
    assert (working / ENTRY).read_bytes() == ORIGINAL.encode("utf-8")
    studio_files.editor_text(mac, TYPO)
    library.press(mac, child, "Close src/review.chatml")
    wait(lambda: session.enabled_button(mac, "Keep draft and close"), "the pending tab close", child)
    library.press(mac, child, "Keep draft and close")
    wait(lambda: not find(mac, "Open Problems", "AXButton")
         and not find(mac, "Hide Problems", "AXButton"),
         "closed source withdraws its analysis", child)


def drive(binary, output, dimensions, endpoint, arrivals, *, cli):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery import element_rect
    from test_gallery_desktop_macos import panel_key

    output.mkdir(mode=0o700)
    working, policy = fixture(output)
    environment = {"HOME": str(output / "home"), "TMPDIR": str(output / "tmp"),
                   "PATH": "/usr/bin:/bin:/usr/sbin:/sbin", "LC_ALL": "C",
                   "API_URL": endpoint, "OPENAI_API_KEY": "studio-analysis-loopback-only"}
    for operation in ("setup", "configure-environment"):
        run(cli, "provider", operation,
            "-key", f"studio-analysis-{operation}", cwd=output, env=environment, timeout=30)
    with (output / "process.log").open("xb") as log:
        child = subprocess.Popen([
            binary, "--content-width", str(dimensions[0]), "--content-height", str(dimensions[1]),
            "--developer-policy", policy,
        ], cwd=output, env=environment, start_new_session=True, stdout=log, stderr=subprocess.STDOUT)
    mac = None
    try:
        mac = Mac(child.pid, child)
        session.connect_local(mac, child, working, working / "review.chatmd", expected="New session")
        with session.retained(mac, mac.window(TITLE)) as window:
            measured = element_rect(mac, window)[2:]
        assert all(abs(a - b) <= 2 for a, b in zip(measured, dimensions)), measured
        session.create_saved(mac, child, studio.NAME)
        exercise(mac, child, output, dimensions[0], working)
        panel_key(mac, KEY_Q, COMMAND)
        library.press(mac, child, "Quit OChat")
        assert child.wait(timeout=20) == 0
        assert arrivals.empty()
        return {"requested": dimensions, "actual": measured, "project": "review",
                "replaced_draft": True, "closed_tab_withdrew_analysis": True, "provider_calls": 0}
    except Exception:
        if mac and child.poll() is None:
            screenshot(mac, output / "failure.png", title=TITLE)
        raise
    finally:
        session.stop_owned(child)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("package", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path,
                        help="Use this already-built local OChat CLI to initialize the fixture")
    parser.add_argument("--size", action="append")
    args = parser.parse_args()
    output = args.output.resolve()
    output.mkdir(mode=0o700)
    manifest = extract(args.package.resolve(), output / "extracted")
    app = output / "extracted" / BINARY
    cli = args.embedded_cli or REPO / "_build/default/bin/main.exe"
    results = []
    for size in args.size or ["1440x900", "390x780"]:
        dimensions = tuple(map(int, size.split("x")))
        with session.serving() as (endpoint, arrivals):
            results.append(drive(app, output / size, dimensions, endpoint, arrivals, cli=cli))
    write_json(output / "receipt.json",
               {"package": manifest, "binary_sha256": digest(app), "results": results})


if __name__ == "__main__":
    main()
