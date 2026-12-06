#!/usr/bin/env python3
"""Exercise a named Project's isolated copy, Save and immutable publication."""

import argparse
from contextlib import ExitStack, redirect_stdout
import json
from pathlib import Path
import sys
from threading import Lock

import library
import runtime_hosts
import session
import studio_files
import studio_workspace as studio
from qualification import BINARY, REPO, digest, extract, run, write_json
from send_receipt_relay import fault_link
from smoke import COMMAND, KEY_ESCAPE, TITLE, find, wait

HOST = "Build host"
REVIEW_HOST = "Copy review host"
SESSION = "Publish a reviewed working copy"
TOKEN = "fixture-daemon-publication"
PACKAGE = "Review Project"
PROJECT = "publication.project.json"
ROOT = "src/main.chatml"
UTILITY = "packages/utility/src/util.chatml"
ROOT_BYTES = b"let main input = Task.pure(`String(Imported.value))\n"
UTILITY_BYTES = b'let value = "Original utility"\n'
EDITED_ROOT = "let marker = 42\n" + ROOT_BYTES.decode("utf-8")
EDITED_UTILITY = 'let value = "Saved dependency π"\n'
NEWER = EDITED_ROOT + "(* newer local draft *)\n"
BEGIN = "authoring.bundle.begin"
CHUNK = "authoring.bundle.chunk"
COMMIT = "authoring.bundle.commit"
READ_BEGIN = "authoring.bundle.read_begin"
STATUS = "authoring.bundle.status"


class PublicationFault:
    def __init__(self, drop):
        self.drop = drop
        self.lock = Lock()
        self.events = []
        self.begin = None

    def response(self, request, encoded):
        method = request.get("method", "")
        if not method.startswith("authoring.bundle."):
            return encoded
        reply = json.loads(encoded)
        with self.lock:
            params = request.get("params", {})
            successful = "result" in reply
            if method == BEGIN and self.begin is None and successful:
                self.begin = params
            elif method == BEGIN and successful:
                assert params.get("parent_context") is None, "A standalone review retained the expired parent"
                assert params["idempotency_key"] != self.begin["idempotency_key"]
                assert params["manifest"] == self.begin["manifest"]
            if method == READ_BEGIN and successful:
                assert params == self.begin, "Read Begin changed the original manifest, key or parent"
            drop = successful and method == self.drop
            self.events.append({"method": method, "admitted": successful, "lostReply": drop,
                                "key": params.get("idempotency_key")})
            if drop:
                self.drop = None
                return None
        return encoded

    def counts(self):
        with self.lock:
            return {method: sum(row["method"] == method for row in self.events)
                    for method in (BEGIN, COMMIT, READ_BEGIN, STATUS)}


def select_paired_host(mac, child, host):
    from test_gallery_desktop_macos import panel_key

    def select():
        menu = mac.find(TITLE, "Runtime host", "AXList")
        if not menu:
            library.activate(mac, "Runtime host", "AXPopUpButton")
            menu = wait(lambda: mac.find(TITLE, "Runtime host", "AXList"),
                        "the Library host picker", child)
        with session.retained(mac, menu):
            options = mac.children(menu)
            try:
                for option in options:
                    if mac.text(option, "AXTitle") == host:
                        mac.perform(option, "AXPress")
                        return True
            finally:
                for option in options:
                    mac.release(option)
        # A picker opened during route entry may still hold the previous Library snapshot.
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not find(mac, "Runtime host", "AXList"),
             "closed the pre-refresh host picker", child)
        return False

    wait(select, f"the confirmed {host} in Library's refreshed host list", child)
    wait(lambda: not find(mac, "Runtime host", "AXList")
         and session.field_equals(mac, "Runtime host", "AXPopUpButton", host),
         "selected the exact named Library host", child)


def create_named_session(mac, child, credential, endpoint, *, host, name):
    runtime_hosts.activate(mac, child)
    runtime_hosts.pair_form(mac, child, credential, endpoint, name=host)
    library.press(mac, child, "Review pairing")
    wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe pairing review", child)
    library.press(mac, child, "Confirm pairing")
    wait(lambda: session.transcript_contains(mac, f"{host} paired")
         and session.focused(mac, host, "AXButton"),
         "named runtime approval and focus", child)
    library.in_sidebar(mac, child, "Sessions")
    select_paired_host(mac, child, host)
    library.choose_session(mac, child, name, "restart.workspace", "restart.prompt")


def pair(mac, child, credential, endpoint, *, host=HOST, name=SESSION):
    create_named_session(mac, child, credential, endpoint, host=host, name=name)
    studio.enter_studio(mac, child, name)


def open_capture(mac, child, compact):
    studio.reopen_explorer(mac, child, compact=compact)
    library.choose(mac, child, "Source root", "Root 1")
    library.press(mac, child, f"Select Project {PROJECT}")
    if compact and find(mac, "Hide Explorer", "AXButton"):
        library.press(mac, child, "Hide Explorer")
    if compact and not find(mac, "Open Project", "AXButton"):
        library.press(mac, child, "Toggle agent definition")
    library.choose(mac, child, "Project entry", "main")
    library.press(mac, child, "Open Project")
    if compact and find(mac, "Hide Agent definition", "AXButton"):
        library.press(mac, child, "Hide Agent definition")
    studio.reopen_explorer(mac, child, compact=compact)
    wait(lambda: find(mac, f"Open captured {ROOT}", "AXButton"), "exact remote Project inventory", child)
    library.press(mac, child, f"Open captured {ROOT}")
    studio.expect_editor(mac, child, ROOT_BYTES.decode())


def copy_review(mac, child):
    studio_files.action(mac, child, "Open working copy…")
    wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe copy chooser", child)
    library.choose(mac, child, "Working copy source", "Remote Project capture")
    wait(lambda: session.enabled_button(mac, "Create local copy and open"),
         "authorized remote copy inventory", child)
    library.choose(mac, child, "Open member", UTILITY)
    session.set_field(mac, "Local folder name", "AXTextField", PACKAGE)
    wait(lambda: session.field_equals(mac, "Local folder name", "AXTextField", PACKAGE),
         "the explicitly named destination copy", child)


def install_copy(mac, child, directory):
    session.choose(mac, child, directory, label="Create local copy and open", accept="Choose folder")


def save(mac, child, file, contents):
    from test_gallery_desktop_macos import panel_key
    session.set_field(mac, studio.EDITOR, studio.ROLE, contents)
    studio.expect_editor(mac, child, contents)
    panel_key(mac, 1, COMMAND)
    wait(lambda: file.read_bytes() == contents.encode(), f"exact Save of {file.name}", child)
    wait(lambda: find(mac, "Saved to disk.", "AXStaticText"), "the clean Save acknowledgement", child)


def local_root(mac, child, compact):
    studio.reopen_explorer(mac, child, compact=compact)
    wait(lambda: session.enabled_button(mac, f"Open {UTILITY}"),
         "the working-copy utility directory", child)
    source_folder = Path(UTILITY).parent
    for folder in (source_folder, source_folder.parent, Path(ROOT).parent):
        library.press(mac, child, "Up to parent folder")
        label = f"Browse folder {folder.as_posix()}"
        wait(lambda: session.enabled_button(mac, label), label, child)
    library.press(mac, child, f"Browse folder {Path(ROOT).parent.as_posix()}")
    library.press(mac, child, f"Open {ROOT}")


def verify_compact_editor(mac, child):
    from test_gallery import element_rect

    with session.retained(mac, mac.wait_find(TITLE, studio.EDITOR, studio.ROLE)) as editor:
        _, _, _, height = element_rect(mac, editor)
    assert height >= 310, ("compact Studio editing area", height)
    assert not find(mac, "Open working copy…", "AXButton")
    wait(lambda: find(mac, f"Back to {SESSION}", "AXButton")
         or find(mac, "Return to session", "AXButton"), "the original return action", child)
    return height


def review_publish(mac, child):
    if not find(mac, "Capture saved sources", "AXButton"):
        library.press(mac, child, "Toggle agent definition")
    library.press(mac, child, "Capture saved sources")
    wait(lambda: session.transcript_contains(mac, "4 saved sources"),
         "the complete reobserved saved Project", child)
    if find(mac, "Hide Agent definition", "AXButton") and session.enabled_button(mac, "Toggle Explorer"):
        studio_files.close_pane(mac, child, "Agent definition", "Toggle agent definition")
    library.press(mac, child, "Publish…")
    wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe Publish confirmation", child)


def publish(mac, child, path, screenshot, faults, lose_begin, allow_rebind, *, host=HOST):
    review_publish(mac, child)
    screenshot(mac, path / "publish-review.png", title=TITLE)
    library.press(mac, child, "Publish revision")
    wait(lambda: session.transcript_contains(mac, "Publish outcome unknown"),
         "the real lost publication response", child)
    wait(lambda: find(mac, "Runtime unavailable", "AXGroup"),
         "the disconnected Studio host footer", child)
    screenshot(mac, path / "publication-unknown.png", title=TITLE)

    before = faults.counts()
    library.press(mac, child, "Check status")
    if lose_begin:
        wait(lambda: session.enabled_button(mac, "Review new publication…"),
             "the staged original receipt and explicit new publication option", child)
        after = faults.counts()
        assert (after[BEGIN], after[COMMIT], after[READ_BEGIN]) == (before[BEGIN], before[COMMIT], 1)
        library.press(mac, child, "Review new publication…")
        wait(lambda: session.focused(mac, "Cancel", "AXButton")
             and session.transcript_contains(mac, "new standalone revision"),
             "the separately reviewed standalone authority", child)
        screenshot(mac, path / "publication-expired-parent-review.png", title=TITLE)
        library.press(mac, child, "Publish standalone revision")
    else:
        assert before[BEGIN] == before[COMMIT] == 1
    finish_publish(mac, child, path, screenshot, faults, 2 if lose_begin else 1,
                   allow_rebind=allow_rebind, host=host)


def finish_publish(mac, child, path, screenshot, faults, expected_begins, *, allow_rebind=None, host=HOST):
    for _ in range(4):
        status = wait(lambda: "published" if session.enabled_button(mac, "Open published bundle")
                      else "validating" if session.transcript_contains(mac, "Validating saved revision")
                      and session.enabled_button(mac, "Check status") else None,
                      "durable publication status", child, timeout=25)
        if status == "published":
            break
        library.press(mac, child, "Check status")
    assert session.enabled_button(mac, "Open published bundle")
    after = faults.counts()
    assert (after[BEGIN], after[COMMIT]) == (expected_begins, 1), after
    screenshot(mac, path / "publication-verified.png", title=TITLE)
    session.set_field(mac, studio.EDITOR, studio.ROLE, NEWER)
    studio.expect_editor(mac, child, NEWER)
    wait(lambda: find(mac, studio.SAVED_EARLIER, "AXStaticText")
         and not find(mac, "Saved to disk.", "AXStaticText"),
         "the edited file identifies its earlier disk save", child)
    library.press(mac, child, "Open published bundle")
    if allow_rebind is not None:
        wait(lambda: session.transcript_contains(mac, "did not authorize this publication step"),
             "the real configured rebind refusal", child)
        studio.expect_editor(mac, child, NEWER)
        screenshot(mac, path / "rebind-denied.png", title=TITLE)
        allow_rebind()
        library.press(mac, child, "Open published bundle")
    wait(lambda: session.transcript_contains(mac, "Bundle ready"), "the checked runtime rebind", child)
    wait(lambda: find(mac, host, "AXGroup"), "the rebound Studio host footer", child)
    studio.expect_editor(mac, child, NEWER)
    assert find(mac, studio.SAVED_EARLIER, "AXStaticText")
    screenshot(mac, path / "bundle-ready.png", title=TITLE)


def drive(binary, path, size, endpoint, daemon_root, fixture_binary, faults, allow_rebind):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery import element_rect

    compact = size[0] <= 510
    path.mkdir(mode=0o700)
    for folder in ("home", "tmp", "parent", "collision"):
        (path / folder).mkdir(mode=0o700)
    collision = path / "collision" / PACKAGE
    collision.mkdir()
    (collision / "keep").write_text("existing folder")
    credential = path / "fixture.token"
    credential.write_text(TOKEN + "\n")
    credential.chmod(0o600)
    env = {"HOME": str(path / "home"), "TMPDIR": str(path / "tmp"),
           "PATH": "/usr/bin:/bin:/usr/sbin:/sbin", "LC_ALL": "C"}
    child = session.launch(binary, path, env, "publication", size, [])
    mac = None
    try:
        mac = Mac(child.pid, child)
        wait(lambda: session.enabled_button(mac, "New session"), "the initial workbench", child)
        mac.set(mac.app, "AXFrontmost", mac.true)
        if compact:
            pair(mac, child, credential, endpoint, host=REVIEW_HOST, name="Review an approved Project")
            open_capture(mac, child, compact)
            wait(lambda: find(mac, REVIEW_HOST, "AXGroup"),
                 "the verified copy-review host footer", child)
            copy_review(mac, child)
            replaced = run(fixture_binary, "--repair-approval", env["HOME"], REVIEW_HOST,
                           cwd=path, env=env, timeout=10, capture=True)
            assert "approved replacement verified de novo" in replaced
            wait(lambda: session.transcript_contains(mac, "original runtime approval or Project capture changed")
                 and not session.enabled_button(mac, "Create local copy and open")
                 and not find(mac, "Open member", "AXPopUpButton")
                 and not find(mac, REVIEW_HOST, "AXGroup"),
                 "the remote inventory and named footer retire after approval replacement",
                 child)
            assert not list((path / "parent").iterdir())
            screenshot(mac, path / "copy-approval-replaced.png", title=TITLE)
            library.press(mac, child, "Cancel")
        pair(mac, child, credential, endpoint)
        with session.retained(mac, mac.window(TITLE)) as window:
            assert all(abs(a - b) <= 2 for a, b in zip(element_rect(mac, window)[2:], size))
        open_capture(mac, child, compact)
        wait(lambda: find(mac, HOST, "AXGroup"), "the verified Studio host footer", child)
        copy_review(mac, child)
        screenshot(mac, path / "copy-review.png", title=TITLE)
        install_copy(mac, child, path / "collision")
        wait(lambda: session.transcript_contains(mac, "already has that name"),
             "real exclusive destination collision", child)
        assert list(collision.iterdir()) == [collision / "keep"]
        assert (collision / "keep").read_text() == "existing folder"
        install_copy(mac, child, path / "parent")
        studio.expect_editor(mac, child, UTILITY_BYTES.decode())
        local = path / "parent" / PACKAGE
        remote = daemon_root / "project"
        exact_members = {PROJECT, ROOT, UTILITY, "packages/utility/utility.project.json"}
        assert {str(file.relative_to(local)) for file in local.rglob("*") if file.is_file()} == exact_members
        save(mac, child, local / UTILITY, EDITED_UTILITY)
        local_root(mac, child, compact)
        studio.expect_editor(mac, child, ROOT_BYTES.decode())
        save(mac, child, local / ROOT, EDITED_ROOT)
        assert (remote / ROOT).read_bytes() == ROOT_BYTES
        assert (remote / UTILITY).read_bytes() == UTILITY_BYTES
        screenshot(mac, path / "local-saved.png", title=TITLE)

        publish(mac, child, path, screenshot, faults, lose_begin=compact, allow_rebind=allow_rebind)
        if compact:
            library.press(mac, child, "Dismiss")
            wait(lambda: session.enabled_button(mac, "Check original status"),
                 "the earlier upload remains in read-only recovery after Dismiss", child)
        assert (local / ROOT).read_text() == EDITED_ROOT, "publishing wrote a newer draft to disk"
        assert (local / UTILITY).read_text() == EDITED_UTILITY
        assert (remote / ROOT).read_bytes() == ROOT_BYTES and (remote / UTILITY).read_bytes() == UTILITY_BYTES
        editor_height = verify_compact_editor(mac, child) if compact else None
        if compact and not find(mac, "Check published bundle", "AXButton"):
            library.press(mac, child, "Toggle agent definition")
            wait(lambda: session.transcript_contains(mac, f"Working copy “{PACKAGE}” on Local folder."),
                 "the actual working-copy provenance in the compact inspector", child)
        library.press(mac, child, "Check published bundle")
        wait(lambda: session.transcript_contains(mac, "Check passed"), "real Check on rebound Project", child)
        screenshot(mac, path / "published-check.png", title=TITLE)
        if compact and find(mac, "Hide Agent definition", "AXButton"):
            studio_files.close_pane(mac, child, "Agent definition", "Toggle agent definition")
            studio_files.action(mac, child, "Open working copy…")
            wait(lambda: session.focused(mac, "Cancel", "AXButton"),
                 "the working-copy chooser remains in File actions", child)
            library.press(mac, child, "Cancel")
            studio.expect_editor(mac, child, NEWER)

        return {"size": list(size), "members": sorted(exact_members), "wire": faults.events,
                "sourceUnchanged": True, "newerDraftPreserved": True,
                "collisionPreserved": True, "oldApprovalRetired": compact,
                "rebindDeniedThenAuthorized": allow_rebind is not None,
                "compactEditorHeight": editor_height}
    except Exception:
        if mac and child.poll() is None:
            try:
                screenshot(mac, path / "failed.png", title=TITLE)
                with (path / "failed-accessibility.txt").open("w") as report:
                    with redirect_stdout(report):
                        mac.dump(TITLE)
            except Exception as capture_error:
                print(f"Could not capture the failure: {capture_error}", file=sys.stderr)
        raise
    finally:
        session.stop_owned(child)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("package", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path,
                        default=REPO / "_build/default/desktop/hosts/test/runtime_hosts_test.exe")
    parser.add_argument("--size", action="append")
    args = parser.parse_args()
    sys.path.insert(0, str(args.gpuio_scripts.resolve(strict=True)))
    from test_agent_chat import Mac

    Mac.require_accessibility()
    root = args.output.resolve()
    root.mkdir(mode=0o700)
    manifest = extract(args.package.resolve(), root / "extracted")
    binary = root / "extracted" / BINARY
    fixture = args.runtime_fixture.resolve(strict=True)
    results = []
    for size in args.size or ["1280x800", "390x760"]:
        dims = tuple(map(int, size.split("x")))
        daemon_root = root / ("daemon-" + size)
        compact = dims[0] <= 510
        mode = ("--serve-studio-publication" if compact
                else "--serve-studio-publication-denied-rebind")
        with ExitStack() as children:
            endpoint, initial_server, stop = children.enter_context(
                runtime_hosts.daemon(fixture, daemon_root, mode=mode))

            def allow_rebind():
                nonlocal endpoint
                stop()
                endpoint, server, _ = children.enter_context(runtime_hosts.daemon(
                    fixture, daemon_root, mode="--serve-studio-publication", resume=True))
                assert initial_server == server, "the host restart changed the durable server"

            with fault_link(lambda: endpoint, faults=PublicationFault(BEGIN if compact else COMMIT)) as (relay, faults):
                results.append(drive(binary, root / size, dims, relay, daemon_root, fixture,
                                     faults, None if compact else allow_rebind))
    write_json(root / "studio-publication.json", {"package": manifest, "binary": digest(binary), "results": results})


if __name__ == "__main__":
    main()
