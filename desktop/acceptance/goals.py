#!/usr/bin/env python3
"""Exercise native Goal admission, continuation and exact Run custody on both runtimes."""

import argparse
from contextlib import suppress
import json
from pathlib import Path
import sys
from threading import Lock
from traceback import print_exc

from borrowed_conversation import write_credential
from inspector import LEFT, RIGHT, focus_is, press_tab, rect, selected
from library import choose, choose_session, in_sidebar, press
from loopback_link import interruptible_link
from managed_runs import provider_inputs
from qualification import BINARY, REPO, check_host, extract, write_json
import runtime_hosts
from send_receipt_relay import fault_link
import session
from session_provider import serving
from smoke import KEY_ESCAPE, TITLE, deny_profile, window_dimensions


DEFINITION = Path(__file__).with_name("fixtures") / "goal-workflow.chatmd"
NAME = "Audit the session"
HOST = "Build host"
READER = "Build host reader"
WRITER_TOKEN = "fixture-daemon-goals-writer"
READER_TOKEN = "fixture-daemon-goals-reader"
OBJECTIVE = "Review the recovery workflow"
CRITERIA = ("Verify the release channel and report the result. "
            "Check the published notes and record the exact recovery guidance.")
WARMUP = "Initialize the isolated Goal fixture."
FIRST = "Review the recovery workflow.\nCheck the notes from cafés."
ANSWER = "Check the beta channel.\nUse the published notes only."
WAITING = "Supply the release channel to inspect."
DRAFT = "Keep this independent Conversation draft 🧪"
SUBMIT = "session.goal.submit_input"
QUERY = "session.goal.input_query"
START = "session.goal.start"
RESUME = "session.goal.resume"
COMMAND = "session.goal.command"
RUN = "session.run"


class GoalFaults:
    """Reject two metadata attempts before dispatch and interrupt two committed replies."""

    def __init__(self):
        self._lock = Lock()
        self._evidence = {
            name: [] for name in (START, RESUME, COMMAND, SUBMIT, RUN, "receipt", "metadata_refusals")
        }

    def reject(self, request):
        if request["method"] != COMMAND:
            return None
        with self._lock:
            rejected = self._evidence["metadata_refusals"]
            codes = ("command_queue_full", "lease_stale")
            if len(rejected) == len(codes):
                return None
            code = codes[len(rejected)]
            rejected.append({"code": code, "params": request["params"]})
        return {"code": code, "message": "Goal metadata write refused.",
                "retryable": code == "command_queue_full", "data": {}}

    def response(self, request, encoded):
        method = request["method"]
        if method not in (*self._evidence, QUERY):
            return encoded
        params = request["params"]
        if method == QUERY:
            if params["intent"]["kind"] != "receipt":
                return encoded
            method = "receipt"
        reply = json.loads(encoded)
        with self._lock:
            self._evidence[method].append({"params": params, "response": reply})
            if (method == START and len(self._evidence[method]) == 1
                    and "admission" in reply.get("result", {})):
                self._evidence[method][-1]["deliveredError"] = "permission_denied"
                refused = {key: value for key, value in reply.items() if key != "result"}
                refused["error"] = {
                    "code": "permission_denied",
                    "message": "Goal Start acknowledgement was withheld.",
                    "retryable": False,
                    "data": {},
                }
                return json.dumps(refused).encode("utf-8")
            if (method == SUBMIT and len(self._evidence[method]) == 1
                    and reply.get("result", {}).get("kind") == "admitted"):
                return None
        return encoded

    def facts(self):
        with self._lock:
            return {name: list(rows) for name, rows in self._evidence.items()}

    def run_id(self):
        starts = self.facts()[START]
        return starts[0]["response"].get("result", {}).get("admission", {}).get("receipt", {}).get("run_id") if starts else None

    def assert_exact(self):
        facts = self.facts()
        assert len(facts[START]) == 2
        assert len(facts[RESUME]) == len(facts[SUBMIT]) == 1
        assert len(facts[COMMAND]) == 2, facts[COMMAND]
        refusals = facts["metadata_refusals"]
        assert [row["code"] for row in refusals] == ["command_queue_full", "lease_stale"]
        assert len({row["params"]["intent"]["key"] for row in refusals + facts[COMMAND]}) == 4
        start, resume, submit = (facts[name][0] for name in (START, RESUME, SUBMIT))
        replay = facts[START][1]
        assert start["response"]["result"]["kind"] in ("activated", "controlled", "settled")
        assert start["deliveredError"] == "permission_denied"
        assert replay["params"]["intent"] == start["params"]["intent"]
        assert replay["response"]["result"]["kind"] == "retained"
        assert replay["response"]["result"]["admission"] == start["response"]["result"]["admission"]
        assert any(row["params"]["run_id"] == self.run_id()
                   and row["params"]["session"] == start["params"]["session"]
                   and row["response"].get("result", {}).get("kind") == "available"
                   for row in facts[RUN]), facts[RUN]
        assert resume["response"]["result"]["kind"] == "resumed"
        assert resume["response"]["result"]["continuation"]["kind"] == "waiting"
        assert start["params"]["session"] == resume["params"]["session"] == submit["params"]["session"]
        original = submit["params"]["intent"]
        assert original["selection"]["run_id"] == resume["params"]["intent"]["run_id"] == self.run_id()
        assert original["input"] == ANSWER
        receipts = [row["response"]["result"]["receipt"] for row in facts["receipt"]
                    if (row["response"].get("result") or {}).get("receipt")]
        assert receipts == [submit["response"]["result"]["receipt"]]
        assert len({start["params"]["intent"]["key"], resume["params"]["intent"]["key"], original["key"]}) == 3


def drive(binary, directory, size, sandbox, *, env, connect, provider, named_access=None):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    child = session.launch(binary, directory, env, directory.name, size, sandbox)
    mac = Mac(child.pid, child)
    captures = {}
    may_capture = False
    faults, credential, set_online = named_access or (None, None, None)

    def wait(predicate, detail, timeout=25):
        return session.wait(predicate, detail, child, timeout=timeout)

    def seen(text):
        return session.transcript_contains(mac, text)

    def enabled(label):
        return session.enabled_button(mac, label)

    def click(label):
        press(mac, child, label)

    def focused(label, role="AXButton"):
        return session.focused(mac, label, role)

    def fill(label, role, text):
        session.set_field(mac, label, role, text)
        wait(lambda: session.field_equals(mac, label, role, text), f"exact {label} field")

    def invoke(label):
        runtime_hosts.invoke_from_focus(mac, child, label)

    def tab(label):
        if not enabled("Close inspector"):
            click("Session inspector")
        press_tab(mac, label)
        wait(lambda: selected(mac, label), f"active {label} inspector tab")

    def capture(state):
        measured = window_dimensions(mac)
        if not measured or any(abs(actual - expected) > 1 for actual, expected in zip(measured, size)):
            raise RuntimeError(f"Expected {size} content points, observed {measured}")
        captures[state] = list(measured)
        screenshot(mac, directory / f"goals-{state}.png", title=TITLE)

    try:
        connect(mac, child, click, wait, seen)
        may_capture = True
        if enabled("Close inspector"):
            click("Close inspector")
        fill("Message", "AXTextArea", WARMUP)
        click("Send")
        provider(1, WARMUP, child)
        wait(lambda: seen("Fixture complete") or seen("Borrowed host completed operation 1."),
             "the completed initial, separately authorized conversation turn")

        # The ordinary slash interpreter must launch the available Goals tab,
        # consume its own command text and avoid sending a provider message.
        fill("Message", "AXTextArea", "/goals")
        wait(lambda: enabled("Run command"), "verified native /goals command")
        panel_key(mac, session.RETURN)
        wait(lambda: selected(mac, "Goals") and enabled("Create goal"),
             "the shared /goals action opens this exact selected Goal inspector")
        if size[0] > 760:
            assert session.field_equals(mac, "Message", "AXTextArea", "")

        invoke("Create goal")
        wait(lambda: focused("Objective", "AXTextArea"), "Create focuses the first meaningful field")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not enabled("Save goal") and focused("Create goal"),
             "Escape restores the initiating native Create control")
        invoke("Create goal")
        fill("Objective", "AXTextArea", OBJECTIVE)
        fill("Success criteria", "AXTextArea", CRITERIA)
        fill("Maximum admitted turns", "AXTextField", "-1")
        click("Save goal")
        wait(lambda: seen("Enter a nonnegative whole number"), "invalid budget stays unadmitted")
        fill("Maximum admitted turns", "AXTextField", "3")
        capture("create")
        if faults is not None:
            for refusal in ("The runtime is busy. Try this Goal action again.",
                            "The runtime did not authorize this action."):
                click("Save goal")
                wait(lambda: seen(refusal) and enabled("Save goal"),
                     "a definite pre-admission refusal leaves the form editable")
                assert session.field_equals(mac, "Objective", "AXTextArea", OBJECTIVE)
                assert not enabled("Retry original Goal decision")
            assert not faults.facts()[COMMAND]
        click("Save goal")
        wait(lambda: seen(OBJECTIVE) and seen(CRITERIA) and seen("0 of 3 admitted turns")
             and enabled("Start goal work"), "the host’s exact held objective and budget")
        from test_gallery import element_rect

        with session.retained(mac, mac.window(TITLE)) as window:
            left, _, width, _ = element_rect(mac, window)
        for label, role in ((OBJECTIVE, "AXStaticText"), ("Held", "AXStaticText"),
                            ("Success criteria", "AXStaticText"), (CRITERIA, "AXStaticText"),
                            ("Start goal work", "AXButton")):
            px, _, extent, _ = rect(mac, label, role)
            assert left <= px and px + extent <= left + width + 1, (label, px, extent, width)
        assert rect(mac, CRITERIA, "AXStaticText")[3] > 24, "criteria spans more than one line"
        capture("held")

        invoke("Start goal work")
        wait(lambda: focused("Input", "AXTextArea"), "Goal Start uses native multiline focus")
        assert session.field_equals(mac, "Input", "AXTextArea",
                                    OBJECTIVE + "\n\nSuccess criteria\n" + CRITERIA)
        fill("Input", "AXTextArea", FIRST)
        capture("start")
        click("Start workflow")
        provider(2, FIRST, child)
        if faults is not None:
            wait(lambda: enabled("Retry original Goal decision"),
                 "a withheld Start acknowledgement preserves its original decision")
            assert seen("Original decision"), "The verified writer can review its exact decision"
            capture("start-unknown")
            click("Retry original Goal decision")
        wait(lambda: selected(mac, "Runs") and seen("native_goals") and seen("Admission committed"),
             "the matching admitted Run receipt, linked by its exact ID")
        if faults is not None:
            wait(lambda: faults.run_id() and seen(faults.run_id()), "the exact authoritative Run ID")
        capture("receipt")

        tab("Goals")
        wait(lambda: seen(WAITING) and enabled("Hold goal") and enabled("Resume goal work"),
             "the authored checkpoint’s actual offered input and matching Run")
        capture("waiting")
        click("Hold goal")
        wait(lambda: seen("Held by operator") and enabled("Resume goal")
             and not enabled("Resume goal work"), "hold keeps the Run but retires the operator input action")
        if faults is not None:
            assert len(faults.facts()[COMMAND]) == 2
        capture("operator-hold")
        invoke("Resume goal")
        wait(lambda: focused("Cancel") and not session.find(mac, "Input", "AXTextArea"),
             "ordinary Resume starts safely and has no input field")
        capture("administrative-resume")
        click("Resume run")
        wait(lambda: enabled("Resume goal work") and seen(WAITING),
             "administrative Resume returned to the same genuine input wait")

        invoke("Resume goal work")
        wait(lambda: focused("Input", "AXTextArea"), "explicit Resume puts focus in the real editor")
        fill("Input", "AXTextArea", "Discard this unsubmitted operator draft")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: focused("Resume goal work") and not enabled("Resume run"),
             "retired Resume restores its invoker and cannot issue input")
        if faults is not None:
            assert not faults.facts()[SUBMIT]
        invoke("Resume goal work")
        wait(lambda: session.field_equals(mac, "Input", "AXTextArea", ""),
             "a newly opened offer has an independent native input draft")
        fill("Input", "AXTextArea", ANSWER)
        capture("resume")
        click("Resume run")
        provider(3, ANSWER, child)

        if faults is not None:
            wait(lambda: seen("Disconnected") and not enabled("Resume run"),
                 "lost reply happens after the genuine input admission")
            if not enabled("Reconnect") and enabled("Close inspector"):
                click("Close inspector")
            wait(lambda: enabled("Reconnect"), "the original named runtime can be verified again")
            write_credential(credential, READER_TOKEN)
            click("Reconnect")
            wait(lambda: (enabled("Session inspector") or enabled("Close inspector"))
                 and not session.find(mac, "Message", "AXTextArea")
                 and not seen("Disconnected"),
                 "the original profile reattaches under a reduced read-only grant")
            tab("Goals")
            wait(lambda: seen(OBJECTIVE) and enabled("View goal run"),
                 "the reduced grant shows the authorized Goal and linked Run")
            assert not enabled("Check original Goal input receipt")
            assert not seen("Original decision")
            assert not session.find(mac, "Input", "AXTextArea")
            capture("reduced-grant")
            set_online(False)
            wait(lambda: seen("Disconnected"), "the read-only attachment was disconnected")
            if not enabled("Reconnect") and enabled("Close inspector"):
                click("Close inspector")
            wait(lambda: enabled("Reconnect"), "a read-only attachment can be verified again")
            write_credential(credential, WRITER_TOKEN)
            set_online(True)
            click("Reconnect")
            wait(lambda: session.field_equals(mac, "Message", "AXTextArea", "")
                 and enabled("Session inspector") and not seen("Disconnected"),
                 "the new verified writer attachment mounts its independent composer")
            tab("Goals")
            wait(lambda: enabled("Check original Goal input receipt"),
                 "the original exact decision remains recoverable after physical reconnection")
            capture("recover-original")
            click("Check original Goal input receipt")
            wait(lambda: any((row["response"].get("result") or {}).get("receipt")
                             for row in faults.facts()["receipt"])
                 and not enabled("Check original Goal input receipt"),
                 "the original receipt was confirmed by the named runtime")
            faults.assert_exact()

        wait(lambda: seen("Run settled") and enabled("View goal run"),
             "the original Goal’s Run reached authoritatively settled state")
        click("View goal run")
        wait(lambda: selected(mac, "Runs") and seen("Completed") and seen("Terminal result committed")
             and seen("Goal episode · admitted"),
             "terminal native receipt for the same Run")
        if faults is not None:
            assert seen(faults.run_id())
        capture("terminal")

        if enabled("Close inspector"):
            click("Close inspector")
        fill("Message", "AXTextArea", DRAFT)
        session.dock_quit(Mac, binary, child)
        wait(lambda: focused("Keep OChat open"), "the independent draft belongs to the ordinary composer")
        click(session.DISCARD_DRAFTS_AND_QUIT)
        assert child.wait(timeout=20) == 0
    except Exception:
        if may_capture and child.poll() is None:
            with suppress(Exception):
                capture("failed")
        raise
    finally:
        session.stop_owned(child)
        if faults is not None:
            write_json(directory / "goals-wire.json", faults.facts())
    return captures


def verify_reader(binary, directory, size, sandbox, env, endpoint, credential, *, limited=False):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    name = "Build host limited reader" if limited else READER
    token = "fixture-daemon-reader" if limited else READER_TOKEN
    case = "limited-reader" if limited else "read-only"
    write_credential(credential, token)
    child = session.launch(binary, directory, env, f"{case}-goals", size, sandbox)
    mac = Mac(child.pid, child)

    def wait(predicate, detail):
        return session.wait(predicate, detail, child)

    try:
        wait(lambda: session.enabled_button(mac, "New session"), "reader workbench")
        mac.set(mac.app, "AXFrontmost", mac.true)
        runtime_hosts.activate(mac, child)
        runtime_hosts.pair_form(mac, child, credential, endpoint, name=name)
        press(mac, child, "Review pairing")
        wait(lambda: session.focused(mac, "Cancel", "AXButton"), "verified read-only approval")
        press(mac, child, "Confirm pairing")
        wait(lambda: session.transcript_contains(mac, f"{name} paired"), "saved read-only pairing")
        in_sidebar(mac, child, "Sessions")
        choose(mac, child, "Runtime host", name)
        press(mac, child, NAME)
        wait(lambda: session.transcript_contains(mac, "Read-only session")
             and session.transcript_contains(mac, "Borrowed host completed operation 3.")
             and session.enabled_button(mac, "Session inspector"),
             "the mounted read-only Conversation and its inspector opener")
        assert not session.find(mac, "Message", "AXTextArea")
        if not session.enabled_button(mac, "Close inspector"):
            runtime_hosts.invoke_from_focus(mac, child, "Session inspector")
        wait(lambda: session.enabled_button(mac, "Close inspector"), "the reader's open inspector")
        press_tab(mac, "Goals")
        wait(lambda: selected(mac, "Goals")
             and session.transcript_contains(mac, OBJECTIVE)
             and (session.transcript_contains(mac, "Associated Run unavailable") if limited
                  else session.enabled_button(mac, "View goal run")),
             "the reader sees only its authorized Goal facts")
        for control in ("Create goal", "Hold goal", "Start goal work", "Resume goal",
                        "Resume goal work", "Check original Goal input receipt"):
            assert not session.enabled_button(mac, control), control
        screenshot(mac, directory / f"goals-{case}.png", title=TITLE)
        if limited:
            assert not session.enabled_button(mac, "View goal run")
            with session.retained(mac, mac.wait_find(TITLE, "Goals", "AXRadioButton")) as tab:
                mac.set(tab, "AXFocused", mac.true)
            wait(lambda: focus_is(mac, "Goals", "AXRadioButton"), "the limited reader focuses Goals")
            panel_key(mac, LEFT)
            wait(lambda: selected(mac, "Runs") and focus_is(mac, "Runs", "AXRadioButton"),
                 "the keyboard reaches Runs from the authorized Goals tab")
            wait(lambda: session.transcript_contains(
                mac, "This account cannot inspect managed runs."),
                "the host refuses Run inspection with the limited grant")
            assert not session.transcript_contains(mac, "Terminal result committed")
            assert not session.transcript_contains(mac, "Source installation")
            assert not session.enabled_button(mac, "New run")
            screenshot(mac, directory / "goals-run-limited.png", title=TITLE)
            panel_key(mac, RIGHT)
            wait(lambda: selected(mac, "Goals")
                 and focus_is(mac, "Goals", "AXRadioButton")
                 and session.transcript_contains(mac, OBJECTIVE),
                 "the keyboard returns to the authorized Goal")
            screenshot(mac, directory / "goals-return-from-limited-run.png", title=TITLE)
        else:
            runtime_hosts.invoke_from_focus(mac, child, "View goal run")
            wait(lambda: selected(mac, "Runs") and focus_is(mac, "Hide Run receipt", "AXButton")
                 and session.transcript_contains(mac, "Terminal result committed"),
                 "the authorized reader's exact terminal Run receipt receives keyboard focus")
            screenshot(mac, directory / "goals-run-read-only.png", title=TITLE)
        session.dock_quit(Mac, binary, child)
        assert child.wait(timeout=20) == 0
    except Exception:
        if child.poll() is None:
            with suppress(Exception):
                screenshot(mac, directory / f"goals-{case}-failed.png", title=TITLE)
        raise
    finally:
        session.stop_owned(child)


def named(binary, output, size, sandbox, fixture, definition):
    name = f"{size[0]}x{size[1]}"
    directory = output / f"named-{name}"
    directory.mkdir(mode=0o700)
    home, tmp = directory / "home", directory / "tmp"
    home.mkdir(mode=0o700)
    tmp.mkdir(mode=0o700)
    credential = directory / "runtime.token"
    write_credential(credential, WRITER_TOKEN)
    env = {"HOME": str(home), "TMPDIR": str(tmp), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}
    daemon = output / f"daemon-{name}"

    def disconnect_input(request, disconnect):
        if request["method"] == SUBMIT:
            disconnect()

    faults = GoalFaults()
    with runtime_hosts.daemon(fixture, daemon, mode="--serve-goals", arguments=(definition,)) as (endpoint, _, _):
        with (fault_link(endpoint, faults=faults, disconnect_subscription=disconnect_input,
                         reject=faults.reject) as (relay, _),
              interruptible_link(relay) as (link, set_online)):
            def connect(mac, child, click, wait, seen):
                wait(lambda: session.enabled_button(mac, "New session"), "native workbench")
                mac.set(mac.app, "AXFrontmost", mac.true)
                runtime_hosts.activate(mac, child)
                runtime_hosts.pair_form(mac, child, credential, link, name=HOST)
                click("Review pairing")
                wait(lambda: session.focused(mac, "Cancel", "AXButton"), "verified named Pair review")
                click("Confirm pairing")
                wait(lambda: seen(f"{HOST} paired"), "confirmed named daemon")
                in_sidebar(mac, child, "Sessions")
                choose(mac, child, "Runtime host", HOST)
                choose_session(mac, child, NAME, "restart.workspace", "restart.prompt")

            def provider(index, text, child):
                session.wait(lambda: provider_inputs(daemon, index)[-1:] == [text],
                             f"real named inference input {index}", child, timeout=30)

            captures = drive(binary, directory, size, sandbox, env=env,
                             connect=connect, provider=provider,
                             named_access=(faults, credential, set_online))
            assert len(list(daemon.glob("provider-request-*"))) == 3
        verify_reader(binary, directory, size, sandbox, env, endpoint, credential)
        verify_reader(binary, directory, size, sandbox, env, endpoint, credential, limited=True)
        assert len(list(daemon.glob("provider-request-*"))) == 3
        return captures


def embedded(binary, output, size, sandbox, cli, definition):
    with serving() as (endpoint, arrivals):
        directory, env, workspace, source, _, _ = session.setup_run(
            output, endpoint, size, "embedded", cli=cli)
        source.write_bytes(definition.read_bytes())

        def connect(mac, child, _click, _wait, _seen):
            session.connect_local(mac, child, workspace, source, expected="New session")
            session.create_saved(mac, child, NAME)

        def provider(index, text, child):
            stream = session.await_request(arrivals, child)
            assert stream.number == index and list(stream.user_messages())[-1:] == [text]
            stream.perform(lambda current: (current.message("Fixture complete.", finalize=True), current.complete()))

        captures = drive(binary, directory, size, sandbox, env=env, connect=connect, provider=provider)
        assert arrivals.empty()
        return captures


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=session.embedded_cli_path, required=True)
    parser.add_argument("--gpuio-scripts", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--size", action="append")
    parser.add_argument("--host", choices=("embedded", "named"), action="append")
    args = parser.parse_args()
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
    sizes = [tuple(map(int, size.split("x"))) for size in (args.size or ["1280x800", "390x760"])]
    fixture = args.runtime_fixture.resolve(strict=True)
    definition = DEFINITION.resolve(strict=True)
    cases = {}
    failures = {}
    for size in sizes:
        for host in (args.host or ("embedded", "named")):
            case = f"{host}-{size[0]}x{size[1]}"
            print(f"Native Goals: {case}", flush=True)
            try:
                cases[case] = (embedded(binary, output, size, sandbox, args.embedded_cli, definition)
                               if host == "embedded"
                               else named(binary, output, size, sandbox, fixture, definition))
            except Exception as error:
                failures[case] = str(error)
                print_exc()
    write_json(output / "goals.json", {
        "outcome": "fail" if failures else "pass", "revision": manifest["revision"],
        "artifactSha256": manifest["artifactSha256"], "cases": cases, "failures": failures,
    })
    if failures:
        raise SystemExit(f"Native Goals failed for {', '.join(failures)}")


if __name__ == "__main__":
    main()
