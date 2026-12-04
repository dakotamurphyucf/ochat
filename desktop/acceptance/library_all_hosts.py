"""Exercise two independently authorized catalogs in the existing Library driver."""

import json

from borrowed_conversation import write_credential
from command_center import APPROVAL, PRINCIPAL, TOOL
from conversation_input import provider_requests, request_users
from library import choose, choose_session, in_sidebar, press
from loopback_link import interruptible_link
import runtime_hosts
import session
from smoke import TITLE, window_dimensions


ALPHA = "Alpha catalog fixture"
BETA = "Beta catalog fixture"
COLLISION = "Review the shared catalog"
LAUNCHER = "Search or run a command"
ATTENTION = "Needs input · 1+"


def terminal(alpha, beta, offer):
    alpha_row, = alpha["sessions"]
    beta_row, = beta["sessions"]
    primary, other = alpha_row["session"], beta_row["session"]
    assert primary["id"] != other["id"]
    assert all(row["creator"] == PRINCIPAL and row["spec"]["display_name"] == COLLISION
               for row in (primary, other))
    assert not beta_row["events"] and not beta["deniedToolExecuted"]
    events = alpha_row["events"]

    def one(kind):
        event, = (event for event in events if event["kind"] == kind)
        assert event["session_id"] == primary["id"]
        return event

    pending, resolved = one("permission.requested"), one("permission.resolved")
    operation = one("operation.started")["payload"]
    finished = one("operation.completed")
    permission = pending["payload"]
    assert offer["session"]["id"] == primary["id"]
    assert offer["operation"]["id"] == operation["id"] == finished["payload"]["id"]
    assert permission == offer["permission"]
    assert operation["generation"] == primary["generation"] == permission["generation"]
    assert (permission["tool_name"], permission["call_id"], permission["state"]) == (
        TOOL, "permission-call-1", "pending"
    )
    decision = resolved["payload"]
    assert all(decision.get(key) == permission.get(key)
               for key in ("id", "session_id", "generation", "call_id", "operation_id"))
    assert decision["state"] == "denied" and decision["resolution"]["principal_id"] == PRINCIPAL
    sequence = [int(event["sequence"]) for event in (pending, resolved, finished)]
    assert sequence[0] < sequence[1] < sequence[2]
    assert primary["observed_state"]["type"] == "idle" and not alpha["deniedToolExecuted"]
    return {"alphaSession": primary["id"], "betaSession": other["id"],
            "permission": permission["id"], "operation": operation["id"],
            "decisionSequences": sequence}


def drive(binary, output, size, endpoint, arrivals, sandbox, *, fixture, cli):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key

    run, env, workspace, definition, *_ = session.setup_run(
        output, endpoint, size, "library-all-hosts", cli=cli)
    alpha, beta = run / "alpha", run / "beta"
    alpha_credential, beta_credential = run / "alpha.token", run / "beta.token"
    write_credential(alpha_credential, "fixture-daemon-inputs")
    write_credential(beta_credential, "fixture-daemon-conversation")
    mode = "--serve-command-center"
    with runtime_hosts.daemon(fixture, alpha, mode=mode) as (alpha_url, alpha_server, alpha_ctl), \
            runtime_hosts.daemon(fixture, beta, mode=mode) as (beta_url, beta_server, beta_ctl), \
            interruptible_link(alpha_url) as (alpha_link, set_alpha_online):
        assert alpha_server != beta_server
        # The provider's post-denial response is request 2 in this scenario.
        (alpha / "release-2").touch()
        child = session.launch(binary, run, env, "all-hosts", size, sandbox)
        mac = None
        windows = {}

        def wait(predicate, why):
            return session.wait(predicate, why, child)

        def enabled(label):
            return session.enabled_button(mac, label)

        def contains(text):
            return session.transcript_contains(mac, text)

        def capture(name):
            windows[name] = list(window_dimensions(mac))
            screenshot(mac, run / f"{name}.png", title=TITLE)

        def enter_library(selected, field):
            in_sidebar(mac, child, "Sessions")
            wait(lambda: session.find(mac, "Runtime host", "AXPopUpButton"), "Library host picker")
            if not session.field_equals(mac, "Runtime host", "AXPopUpButton", selected):
                choose(mac, child, "Runtime host", selected)
            wait(lambda: session.field_equals(mac, "Runtime host", "AXPopUpButton", selected)
                 and session.find(mac, field, "AXTextField"), f"Library for {selected}")

        def pair(name, credential, address):
            runtime_hosts.activate(mac, child)
            runtime_hosts.pair_form(mac, child, credential, address, name=name)
            press(mac, child, "Review pairing")
            wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe pairing confirmation")
            press(mac, child, "Confirm pairing")
            wait(lambda: contains(f"{name} paired"), f"verified {name}")
            press(mac, child, "Browse sessions")
            enter_library(name, "Search this runtime")

        def approvals():
            store = run / "home/.ochat/desktop/runtime-hosts.json"
            profiles = json.loads(store.read_text())["payload"]["profiles"]
            approvals = {}
            for profile in profiles:
                name = profile["descriptor"]["payload"]["name"]
                server_id = {ALPHA: alpha_server, BETA: beta_server}[name]
                assert (profile["server"], profile["principal"]) == (server_id, PRINCIPAL)
                approvals[name] = profile["approval"]
            return approvals

        try:
            mac = Mac(child.pid, child)
            session.connect_local(mac, child, workspace, definition, expected="New session")
            pair(ALPHA, alpha_credential, alpha_link)
            choose_session(mac, child, COLLISION, "restart.workspace", "restart.prompt")
            pair(BETA, beta_credential, beta_url)
            choose_session(mac, child, COLLISION, "restart.workspace", "restart.prompt")
            original = approvals()
            assert original.keys() == {ALPHA, BETA}
            enter_library("All hosts", "Search all hosts")
            wait(lambda: enabled(f"{COLLISION} · {ALPHA}") and enabled(f"{COLLISION} · {BETA}"),
                 "both exact named sources in All hosts")
            capture("all-hosts")
            press(mac, child, LAUNCHER)
            session.set_field(mac, LAUNCHER, "AXComboBox", COLLISION)
            alpha_result = f"Open session {COLLISION} · {ALPHA}"
            beta_result = f"Open session {COLLISION} · {BETA}"
            wait(lambda: session.find(mac, alpha_result) and session.find(mac, beta_result),
                 "launcher distinguishes colliding names by verified source")
            capture("all-hosts-launcher")
            with session.retained(mac, mac.wait_find(TITLE, alpha_result)) as result:
                mac.perform(result, "AXPress")
            wait(lambda: contains(COLLISION) and session.find(mac, "Message", "AXTextArea"),
                 "the selected named result mounted a composer")
            session.set_field(mac, "Message", "AXTextArea", APPROVAL)
            press(mac, child, "Send")
            wait(lambda: enabled("Deny") and contains(TOOL), "the single real pending offer")
            alpha_ctl("read-offer")
            wait((alpha / "offer.json").is_file, "independent host read of that pending offer")
            offer = json.loads((alpha / "offer.json").read_text())

            enter_library(BETA, "Search this runtime")
            wait(lambda: enabled(ATTENTION), "global attention with one known offer and a restricted host")
            press(mac, child, ATTENTION)
            wait(lambda: session.find(mac, "Search pending requests", "AXTextField")
                 and enabled(f"{COLLISION} · {ALPHA}")
                 and not enabled(f"{COLLISION} · {BETA}")
                 and contains(f"{BETA} · This account cannot view pending requests."),
                 "global attention presents Alpha's exact row and reports Beta's denied scope")
            capture("needs-input")
            press(mac, child, f"{COLLISION} · {ALPHA}")
            wait(lambda: enabled("Deny") and contains(TOOL) and not enabled(ATTENTION),
                 "original requested approval opened and redundant badge retired")
            capture("exact-permission")
            press(mac, child, "Deny")
            wait(lambda: contains("Tool permission denied") and contains("Turn completed"),
                 "the original operation terminally denied the tool")

            enter_library("All hosts", "Search all hosts")
            session.set_field(mac, "Search all hosts", "AXTextField", APPROVAL)
            panel_key(mac, session.RETURN)
            alpha_message = f"Open message in {COLLISION} · {ALPHA}"
            wait(lambda: enabled(alpha_message)
                 and not enabled(f"Open message in {COLLISION} · {BETA}"),
                 "only Alpha owns the canonical passage across matching names")
            press(mac, child, alpha_message)
            wait(lambda: contains(APPROVAL) and enabled("Jump to latest"),
                 "authorized Alpha hit opened at its canonical history occurrence")
            capture("exact-search-origin")
            press(mac, child, "Go back")
            wait(lambda: session.field_equals(mac, "Search all hosts", "AXTextField", APPROVAL),
                 "Back restores the aggregate query to its original Library entry")
            session.set_field(mac, "Search all hosts", "AXTextField", "")
            panel_key(mac, session.RETURN)
            wait(lambda: enabled(f"{COLLISION} · {ALPHA}") and enabled(f"{COLLISION} · {BETA}"),
                 "both retained catalogs before real transport loss")
            set_alpha_online(False)
            recovery = f"View {ALPHA} in Runtime hosts"
            wait(lambda: enabled(recovery) and not enabled(f"{COLLISION} · {ALPHA}")
                 and enabled(f"{COLLISION} · {BETA}"),
                 "transport loss withdraws Alpha while Beta remains usable")
            capture("partial-after-disconnect")
            set_alpha_online(True)
            assert enabled(recovery) and not enabled(f"{COLLISION} · {ALPHA}")
            press(mac, child, recovery)
            wait(lambda: enabled("Reconnect") and enabled("Forget profile"), "exact disconnected Alpha profile")
            runtime_hosts.invoke_from_focus(mac, child, "Forget profile")
            wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe default for the scoped forget")
            panel_key(mac, session.KEY_ESCAPE)
            wait(lambda: session.focused(mac, "Forget profile", "AXButton"),
                 "cancelling forget restores focus and the original approval")
            assert approvals() == original
            runtime_hosts.invoke_from_focus(mac, child, "Forget profile")
            wait(lambda: session.focused(mac, "Cancel", "AXButton"), "reopened scoped forget")
            panel_key(mac, 48)  # Tab from Cancel to the typed confirmation.
            panel_key(mac, session.RETURN)
            wait(lambda: not enabled(ALPHA) and session.focused(mac, "Pair runtime", "AXButton"),
                 "confirmed forget removes only Alpha")
            assert approvals() == {BETA: original[BETA]}
            pair(ALPHA, alpha_credential, alpha_link)
            replacement = approvals()
            assert replacement[BETA] == original[BETA] and replacement[ALPHA] != original[ALPHA]
            enter_library("All hosts", "Search all hosts")
            wait(lambda: enabled(f"{COLLISION} · {ALPHA}") and enabled(f"{COLLISION} · {BETA}"),
                 "both exact catalogs after Alpha's explicit replacement pairing")
            press(mac, child, f"{COLLISION} · {BETA}")
            wait(lambda: contains(COLLISION) and session.find(mac, "Message", "AXTextArea")
                 and not contains(APPROVAL), "Beta's colliding conversation excludes Alpha's transcript")
            capture("beta-conversation")
            assert arrivals.empty()
            session.dock_quit(Mac, binary, child)
            assert child.wait(timeout=20) == 0
        finally:
            try:
                if mac is not None and child.poll() is None:
                    capture("failure")
            finally:
                session.stop_owned(child)

        alpha_ctl("read-terminal")
        beta_ctl("read-terminal")
        alpha_ctl()
        beta_ctl()
        alpha_report, beta_report = (directory / "terminal.json" for directory in (alpha, beta))
        receipt = terminal(json.loads(alpha_report.read_text()), json.loads(beta_report.read_text()), offer)
        requests = provider_requests(alpha)
        assert set(requests) == {"provider-request-1", "provider-request-2"}
        assert all(list(request_users(request))[-1:] == [APPROVAL] for request in requests.values())
        assert not provider_requests(beta)
        return {"size": list(size), "measuredWindows": windows, "alphaServer": alpha_server,
                "betaServer": beta_server, "terminal": receipt, "normalExit": True,
                "retainedBetaApproval": replacement[BETA] == original[BETA],
                "explicitAlphaRepair": replacement[ALPHA] != original[ALPHA]}
