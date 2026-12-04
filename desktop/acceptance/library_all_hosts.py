"""Exercise two independently authorized catalogs in the existing Library driver."""

import json
from threading import Event

from borrowed_conversation import write_credential
from command_center import APPROVAL, PRINCIPAL, TOOL
from conversation_input import provider_requests, request_users
from library import activate, choose, choose_session, press
from loopback_link import interruptible_link
import runtime_hosts
import session
import session_commands as launcher
from qualification import write_json
from smoke import TITLE, retry_missing_ax_enabled, window_dimensions


ALPHA = "Alpha catalog fixture"
BETA = "Beta catalog fixture"
COLLISION = "Review the shared catalog"
LAUNCHER = launcher.LAUNCHER
GLOBAL_ATTENTION = "Needs input across hosts"
LOCAL_NEEDS_INPUT = "Needs input"
ALPHA_APPROVAL = APPROVAL + " Verify Alpha’s exact occurrence."
BETA_APPROVAL = APPROVAL + " This is Beta’s private request."
FRONTIER_FIRST = "library-attention-frontier-01"
SWITCHED_SESSION = "Create on the explicitly selected runtime 🧪"
CANCELLED_SESSION = "Cancel after the selected runtime disconnects"
CREATION_RUNTIME = "Runtime host for new session"


def terminal_turn(row, offer, outcome):
    summary = row["session"]
    events = row["events"]
    assert [event["kind"] for event in events] == [
        "operation.started", "permission.requested", "permission.resolved", f"operation.{outcome}",
    ], "Unexpected durable operation or permission sequence"
    assert all(event["session_id"] == summary["id"] for event in events), (
        "Durable events belong to a different session"
    )
    sequences = [int(event["sequence"]) for event in events]
    assert all(before < after for before, after in zip(sequences, sequences[1:])), (
        "Durable events are out of order"
    )
    operation, permission, resolution, settled = (event["payload"] for event in events)
    assert offer["session"]["id"] == summary["id"] and permission == offer["permission"], (
        "The host settled a different permission offer"
    )
    admitted = offer["operation"]
    assert operation["id"] == admitted["id"] == settled["id"] and all(
        item["generation"] == summary["generation"]
        for item in (operation, settled, admitted, permission, resolution)
    ), "The settled operation does not match the admitted operation and generation"
    assert settled["state"]["type"] == outcome and summary["observed_state"]["type"] == "idle", (
        "The host did not settle the operation to the expected state"
    )
    assert (permission["tool_name"], permission["call_id"], permission["state"]) == (
        TOOL, "permission-call-1", "pending"
    ), "The expected tool was not held for approval"
    assert permission["session_id"] == summary["id"] and all(
        resolution[key] == permission[key]
        for key in ("id", "session_id", "generation", "invocation_id", "call_id")
    ), "The resolution does not match the admitted permission and invocation"
    return permission, resolution, operation, sequences[1:]


def terminal(alpha, beta, offer, beta_offer, frontier):
    alpha_row, = (row for row in alpha["sessions"]
                  if row["session"]["spec"]["display_name"] == COLLISION)
    beta_row, = (row for row in beta["sessions"]
                 if row["session"]["spec"]["display_name"] == COLLISION)
    primary, other = alpha_row["session"], beta_row["session"]
    created, = (row for row in beta["sessions"] if row is not beta_row)
    selected = created["session"]
    assert all(row["creator"] == PRINCIPAL for row in (primary, other, selected)), (
        "The committed session creator does not match the authenticated fixture principal"
    )
    assert len({primary["id"], other["id"], selected["id"]}) == 3, (
        "A selected session was substituted across runtimes"
    )
    assert selected["spec"]["display_name"] == SWITCHED_SESSION, "Beta admitted an unexpected session"
    assert (not selected["spec"]["start_immediately"] and not created["events"]
            and selected["observed_state"]["type"] == "stopped"
            and int(selected["inference_summary"]["retained_attempts"]) == 0), (
        "The new Beta session started work or admitted an unexpected operation"
    )
    assert all(selected["spec"][field] == other["spec"][field]
               for field in ("prompt", "workspace", "execution_host")), (
        "The new session did not use Beta's selected configuration"
    )
    seeded_rows = [row for row in alpha["sessions"] if row is not alpha_row]
    seeded_ids = set(frontier["created"])
    assert len(frontier["created"]) == len(seeded_ids) == len(seeded_rows) == 21 and {
        row["session"]["id"] for row in seeded_rows
    } == seeded_ids and all(not row["events"] for row in seeded_rows), "Unexpected Alpha admissions"
    leading_ids = set(frontier["first"] + frontier["second"])
    assert (len(frontier["first"]) == len(frontier["second"]) == 10 and len(leading_ids) == 20
            and leading_ids <= seeded_ids and frontier["pending_session"] == primary["id"]
            and frontier["pending_permission"] == offer["permission"]["id"]), (
        "Alpha's permission is not beyond the two verified catalog pages"
    )
    beta_permission, withdrawal, beta_operation, _ = terminal_turn(beta_row, beta_offer, "cancelled")
    assert withdrawal["state"] == "cancelled" and withdrawal["resolution"].get("principal_id") is None, (
        "Beta's withheld offer acquired a human decision"
    )
    permission, decision, operation, sequence = terminal_turn(alpha_row, offer, "completed")
    assert (decision["state"] == "denied" and decision["resolution"]["choice"] == "deny"
            and decision["resolution"]["principal_id"] == PRINCIPAL), (
        "Alpha's permission was not denied by the authenticated principal"
    )
    assert alpha["deniedToolExecuted"] is False and beta["deniedToolExecuted"] is False, (
        "A denied or withheld tool ran"
    )
    return {"alphaSession": primary["id"], "betaSession": other["id"],
            "newSessionOnBeta": selected["id"],
            "newSessionOnBetaCreator": selected["creator"],
            "permission": permission["id"], "operation": operation["id"],
            "decisionSequences": sequence, "frontierSessions": len(frontier["created"]),
            "betaWithheldPermission": beta_permission["id"],
            "betaCancelledOperation": beta_operation["id"]}


def terminal_evidence(alpha, beta, offer, beta_offer, frontier):
    try:
        reports = [json.loads((side / "terminal.json").read_bytes()) for side in (alpha, beta)]
        receipt = terminal(*reports, offer, beta_offer, frontier)
        alpha_requests, beta_requests = (provider_requests(side) for side in (alpha, beta))
        assert set(alpha_requests) == {"provider-request-1", "provider-request-2"} and all(
            list(request_users(request))[-1:] == [ALPHA_APPROVAL] for request in alpha_requests.values()
        ), "Unexpected Alpha provider admissions"
        assert set(beta_requests) == {"provider-request-1"} and list(
            request_users(beta_requests["provider-request-1"])
        )[-1:] == [BETA_APPROVAL], "Unexpected Beta provider admissions"
        return receipt
    except (KeyError, TypeError, ValueError, OSError):
        raise AssertionError("The stock daemon's terminal evidence is missing or invalid") from None


@retry_missing_ax_enabled()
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
    mode = "--serve-library-all-hosts"
    alpha_link_accepted = Event()
    with runtime_hosts.daemon(fixture, alpha, mode=mode) as (alpha_url, alpha_server, alpha_ctl), \
            runtime_hosts.daemon(fixture, beta, mode=mode) as (beta_url, beta_server, beta_ctl), \
            interruptible_link(alpha_url, on_accept=alpha_link_accepted.set) as (
                alpha_link, set_alpha_online):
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

        def button_available(label):
            state, = wait(lambda: (enabled(label),), f"read availability of {label}")
            return state

        def in_sidebar(label):
            if not button_available(label):
                press(mac, child, "Toggle sidebar")
            press(mac, child, label)

        def open_runtime_hosts():
            in_sidebar("Runtime hosts")
            wait(lambda: enabled("Pair runtime"), "Runtime hosts pair action")

        def has_button(label):
            return session.find(mac, label, "AXButton")

        def contains(text):
            return session.transcript_contains(mac, text)

        def global_attention_visible():
            # Match both count variants of the shell action as well as its uncounted name.
            with session.retained(
                mac, mac.find(TITLE, GLOBAL_ATTENTION, "AXButton", contains=True)
            ) as button:
                return bool(button)

        def capture(name):
            windows[name] = list(window_dimensions(mac))
            screenshot(mac, run / f"{name}.png", title=TITLE)

        def enter_library(selected, field):
            in_sidebar("Sessions")
            wait(lambda: session.find(mac, "Runtime host", "AXPopUpButton"), "Library host picker")
            if not session.field_equals(mac, "Runtime host", "AXPopUpButton", selected):
                choose(mac, child, "Runtime host", selected)
            wait(lambda: session.field_equals(mac, "Runtime host", "AXPopUpButton", selected)
                 and session.find(mac, field, "AXTextField"), f"Library for {selected}")

        def pair(name, credential, address):
            open_runtime_hosts()
            runtime_hosts.pair_form(mac, child, credential, address, name=name)
            press(mac, child, "Review pairing")
            wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe pairing confirmation")
            press(mac, child, "Confirm pairing")
            wait(lambda: contains(f"{name} paired"), f"verified {name}")
            press(mac, child, "Browse sessions")
            enter_library(name, "Search this runtime")

        def start_offer(control, directory, text):
            session.set_field(mac, "Message", "AXTextArea", text)
            press(mac, child, "Send")
            control("await-offer")
            wait((directory / "offer.json").is_file, "independent host read of that pending offer")
            offer = json.loads((directory / "offer.json").read_text())
            assert offer["permission"]["tool_name"] == TOOL
            assert offer["permission"]["state"] == "pending"
            return offer

        def workspace_choices(trigger, expected_host, restarts, *, current=None):
            if not button_available(trigger):
                press(mac, child, "Toggle sidebar")
            runtime_hosts.invoke_from_focus(mac, child, trigger)
            restart_label = f"restart.workspace, {restarts} {'session' if restarts == 1 else 'sessions'}"
            secondary_label = "library.secondary, 0 sessions"
            if current == "restart.workspace":
                restart_label += ", current workspace"
            if current == "library.secondary":
                secondary_label += ", current workspace"
            wait(lambda: contains("Workspaces") and contains(expected_host)
                 and enabled(restart_label) and enabled(secondary_label),
                 "the selected runtime's exact workspace names, counts and current choice")
            return secondary_label

        def current_filter(label):
            with session.retained(mac, mac.find(TITLE, label, "AXButton")) as control:
                return bool(control and mac.text(control, "AXHelp") == "Current filter")

        def exercise_workspace_switch():
            field = "Search this runtime"
            enter_library(BETA, field)
            press(mac, child, "Archived")
            wait(lambda: current_filter("Archived"), "the previous named catalog filter")
            session.set_field(mac, field, "AXTextField", "retain this search")
            panel_key(mac, session.RETURN)
            wait(lambda: session.field_equals(mac, field, "AXTextField", "retain this search"),
                 "the named Library's previous search")
            secondary = workspace_choices("Choose workspace", BETA, 1)
            capture("workspaces-named")
            panel_key(mac, session.KEY_ESCAPE)
            wait(lambda: session.focused(mac, "Choose workspace", "AXButton")
                 and session.field_equals(mac, field, "AXTextField", "retain this search")
                 and current_filter("Archived"),
                 "Escape restores the invoker and leaves the previous query alone")
            workspace_choices("Choose workspace", BETA, 1)
            # Select with keyboard from the verified exact choice.
            runtime_hosts.invoke_from_focus(mac, child, secondary)
            wait(lambda: session.field_equals(mac, field, "AXTextField", "")
                 and session.field_equals(mac, "Runtime host", "AXPopUpButton", BETA)
                 and current_filter("All")
                 and contains("library.secondary") and not enabled(COLLISION),
                 "the authorized empty workspace opens with a fresh catalog")
            capture("workspace-selected")
            workspace_choices("Workspace: library.secondary", BETA, 1, current="library.secondary")
            press(mac, child, "Cancel")
            wait(lambda: session.focused(mac, "Workspace: library.secondary", "AXButton"),
                 "Cancel restores the exact selected workspace control")
            if size[0] <= 660:
                press(mac, child, "Close")
                wait(lambda: not session.find(mac, "Close", "AXButton"),
                     "the compact drawer closes before using the toolbar history")

            def previous_catalog():
                return (session.field_equals(mac, "Runtime host", "AXPopUpButton", BETA)
                        and session.field_equals(mac, field, "AXTextField", "retain this search")
                        and current_filter("Archived"))

            press(mac, child, "Go back")
            wait(previous_catalog,
                 "Back restores the previous named Library filter and query")
            press(mac, child, "Go forward")
            wait(lambda: session.field_equals(mac, "Runtime host", "AXPopUpButton", BETA)
                 and session.field_equals(mac, field, "AXTextField", "")
                 and current_filter("All") and contains("library.secondary"),
                 "Forward restores the empty selected workspace and cleared query")
            press(mac, child, "Go back")
            wait(previous_catalog,
                 "return to exact named scope before continuing the established workflow")
            # Reset the ordinary filter/string before re-opening the existing Beta session.
            press(mac, child, "All")
            session.set_field(mac, field, "AXTextField", "")
            panel_key(mac, session.RETURN)
            wait(lambda: enabled(COLLISION), "the authorized original Beta session")
            press(mac, child, COLLISION)
            wait(lambda: session.find(mac, "Message", "AXTextArea"),
                 "the original Beta composer is available for the existing operation")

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
            if size[0] <= 660:
                press(mac, child, "Toggle sidebar")
            runtime_hosts.invoke_from_focus(mac, child, "Choose workspace")
            wait(lambda: contains("Select a connected runtime in Sessions that can list workspaces.")
                 and enabled("Cancel")
                 and not contains("restart.workspace"),
                 "fresh Workspaces shows no choices before authorized runtime selection")
            capture("workspaces-no-runtime")
            panel_key(mac, session.KEY_ESCAPE)
            wait(lambda: session.focused(mac, "Choose workspace", "AXButton"),
                 "the empty Workspaces sheet returns focus to its trigger")
            if size[0] <= 660:
                press(mac, child, "Close")
            session.connect_local(mac, child, workspace, definition, expected="New session")
            pair(ALPHA, alpha_credential, alpha_link)
            choose_session(mac, child, COLLISION, "restart.workspace", "restart.prompt")
            pair(BETA, beta_credential, beta_url)
            choose_session(mac, child, COLLISION, "restart.workspace", "restart.prompt")
            original = approvals()
            assert original.keys() == {ALPHA, BETA}
            exercise_workspace_switch()
            beta_offer = start_offer(beta_ctl, beta, BETA_APPROVAL)
            enter_library(BETA, "Search this runtime")
            wait(lambda: enabled(COLLISION) and contains("Work active"),
                 "named restricted Library projects the pending turn as active work")
            assert session.find(mac, LOCAL_NEEDS_INPUT, "AXButton")
            assert not session.find(mac, "Review request", "AXButton")
            assert not global_attention_visible()
            capture("restricted-named-pending")
            enter_library("All hosts", "Search all hosts")
            wait(lambda: enabled(f"{COLLISION} · {ALPHA}") and enabled(f"{COLLISION} · {BETA}"),
                 "both exact named sources in All hosts")
            wait(lambda: contains("Work active")
                 and not session.find(mac, "Review request", "AXButton"),
                 "aggregate Library uses the same restricted activity projection")
            capture("all-hosts")
            press(mac, child, LAUNCHER)
            session.set_field(mac, LAUNCHER, "AXComboBox", COLLISION)
            alpha_launcher_result = f"Open session {COLLISION} · restart.workspace · {ALPHA}"
            beta_launcher_result = f"Open session {COLLISION} · restart.workspace · {BETA}"
            wait(lambda: session.find(mac, alpha_launcher_result, "AXStaticText")
                 and session.find(mac, beta_launcher_result, "AXStaticText"),
                 "launcher options name the authorized workspace and host of each match")
            capture("all-hosts-launcher")
            with session.retained(mac, mac.wait_find(TITLE, alpha_launcher_result, "AXStaticText")) as result:
                mac.perform(result, "AXPress")
            wait(lambda: contains(COLLISION) and session.find(mac, "Message", "AXTextArea"),
                 "the selected named result mounted a composer")
            offer = start_offer(alpha_ctl, alpha, ALPHA_APPROVAL)
            wait(lambda: enabled("Deny") and contains(TOOL), "the authorized real pending offer")
            alpha_ctl("seed-attention-frontier")
            frontier_path = alpha / "attention-frontier.json"
            wait(frontier_path.is_file, "21 newer nonpending catalog rows created by Alpha")
            frontier = json.loads(frontier_path.read_text())

            query, field = "library-attention-frontier-", "Search all hosts"
            def frontier_name(id):
                return f"{query}{frontier['created'].index(id) + 1:02d}"

            first = frontier_name(frontier["first"][0])
            # Aggregate search takes 12 from Alpha's 13-row read. Next shows the
            # retained 13th match before advancing Alpha's cursor on a later page.
            second = frontier_name(frontier["second"][2])
            later = frontier_name(frontier["second"][-1])
            first_result = f"Open session {first} · {ALPHA}"
            second_result = f"Open session {second} · {ALPHA}"
            later_result = f"Open session {later} · {ALPHA}"
            enter_library("All hosts", field)
            draft = "unsubmitted Library search"
            session.set_field(mac, field, "AXTextField", draft)
            wait(lambda: session.field_equals(mac, field, "AXTextField", draft),
                 "retained unsubmitted Library search before the launcher handoff")
            launcher.open_launcher(mac, child)
            session.set_field(mac, LAUNCHER, "AXComboBox", query)
            more = "See results and runtime status in Library"
            wait(lambda: session.field_equals(mac, LAUNCHER, "AXComboBox", query)
                 and session.find(mac, f"Open session {first} · restart.workspace · {ALPHA}",
                                  "AXStaticText"),
                 "the first actual matching launcher page")
            panel_key(mac, 126)  # Up wraps to the More result below the bounded suggestions.
            wait(lambda: session.find(mac, more, "AXStaticText"),
                 "the native launcher overflow option after Up")
            capture("launcher-more")
            panel_key(mac, session.RETURN)

            wait(lambda: not session.find(mac, LAUNCHER, "AXComboBox")
                 and session.field_equals(mac, field, "AXTextField", query),
                 "the launcher query displayed in the Library search field")
            wait(lambda: enabled("Next") and enabled(first_result)
                 and not has_button(second_result),
                 "the first authorized results page with a next page")
            capture("launcher-more-library")
            press(mac, child, "Next")
            wait(lambda: session.field_equals(mac, field, "AXTextField", query)
                 and contains("13–13")
                 and enabled("Previous") and enabled("Next") and enabled(second_result)
                 and not has_button(first_result) and not has_button(later_result),
                 "new authorized matches on the next Library page with the same query")
            capture("launcher-more-next")
            press(mac, child, "Next")
            wait(lambda: session.field_equals(mac, field, "AXTextField", query)
                 and enabled("Previous") and enabled(later_result)
                 and not has_button(first_result) and not has_button(second_result),
                 "the later authorized match after advancing the runtime cursor")
            capture("launcher-more-later")
            write_json(run / "launcher-overflow.json",
                       {"query": query, "workspaceHost": f"restart.workspace · {ALPHA}",
                        "firstPageWitness": first, "nextPageWitness": second,
                        "laterPageWitness": later})

            enter_library(BETA, "Search this runtime")
            wait(lambda: enabled(GLOBAL_ATTENTION),
                 "global attention remains reachable without a known visible pending count")
            activate(mac, GLOBAL_ATTENTION)
            wait(lambda: session.find(mac, "Search pending requests", "AXTextField")
                 and enabled("Next")
                 and contains("No pending requests observed in this page.")
                 and not enabled(f"{COLLISION} · {ALPHA}")
                 and not enabled(f"{COLLISION} · {BETA}")
                 and contains(f"{BETA} · This account cannot view pending requests."),
                 "the first two Alpha pages have no pending row and Beta’s offer is withheld")
            capture("needs-input-incomplete")
            assert not global_attention_visible()
            press(mac, child, "Next")
            wait(lambda: enabled(f"{COLLISION} · {ALPHA}")
                 and not enabled(f"{COLLISION} · {BETA}"),
                 "the next authorized page exposes exactly Alpha's real pending request")
            capture("needs-input")

            def second_attention_page():
                return (session.find(mac, "Search pending requests", "AXTextField")
                        and enabled("Previous") and enabled(f"{COLLISION} · {ALPHA}")
                        and not enabled(f"{COLLISION} · {BETA}")
                        and contains(f"{BETA} · This account cannot view pending requests."))

            press(mac, child, "New session")
            wait(lambda: session.focused(mac, "Session name", "AXTextField")
                 and session.field_equals(mac, CREATION_RUNTIME, "AXPopUpButton", "This Mac"),
                 "one creation sheet defaults to the already connected This Mac")
            session.set_field(mac, "Session name", "AXTextField", CANCELLED_SESSION)
            choose(mac, child, CREATION_RUNTIME, BETA)
            wait(lambda: session.field_equals(mac, CREATION_RUNTIME, "AXPopUpButton", BETA)
                 and session.field_equals(mac, "Session name", "AXTextField", CANCELLED_SESSION),
                 "host selection keeps the typed name in the same creation sheet")
            capture("attention-new-session-beta")
            panel_key(mac, session.KEY_ESCAPE)
            wait(lambda: not enabled("Close new session") and second_attention_page(),
                 "cancelling creation returns to the same Attention page")
            assert arrivals.empty()

            in_sidebar("Runtime hosts")
            wait(lambda: enabled("Pair runtime"), "the actual Runtime hosts route")
            in_sidebar("Go back")
            wait(second_attention_page, "Back restores Alpha's exact second Attention page")
            capture("needs-input-history-back")
            in_sidebar("Go forward")
            wait(lambda: enabled("Pair runtime"), "Forward restores Runtime hosts")
            in_sidebar("Go back")
            wait(second_attention_page, "Back restores the same page after Forward")

            in_sidebar("Sessions")
            wait(lambda: session.find(mac, "Search all hosts", "AXTextField")
                 and session.find(mac, "Runtime host", "AXPopUpButton"),
                 "Sessions leaves Attention for the All hosts overview")
            in_sidebar("Go back")
            wait(second_attention_page, "Back restores Attention after explicitly opening Sessions")

            press(mac, child, f"{COLLISION} · {ALPHA}")
            wait(lambda: enabled("Deny") and contains(TOOL),
                 "original requested approval opened from the deeper page")
            capture("exact-permission")
            press(mac, child, "Deny")
            wait(lambda: contains("Tool permission denied") and contains("Turn completed"),
                 "the original operation terminally denied the tool")

            enter_library(BETA, "Search this runtime")
            press(mac, child, COLLISION)
            wait(lambda: contains(BETA_APPROVAL) and enabled("Cancel operation")
                 and not enabled("Deny"), "Beta can cancel its operation without approval access")
            press(mac, child, "Cancel operation")
            wait(lambda: contains("Turn cancelled") and not enabled("Cancel operation"),
                 "the original restricted operation was cancelled normally")

            enter_library("All hosts", "Search all hosts")
            session.set_field(mac, "Search all hosts", "AXTextField", ALPHA_APPROVAL)
            panel_key(mac, session.RETURN)
            alpha_message = f"Open message in {COLLISION} · {ALPHA}"
            wait(lambda: enabled(alpha_message) and enabled("New session")
                 and not enabled("Search results")
                 and not enabled(f"Open message in {COLLISION} · {BETA}"),
                 "only Alpha owns the canonical passage across matching names")
            press(mac, child, alpha_message)
            wait(lambda: contains(ALPHA_APPROVAL) and enabled("Jump to latest"),
                 "authorized Alpha hit opened at its canonical history occurrence")
            capture("exact-search-origin")
            press(mac, child, "Jump to latest")
            wait(lambda: contains(ALPHA_APPROVAL) and not enabled("Jump to latest"),
                 "the same idle Alpha conversation returned to its live tail")
            press(mac, child, "Go back")
            wait(lambda: session.field_equals(mac, "Search all hosts", "AXTextField", ALPHA_APPROVAL),
                 "Back restores the aggregate query to its original Library entry")
            session.set_field(mac, "Search all hosts", "AXTextField", "")
            panel_key(mac, session.RETURN)
            alpha_catalog = f"{COLLISION} · {ALPHA}"
            beta_catalog = f"{COLLISION} · {BETA}"
            recovery = f"View {ALPHA} in Runtime hosts"
            wait(lambda: session.field_equals(mac, "Search all hosts", "AXTextField", "")
                 and enabled(alpha_catalog) and enabled(beta_catalog)
                 and contains(FRONTIER_FIRST),
                 "the cleared search exposes both retained catalog sources before transport loss")
            enter_library(ALPHA, "Search this runtime")
            workspace_choices("Choose workspace", ALPHA, 22)
            set_alpha_online(False)
            wait(lambda: contains("This runtime changed. Reopen Workspaces.")
                 and not enabled("restart.workspace, 22 sessions")
                 and not enabled("library.secondary, 0 sessions") and enabled("Cancel"),
                 "withdraw retired workspace rows and counts before allowing a new choice")
            capture("workspaces-scope-retired")
            panel_key(mac, session.KEY_ESCAPE)
            enter_library("All hosts", "Search all hosts")
            wait(lambda: enabled(recovery) and not enabled(alpha_catalog) and enabled(beta_catalog),
                 "the disconnected workspace source withdraws while Beta stays usable")

            # Re-admit the same saved profile explicitly before testing a separate open sheet.
            set_alpha_online(True)
            wait(lambda: enabled(recovery) and not enabled(alpha_catalog),
                 "restoring transport does not reconnect the retired catalog")
            press(mac, child, recovery)
            wait(lambda: enabled("Reconnect"), "the saved Alpha profile remains disconnected")
            press(mac, child, "Reconnect")
            wait(lambda: enabled("Browse sessions"), "the same Alpha profile reconnected explicitly")
            assert approvals() == original
            press(mac, child, "Browse sessions")
            enter_library("All hosts", "Search all hosts")
            wait(lambda: enabled(alpha_catalog) and enabled(beta_catalog) and contains(FRONTIER_FIRST),
                 "both retained catalogs are usable again before the creation test")
            press(mac, child, "New session")
            wait(lambda: session.focused(mac, "Session name", "AXTextField"),
                 "a new creation form starts with its own editor")
            assert session.field_equals(mac, "Session name", "AXTextField", "")
            session.set_field(mac, "Session name", "AXTextField", CANCELLED_SESSION)
            choose(mac, child, CREATION_RUNTIME, ALPHA)
            choose(mac, child, "Workspace", "restart.workspace")
            choose(mac, child, "Agent definition", "restart.prompt")
            wait(lambda: enabled("Create session"), "the current Alpha selection is eligible")
            set_alpha_online(False)
            wait(lambda: contains("This runtime is no longer available for creation.")
                 and session.field_equals(mac, "Session name", "AXTextField", CANCELLED_SESSION)
                 and not enabled("Create session"),
                 "a retired Alpha selection loses Create without discarding the typed name")
            capture("new-session-host-retired")
            panel_key(mac, session.KEY_ESCAPE)
            wait(lambda: enabled(recovery) and not enabled(alpha_catalog)
                 and not contains(FRONTIER_FIRST) and enabled(beta_catalog),
                 "transport loss withdraws Alpha while Beta remains usable")
            capture("partial-after-disconnect")
            set_alpha_online(True)
            wait(lambda: enabled(recovery) and not enabled(alpha_catalog) and not contains(FRONTIER_FIRST),
                 "restored transport leaves the retired Alpha catalog withdrawn")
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
            wait(lambda: enabled(alpha_catalog) and enabled(beta_catalog),
                 "both exact catalogs after Alpha's explicit replacement pairing")
            press(mac, child, f"{COLLISION} · {BETA}")
            wait(lambda: contains(COLLISION) and session.find(mac, "Message", "AXTextArea")
                 and contains(BETA_APPROVAL) and not contains(ALPHA_APPROVAL),
                 "Beta's colliding conversation retains its exact transcript")
            capture("beta-conversation")

            enter_library(ALPHA, "Search this runtime")
            press(mac, child, "New session")
            wait(lambda: session.focused(mac, "Session name", "AXTextField")
                 and session.field_equals(mac, CREATION_RUNTIME, "AXPopUpButton", ALPHA),
                 "the scoped New Session form starts on Alpha")
            session.set_field(mac, "Session name", "AXTextField", SWITCHED_SESSION)
            choose(mac, child, CREATION_RUNTIME, BETA)
            wait(lambda: session.field_equals(mac, CREATION_RUNTIME, "AXPopUpButton", BETA)
                 and session.field_equals(mac, "Session name", "AXTextField", SWITCHED_SESSION)
                 and not enabled("Create session"),
                 "switching to Beta requires selecting from Beta's configured catalog")
            choose(mac, child, "Workspace", "restart.workspace")
            choose(mac, child, "Agent definition", "restart.prompt")
            wait(lambda: enabled("Create session"), "the exact Beta choices are ready")
            capture("new-session-beta-ready")
            press(mac, child, "Create session")
            wait(lambda: contains(SWITCHED_SESSION) and contains(BETA)
                 and session.find(mac, "Message", "AXTextArea"),
                 "explicit Create opened the new conversation on Beta")
            capture("new-session-beta-created")

            # Keep the Alpha relay online: only the user retires this catalog connection.
            open_runtime_hosts()
            press(mac, child, ALPHA)
            wait(lambda: enabled("Disconnect catalog") and enabled("Browse sessions"),
                 "the connected Alpha catalog offers explicit disconnect")
            alpha_link_accepted.clear()
            press(mac, child, "Disconnect catalog")
            wait(lambda: contains("Disconnected") and enabled("Reconnect")
                 and not enabled("Disconnect catalog") and not enabled("Browse sessions"),
                 "explicit disconnect leaves Alpha saved and withdraws its catalog actions")
            enter_library("All hosts", "Search all hosts")
            wait(lambda: enabled(recovery) and not enabled(alpha_catalog) and enabled(beta_catalog),
                 "All hosts withdraws the disconnected Alpha only")
            session.set_field(mac, "Search all hosts", "AXTextField", COLLISION)
            panel_key(mac, session.RETURN)
            alpha_library_result = f"Open session {COLLISION} · {ALPHA}"
            beta_library_result = f"Open session {COLLISION} · {BETA}"
            wait(lambda: session.field_equals(mac, "Search all hosts", "AXTextField", COLLISION)
                 and enabled(recovery) and enabled(beta_library_result)
                 and not has_button(alpha_library_result),
                 "a fresh authorized search still uses Beta without reconnecting Alpha")
            assert approvals() == replacement
            capture("explicit-catalog-disconnect")
            press(mac, child, recovery)
            wait(lambda: contains("Disconnected") and enabled("Reconnect"),
                 "Alpha's saved profile still requires an explicit reconnect")
            assert not alpha_link_accepted.is_set(), "catalog browse or search silently dialed Alpha"
            press(mac, child, "Reconnect")
            wait(lambda: alpha_link_accepted.is_set() and enabled("Browse sessions"),
                 "explicit reconnect opens a new Alpha link using the retained pairing")
            assert approvals() == replacement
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
        receipt = terminal_evidence(alpha, beta, offer, beta_offer, frontier)
        return {"size": list(size), "measuredWindows": windows, "alphaServer": alpha_server,
                "betaServer": beta_server, "terminal": receipt, "normalExit": True,
                "restoredSecondAttentionPage": True,
                "sessionsLeavesAttention": True, "explicitCreationHostAndCancel": True,
                "workspaceSelectionAndHistory": True, "retiredWorkspaceChoicesWithheld": True,
                "retiredCreationHostWithNameRetained": True,
                "explicitCatalogDisconnectWithoutAutoReconnect": True,
                "retainedBetaApproval": replacement[BETA] == original[BETA],
                "explicitAlphaRepair": replacement[ALPHA] != original[ALPHA]}
