#!/usr/bin/env python3
"""Exercise the native Schedules inspector against a named scheduler with a controlled clock."""

import argparse
from contextlib import suppress
import ctypes as C
import json
from pathlib import Path
import sys
from threading import Lock
from time import monotonic

from borrowed_conversation import write_credential
from conversation_find import FIND, open_header as open_find
from inspector import SPACE, press_tab, selected
from library import choose, in_sidebar, pointer_press, press, reveal_control
from qualification import BINARY, REPO, check_host, extract, write_json
import runtime_hosts
from send_receipt_relay import fault_link
import session
from managed_runs import provider_inputs
from session_removal import independent_client
from smoke import COMMAND as KEY_COMMAND, KEY_ESCAPE, KEY_K, KEY_Q, TITLE, deny_profile, window_dimensions


HOST = "Build host"
TOKEN = "fixture-daemon-schedules"
NAME = "Review scheduled work"
EDITOR = "Message for the existing session"
ORIGINAL = "Review the exact scheduled change.\nThe cafés report is attached to the conversation."
WARMUP = "Open this controller for scheduled work."
WORKER_PROMPT = "Review the offline schedule."
WORKER_REPLY = "Borrowed host completed operation 3."
DRAFT = "Keep this independent native composer draft."
COMMAND = "session.recurrence.command"
HISTORY = "session.recurrence.history"
STATUS = "session.recurrence.status"
LAUNCHER = "Search or run a command"
PANEL = "Schedules panel"
INTERVAL_FIELD = "Interval (minutes)"
INTERVAL_GUIDANCE = "Enter a positive interval in minutes or whole milliseconds"
DATE_GUIDANCE = "Enter the date as YYYY-MM-DD."
FIRST_DUE_GUIDANCE = "Enter the first due time as UTC, ending in Z."
MESSAGE_GUIDANCE = "Provide a message for the existing session."
TIME_GUIDANCE = "Enter local time as HH:MM."
POLICY_GUIDANCE = "Enter grace from 0 to 9223372036854 milliseconds."
GRACE_FIELD = "Grace period (ms)"
CATCH_UP_FIELD = "Maximum catch-up slots"
CHOOSE_LAST_DATE = "Choose last date"
LAST_DATE_CALENDAR = "Last date calendar"
APPLY_LAST_DATE = "Apply last date"
CANCEL_DATE = "Cancel date"
FIND_QUERY = "Open this controller"
DRAFT_SELECTION = (10, 11)
REMOVAL = ("session.delete", "session.retained_delete")
DELETE_CONFLICT = "session has a live durable delegation obligation"
KEY_SHIFT = 1 << 17
KEY_HOME = 115
KEY_END = 119


class ScheduleFacts:
    def __init__(self):
        self.lock = Lock()
        self.commands = []
        self.observations = {}
        self.runs = []
        self.removals = []
        self.disconnected = 0

    def response(self, request, encoded):
        method = request.get("method")
        if method not in (COMMAND, HISTORY, STATUS, "session.run", *REMOVAL):
            return encoded
        envelope = json.loads(encoded)
        result = envelope.get("result")
        with self.lock:
            if method == COMMAND:
                self.commands.append({"params": request["params"], "receipt": result,
                                      "error": envelope.get("error")})
                if result and len(self.commands) == 1:
                    return None
            elif method == "session.run" and result and result.get("kind") == "available":
                self.runs.append(result["view"])
            elif method in REMOVAL:
                self.removals.append({"method": method, "params": request["params"], "receipt": result,
                                      "error": envelope.get("error")})
            elif result:
                self.observations[method] = result
        return encoded

    def sever(self, request, sever):
        if request.get("method") == COMMAND:
            disconnected = sever()
            with self.lock:
                self.disconnected += disconnected

    def snapshot(self):
        with self.lock:
            return {"commands": self.commands.copy(), "observations": self.observations.copy(),
                    "runs": self.runs.copy(), "removals": self.removals.copy(),
                    "disconnectedSubscriptions": self.disconnected}


def run_receipts(view):
    run = view["run"]
    receipts = {}
    for kind in ("admission", "terminal"):
        receipt = view[f"{kind}_receipt"]
        assert receipt and receipt["kind"] == kind and receipt["run_id"] == run["id"], receipt
        assert receipt["source"] == run["source"] and receipt["principal_id"] == run["principal_id"], receipt
        receipts[kind] = {field: receipt[field] for field in ("run_id", "run_revision", "session_revision")}
    return receipts


def authored_operation(view, target, run_id):
    run = view["run"]
    source = run["source"]
    assert run["id"] == run_id and run["session"] == target, run
    assert run["mode"] == "single_turn" and source["script_id"] == "scheduled_worker", run
    lifecycle = run["lifecycle"]
    assert lifecycle["kind"] == "terminal" and lifecycle["terminal"]["kind"] == "completed", lifecycle
    operations = [item for item in run["terminal_work"] if item["work"]["key"]["kind"] == "operation"]
    assert len(operations) == 1, f"Completed scheduled Run has no unique owned operation: {run_id}, {operations}"
    operation = operations[0]
    assert operation["outcome"] == "succeeded" and operation["work"]["generation"] == source["generation"], operation
    return {"runId": run_id, "mode": run["mode"], "source": source, "receipts": run_receipts(view),
            "terminalWork": operation}


def authored_inference(observation, operation):
    turns = observation["summary"]["turns"]
    assert all(int(turns[kind]) == 0 for kind in ("failed", "cancelled", "interrupted")), turns
    page = observation["attempts"]
    assert not page.get("next_cursor"), "Unexpected additional inference evidence for the one-turn child"
    work = operation["terminalWork"]["work"]
    matches = [item for item in page["items"]
               if item["operation_id"] == work["key"]["id"] and item["generation"] == work["generation"]
               and item["invocation_id"] is None and item["scope"]["parent"] is None]
    assert len(matches) <= 1, f"Multiple provider attempts for the fixture's one scheduled turn: {matches}"
    if not matches:
        assert int(turns["completed"]) == 0, f"Completed inference belongs to a different operation: {turns}"
        return None
    attempt = matches[0]
    state = attempt["state"]
    if state["kind"] in ("prepared", "running"):
        return None
    assert state["kind"] == "terminal" and state["terminal"]["outcome"]["type"] == "completed", state
    if int(turns["pending"]) != 0 or int(turns["completed"]) == 0:
        return None
    assert int(turns["completed"]) == 1, turns
    return {"operationId": attempt["operation_id"], "generation": attempt["generation"],
            "ordinal": attempt["ordinal"], "providerOutcome": "completed", "turns": turns}


def assistant_reply(entry):
    body = entry["body"]
    if body["type"] == "full":
        message = body["payload"]["payload"]["semantic"]
        role = message.get("role")
    elif body["type"] == "visible":
        message = body["view"]
        role = message.get("header", {}).get("role")
    else:
        return False
    return (message["type"] == "message" and role == "assistant"
            and any(part["type"] == "text" and part["text"] == WORKER_REPLY for part in message["content"]))


def drive(binary, directory, size, sandbox, relay, endpoint, daemon, server_id, advance, facts):
    from test_agent_chat import Mac
    from test_canvas import screenshot
    from test_gallery_desktop_macos import panel_key
    from test_macos_text_selection import Selection

    directory.mkdir(mode=0o700)
    home, tmp = directory / "home", directory / "tmp"
    home.mkdir(mode=0o700)
    tmp.mkdir(mode=0o700)
    credential = directory / "runtime.token"
    write_credential(credential, TOKEN)
    env = {"HOME": str(home), "TMPDIR": str(tmp), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}
    child = session.launch(binary, directory, env, "schedules", size, sandbox)
    mac = None
    dimensions = {}
    wide = size[0] > 660
    interval_draft, interval_ms = ("60", 3600000) if wide else ("3600001 ms", 3600001)
    rule_name = "Weekday calendar" if wide else "Day of month calendar"
    pattern = {"kind": "weekdays", "days": [0, 1, 3]} if wide else {
        "kind": "month_days", "days": [2, 9, 31],
    }
    last_date = "2030-01-13" if wide else None
    stopped_due = "2030-01-06T15:00:01Z" if wide else "2030-01-09T15:00:01Z"
    later_due = "2030-01-07T15:00:01Z" if wide else "2030-01-31T15:00:01Z"
    grace = "60001" if wide else "60007"
    catch_up = 32 if wide else 1

    def wait(predicate, detail):
        return session.wait(predicate, detail, child)

    def seen(text):
        return session.transcript_contains(mac, text)

    def enabled(label):
        return session.enabled_button(mac, label)

    def has_button(label):
        return session.find(mac, label, "AXButton")

    def click(label):
        with session.retained(mac, mac.wait_find(TITLE, label, "AXButton")) as node:
            with suppress(RuntimeError):
                mac.perform(node, "AXScrollToVisible")
        press(mac, child, label)

    def capture(name):
        bounds = window_dimensions(mac)
        if not bounds or any(abs(actual - expected) > 1 for actual, expected in zip(bounds, size)):
            raise RuntimeError(f"Window dimension mismatch {bounds}, expected {size}")
        dimensions[name] = list(bounds)
        screenshot(mac, directory / f"{name}.png", title=TITLE)

    from test_gallery import element_rect

    def schedules():
        if not enabled("Close inspector"):
            click("Session inspector")
        press_tab(mac, "Schedules")
        wait(lambda: selected(mac, "Schedules") and seen(PANEL), "Schedules inspector")

    def panel_rect():
        with session.retained(mac, mac.wait_find(TITLE, PANEL, "AXGroup")) as panel:
            return element_rect(mac, panel)

    def find_under(root, label, role, *, contains=False, eligible=lambda _: True):
        values, children = mac.node_values(root)
        try:
            matches = any(label in value if contains else label == value for value in values[1:])
            if values[0] == role and matches and eligible(root):
                return mac.retain(root)
            for node in children:
                found = find_under(node, label, role, contains=contains, eligible=eligible)
                if found:
                    return found
            return None
        finally:
            for node in children:
                mac.release(node)

    def in_viewport(node, viewport):
        left, top, width, height = viewport
        x, y, w, h = element_rect(mac, node)
        return x < left + width and left < x + w and y < top + height and top < y + h

    def schedule_node(label, role, *, contains=False):
        with session.retained(mac, mac.find(TITLE, PANEL, "AXGroup")) as panel:
            if not panel:
                return None
            viewport = element_rect(mac, panel)
            return find_under(
                panel, label, role, contains=contains,
                eligible=lambda node: in_viewport(node, viewport)
                and (role != "AXButton" or session.enabled(mac, node)),
            )

    def schedule_button(label):
        with session.retained(mac, schedule_node(label, "AXButton")) as node:
            return bool(node)

    def schedule_text(label, *, contains=True):
        with session.retained(mac, schedule_node(label, "AXStaticText", contains=contains)) as node:
            return bool(node)

    def verify_button_bounds(owner, label, *, min_width, min_height, max_height=None):
        left, top, width, height = element_rect(mac, owner)
        with session.retained(mac, find_under(owner, label, "AXButton")) as button:
            assert button and session.enabled(mac, button), label
            x, y, w, h = rect = element_rect(mac, button)
        assert (w >= min_width and h >= min_height and (max_height is None or h <= max_height)
                and left <= x and x + w <= left + width and top <= y and y + h <= top + height), (
                    label, rect, (left, top, width, height))
        return rect

    def verify_sheet_footer(title):
        with session.retained(mac, mac.wait_find(TITLE, title, "AXWindow")) as dialog:
            for label in ("Cancel", "Save paused"):
                rect = verify_button_bounds(dialog, label, min_width=36, min_height=36 if wide else 44)
                print(f"AX_FOOTER {title} {label} {rect} in {element_rect(mac, dialog)}", flush=True)

    def schedule_row_node(identity, *, label=None, role="AXButton"):
        with session.retained(mac, mac.find(TITLE, PANEL, "AXGroup")) as panel:
            if not panel:
                return None
            viewport = element_rect(mac, panel)
            with session.retained(mac, find_under(panel, "", "AXList")) as entries:
                if not entries:
                    return None
                rows = mac.children(entries)
                try:
                    def row_displays(row, field):
                        with session.retained(
                            mac, find_under(row, field, "AXStaticText",
                                            eligible=lambda node: label is not None or in_viewport(node, viewport)),
                        ) as node:
                            return bool(node)

                    for row in rows:
                        if all(row_displays(row, field) for field in identity):
                            if label is None:
                                return mac.retain(row)
                            node = find_under(row, label, role, contains=role == "AXStaticText",
                                              eligible=lambda node: in_viewport(node, viewport)
                                              and (role != "AXButton" or session.enabled(mac, node)))
                            if node:
                                return node
                    return None
                finally:
                    for row in rows:
                        mac.release(row)

    def occurrence_node(nominal, target_session, *, label=None, role="AXButton"):
        identity = (f"Slot {nominal['occurrence']['slot']}", nominal["at"], target_session, "Completed")
        return schedule_row_node(identity, label=label, role=role)

    def occurrence_visible(nominal, target_session, label=None):
        with session.retained(mac, occurrence_node(nominal, target_session, label=label, role="AXStaticText")) as node:
            return bool(node)

    def click_occurrence(nominal, target_session, label):
        reveal_schedule(lambda: press_schedule_node(occurrence_node(nominal, target_session, label=label)), label)

    def reveal_schedule(visible, detail, *, direction=-1):
        x, y, width, height = panel_rect()
        assert width > 30 and height > 30, (x, y, width, height)
        next_scroll = 0.0

        def observe():
            nonlocal next_scroll
            if visible():
                return True
            if monotonic() >= next_scroll:
                session.scroll_owned(mac, (x + width / 2, y + height / 2), direction * 140)
                next_scroll = monotonic() + 0.15
            return False

        wait(observe, detail)

    def press_schedule_node(node):
        with session.retained(mac, node) as node:
            if not node:
                return False
            mac.perform(node, "AXPress")
            return True

    def press_schedule(label):
        return press_schedule_node(schedule_node(label, "AXButton"))

    def click_schedule(label, *, direction=-1):
        reveal_schedule(lambda: press_schedule(label), label, direction=direction)

    def fill(label, value, role="AXTextField"):
        with session.retained(mac, mac.wait_find(TITLE, label, role)) as node:
            with suppress(RuntimeError):
                mac.perform(node, "AXScrollToVisible")
        session.set_field(mac, label, role, value)
        wait(lambda: session.field_equals(mac, label, role, value), label)

    def choose_field(label, value):
        with session.retained(mac, mac.wait_find(TITLE, label, "AXPopUpButton")) as node:
            with suppress(RuntimeError):
                mac.perform(node, "AXScrollToVisible")
        choose(mac, child, label, value)

    def choose_catch_up():
        with session.retained(mac, mac.wait_find(TITLE, CATCH_UP_FIELD, "AXPopUpButton")) as node:
            with suppress(RuntimeError):
                mac.perform(node, "AXScrollToVisible")
            mac.set(node, "AXFocused", mac.true)
        wait(lambda: session.focused(mac, CATCH_UP_FIELD, "AXPopUpButton"), "catch-up selector focused")
        # Home and End open the virtualized popup at the actual selectable bounds.
        panel_key(mac, KEY_END if wide else KEY_HOME)
        wait(lambda: session.find(mac, CATCH_UP_FIELD, "AXList"), "open catch-up choices")
        panel_key(mac, session.RETURN)
        wait(lambda: not session.find(mac, CATCH_UP_FIELD, "AXList")
             and session.field_equals(mac, CATCH_UP_FIELD, "AXPopUpButton", str(catch_up)),
             f"selected catch-up bound {catch_up}")

    def checkbox_value(node):
        with session.retained(mac, mac.attr(node, "AXValue")) as raw:
            if not raw:
                return None
            boolean_type = mac.cf.CFBooleanGetTypeID
            boolean_type.restype, boolean_type.argtypes = C.c_ulong, []
            if mac.type_id(raw) == boolean_type():
                boolean = mac.cf.CFBooleanGetValue
                boolean.restype, boolean.argtypes = C.c_bool, [C.c_void_p]
                return int(boolean(raw))
            number_type = mac.cf.CFNumberGetTypeID
            number_type.restype, number_type.argtypes = C.c_ulong, []
            if mac.type_id(raw) == number_type():
                number = mac.cf.CFNumberGetValue
                number.restype, number.argtypes = C.c_bool, [C.c_void_p, C.c_int, C.c_void_p]
                value = C.c_longlong()
                if number(raw, 4, C.byref(value)):
                    return value.value
            return None

    def set_day(label, checked):
        with session.retained(mac, mac.wait_find(TITLE, label, "AXCheckBox")) as node:
            with suppress(RuntimeError):
                mac.perform(node, "AXScrollToVisible")
            prior = checkbox_value(node)
            assert prior in (0, 1), (label, prior)
            if prior != checked:
                mac.perform(node, "AXPress")

        def selected_day():
            with session.retained(mac, mac.find(TITLE, label, "AXCheckBox")) as node:
                return node and checkbox_value(node) == checked

        wait(selected_day, f"{label} checked state {checked}")

    def date_trigger(date):
        return f"Last date {date}" if date else CHOOSE_LAST_DATE

    def verify_date_trigger(date):
        label = date_trigger(date)
        with session.retained(mac, mac.wait_find(TITLE, label, "AXButton")) as node:
            with suppress(RuntimeError):
                mac.perform(node, "AXScrollToVisible")
        with session.retained(mac, mac.wait_find(TITLE, "Edit paused schedule", "AXWindow")) as dialog:
            rect = verify_button_bounds(dialog, label, min_width=168, min_height=36 if wide else 44, max_height=56)
        print(f"AX_DATE_TRIGGER {label} {rect}", flush=True)

    def picker_day(day, *, committed, apply):
        calendar_cell = f"January {day}, 2030"
        verify_date_trigger(committed)
        pointer_press(mac, child, date_trigger(committed))

        def cell():
            with session.retained(mac, mac.find(TITLE, LAST_DATE_CALENDAR, "AXGroup")) as calendar:
                return find_under(calendar, calendar_cell, "AXCheckBox") if calendar else None

        with session.retained(mac, wait(cell, calendar_cell)) as node:
            assert checkbox_value(node) == 0, calendar_cell
            mac.perform(node, "AXPress")

        def day_selected():
            with session.retained(mac, cell()) as node:
                return node and checkbox_value(node) == 1

        wait(day_selected, f"selected {calendar_cell} in the open date picker")
        with session.retained(mac, mac.window(TITLE)) as window:
            cancel = verify_button_bounds(window, CANCEL_DATE, min_width=64, min_height=36)
            apply_button = verify_button_bounds(window, APPLY_LAST_DATE, min_width=64, min_height=36)
        assert cancel[0] + cancel[2] <= apply_button[0], (cancel, apply_button)
        print(f"AX_DATE_ACTIONS cancel={cancel} apply={apply_button}", flush=True)
        if apply:
            capture("calendar-last-date")
        pointer_press(mac, child, APPLY_LAST_DATE if apply else CANCEL_DATE)
        result = f"2030-01-{day:02d}" if apply else committed
        wait(lambda: not has_button(CANCEL_DATE) and enabled(date_trigger(result)),
             f"closed date picker with {date_trigger(result)}")
        verify_date_trigger(result)
        if apply:
            capture("calendar-last-date-trigger")

    def find_result_retained():
        return (session.field_equals(mac, FIND, "AXTextField", FIND_QUERY)
                and session.find(mac, FIND_QUERY, "AXStaticText")
                and any(session.find(mac, status, "AXStaticText") for status in (
                    "1 matching message", "1 found · Earlier pages", "1 found · Some text unavailable",
                )))

    def expect_background():
        wait(lambda: find_result_retained() and session.field_equals(mac, "Message", "AXTextArea", DRAFT),
             "the open Find query, exact match and unchanged composer draft")
        with session.retained(mac, mac.wait_find(TITLE, "Message", "AXTextArea")) as composer:
            start, length = DRAFT_SELECTION
            return selection.expect(composer, DRAFT[start:start + length], start, length)

    def verify_policy_return_bindings(label, draft, *, can_save):
        wait(lambda: session.focused(mac, label, "AXTextField"), f"{label} focused")
        for name, modifiers in (("Return", 0), ("Shift+Return", KEY_SHIFT),
                                ("Command+Return", KEY_COMMAND)):
            panel_key(mac, session.RETURN, modifiers)
            # The posted key is asynchronous. Sample over several UI polls
            # before accepting that the raw native value stayed unchanged.
            settle_at = monotonic() + 0.25

            def retained():
                assert session.field_equals(mac, label, "AXTextField", draft), (label, name, draft)
                assert enabled("Save paused") == can_save, (label, name)
                return monotonic() >= settle_at

            wait(retained, f"{label} remains {draft} after {name}")

    def interval(*, validate=False):
        with session.retained(mac, mac.wait_find(TITLE, "Create schedule", "AXButton")) as opener:
            mac.set(opener, "AXFocused", mac.true)
        wait(lambda: session.focused(mac, "Create schedule", "AXButton"), "Create schedule focused")
        panel_key(mac, SPACE)
        wait(lambda: seen("Create schedule") and not enabled("Save paused"), "empty interval form")
        if validate:
            assert not seen(FIRST_DUE_GUIDANCE) and not seen(MESSAGE_GUIDANCE)
            fill(INTERVAL_FIELD, "0")
            wait(lambda: seen(INTERVAL_GUIDANCE) and not enabled("Save paused"),
                 "malformed interval has inline guidance and cannot be saved")
            assert not seen(FIRST_DUE_GUIDANCE) and not seen(MESSAGE_GUIDANCE)
            capture("interval-invalid")
        fill(INTERVAL_FIELD, interval_draft)
        if validate:
            wait(lambda: not seen(INTERVAL_GUIDANCE) and not enabled("Save paused"),
                 "corrected interval clears its guidance while pristine requirements remain")
        fill("First due (UTC)", "2030-01-01T01:00:00Z")
        fill(EDITOR, ORIGINAL, "AXTextArea")
        wait(lambda: enabled("Save paused"), "valid interval and exact multiline input")

    def refresh_when(predicate, visible, detail, *, direction=-1):
        x, y, width, height = panel_rect()
        assert width > 30 and height > 30, (x, y, width, height)
        point = (x + width / 2, y + height / 2)
        next_action = 0.0

        def observe():
            nonlocal next_action
            reading = seen("Reading host occurrence history") or seen("Reading schedules")
            stale = seen("The schedule changed. Refresh to see its current occurrences.")
            ready = bool(predicate()) and not stale
            if ready and not reading and visible():
                return True
            if not reading and monotonic() >= next_action:
                if ready:
                    session.scroll_owned(mac, point, direction * 140)
                elif not press_schedule("Refresh schedules"):
                    session.scroll_owned(mac, point, 140)
                next_action = monotonic() + 0.3
            return False
        return wait(observe, detail)

    def observed_history():
        observations = facts.snapshot()["observations"]
        status, history = observations.get(STATUS, {}), observations.get(HISTORY, {})
        if status.get("kind") != "available" or history.get("kind") != "available":
            return {}
        # Match the native view's revision fence before trusting a terminal wire reply.
        fields = ("definition_revision", "control_revision")
        if (status["basis"]["session"] != history["basis"]["session"]
                or status["basis"]["catalog_revision"] != history["basis"]["catalog_revision"]
                or any(status["value"]["entry"][field] != history["value"]["entry"][field]
                       for field in fields)):
            return {}
        return history["value"]

    def authored_completion(controller, recurrence, revision):
        for occurrence in observed_history().get("occurrences", []):
            nominal = occurrence["nominal"]
            timestamp = nominal["at"]
            second, _, subsecond = timestamp.removesuffix("Z").partition(".")
            identity = nominal["occurrence"]
            if (not timestamp.endswith("Z") or second != "2030-01-02T15:00:00" or subsecond.strip("0")
                    or identity["slot"] != "0" or identity["definition"] != {
                        "controller": controller, "recurrence_id": recurrence, "revision": revision,
                    }):
                continue
            if not occurrence["attempts"]:
                return None
            attempt, = occurrence["attempts"]
            assert attempt["number"] == 0 and not attempt["rejection"], attempt
            if not attempt["terminal_recorded"]:
                return None
            target = attempt["target"]
            assert attempt["admission_recorded"] and target["kind"] == "visible", attempt
            assert target["session"]["server_id"] == controller["server_id"] and target["session"] != controller, target
            run = target["run"]
            assert run and (run.get("retained_outcome") or {}).get("kind") == "completed", target
            return nominal, target["session"], run["id"]
        return None

    try:
        mac = Mac(child.pid, child)
        selection = Selection(mac)
        wait(lambda: enabled("New session"), "native workbench")
        mac.set(mac.app, "AXFrontmost", mac.true)
        runtime_hosts.activate(mac, child)
        runtime_hosts.pair_form(mac, child, credential, relay, name=HOST)
        click("Review pairing")
        wait(lambda: session.focused(mac, "Cancel", "AXButton"), "verified named Pair review")
        click("Confirm pairing")
        wait(lambda: seen(f"{HOST} paired"), "named daemon paired")
        in_sidebar(mac, child, "Sessions")
        choose(mac, child, "Runtime host", HOST)
        click(NAME)
        wait(lambda: seen(NAME) and session.find(mac, "Message", "AXTextArea"), "exact retained controller")
        click("Start")  # The retained fixture creates its controller stopped.
        fill("Message", WARMUP, "AXTextArea")
        wait(lambda: enabled("Send"), "started controller has fully restored its writer")
        click("Send")
        wait(lambda: provider_inputs(daemon, 1)[-1:] == [WARMUP]
             and seen("Borrowed host completed operation 1."), "controller warm-up")
        fill("Message", "/schedules", "AXTextArea")
        wait(lambda: enabled("Run command"), "typed negotiated /schedules command")
        panel_key(mac, session.RETURN)
        wait(lambda: selected(mac, "Schedules") and session.focused(mac, "Schedules", "AXRadioButton"),
             "typed /schedules focuses the exact inspector section")
        click("Close inspector")
        wait(lambda: session.focused(mac, "Message", "AXTextArea")
             and session.field_equals(mac, "Message", "AXTextArea", ""),
             "accepted command consumed and focus restored to the composer")
        fill("Message", DRAFT, "AXTextArea")
        panel_key(mac, KEY_K, KEY_COMMAND)
        wait(lambda: session.focused(mac, LAUNCHER, "AXComboBox"), "native launcher search focused")
        for key in (1, 8, 4, 14, 2, 32, 37, 14, 1):  # schedules
            panel_key(mac, key)
        wait(lambda: session.field_equals(mac, LAUNCHER, "AXComboBox", "schedules"),
             "launcher finds the negotiated Schedules section")
        panel_key(mac, session.RETURN)
        wait(lambda: selected(mac, "Schedules") and session.focused(mac, "Schedules", "AXRadioButton"),
             "launcher opens and focuses the exact Schedules section")
        click("Close inspector")
        wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT),
             "launcher round trip preserved the independent draft")
        assert not provider_inputs(daemon, 2)

        schedules()
        wait(lambda: enabled("Create schedule"), "selected writer and negotiated Schedules controls")
        interval(validate=True)
        verify_sheet_footer("Create schedule")
        capture("interval-form")
        fill(GRACE_FIELD, "60000")
        wait(lambda: session.focused(mac, GRACE_FIELD, "AXTextField"), "grace text field focused")
        panel_key(mac, KEY_ESCAPE)
        wait(lambda: not has_button("Save paused") and session.focused(mac, "Create schedule", "AXButton"),
             "Escape restores focus and leaves the schedule unset")
        assert not facts.snapshot()["commands"]
        interval()
        pointer_press(mac, child, "Cancel")
        wait(lambda: not has_button("Save paused") and session.focused(mac, "Create schedule", "AXButton"),
             "pointer Cancel restores focus and leaves the schedule unset")
        assert not facts.snapshot()["commands"]
        interval()
        pointer_press(mac, child, "Save paused")
        wait(lambda: len(facts.snapshot()["commands"]) == 1 and seen("Disconnected"),
             "committed paused schedule with its transport reply lost")
        if enabled("Close inspector"):
            click("Close inspector")
        wait(lambda: enabled("Reconnect"), "named session can reverify access")
        panel_key(mac, KEY_Q, KEY_COMMAND)
        wait(lambda: session.focused(mac, "Keep OChat open", "AXButton")
             and seen("Quitting discards this app's request record")
             and seen("if the original runtime and approval are available."),
             "Quit protects named original-request custody")
        click("Keep OChat open")
        wait(lambda: not has_button("Keep OChat open") and enabled("Reconnect"),
             "dismissed Quit leaves the exact reconnect available")
        assert not has_button("Check original request") and not provider_inputs(daemon, 2)
        click("Reconnect")
        schedules()
        wait(lambda: enabled("Check original request"), "retained original after reconnect")
        capture("unconfirmed-receipt")
        click("Check original request")
        wait(lambda: enabled("Resume") and seen("Schedule saved paused."), "exact original paused receipt")
        initial, replay = facts.snapshot()["commands"][:2]
        assert initial["receipt"] == replay["receipt"]
        assert initial["params"]["session"] == replay["params"]["session"] == {
            "server_id": server_id, "session_id": (daemon / "schedule-controller-id").read_text(),
        }
        assert initial["params"]["intent"] == replay["params"]["intent"]
        assert initial["params"]["attachment_id"] != replay["params"]["attachment_id"]
        assert initial["params"]["intent"]["action"]["capture"]["schedule"]["rule"]["period_ms"] == interval_ms
        assert not provider_inputs(daemon, 2)

        click("Resume")
        wait(lambda: enabled("Pause") and not enabled("Edit"), "enabled schedule and guarded Edit")
        click("Close inspector")
        advance("advance 2030-01-01T01:00:01Z")
        wait(lambda: provider_inputs(daemon, 2)[-1:] == [ORIGINAL], "exact host message with inspector closed")
        schedules()
        refresh_when(
            lambda: any(attempt["terminal_recorded"]
                        and attempt["target"].get("session") == initial["params"]["session"]
                        for occurrence in observed_history().get("occurrences", [])
                        for attempt in occurrence["attempts"]),
            lambda: schedule_text("Completed") and schedule_button("Occurrence details"),
            "matching host and visible completed existing occurrence")
        click_schedule("Occurrence details")
        click_schedule("View run receipt")
        wait(lambda: bool(facts.snapshot()["runs"]), "exact authorized Run read")
        reveal_schedule(lambda: schedule_text("Admission committed"), "admitted Run receipt in Schedules")
        reveal_schedule(lambda: schedule_text("Terminal result committed"), "terminal Run receipt in Schedules")
        completed = facts.snapshot()["runs"][-1]
        assert completed["run"]["session"] == initial["params"]["session"]
        run_receipts(completed)
        capture("occurrence-receipt")
        advance("advance 2030-01-01T02:10:00Z")
        refresh_when(
            lambda: any(item["kind"] == "skipped" and item["reason"] == "expired"
                        for item in observed_history().get("retained_ranges", [])),
            lambda: schedule_text("Grace period expired") and schedule_button("Missed occurrence details"),
            "matching host and visible missed occurrence")
        assert not provider_inputs(daemon, 3)
        click_schedule("Missed occurrence details")
        reveal_schedule(lambda: schedule_text("Definition revision"), "missed range facts disclosed")
        capture("occurrence-missed")
        click_schedule("Pause", direction=1)
        wait(lambda: enabled("Resume") and enabled("Edit"), "explicit Pause")
        if wide:
            with session.retained(mac, mac.wait_find(TITLE, "Message", "AXTextArea")) as composer:
                selection.set(composer, *DRAFT_SELECTION)
            open_find(mac, child)
            fill(FIND, FIND_QUERY)
            expect_background()
            capture("find-before-calendar")
        click_schedule("Edit", direction=1)
        wait(lambda: seen("Edit paused schedule") and seen("The original target details are private."),
             "replacement target must be supplied explicitly")
        assert not session.find(mac, EDITOR, "AXTextArea") and not enabled("Save paused")
        choose_field("Run target", "Fresh run · authored worker")
        fill("Declared worker name", "review_worker")
        choose_field("Mode", "Single turn")
        choose_field("Rule", rule_name)
        if wide:
            for day, checked in (("Monday", True), ("Tuesday", False), ("Wednesday", True),
                                 ("Thursday", False), ("Friday", False), ("Sunday", True)):
                set_day(day, checked)
        else:
            for day, checked in ((1, False), (2, True), (9, True), (31, True)):
                set_day(f"Day {day}", checked)
        assert not seen(DATE_GUIDANCE) and not seen(TIME_GUIDANCE)
        fill("Local time", "25:30")
        wait(lambda: seen(TIME_GUIDANCE) and not enabled("Save paused"),
             "malformed calendar time has inline guidance and cannot be saved")
        assert not seen(DATE_GUIDANCE)
        capture("calendar-invalid")
        fill("Local time", "09:00")
        wait(lambda: not seen(TIME_GUIDANCE) and not enabled("Save paused"),
             "corrected local time clears its guidance before the first date is entered")
        fill("First date", "2030-01-02")
        fill("Time zone", "America/Chicago")
        wait(lambda: enabled("Save paused"), "complete calendar before setting the optional last date")
        picker_day(13, committed=None, apply=True)
        if wide:
            picker_day(9, committed=last_date, apply=False)
        else:
            click("Clear last date")
            wait(lambda: not has_button("Clear last date") and enabled(CHOOSE_LAST_DATE),
                 "the optional last date is cleared")
        choose_field("DST gap", "End of gap")
        choose_field("DST repeat", "Both")
        choose_field("Missed occurrences", "Catch up")
        choose_catch_up()
        if wide:
            fill(GRACE_FIELD, "1.5")
            wait(lambda: seen("Enter grace in milliseconds.") and not enabled("Save paused"),
                 "fractional grace has inline guidance and cannot be saved")
            verify_policy_return_bindings(GRACE_FIELD, "1.5", can_save=False)
            fill(GRACE_FIELD, "9223372036855")
            wait(lambda: seen(POLICY_GUIDANCE) and not enabled("Save paused"), "grace above exact bound")
            fill(GRACE_FIELD, "9223372036854")
            wait(lambda: enabled("Save paused"), "exact maximum grace is eligible")
            fill(GRACE_FIELD, "9223372036853")
            verify_policy_return_bindings(GRACE_FIELD, "9223372036853", can_save=True)
        fill(GRACE_FIELD, grace)
        verify_policy_return_bindings(GRACE_FIELD, grace, can_save=True)
        wait(lambda: enabled("Save paused") and not seen(POLICY_GUIDANCE), "complete authored calendar replacement")
        verify_sheet_footer("Edit paused schedule")
        capture("calendar-form")
        previous_commands = len(facts.snapshot()["commands"])
        pointer_press(mac, child, "Save paused")
        wait(lambda: len(facts.snapshot()["commands"]) > previous_commands, "host calendar edit response")
        edit = facts.snapshot()["commands"][-1]
        assert edit["receipt"] and edit["receipt"]["verb"] == "edit", edit["error"]
        wait(lambda: not seen("Edit paused schedule"), "the committed calendar edit closes")
        reveal_schedule(lambda: schedule_text("Fresh run · authored worker"),
                        "the authored target in the saved schedule", direction=1)
        reveal_schedule(lambda: schedule_text("America/Chicago"), "the saved schedule time zone")
        reveal_schedule(lambda: schedule_button("Resume"), "the paused schedule can be resumed")
        replacement = edit["params"]["intent"]["action"]["capture"]
        policy = replacement["policy"]
        assert policy["misfire"] == {"kind": "catch_up", "limit": catch_up} and policy["grace_ms"] == grace
        assert replacement["target"] == {"kind": "authored_child", "name": "review_worker", "mode": "single_turn"}
        schedule = {"session": initial["params"]["session"], "attachment_id": None,
                    "recurrence_id": edit["receipt"]["recurrence_id"]}
        assert edit["params"]["session"] == edit["receipt"]["session"] == schedule["session"]
        assert schedule["recurrence_id"] == initial["receipt"]["recurrence_id"]
        with independent_client(endpoint, token=TOKEN, features=("sessions.recurrences",)) as observe:
            paused = observe(STATUS, schedule)
        assert paused["kind"] == "available", paused
        assert paused["basis"]["session"] == schedule["session"]
        assert paused["basis"]["catalog_revision"] == edit["receipt"]["catalog_revision"]
        entry = paused["value"]["entry"]
        assert entry["controller"] == schedule["session"] and entry["id"] == schedule["recurrence_id"]
        assert entry["control"]["kind"] == "paused" and paused["value"]["alarm_due_at"] is None
        assert all(entry[field] == edit["receipt"][field] for field in ("definition_revision", "control_revision"))
        assert entry["schedule"] == replacement["schedule"] and entry["policy"] == policy
        calendar_rule = entry["schedule"]["rule"]
        assert entry["schedule"]["kind"] == calendar_rule["kind"] == "calendar"
        saved_pattern = calendar_rule["pattern"]
        assert saved_pattern["kind"] == pattern["kind"] and sorted(saved_pattern["days"]) == pattern["days"]
        assert calendar_rule["start_date"] == "2030-01-02" and calendar_rule["end_date"] == last_date
        assert calendar_rule["zone"] == "America/Chicago" and calendar_rule["ofday"] == "09:00:00.000000000"
        assert (calendar_rule["gap"], calendar_rule["repeat"]) == ("at_gap_end", "both")
        write_json(directory / "paused-calendar.json", paused)
        assert not provider_inputs(daemon, 3)
        capture("calendar-paused")
        if wide:
            expect_background()
            identity = (rule_name, "Paused", "Fresh run · authored worker", "America/Chicago")

            def calendar_edit():
                return schedule_row_node(identity, label="Edit")

            def edit_visible():
                with session.retained(mac, calendar_edit()) as edit:
                    return bool(edit)

            reveal_schedule(edit_visible, "Edit in the matched paused calendar", direction=1)
            with session.retained(mac, calendar_edit()) as edit:
                mac.set(edit, "AXFocused", mac.true)
                wait(lambda: session.verify_focus(mac, edit), "initial focus on the exact calendar Edit opener")
                panel_key(mac, SPACE)
                wait(lambda: seen("Edit paused schedule") and enabled(date_trigger(last_date))
                     and session.field_equals(mac, GRACE_FIELD, "AXTextField", grace),
                     "reopened paused edit shows its saved date and grace")
                pointer_press(mac, child, "Cancel")
                wait(lambda: not seen("Edit paused schedule") and session.verify_focus(mac, edit),
                     "pointer Cancel returns accessible focus to the same focused calendar Edit opener")
            draft_selection = expect_background()
            write_json(directory / "calendar-background.json", {
                "findQuery": FIND_QUERY, "matchingMessage": WARMUP, "composerDraft": DRAFT,
                "composerSelection": draft_selection, "restoredFocus": "Edit",
            })
            capture("find-after-calendar")
            click("Close find")
        click_schedule("Resume", direction=1)
        wait(lambda: enabled("Pause"), "calendar schedule explicitly enabled")
        advance("advance 2030-01-02T15:00:01Z")
        wait(lambda: (daemon / "provider-request-3").exists(), "authored child admitted from the calendar")
        provider_request = json.loads((daemon / "provider-request-3").read_text())
        assert any(item.get("role") == "developer"
                   and any(part.get("text") == WORKER_PROMPT for part in item["content"])
                   for item in provider_request), "The third fixture request must carry the authored worker prompt"
        calendar = facts.snapshot()["commands"][-1]["receipt"]

        def child_complete():
            return authored_completion(schedule["session"], schedule["recurrence_id"], calendar["definition_revision"])

        def child_visible():
            occurrence = child_complete()
            return occurrence is not None and occurrence_visible(occurrence[0], occurrence[1]["session_id"])

        refresh_when(child_complete, child_visible,
                     "matching host and visible nominal Chicago time, authored child and completion")
        child_occurrence, target, child_run = child_complete()
        child_id = target["session_id"]
        capture("authored-child")
        click_occurrence(child_occurrence, child_id, "Occurrence details")
        click_occurrence(child_occurrence, child_id, "View run receipt")

        def child_run_view():
            return next((view for view in reversed(facts.snapshot()["runs"])
                         if view["run"]["id"] == child_run), None)

        operation = authored_operation(wait(child_run_view, "the selected child Run receipt"), target, child_run)
        for field in (child_run, "Terminal result committed"):
            reveal_schedule(lambda: occurrence_visible(child_occurrence, child_id, field), field)
        capture("authored-child-receipt")

        with independent_client(endpoint, token=TOKEN, features=("inference.observations.v1",)) as observe:
            next_inference_read = 0.0

            def completed_inference():
                nonlocal next_inference_read
                if monotonic() < next_inference_read:
                    return None
                next_inference_read = monotonic() + 0.25
                return authored_inference(observe("session.inference_observations", {
                    "session_id": child_id, "limit": 8, "include_configuration": False, "include_diagnostics": False,
                }), operation)

            inference = wait(completed_inference, "the owned scheduled operation's successful child inference")
            snapshot = observe("session.get", {
                "session_id": child_id,
                "history": {"position": "tail", "tail_count": 8, "limit": 8, "effective": False},
            })
        assert snapshot["session"]["id"] == child_id and not snapshot.get("failure"), snapshot["session"]
        replies = [entry["id"] for entry in snapshot["canonical_history"]["entries"]
                   if assistant_reply(entry)]
        assistant_message, = replies
        write_json(directory / "authored-child-settlement.json", {
            "nominal": child_occurrence, "attempt": 0, "target": target, "run": operation, "inference": inference,
            "fixtureInput": WORKER_PROMPT, "assistantMessage": assistant_message, "fixtureReply": WORKER_REPLY,
        })
        click("Close inspector")
        wait(lambda: session.field_equals(mac, "Message", "AXTextArea", DRAFT), "unchanged independent draft")
        click("Session inspector")
        press_tab(mac, "Details")
        wait(lambda: selected(mac, "Details"), "current controller Details")
        click("Stop session")
        wait(lambda: session.focused(mac, "Cancel", "AXButton"), "safe Stop review")
        click("Confirm stop")
        wait(lambda: enabled("Start stopped session"), "graceful Stop of the exact controller")
        schedules()
        stopped_control = {"kind": "paused", "reason": "controller_stop"}

        def stopped_history():
            return observed_history().get("entry", {}).get("control") == stopped_control

        refresh_when(stopped_history, lambda: schedule_text("The controller is stopped."),
                     "matching host and visible automatic pause reason after controller Stop", direction=1)
        assert not has_button("Pause")
        capture("controller-stopped-reason")
        reveal_schedule(lambda: schedule_text("Paused", contains=False),
                        "visible paused definition after controller Stop", direction=1)
        history = facts.snapshot()["observations"][HISTORY]["value"]
        assert any((attempt["target"].get("run") or {}).get("id") == completed["run"]["id"]
                   for occurrence in history["occurrences"] for attempt in occurrence["attempts"])
        assert child_complete() == (child_occurrence, target, child_run)
        capture("controller-stopped")
        # Cross real later slots of the rule that was saved in this window.
        advance(f"advance {stopped_due}")
        controller = schedule["session"]
        with independent_client(endpoint, token=TOKEN, features=("sessions.recurrences",)) as observe:
            stopped = observe("session.recurrence.status", schedule)["value"]
        assert stopped["entry"]["control"] == stopped_control and stopped["alarm_due_at"] is None
        assert not provider_inputs(daemon, 4)
        in_sidebar(mac, child, "Sessions")
        choose(mac, child, "Runtime host", HOST)
        click(f"Manage {NAME}")
        reveal_control(mac, child, "Delete…")
        pointer_press(mac, child, "Delete…")
        wait(lambda: seen("Delete session?") and session.focused(mac, "Cancel", "AXButton"),
             "safe exact controller Delete review")
        pointer_press(mac, child, "Delete session")
        wait(lambda: bool(facts.snapshot()["removals"]) and seen("Delete session?") and seen(DELETE_CONFLICT),
             "host's live-delegation refusal stays visible in the controller Delete review")
        removal, = facts.snapshot()["removals"]
        assert removal["receipt"] is None and removal["error"]["code"] == "conflict", removal
        assert removal["error"]["message"] == DELETE_CONFLICT and not removal["error"]["retryable"], removal
        assert removal["params"]["policy"] == "remove"
        assert removal["params"]["confirmation"] == controller["session_id"]
        capture("controller-delete-refused")
        advance(f"advance {later_due}")
        with independent_client(endpoint, token=TOKEN, features=("sessions.recurrences",)) as observe:
            preserved = observe(STATUS, schedule)
        assert preserved["kind"] == "available" and preserved["basis"]["session"] == controller, preserved
        assert preserved["basis"]["availability"] == "stopped", preserved
        assert preserved["value"]["entry"]["control"] == stopped_control and preserved["value"]["alarm_due_at"] is None
        write_json(directory / "controller-delete-refused.json", {
            "controller": controller, "dueCrossed": later_due, "error": removal["error"], "status": preserved,
        })

        proof = facts.snapshot()
        receipts = [item["receipt"] for item in proof["commands"] if item["receipt"]]
        assert [item["verb"] for item in receipts] == ["create", "create", "enable", "pause", "edit", "enable"]
        assert len({item["recurrence_id"] for item in receipts}) == 1
        assert proof["disconnectedSubscriptions"] == 1
        assert len(list(daemon.glob("provider-request-*"))) == 3
    except Exception:
        if child.poll() is None and mac is not None:
            with suppress(Exception):
                mac.dump(TITLE)
            with suppress(Exception):
                capture("failed-drive")
        raise
    finally:
        session.stop_owned(child)
        write_json(directory / "schedule-wire.json", facts.snapshot())

    return {"requestedContentSize": list(size), "windowDimensions": dimensions,
            "originalReceiptReconciled": True, "deterministicHostClock": True,
            "authoritativeRunReceipt": True, "existingAndCapturedChild": True,
            "authoredChildOperationSettled": True,
            "missedOccurrence": True, "composerDraftPreserved": True,
            "typedCommandAndLauncher": True, "namedQuitReceiptCustody": True,
            "inlineIntervalAndCalendarValidation": True, "ownedSchedulesScrolling": True,
            "visibleSheetFooterAndPointerSave": True, "exactNumericPolicyDrafts": True,
            "calendarPattern": pattern, "lastDate": last_date, "catchUpLimit": catch_up, "graceMs": grace,
            "findAndComposerSelectionPreserved": wide,
            "stoppedControllerPaused": True, "controllerDeleteRefusedWithLiveDelegation": True}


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
    sizes = [tuple(map(int, raw.split("x"))) for raw in (args.size or ["1280x800", "390x760"])]
    fixture = args.runtime_fixture.resolve(strict=True)
    cases = []
    for size in sizes:
        name = f"{size[0]}x{size[1]}"
        daemon = output / f"daemon-{name}"
        facts = ScheduleFacts()
        with runtime_hosts.daemon(fixture, daemon, mode="--serve-schedules") as (endpoint, server_id, advance):
            with fault_link(endpoint, faults=facts, disconnect_subscription=facts.sever) as (relay, _):
                cases.append(drive(binary, output / name, size, sandbox, relay, endpoint, daemon,
                                   server_id, advance, facts))
    write_json(output / "session-schedules.json", {"outcome": "pass", "revision": manifest["revision"],
                                                  "artifactSha256": manifest["artifactSha256"], "cases": cases})


if __name__ == "__main__":
    main()
