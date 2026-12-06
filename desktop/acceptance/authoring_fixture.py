"""Package inputs and host observations for the installed authoring journey."""

from base64 import b64decode, b64encode
from dataclasses import dataclass
from hashlib import sha256
import json
from pathlib import Path
import sys
from threading import Lock

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from qualification import (
    AUTHORING_WORKFLOW, BRIDGE, FIXTURE_CLI, PINS, SESSION_FIXTURE, digest, source_identity,
    verified_fixture, verified_sdk,
)
from smoke import wait
import studio_publication as publication
from send_receipt_relay import ReceiptFaults, SEND, RECEIPT

HOST = "Authoring build host"
NAME = "Review the authoring fixture"
PRINCIPAL = "pri_named_fixture"
CONTEXT_OPEN = "authoring.context.open"
HOST_READ = "authoring.host.read"
SOURCE_READ = "authoring.source.read"
SCRIPT_ANALYSIS = "authoring.analysis"
QUERY = "authoring.query"
TRACE_PAGE = "developer.trace.page"
TESTING_SUBMIT = "developer.submit"
TESTING_OBSERVE = "developer.observe"
EXTERNAL_SCRIPT = "external-authoring.chatml"
SCRIPT_ENVIRONMENTS = {"embedded": "embedded-review", "external": "external-review"}
TASK_RECEIPTS = ("developer.repl.task.submit", "developer.repl.task.await_terminal")


@dataclass(frozen=True)
class Candidate:
    package: Path
    prefix: Path
    cli: Path
    runtime: Path
    revision: str
    archive_sha256: str
    cli_sha256: str
    runtime_sha256: str
    sdk_sha256: str
    bridge_sha256: str

    @classmethod
    def read(cls, package, prefix, cli, runtime):
        package = package.resolve(strict=True)
        prefix = prefix.resolve(strict=True)
        receipt = json.loads((package / "package.json").read_text())
        revision = receipt["revision"]
        if receipt.get("sourceClean") is not True or source_identity() != (revision, True):
            raise ValueError("Authoring qualification requires the exact clean package source")
        archive = package / "OChat.app.zip"
        if not archive.is_file() or archive.is_symlink():
            raise ValueError("Authoring qualification requires the sealed app archive")
        archive_sha = digest(archive)
        if archive_sha != receipt["artifactSha256"]:
            raise ValueError("Authoring archive digest differs from its package receipt")
        exact_cli = verified_fixture(package, receipt, "fixtureCli", FIXTURE_CLI)
        exact_runtime = verified_fixture(package, receipt, "sessionFixture", SESSION_FIXTURE)
        inputs = ((cli, exact_cli), (runtime, exact_runtime))
        if any(path.is_symlink() or path.resolve(strict=True) != exact for path, exact in inputs):
            raise ValueError("Authoring must use the exact packaged fixture paths")
        bridge = digest(prefix / BRIDGE)
        sdk = verified_sdk(prefix, bridge)
        if (sdk is None or receipt.get("sdkSha256") != sdk
                or receipt.get("bridgeSha256") != bridge
                or receipt.get("gpuio") != PINS["gpuio"]["commit"]):
            raise ValueError("Authoring qualification requires the matching staged GPUIO SDK")
        return cls(package, prefix, exact_cli, exact_runtime, revision, archive_sha,
                   receipt["fixtureCli"]["sha256"], receipt["sessionFixture"]["sha256"],
                   sdk, bridge)

    def recheck(self):
        if Candidate.read(self.package, self.prefix, self.cli, self.runtime) != self:
            raise ValueError("Authoring package, fixtures, source, or SDK changed during the run")

    def receipt_identity(self):
        return {"revision": self.revision, "artifactSha256": self.archive_sha256,
                "fixtureCliSha256": self.cli_sha256,
                "runtimeFixtureSha256": self.runtime_sha256,
                "sdkSha256": self.sdk_sha256, "bridgeSha256": self.bridge_sha256,
                "workflow": AUTHORING_WORKFLOW}


@dataclass(frozen=True)
class SessionPin:
    """Exact identity from the host's ordinary session receipt."""

    session: str
    principal: str
    revision: str

    @classmethod
    def of_summary(cls, summary):
        fields = tuple(summary.get(key) for key in ("id", "creator", "prompt_revision"))
        if not all(isinstance(value, str) and value for value in fields):
            raise ValueError("Host session lacks an exact session, principal or pinned revision")
        return cls(*fields)


class SessionPins:
    """Track only the authoring session, without logging history or credentials."""

    def __init__(self, display_name):
        self._display_name = display_name
        self._created = None
        self._readbacks = []
        self._lock = Lock()

    def response(self, request, encoded):
        method = request.get("method")
        if method not in ("session.create", "session.get"):
            return encoded
        response = json.loads(encoded)
        result = response.get("result")
        if not isinstance(result, dict) or not isinstance(result.get("session"), dict):
            return encoded
        summary = result["session"]
        if summary.get("spec", {}).get("display_name") != self._display_name:
            return encoded
        pin = SessionPin.of_summary(summary)
        with self._lock:
            if method == "session.create":
                if self._created is not None:
                    raise ValueError("The authoring journey created a second named session")
                self._created = pin
            elif self._created is not None:
                if request.get("params", {}).get("session_id") != self._created.session:
                    raise ValueError("Authoring readback selected another session")
                self._readbacks.append(pin)
        return encoded

    def initial(self):
        with self._lock:
            if self._created is None:
                raise ValueError("The host has no observed authoring session creation")
            return self._created

    def unchanged_after(self, previous):
        with self._lock:
            readbacks = self._readbacks[previous:]
            if not readbacks or self._created is None:
                raise ValueError("No fresh host session readback followed the authoring step")
            if any(pin != self._created for pin in readbacks):
                raise ValueError("Authoring changed the session, principal, or pinned revision")
            return self._created

    def checkpoint(self):
        with self._lock:
            return len(self._readbacks)


def manifest_members(rows):
    by_source = {}
    for row in rows:
        source = row["id"]
        identity = (source["namespace_base64"], source["member"])
        if identity in by_source:
            raise ValueError(f"The authoring fixture manifest has a duplicate source: {identity}")
        by_source[identity] = row
    return [by_source[identity] for identity in sorted(by_source)]


def saved_manifest_members(copy, saved_disk_members):
    """Bind the four actual saved disk files to package-relative Source IDs."""
    project = copy / publication.PROJECT
    root = json.loads(project.read_bytes())
    dependency = root["dependencies"]["dep"]
    assert dependency == {
        "source": {"kind": "local", "path": "packages/utility"},
        "project": "utility.project.json",
    }
    dependency_dir = Path("packages/utility")
    utility_project = dependency["project"]
    utility = json.loads((copy / dependency_dir / utility_project).read_bytes())
    packages = (
        (Path("."), root, (publication.PROJECT, publication.ROOT)),
        (dependency_dir, utility, (utility_project, str(Path(publication.UTILITY).relative_to(dependency_dir)))),
    )
    rows = []
    consumed = set()
    for directory, declaration, relative_paths in packages:
        namespace = b64encode(declaration["namespace"].encode("utf-8")).decode("ascii")
        for relative_path in relative_paths:
            disk_path = str(directory / relative_path)
            body = (copy / disk_path).read_bytes()
            member_digest = sha256(body).hexdigest()
            assert member_digest == saved_disk_members[disk_path]
            consumed.add(disk_path)
            rows.append({"id": {"namespace_base64": namespace, "member": relative_path},
                         "digest": member_digest, "byte_length": len(body)})
    assert consumed == set(saved_disk_members)
    return manifest_members(rows)


def capture_digest(capture):
    return sha256(json.dumps(capture, sort_keys=True, separators=(",", ":")).encode()).hexdigest()


class AuthoringWire:
    """Record only bounded identities from the fixture's actual authenticated responses."""

    def __init__(self, *, lose_begin, lose_send=False):
        self.pins = SessionPins(NAME)
        self._lost_method = publication.BEGIN if lose_begin else publication.COMMIT
        self.publication = publication.PublicationFault(self._lost_method)
        self.send_fault = ReceiptFaults(obscured_receipt_statuses=()) if lose_send else None
        self._lock = Lock()
        self._reports = []

    def response(self, request, encoded):
        self.pins.response(request, encoded)
        method = request.get("method", "")
        if self.send_fault is not None and method in (SEND, RECEIPT):
            return self.send_fault.response(request, encoded)
        params = request.get("params", {})
        bundle_methods = (publication.BEGIN, publication.READ_BEGIN, publication.CHUNK,
                          publication.COMMIT, publication.STATUS)
        observed = (*bundle_methods, CONTEXT_OPEN, HOST_READ, SOURCE_READ, SCRIPT_ANALYSIS,
                    QUERY, TRACE_PAGE, TESTING_SUBMIT, TESTING_OBSERVE, *TASK_RECEIPTS)
        if method in observed:
            reply = json.loads(encoded)
            result = reply.get("result") or {}
            if method in bundle_methods:
                report = {"upload": result.get("upload_id"),
                          "requestedUpload": params.get("upload_id"),
                          "owner": result.get("owner"),
                          "key": params.get("idempotency_key"),
                          "acknowledgedKey": result.get("idempotency_key"),
                          "error": (reply.get("error") or {}).get("code")}
                if method in (publication.BEGIN, publication.READ_BEGIN):
                    report["requestDigest"] = capture_digest(params)
                    report["parent"] = params.get("parent_context")
                    report["members"] = manifest_members(params["manifest"]["members"])
                    if result:
                        assert result.get("parent_context") == report["parent"]
                        report["manifest"] = result["manifest_fingerprint"]
                if method == publication.STATUS and result:
                    report["published"] = result["state"].get("receipt")
                elif method == publication.COMMIT and result:
                    report["published"] = result["outcome"].get("receipt")
            elif method == CONTEXT_OPEN and result:
                origin = result["origin"]
                if origin["kind"] == "host_document":
                    assert (params["kind"], params["root"], params["member"]) == (
                        "host_document", origin["root"], origin["source"]["id"]["member"])
                expected = {"context_id": result["id"], "host": result["host"],
                            "generation": result["generation"],
                            "basis_fingerprint": result["basis_fingerprint"]}
                report = {"context": result["id"], "expected": expected, "origin": origin,
                          "host": result["host"],
                          "environment": (result["basis"].get("selection") or {}).get("environment")}
            elif method in (HOST_READ, SOURCE_READ) and result:
                source = result["source"]
                body = b64decode(result["contents_base64"], validate=True)
                assert sha256(body).hexdigest() == source["digest"]
                report = {"source": source["id"], "digest": source["digest"], "bytes": len(body)}
                if method == HOST_READ:
                    assert (result["root"], result["member"]) == (params["root"], params["member"])
                    report["member"] = result["member"]
                    report["root"] = result["root"]
                else:
                    assert result["context"] == params["context"]
                    assert source["id"] == params["source_id"]
                    report["context"] = result["context"]
            elif method == SCRIPT_ANALYSIS:
                if params.get("target", {}).get("kind") != "selected_script" or result.get("status") != "complete":
                    return encoded
                capture = result["capture"]
                target = capture["target"]
                assert target["kind"] == "selected_script" and target["script_id"] == params["target"]["script_id"]
                assert capture["context"] == params["context"]
                report = {"script": target["script_id"], "environment": capture["environment"],
                          "fingerprint": capture["input_fingerprint"], "context": capture["context"],
                          "captureSha256": capture_digest(capture),
                          "document": target["document_source"],
                          "documentDigest": target["document_source"]["digest"],
                          "source": target["selected_script_source"]["id"],
                          "sourceDigest": target["selected_script_source"]["digest"]}
            elif method == QUERY:
                kind = params.get("kind", {})
                authored_type = kind.get("kind") == "authored_type_at"
                external_navigation = (kind.get("kind"), kind.get("coordinates")) == (
                    "navigate", "compiled_source")
                if not result or not (authored_type or external_navigation):
                    return encoded
                evidence = params["evidence"]
                if evidence["kind"] != "certified":
                    return encoded
                capture = evidence["capture"]
                if capture["target"]["kind"] != "selected_script":
                    return encoded
                assert result["request"] == params
                payload = result["payload"]
                report = {"script": capture["target"]["script_id"], "environment": capture["environment"],
                          "fingerprint": capture["input_fingerprint"], "context": capture["context"],
                          "document": capture["target"]["document_source"],
                          "offset": params["byte_offset"], "source": params["source"]}
                if authored_type:
                    assert payload["kind"] == "type_at"
                    if payload["result"]["status"] != "selected":
                        return encoded
                    report["display"] = payload["result"]["value"]
                    report["captureSha256"] = capture_digest(capture)
                else:
                    navigation = payload["result"]
                    report["purpose"] = kind["purpose"]
                    report["sites"] = navigation["page"]["items"] if navigation["status"] == "available" else []
            elif method in (TESTING_SUBMIT, TESTING_OBSERVE):
                command = result if method == TESTING_SUBMIT else result.get("view")
                if not command:
                    return encoded
                owner = command["owner"]
                lookup = {"run_id": owner["run_id"], "key": command["key"]}
                assert all(params[field] == value for field, value in lookup.items())
                report = {"command": command["command_id"], "lookup": lookup, "owner": owner,
                          "kind": command["kind"], "submission": command["request_fingerprint"],
                          "capture": command["capture_fingerprint"]}
                if method == TESTING_SUBMIT:
                    assert params["kind"] == command["kind"]
                    report["route"] = params["route"]
                    report["target"] = (params["target"], params["entrypoint"])
                    report["input"] = capture_digest({"input": params["input"],
                                                      "fixtures": params.get("fixtures")})
                phase = command["phase"]
                if phase["state"] == "terminal":
                    receipt = phase["receipt"]
                    assert receipt["kind"] == command["kind"]
                    report["state"] = receipt["state"]
                    report["outcome"] = (receipt.get("outcome") or {}).get("kind")
                    if command["kind"] == "fixture_run" and report["outcome"] == "succeeded":
                        report["value"] = capture_digest(receipt["outcome"]["value"])
                        report["graph"] = receipt["graph_fingerprint"]
            elif method in TASK_RECEIPTS and result:
                report = {"command": result["command_id"], "key": result["key"],
                          "run": result["owner"]["run_id"],
                          "submission": result["request_fingerprint"]}
            elif method == TRACE_PAGE and result.get("kind") == "retained":
                page = result["page"]
                if page["locator"] != params.get("locator"):
                    raise RuntimeError("The host trace changed the selected locator")
                report = {"locator": page["locator"], "header": page["header"],
                          "state": page["state"], "lastSequence": page["last_sequence"],
                          "sites": [{**row["site"], "sequence": row["sequence"]}
                                    for row in page["events"] if "site" in row]}
            else:
                return encoded
            with self._lock:
                self._reports.append((method, report))
            if method == publication.BEGIN and report["error"] == "permission_denied":
                return encoded
        return self.publication.response(request, encoded)

    def mark(self):
        with self._lock:
            return len(self._reports)

    def reports(self, method, *, after=0):
        with self._lock:
            return [report for observed, report in self._reports[after:] if observed == method]

    def checkpoints(self):
        with self._lock:
            rows = [{"method": method, **report} for method, report in self._reports]
        if self.send_fault is not None:
            rows.extend({"method": SEND, **row} for row in self.send_fault.sends())
            rows.extend({"method": RECEIPT, **row} for row in self.send_fault.receipts())
        return rows

    def rejected_upload(self):
        denied, = self.reports(publication.BEGIN)
        assert denied["error"] == "permission_denied" and denied["upload"] is None, denied
        assert not self.reports(publication.CHUNK) and not self.reports(publication.COMMIT)
        return denied

    def original_lookup(self, original, *, after):
        readback, = self.reports(publication.READ_BEGIN, after=after)
        assert readback["error"] == "invalid_request" and not readback["upload"]
        assert all(readback[field] == original[field]
                   for field in ("key", "requestDigest", "parent", "members"))
        return readback

    def verified_publication(self, *, server, members, denied=None):
        active, = [row for row in self.reports(publication.BEGIN) if row["upload"]]
        commit, = self.reports(publication.COMMIT)
        owner = {"host": server, "principal": PRINCIPAL}
        lost_begin = self._lost_method == publication.BEGIN
        assert active["owner"] == owner and active["members"] == members
        assert active["manifest"] and active["key"] == active["acknowledgedKey"]
        assert commit["owner"] == owner and commit["acknowledgedKey"] == commit["key"]
        assert active["key"] and commit["key"] and active["key"] != commit["key"]
        assert active["upload"] == commit["requestedUpload"] == commit["upload"]
        chunks = self.reports(publication.CHUNK)
        assert chunks and all(row["owner"] == owner and not row["error"]
                              and row["requestedUpload"] == row["upload"] == active["upload"]
                              for row in chunks)
        read_begins = self.reports(publication.READ_BEGIN)
        denied_reads = []
        if lost_begin:
            first, second = self.reports(publication.BEGIN)
            assert first == denied and second == active
            assert denied["parent"] and denied["key"] != active["key"] and not active["parent"]
            assert denied["members"] == members
            denied_reads = [row for row in read_begins if row["key"] == denied["key"]]
            # Explicit Check, confirmation-time revalidation and retained read-only Check.
            assert len(denied_reads) == 3
            assert all(row["error"] == "invalid_request" and row["upload"] is None
                       and row["requestDigest"] == denied["requestDigest"] for row in denied_reads)
            readback, = [row for row in read_begins if row["key"] != denied["key"]]
            assert readback["owner"] == owner and readback["error"] is None
            assert all(readback[field] == active[field] for field in (
                "key", "acknowledgedKey", "requestDigest", "upload", "manifest", "members"))
        else:
            assert denied is None and len(self.reports(publication.BEGIN)) == 1 and not read_begins
        statuses = self.reports(publication.STATUS)
        assert statuses and all(
            row["requestedUpload"] == row["upload"] == active["upload"] and row["owner"] == owner
            for row in statuses)
        receipts = [row["published"] for row in statuses if row["published"]]
        assert lost_begin or receipts, "The original Commit did not settle through Status"
        if commit["published"]:
            receipts.append(commit["published"])
        assert receipts and all(row == receipts[0] for row in receipts)
        receipt = receipts[0]
        assert (receipt["owner"], receipt["upload_id"], receipt["manifest_fingerprint"]) == (
            owner, active["upload"], active["manifest"]
        )
        bundle = receipt["bundle_id"]
        assert any(row["origin"] == {"kind": "uploaded_project", "bundle": bundle}
                   and row["host"] == server for row in self.reports(CONTEXT_OPEN))
        dropped, = [row for row in self.publication.events if row["lostReply"]]
        expected_lost_key = active["key"] if lost_begin else commit["key"]
        assert (dropped["method"], dropped["key"]) == (self._lost_method, expected_lost_key)
        return {"bundle": bundle, "upload": active["upload"], "manifest": active["manifest"],
                "lostMethod": self._lost_method, "originalKey": expected_lost_key,
                "originalUpload": active["upload"], "statusReads": len(statuses), "owner": owner,
                "retainedOriginal": {"key": denied["key"], "checks": len(denied_reads)} if denied else None}

    def host_read(self, *, member, digest, byte_count, after, root=None):
        reads = [report for report in self.reports(HOST_READ, after=after) if report["member"] == member]
        assert reads and all(row["digest"] == digest and row["bytes"] == byte_count for row in reads)
        observed_root = root if root is not None else reads[0]["root"]
        assert observed_root and all(row["root"] == observed_root for row in reads)
        return reads[-1]

    def named_source(self, *, server, document, after):
        contexts = [report for report in self.reports(CONTEXT_OPEN, after=after)
                    if report["origin"]["kind"] == "host_project"
                    and report["origin"]["project_member"] == publication.PROJECT]
        assert contexts and all(report["host"] == server and report["environment"] == "default"
                                and report["origin"]["root"] == document["root"]
                                and report["origin"]["selection"]["entry"] == "main"
                                for report in contexts)
        return {"document": document, "project": contexts[-1]}

    def selected_script(self, script, *, server, document, after, context=None):
        matches = [row for row in self.reports(SCRIPT_ANALYSIS, after=after)
                   if row["script"] == script and row["documentDigest"] == document["digest"]
                   and (context is None or row["context"] == context)]
        assert matches, (script, "no checked analysis during the action")
        contexts = {row["context"]: row for row in self.reports(CONTEXT_OPEN, after=after)}
        for row in matches:
            checked = row["context"]
            admitted = contexts.get(checked["context_id"])
            assert admitted and admitted["expected"] == checked and admitted["host"] == server
            origin = admitted["origin"]
            assert origin["kind"] == "host_document" and origin["root"] == document["root"]
            assert origin["source"] == row["document"]
            assert (origin["source"]["id"]["member"], origin["source"]["byte_length"]) == (
                document["member"], document["bytes"])
            assert row["environment"] == SCRIPT_ENVIRONMENTS[script]
        selected = matches[-1]
        assert all((row["source"], row["sourceDigest"], row["fingerprint"]) == (
            selected["source"], selected["sourceDigest"], selected["fingerprint"]) for row in matches)
        return {**selected, "root": document["root"]}

    def embedded_type(self, *, server, document, after, call):
        queries = [row for row in self.reports(QUERY, after=after)
                   if "display" in row and row["script"] == "embedded" and row["offset"] == call
                   and row["document"]["digest"] == document["digest"]]
        assert queries, "no checked type query for the admitted embedded point"
        matched = []
        for query in queries:
            checked = self.selected_script("embedded", server=server, document=document,
                                           after=after, context=query["context"])
            assert query["captureSha256"] == checked["captureSha256"]
            assert query["source"] == query["document"] == checked["document"]
            assert (query["environment"], query["fingerprint"]) == (
                checked["environment"], checked["fingerprint"])
            assert query["display"]["kind"] == "type" and query["display"]["text"]
            matched.append((checked, query))

        checked, query = matched[-1]
        stable = ("source", "sourceDigest", "document", "environment", "fingerprint")
        assert all(all(other[key] == checked[key] for key in stable)
                   and observation["display"] == query["display"]
                   for other, observation in matched)
        return checked, query

    def external_definition(self, script, *, server, document, opened_after, after, call, start, end):
        assert script["script"] == "external" and script["source"]["member"] == EXTERNAL_SCRIPT
        query, = [row for row in self.reports(QUERY, after=after)
                  if (row["script"], row["environment"], row["fingerprint"], row["offset"],
                      row.get("purpose")) == ("external", script["environment"], script["fingerprint"],
                                          call, "declaration")]
        # F12 can reuse the selected-script context admitted when its read-only tab opened.
        checked = self.selected_script("external", server=server, document=document,
                                       after=opened_after, context=query["context"])
        assert (checked["document"], checked["fingerprint"]) == (query["document"], query["fingerprint"])
        assert checked["source"] == query["source"]["id"] == script["source"]
        assert checked["sourceDigest"] == query["source"]["digest"] == script["sourceDigest"]
        site, = query["sites"]
        assert site["native"] == {"source": query["source"], "start_byte": start, "end_byte": end}, site
        assert site["projection"] == {"kind": "external_origin", "member": EXTERNAL_SCRIPT,
                                       "body_digest": script["sourceDigest"],
                                       "start_byte": start, "end_byte": end}, site
        return {**query, "root": checked["root"]}

    def testing_receipt(self, kind, basis, *, after, fixture_input=None):
        submits = self.reports(TESTING_SUBMIT, after=after)
        if not submits:
            return None
        submit, = submits
        assert submit["kind"] == kind and submit["target"] == ("one_off_v1", "main")
        route = submit["route"]
        assert route["kind"] == "authoring_project"
        expected = route["expected"]
        assert expected["basis_fingerprint"] == basis and expected["generation"] == 0
        host = expected["host"]
        assert (submit["owner"]["host_id"], submit["owner"]["principal_id"]) == (host, PRINCIPAL)
        published = [row["published"] for method in (publication.COMMIT, publication.STATUS)
                     for row in self.reports(method) if row["published"]]
        assert published and all(row == published[0] for row in published)
        origin = {"kind": "uploaded_project", "bundle": published[0]["bundle_id"]}
        assert published[0]["owner"] == {"host": host, "principal": PRINCIPAL}
        assert any(row["expected"] == expected and row["origin"] == origin and row["environment"] == "default"
                   for row in self.reports(CONTEXT_OPEN))
        assert submit["input"] == capture_digest(fixture_input or {"input": None, "fixtures": None})
        for row in [submit, *self.reports(TESTING_OBSERVE, after=after)]:
            if row["lookup"] != submit["lookup"] or "state" not in row:
                continue
            assert all(row[field] == submit[field] for field in ("command", "owner", "kind", "submission", "capture"))
            if kind == "check":
                assert row["state"] == "ready", row
            else:
                assert (row["state"], row["outcome"], row.get("value")) == (
                    "completed", "succeeded", capture_digest("Saved dependency π")), row
            return {**submit, **row}
        return None

    def trace(self, kind, label, *, fixture=None):
        locator_kind = {"Fixture": "command", "Statement": "repl_statement", "Task": "repl_task"}[kind]
        traces = [row for row in self.reports(TRACE_PAGE)
                  if row["locator"]["kind"] == locator_kind]
        assert traces and all(row["locator"] == traces[0]["locator"] for row in traces)
        row = traces[-1]
        assert row["state"]["kind"] == "complete", row["state"]
        assert row["state"]["terminal"]["disposition"]["kind"] == "succeeded"
        if kind == "Fixture":
            assert row["locator"]["lookup"] == fixture["lookup"]
            assert row["header"]["submission_fingerprint"] == fixture["submission"]
            assert row["header"]["graph_fingerprint"] == fixture["graph"]
            assert label.startswith(sha256(fixture["command"].encode()).hexdigest()[:8] + " · Fixture · ")
        if kind == "Statement":
            key = row["locator"]["key"].encode("utf-8")
            assert label.startswith(sha256(key).hexdigest()[:8] + " · Statement · ")
        if kind == "Task":
            submitted, = self.reports(TASK_RECEIPTS[0])
            lookup = row["locator"]["lookup"]
            assert (lookup["run_id"], lookup["key"]) == (submitted["run"], submitted["key"])
            assert row["header"]["submission_fingerprint"] == submitted["submission"]
            assert all(receipt == submitted for receipt in self.reports(TASK_RECEIPTS[1]))
            assert label.startswith(sha256(submitted["command"].encode()).hexdigest()[:8] + " · Task · ")
        return row


def profile_identity(home, server, endpoint):
    path = home / ".ochat/desktop/runtime-hosts.json"
    if not path.is_file():
        return None
    profile, = json.loads(path.read_text())["payload"]["profiles"]
    assert (profile["server"], profile["principal"], profile["authentication_kind"]) == (
        server, PRINCIPAL, "synthetic.bearer"
    )
    descriptor = profile["descriptor"]["payload"]
    assert (descriptor["name"], descriptor["endpoint"]) == (HOST, endpoint)
    assert profile["approval"]
    return profile["approval"]


def read_session_state(path, pin, control, child, *, name):
    report = path / "authoring-terminal.json"
    saved = path / name
    assert not report.exists() and not saved.exists()
    control("read-terminal")
    wait(report.is_file, "the host's independent authoring session and journal record", child)
    data = json.loads(report.read_text())
    report.rename(saved)
    summary = data["session"]
    assert SessionPin.of_summary(summary) == pin
    events = data["events"]
    assert all(event["session_id"] == pin.session for event in events)
    assert all(int(a["sequence"]) < int(b["sequence"]) for a, b in zip(events, events[1:]))
    assert int(events[-1]["sequence"]) <= int(summary["latest_event_sequence"])
    return data


def terminal(path, pin, control, child, *, name="authoring-terminal.json"):
    data = read_session_state(path, pin, control, child, name=name)
    summary = data["session"]
    assert summary["observed_state"]["type"] == "idle" and "active_operation" not in summary
    return data


def main():
    """Check pinned packaged inputs without extracting or launching the app."""
    import argparse

    parser = argparse.ArgumentParser(description=main.__doc__)
    parser.add_argument("--package", type=Path, required=True)
    parser.add_argument("--gpuio-prefix", type=Path, required=True)
    parser.add_argument("--embedded-cli", type=Path, required=True)
    parser.add_argument("--runtime-fixture", type=Path, required=True)
    args = parser.parse_args()
    candidate = Candidate.read(args.package, args.gpuio_prefix,
                               args.embedded_cli, args.runtime_fixture)
    print(json.dumps(candidate.receipt_identity(), sort_keys=True))


if __name__ == "__main__":
    main()
