"""Exercise receipt recovery by withholding selected real loopback replies."""

from contextlib import contextmanager, suppress
from http.client import HTTPConnection, IncompleteRead
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import socket
from threading import Condition, Lock, Thread
from time import sleep
from urllib.parse import urlsplit


SEND = "session.send_message"
RECEIPT = "command.receipt"


class ReceiptFaults:
    def __init__(self, *, obscured_receipt_statuses=("missing", "unavailable")):
        self._lock = Lock()
        self._obscured_receipt_statuses = obscured_receipt_statuses
        self._original_params = None
        self._sends = []
        self._receipts = []
        self._history = []
        self._catalog = []
        self._creations = []

    def sends(self):
        with self._lock:
            return list(self._sends)

    def receipts(self):
        with self._lock:
            return list(self._receipts)

    def history(self):
        with self._lock:
            return list(self._history)

    def catalog(self):
        with self._lock:
            return list(self._catalog)

    def creations(self):
        with self._lock:
            return list(self._creations)

    def response(self, request, encoded):
        method = request.get("method")
        if method not in (SEND, RECEIPT, "session.get", "session.create", "workspace.get", "workspace.list"):
            return encoded
        reply = json.loads(encoded)
        if "result" not in reply:
            return encoded
        params, result = request["params"], reply["result"]
        with self._lock:
            if method == SEND:
                lost = self._original_params is None
                self._sends.append({
                    "key": params["idempotency_key"],
                    "session": params["session_id"],
                    "text": params["content"]["text"],
                    "historyId": result["history_id"],
                    "operationId": result["operation_id"],
                    "replyLost": lost,
                })
                if lost:
                    self._original_params = params
                    return None
            elif method == RECEIPT and params["method"] == SEND:
                original = self._original_params
                if original is None or params["params"] != original:
                    raise AssertionError("Receipt did not use the exact original Send parameters")
                summary = result.get("summary", {})
                expected = ("committed", "sent_message", original["session_id"], self._sends[0]["historyId"])
                observed = (result["status"], summary.get("kind"), summary.get("session_id"),
                            summary.get("history_id"))
                if observed != expected:
                    raise AssertionError("Actual host receipt did not prove the original committed Send")
                previous = len(self._receipts)
                statuses = self._obscured_receipt_statuses
                delivered = statuses[previous] if previous < len(statuses) else "committed"
                self._receipts.append({"key": original["idempotency_key"],
                                       "hostStatus": result["status"], "deliveredStatus": delivered,
                                       "historyId": summary["history_id"]})
                if delivered != "committed":
                    reply["result"] = {"status": delivered}
                    return json.dumps(reply).encode("utf-8")
            elif method == "session.create":
                self._creations.append({
                    "key": params["idempotency_key"],
                    "workspace": params["spec"]["workspace"]["workspace_id"],
                    "session": result["session"]["id"],
                })
            elif method == "workspace.get":
                self._catalog.append({"lookup": params["workspace_id"], "returned": result["id"]})
            elif method == "workspace.list":
                key = "laterPage" if params.get("cursor") else "firstPage"
                self._catalog.append({key: [{"id": row["id"], "name": row["name"]}
                                            for row in result["items"]]})
            elif method == "session.get" and params.get("history"):
                window = result["canonical_history"]
                self._history.append({
                    "session": params["session_id"],
                    "anchor": params["history"].get("anchor"),
                    "requestedHistoryId": params["history"].get("history_id"),
                    "historyIds": [entry["id"] for entry in window["entries"]],
                })
        return encoded


class NamedCreationRecovery:
    """Drop the first committed Create and guarded Attach replies for one named session."""

    CREATE = "session.create"
    ATTACH = "session.attach_observed"
    STEPS = (CREATE, RECEIPT, ATTACH, RECEIPT, ATTACH, SEND)
    CREATE_HOLD_SECONDS = 25

    def __init__(self, *, name, server_id, hold_create=False):
        self._name = name
        self._server_id = server_id
        self._lock = Condition()
        self._create_hold = "armed" if hold_create else None
        self._active = True
        self._in_flight = None
        self._error = None
        self._originals = {}
        self._session_id = None
        self._events = []

    @staticmethod
    def _check(condition, reason):
        if not condition:
            raise ValueError(reason)

    def _verify_request(self, method, params, phase):
        if method != RECEIPT:
            key = params["idempotency_key"]
            self._check(isinstance(key, str) and key, "Missing mutation key")
        if method == self.CREATE:
            self._check(params["spec"]["display_name"] == self._name, "Wrong Create name")
        elif method == self.ATTACH:
            reference = {"server_id": self._server_id, "session_id": self._session_id}
            expected = params["expected"]
            self._check(expected["reference"] == reference, "Attach targeted another host or session")
            generation = expected["generation"]
            self._check(type(generation) is int and generation >= 0, "Invalid Attach generation")
            self._check(params["requested_mode"] == "read_write", "Expected a named writer")
            if phase == 4:
                self._check(generation == self._events[2]["generation"],
                            "Attach targeted another generation")
                self._check(params["idempotency_key"] != self._originals[method]["idempotency_key"],
                            "The old Attach key was replayed")
        elif method == RECEIPT:
            original = self.CREATE if phase == 1 else self.ATTACH
            self._check(params["method"] == original and params["params"] == self._originals[original],
                        "Receipt did not name the exact original request")
        else:
            self._check(params["session_id"] == self._session_id, "Send targeted another session")
            self._check(params["attachment_id"] == self._events[4]["attachment"],
                        "Send did not use the recovered writer")

    def reject(self, request):
        method, params = request["method"], request.get("params")
        if method == RECEIPT:
            if isinstance(params, dict) and params.get("method") not in (self.CREATE, self.ATTACH, "session.attach"):
                return None
        elif method not in (self.CREATE, self.ATTACH, "session.attach", SEND):
            return None
        with self._lock:
            if not self._active:
                return None
            phase = len(self._events)
            if self._error is None:
                try:
                    self._check(self._in_flight is None and phase < len(self.STEPS)
                                and method == self.STEPS[phase], f"Unexpected request {method}")
                    self._verify_request(method, params, phase)
                except (KeyError, TypeError, ValueError) as error:
                    self._error = f"Named recovery step {phase + 1}: {error}"
                    self._lock.notify_all()
                else:
                    self._in_flight = request
                    if method == self.CREATE and self._create_hold == "armed":
                        # Hold before upstream dispatch. The app owns an outstanding
                        # Create but the runtime has not admitted any mutation yet.
                        self._create_hold = "held"
                        if not self._lock.wait_for(lambda: self._create_hold != "held" or self._error,
                                                   timeout=self.CREATE_HOLD_SECONDS):
                            self._create_hold = "expired"
                            self._error = "Create hold expired before dispatch"
                    if self._error is None:
                        return None
                    self._in_flight = None
            return {"code": "invalid_request", "message": self._error, "retryable": False, "data": {}}

    def create_is_held(self):
        with self._lock:
            if self._error:
                raise AssertionError(self._error)
            return self._create_hold == "held"

    def release_create(self):
        with self._lock:
            if self._create_hold != "held" or self._error:
                raise AssertionError("Expected the original Create to be held before dispatch")
            self._create_hold = "released"
            self._lock.notify_all()

    def cancel_create_hold(self):
        with self._lock:
            if self._create_hold in ("armed", "held"):
                self._error = self._error or "Create hold was cancelled before dispatch"
                self._create_hold = "cancelled"
                self._lock.notify_all()

    def response(self, request, encoded):
        with self._lock:
            if request is not self._in_flight:
                return encoded
            self._in_flight = None
            method, params = request["method"], request["params"]
            phase = len(self._events)
            lost = phase in (0, 2)
            observed = {"method": method, "replyLost": lost}
            try:
                reply = json.loads(encoded)
                self._check(reply["id"] == request["id"] and "result" in reply,
                            "Host did not return a successful reply to this request")
                result = reply["result"]
                if method == self.CREATE:
                    self._session_id = result["session"]["id"]
                    self._check(isinstance(self._session_id, str) and self._session_id
                                and result.get("attachment") is None,
                                "Create did not commit an unattached session")
                elif method == self.ATTACH:
                    attachment = result["attachment"]
                    self._check(attachment["mode"] == "read_write"
                                and attachment["session_id"] == self._session_id,
                                "Attach did not admit the exact named writer")
                    attachment_id = attachment["id"]
                    self._check(isinstance(attachment_id, str) and attachment_id,
                                "Host returned no attachment identity")
                    if phase == 4:
                        self._check(attachment_id != self._events[2]["attachment"],
                                    "Host replayed the lost attachment")
                    observed.update({"generation": params["expected"]["generation"],
                                     "attachment": attachment_id})
                elif method == RECEIPT:
                    original = params["method"]
                    kind = "created_session" if phase == 1 else "attached_session"
                    summary = result["summary"]
                    self._check(result["status"] == "committed" and summary["kind"] == kind
                                and summary["session_id"] == self._session_id,
                                "Host receipt did not prove the original committed request")
                    if original == self.ATTACH:
                        self._check(summary["recovery"] == "reattach_required",
                                    "Host receipt did not require reattachment")
                    observed.update({"originalMethod": original, "receipt": kind, "status": "committed"})
                else:
                    self._check(result["history_id"], "Recovered session did not admit the Send")
                    observed["attachment"] = params["attachment_id"]
                if lost:
                    self._originals[method] = params
                key_params = params["params"] if method == RECEIPT else params
                observed.update({"key": key_params["idempotency_key"], "session": self._session_id})
            except (KeyError, TypeError, ValueError) as error:
                self._error = f"Named recovery step {phase + 1}: {error}"
                return encoded
            self._events.append(observed)
            return None if lost else encoded

    def reached(self, steps):
        with self._lock:
            if self._error:
                raise AssertionError(self._error)
            return len(self._events) == steps

    def evidence(self, *, finish=False):
        with self._lock:
            if finish:
                if self._error or len(self._events) != len(self.STEPS) or self._in_flight is not None:
                    raise AssertionError(self._error or "Did not verify every named recovery step")
                self._active = False
            return {"server": self._server_id, "events": list(self._events), "error": self._error,
                    "createHold": self._create_hold}


@contextmanager
def fault_link(endpoint, *, faults=None, disconnect_subscription=None, reject=None):
    def target_port():
        target = urlsplit(endpoint() if callable(endpoint) else endpoint)
        if (target.scheme, target.hostname, target.path) != ("http", "127.0.0.1", ""):
            raise ValueError("The receipt fault requires an isolated loopback daemon")
        return target.port

    target_port()
    if faults is None:
        faults = ReceiptFaults()
    hop_headers = {"connection", "host", "keep-alive", "transfer-encoding", "content-length",
                   "proxy-authenticate", "proxy-authorization", "trailer", "upgrade"}
    upstreams = set()
    events = {}
    lock = Lock()

    class Handler(BaseHTTPRequestHandler):
        protocol_version = "HTTP/1.1"

        def log_message(self, *_):
            pass

        def relay(self):
            self.close_connection = True
            address = urlsplit(self.path)
            if address.scheme or address.netloc or address.path not in (
                    "/v1/rpc", "/v1/events", "/v1/connection"):
                self.send_error(404)
                return
            length = int(self.headers.get("Content-Length", "0"))
            if not 0 <= length <= 1048576 or self.headers.get("Transfer-Encoding"):
                self.send_error(400)
                return
            body = self.rfile.read(length) if length else None
            rpc = self.command == "POST" and address.path == "/v1/rpc"
            request = json.loads(body) if rpc and reject is not None else None
            if request is not None:
                error = reject(request)
                if error is not None:
                    content = json.dumps({
                        "jsonrpc": request["jsonrpc"],
                        "id": request["id"],
                        "error": error,
                    }).encode("utf-8")
                    self.send_response_only(200)
                    self.send_header("Content-Type", "application/json")
                    self.send_header("Connection", "close")
                    self.send_header("Content-Length", str(len(content)))
                    self.end_headers()
                    self.wfile.write(content)
                    return
            headers = {name: value for name, value in self.headers.items()
                       if name.lower() not in hop_headers}
            headers["Connection"] = "close"
            upstream = HTTPConnection("127.0.0.1", target_port(), timeout=60)
            connection = None
            lease_id = self.headers.get("ochat-connection-id")
            try:
                upstream.connect()
                connection = upstream.sock
                with lock:
                    upstreams.add(connection)
                upstream.request(self.command, self.path, body=body, headers=headers)
                with upstream.getresponse() as response:
                    if rpc:
                        if request is None:
                            request = json.loads(body)
                        returned = faults.response(request, response.read())
                        if returned is None:
                            if disconnect_subscription is not None:
                                def disconnect():
                                    with lock:
                                        affected = tuple(events.get(lease_id, ()))
                                    disconnected = 0
                                    for stream in affected:
                                        with suppress(OSError):
                                            stream.shutdown(socket.SHUT_RDWR)
                                            disconnected += 1
                                    if disconnected:
                                        # Let the attachment observe EOF while the RPC is still in flight.
                                        sleep(.2)
                                    return disconnected
                                disconnect_subscription(request, disconnect)
                            self.connection.shutdown(socket.SHUT_RDWR)
                            return
                        self.reply(response, length=len(returned))
                        self.wfile.write(returned)
                    elif (address.path == "/v1/events" and response.status == 200
                          and "text/event-stream" in response.getheader("Content-Type", "")):
                        # Keep exact subscriptions open while the fixture is idle.
                        connection.settimeout(None)
                        with lock:
                            events.setdefault(lease_id, set()).add(self.connection)
                        try:
                            self.reply(response)
                            try:
                                while chunk := response.read1(65536):
                                    self.wfile.write(f"{len(chunk):x}\r\n".encode("ascii") + chunk + b"\r\n")
                            except IncompleteRead:
                                # Abrupt host stream shutdown must also look interrupted to the app.
                                return
                            self.wfile.write(b"0\r\n\r\n")
                        finally:
                            with lock:
                                streams = events[lease_id]
                                streams.discard(self.connection)
                                if not streams:
                                    del events[lease_id]
                    else:
                        content = response.read()
                        self.reply(response, length=len(content))
                        self.wfile.write(content)
            except (BrokenPipeError, ConnectionResetError):
                pass
            finally:
                upstream.close()
                with lock:
                    upstreams.discard(connection)

        def reply(self, response, *, length=None):
            self.send_response_only(response.status, response.reason)
            for name, value in response.getheaders():
                if name.lower() not in hop_headers:
                    self.send_header(name, value)
            self.send_header("Connection", "close")
            if length is None:
                self.send_header("Transfer-Encoding", "chunked")
            elif response.status != 204:
                self.send_header("Content-Length", str(length))
            self.end_headers()

        do_GET = relay
        do_POST = relay
        do_DELETE = relay

    class RelayServer(ThreadingHTTPServer):
        # A Library refresh opens several scoped connections in parallel.
        request_queue_size = 64

    with RelayServer(("127.0.0.1", 0), Handler) as server:
        thread = Thread(target=server.serve_forever, kwargs={"poll_interval": 0.05},
                        name="native-send-receipt-relay")
        thread.start()
        try:
            yield f"http://127.0.0.1:{server.server_port}", faults
        finally:
            server.shutdown()
            with lock:
                for connection in upstreams:
                    try:
                        connection.shutdown(socket.SHUT_RDWR)
                    except OSError:
                        pass
            thread.join(timeout=5)
            if thread.is_alive():
                raise RuntimeError("The owned receipt relay did not stop")
