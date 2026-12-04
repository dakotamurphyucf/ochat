"""Lose one real Send reply on loopback and optionally mask receipt reads."""

from contextlib import contextmanager, suppress
from http.client import HTTPConnection, IncompleteRead
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import socket
from threading import Lock, Thread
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
