"""Loopback Responses fixture. Only disposable desktop acceptance uses it."""

from contextlib import contextmanager
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import queue
import threading


FINAL_TEXT = (
    "The **editor fixture** is ready. The file contains the expected `workspace-ok` marker."
    "\n\n```ocaml\nlet fixture_status = \"workspace-ok\"\n```"
)
CANCEL_TEXT = "This turn stays open until cancellation."
LATE_TEXT = "Late response must stay out of the transcript."


def output_text(text):
    return {"type": "output_text", "text": text, "annotations": []}


class Stream:
    def __init__(self, handler, body, number):
        self.handler = handler
        self.body = body
        self.number = number
        self.sequence = 0
        self.items = []
        self.open_message = None
        self.actions = queue.Queue()
        self.finished = threading.Event()
        self.error = None

    def event(self, type_, **fields):
        data = json.dumps({"type": type_, "sequence_number": self.sequence, **fields})
        self.sequence += 1
        self.handler.wfile.write((f"event: {type_}\ndata: {data}\n\n").encode())
        self.handler.wfile.flush()

    def message(self, text, *, finalize):
        if self.open_message is not None:
            raise RuntimeError("Fixture already has an open message")
        index = len(self.items)
        item_id = f"fixture-message-{self.number}-{index}"
        item = {"type": "message", "id": item_id, "role": "assistant", "status": "in_progress", "content": []}
        self.event("response.output_item.added", output_index=index, item=item)
        self.event("response.content_part.added", output_index=index, item_id=item_id,
                   content_index=0, part=output_text(""))
        self.open_message = item, ""
        self.append_text(text, finalize=finalize)

    def append_text(self, text, *, finalize):
        item, received = self.open_message
        index = len(self.items)
        for part in text.splitlines(keepends=True):
            self.event("response.output_text.delta", output_index=index, item_id=item["id"],
                       content_index=0, delta=part)
        received += text
        if finalize:
            item = {**item, "status": "completed", "content": [output_text(received)]}
            self.event("response.output_item.done", output_index=index, item=item)
            self.items.append(item)
            self.open_message = None
        else:
            self.open_message = item, received

    def read_workspace(self):
        self.function_call("read_file", {"root": "workspace", "file": "evidence.txt"})

    def function_call(self, name, arguments):
        index = len(self.items)
        item_id = f"fixture-tool-item-{self.number}-{index}"
        arguments = json.dumps(arguments)
        item = {"type": "function_call", "id": item_id, "call_id": f"fixture-tool-call-{self.number}-{index}",
                "name": name, "status": "in_progress", "arguments": ""}
        self.event("response.output_item.added", output_index=index, item=item)
        self.event("response.function_call_arguments.done", output_index=index, item_id=item_id, arguments=arguments)
        item = {**item, "status": "completed", "arguments": arguments}
        self.event("response.output_item.done", output_index=index, item=item)
        self.items.append(item)

    def terminal(self, status, **details):
        self.event(f"response.{status}", response={
            "id": f"fixture-response-{self.number}", "object": "response",
            "created_at": 1733100000, "status": status, "model": self.body["model"],
            "output": self.items, **details,
        })
        self.handler.wfile.write(b"data: [DONE]\n\n")
        self.handler.wfile.flush()

    def complete(self):
        self.terminal("completed")

    def fail(self):
        self.terminal("failed", error={
            "type": "invalid_request_error", "code": "fixture_invalid_request",
            "message": "The isolated provider cannot complete this turn.", "param": None,
        })

    def user_messages(self):
        for item in self.body.get("input", []):
            if item.get("role") == "user":
                content = item.get("content", [])
                yield content if isinstance(content, str) else "".join(
                    part.get("text", "") for part in content
                )

    def perform(self, action):
        self.actions.put(action)


@contextmanager
def serving(*, expected_bearer=None):
    arrivals = queue.Queue()
    streams = []
    lock = threading.Lock()

    class Handler(BaseHTTPRequestHandler):
        def do_POST(self):
            if self.path != "/v1/responses":
                self.send_error(404)
                return
            if (expected_bearer is not None
                    and self.headers.get("Authorization") != f"Bearer {expected_bearer}"):
                self.send_error(401)
                return
            body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            if not body.get("stream"):
                self.send_error(400)
                return
            with lock:
                stream = Stream(self, body, len(streams) + 1)
                streams.append(stream)
            self.send_response(200)
            self.send_header("Content-Type", "text/event-stream")
            self.end_headers()
            arrivals.put(stream)
            try:
                while (action := stream.actions.get(timeout=120)) is not None:
                    action(stream)
            except (ConnectionResetError, BrokenPipeError, queue.Empty) as e:
                stream.error = type(e).__name__
            finally:
                stream.finished.set()

        def log_message(self, *_):
            pass

    server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
    server_thread = threading.Thread(target=server.serve_forever, daemon=True)
    server_thread.start()
    try:
        yield f"http://127.0.0.1:{server.server_port}", arrivals
    finally:
        with lock:
            for stream in streams:
                stream.perform(None)
        server.shutdown()
        server.server_close()
        server_thread.join(timeout=5)
