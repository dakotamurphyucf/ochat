"""Stock HTTP daemon for the opt-in native configuration acceptance."""

from contextlib import contextmanager
from dataclasses import dataclass
import hashlib
from http.client import HTTPConnection, HTTPException
import json
from pathlib import Path
import secrets
import socket
import subprocess
import tempfile
import time

from qualification import run
from session import stop_owned


HOST = "Build host"
WORKSPACE = "named-settings-workspace"
DEFINITION = "named-settings-agent"
PROFILE = "first-party-openai-responses"
PRINCIPAL = "pri_named_settings"
AUTHENTICATION = "http.static_bearer"

# This actor can inspect and sign out its host provider, and create and write
# its own Conversation. It has no configuration administration or Stop grant.
SCOPES = (
    "prompt.list", "workspace.list", "session.create", "session.transcript.read",
    "session.message.send", "session.own", "provider.view", "provider.manage",
)


@dataclass(frozen=True)
class NamedHost:
    endpoint: str
    credential: Path
    server: str

    def paired_in(self, home):
        saved = Path(home) / ".ochat" / "desktop" / "runtime-hosts.json"
        if not saved.is_file():
            return False
        profiles = json.loads(saved.read_text())["payload"]["profiles"]
        return len(profiles) == 1 and any(
            profile["descriptor"]["payload"]["name"] == HOST
            and profile["descriptor"]["payload"]["endpoint"] == self.endpoint
            and profile["server"] == self.server
            and profile["principal"] == PRINCIPAL
            and profile["authentication_kind"] == AUTHENTICATION
            for profile in profiles
        )


def wait_ready(child, unix_socket, port, token):
    deadline = time.monotonic() + 20
    while time.monotonic() < deadline:
        if child.poll() is not None:
            raise RuntimeError(
                f"Stock daemon exited ({child.returncode}) before binding loopback port {port}; "
                "check the private daemon log for bind or configuration errors."
            )
        if unix_socket.is_socket():
            # The Unix socket is in this case's private directory. A readiness
            # answer on the selected HTTP port must also accept this case's token.
            connection = HTTPConnection("127.0.0.1", port, timeout=0.5)
            try:
                connection.request("GET", "/v1/health", headers={"Authorization": f"Bearer {token}"})
                response = connection.getresponse()
                if response.status == 200 and json.load(response)["ready"]:
                    return
            except (OSError, HTTPException, ValueError, KeyError):
                pass
            finally:
                connection.close()
        time.sleep(0.05)
    raise RuntimeError(
        f"Stock daemon did not become ready on authenticated loopback port {port}; "
        "check the private daemon log."
    )


@contextmanager
def serving_daemon(binary, cli, root, provider_endpoint, provider_key, *, model):
    root.mkdir(mode=0o700)
    home = root / "home"
    workspace = root / "workspace"
    home.mkdir(mode=0o700)
    workspace.mkdir(mode=0o700)
    prompt = workspace / "named-settings.chatmd"
    prompt.write_text(
        f'<config model="{model}" reasoning_effort="low"/>\n'
        "<developer>Use only authored input in this isolated fixture.</developer>\n"
    )
    token = secrets.token_urlsafe(32)
    credential = root / "daemon-credential"
    credential.touch(mode=0o600, exist_ok=False)
    credential.write_text(token)
    static_tokens = root / "tokens.sexp"
    static_tokens.touch(mode=0o600, exist_ok=False)
    token_digest = hashlib.sha256(token.encode("ascii")).hexdigest()
    static_tokens.write_text(
        f"(((token_sha256 {token_digest}) (principal_id {PRINCIPAL})"
        f" (scopes ({' '.join(SCOPES)})) (attributes ()) (expires_at none)))\n"
    )
    env = {
        "HOME": str(home), "TMPDIR": str(root), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin",
        "LC_ALL": "C", "API_URL": provider_endpoint, "OPENAI_API_KEY": provider_key,
    }

    with (root / "provider-bootstrap.log").open("xb") as log:
        for operation in ("setup", "configure-environment"):
            run(cli, "provider", operation, "-key", f"named-settings-{operation}",
                cwd=root, env=env, timeout=30, stdout=log, stderr=subprocess.STDOUT)

    # macOS Unix sockets require a short pathname. The HTTP listener uses the
    # stock daemon's configured literal loopback port.
    with tempfile.TemporaryDirectory(prefix="och792-", dir="/tmp") as sockets, socket.socket() as reservation:
        socket_path = Path(sockets) / "agent.sock"
        reservation.bind(("127.0.0.1", 0))
        port = reservation.getsockname()[1]
        data_dir, unix_socket, tokens, path, definition = (
            json.dumps(str(value), ensure_ascii=False)
            for value in (root / "data", socket_path, static_tokens, workspace, prompt)
        )
        config = root / "server.sexp"
        config.write_text(f"""
(version 1)
(server
 ((data_dir {data_dir})
  (unix_socket {unix_socket})
  (shutdown_grace_ms 1000)
  (max_attachments_per_session 16)
  (subscriber_queue_capacity 96)
  (http
   ((enabled true) (address 127.0.0.1) (port {port})
    (require_auth true) (static_tokens_file {tokens})
    (max_connections 32) (idle_connection_timeout_ms 30000)))
  (event_retention
   ((completed_stream_ms 60000) (response_artifact_ms 60000) (max_events_per_session 1000)))
  (durability
   ((journal_flush each) (journal_flush_ms 10) (snapshot_every_events 10) (snapshot_every_ms 1000)))
  (unsafe_allow_unauthenticated_remote_http false)
  (configuration_choices
   (((adapter openai.responses) (profile {PROFILE})
     (choices (((model {model}) (reasoning_effort low))
               ((model {model}) (reasoning_effort high)))))))))
(workspaces (((id {WORKSPACE}) (source (physical {path})) (access shared_write))))
(prompts
 (((id {DEFINITION}) (path {definition}) (allowed_workspaces ({WORKSPACE}))
   (permission_profile unattended) (enabled true))))
(permission_profiles
 (((id unattended) (tool_default deny) (approval_timeout none)
   (approval_fallback deny) (manifest_authorization deny))))
(manifest_grants ())
""")
        with (root / "daemon.log").open("xb") as log:
            # Keep the port reserved until the stock daemon needs to bind it.
            reservation.close()
            child = subprocess.Popen(
                [binary, "-config", config], cwd=root, env=env,
                start_new_session=True, stdout=log, stderr=subprocess.STDOUT,
            )
            try:
                wait_ready(child, socket_path, port, token)
                server = (root / "data" / "server-id").read_text().strip()
                yield NamedHost(f"http://127.0.0.1:{port}", credential, server)
                child.terminate()
                if child.wait(timeout=15) != 0:
                    raise RuntimeError("The stock named daemon did not close cleanly")
            finally:
                stop_owned(child)
