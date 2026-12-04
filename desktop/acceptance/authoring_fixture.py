"""Package inputs and host observations for the installed authoring journey."""

from dataclasses import dataclass
import json
from pathlib import Path
import sys
from threading import Lock

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from qualification import (
    AUTHORING_WORKFLOW, BRIDGE, FIXTURE_CLI, PINS, SESSION_FIXTURE, digest, source_identity,
    verified_fixture, verified_sdk,
)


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
