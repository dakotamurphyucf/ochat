#!/usr/bin/env python3
"""Stage, package and qualify the opt-in macOS arm64 workbench."""

import argparse
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import plistlib
import re
import shutil
import signal
import stat
import subprocess
import sys
import tempfile
from time import monotonic
import zipfile


DESKTOP = Path(__file__).resolve().parent
REPO = DESKTOP.parent
PINS = json.loads((DESKTOP / "pins.json").read_text())
BUNDLE = "OChat.app"
BINARY = f"{BUNDLE}/Contents/MacOS/ochat-desktop"
TARGET = "desktop/app/ochat_desktop.exe"
LOCAL_CATALOG_CHECK = "@desktop/controller/test/desktop-local-catalog"
EXECUTABLES_CHECK = "@desktop/executables/test/runtest"
DRAFT_CHECKPOINT_CHECK = "@desktop/draft_checkpoint/test/runtest"
CONVERSATION_DRAFT_CHECK = "@desktop/app/tests/desktop-conversation-draft-checkpoint"
STUDIO_SOURCE_KIND_CHECK = "@desktop/studio/runtest-studio_source_kind"
FIXTURE_TARGET = "bin/main.exe"
FIXTURE_CLI = "fixture/ochat"
SESSION_FIXTURE_TARGET = "desktop/hosts/test/runtime_hosts_test.exe"
SESSION_FIXTURE = "fixture/runtime-hosts"
AUTHORING_WORKFLOW = "installed-authoring"
BRIDGE = "lib/gpuio/native/default/libgpuio_native.a"


def digest(file):
    sha256 = hashlib.sha256()
    with file.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            sha256.update(chunk)
    return sha256.hexdigest()


def sdk_digest(prefix):
    """Hash the staged SDK's relative filenames and contents, including OCaml libraries."""
    entries = []
    for file in sorted(prefix.rglob("*")):
        if file.is_symlink() or not (file.is_dir() or file.is_file()):
            raise ValueError("Unexpected SDK entry: " + str(file.relative_to(prefix)))
        if file.is_file():
            entries.append([file.relative_to(prefix).as_posix(), digest(file)])
    return hashlib.sha256(json.dumps(entries, separators=(",", ":")).encode()).hexdigest()


def verified_sdk(prefix, bridge):
    receipt = prefix.parent / "stage.json"
    if not receipt.exists():
        return None
    data = json.loads(receipt.read_text())
    if data.get("source") != PINS["gpuio"] or data.get("bridgeSha256") != bridge:
        raise ValueError("SDK staging receipt does not match the reviewed GPUIO pin and bridge")
    recorded = data.get("sdkSha256")
    if recorded is None:
        return None  # Earlier staging receipts recorded only the native bridge.
    if recorded != sdk_digest(prefix):
        raise ValueError("Installed GPUIO SDK differs from the staged libraries")
    return recorded


def run(*command, capture=False, timeout=60, **kwargs):
    return subprocess.run(command, check=True, text=True, capture_output=capture,
                          timeout=timeout, **kwargs).stdout


def write_json(file, data):
    with file.open("x") as handle:
        json.dump(data, handle, indent=2, sort_keys=True)
        handle.write("\n")


def check_host():
    if sys.platform != "darwin" or os.uname().machine != "arm64":
        raise ValueError("The desktop package requires macOS arm64")


def stage(output, archive, rustup, jobs=2):
    check_host()
    output.mkdir()
    pin = PINS["gpuio"]
    source = output / pin["directory"]
    if archive is None:
        archive = output / "source.tar.gz"
        run("/usr/bin/curl", "--fail", "--silent", "--show-error", "--location",
            "--proto", "=https", "--retry", "3", "--output", archive, pin["source"], timeout=240)
    if digest(archive) != pin["sha256"]:
        raise ValueError("GPUIO source archive digest does not match the reviewed pin")
    run("/usr/bin/tar", "-xzf", archive, "-C", output, timeout=120)
    if not source.is_dir() or source.is_symlink():
        raise ValueError("Missing GPUIO source directory")
    toolchain = (source / "rust-toolchain.toml").read_text()
    if f'channel = "{pin["rust"]}"' not in toolchain.splitlines():
        raise ValueError("Unexpected GPUIO Rust toolchain pin")
    env = dict(os.environ)
    for key in ("DUNE_BUILD_DIR", "OCAMLPATH", "OCHAT_DESKTOP"):
        env.pop(key, None)
    env.update(CARGO_HOME=str(output / "cargo-home"), RUSTUP_HOME=str(output / "rustup-home"),
               RUSTUP_TOOLCHAIN=pin["rust"],
               CARGO_TARGET_DIR=str(output / "cargo-target"), CARGO_INCREMENTAL="0", GPUIO_JOBS=str(jobs))
    bin_dir = output / "rust-bin"
    bin_dir.mkdir()
    for name in ("cargo", "rustc"):
        # Rustup dispatches on argv[0]; these private links cannot change host defaults.
        (bin_dir / name).symlink_to(rustup.resolve(strict=True))
    env["PATH"] = f"{bin_dir}:{env['PATH']}"
    run(rustup, "toolchain", "install", pin["rust"], "--profile", "minimal", "--no-self-update",
        cwd=output, env=env, timeout=300)
    version = run(bin_dir / "rustc", "--version", cwd=source, env=env, capture=True).strip()
    if not version.startswith(f'rustc {pin["rust"]} '):
        raise ValueError("Unexpected Rust compiler version")
    dune_options = ["--build-dir", "_build", "--no-config", "--cache=disabled"]
    packages = pin["vendor"]
    manifests = [f"vendor/{name}/{name}.install" for name in packages]
    run("dune", "build", *dune_options, "-j", str(jobs), "@install", *manifests, cwd=source, env=env, timeout=3600)
    prefix = output / "prefix"
    run("dune", "install", *dune_options, "--prefix", prefix, "gpuio", *packages, cwd=source, env=env, timeout=180)
    installed = digest(prefix / BRIDGE)
    if installed != digest(source / "_build/default/lib/native_default/libgpuio_native.a"):
        raise ValueError("Installed GPUIO bridge differs from the native producer")
    write_json(output / "stage.json", {"source": pin, "bridgeSha256": installed,
                                      "sdkSha256": sdk_digest(prefix), "rustc": version,
                                      "ocaml": run("ocamlc", "-version", capture=True).strip()})


def source_identity():
    revision = run("/usr/bin/git", "rev-parse", "HEAD", cwd=REPO, capture=True).strip()
    clean = not run("/usr/bin/git", "status", "--porcelain", cwd=REPO, capture=True)
    return revision, clean


def check_arm64_executable(file):
    if not file.is_file() or not os.access(file, os.X_OK):
        raise ValueError(f"Missing executable build output: {file}")
    machine = run("/usr/bin/file", "-b", file, capture=True)
    if "Mach-O 64-bit executable arm64" not in machine:
        raise ValueError(f"Expected a native arm64 executable: {file}")


def package(output, prefix, expected_bridge, build_dir, jobs=2, *, profile="smoke",
            check_local_catalog=False):
    check_host()
    integrated = profile == "integrated"
    candidate = source_identity() if integrated else None
    if candidate is not None and not candidate[1]:
        raise ValueError("Integrated packaging requires a clean worktree candidate")
    output.mkdir()
    bridge = digest(prefix / BRIDGE)
    if bridge != expected_bridge:
        raise ValueError("Installed GPUIO bridge differs from the staged producer")
    sdk = verified_sdk(prefix, bridge)
    for name, sha256 in PINS["fonts"]["files"].items():
        if digest(DESKTOP / "resources" / name) != sha256:
            raise ValueError(f"Bundled font input mismatch: {name}")
    # Ordinary core builds do not see GPUIO. Only this command enables the app.
    env = {**os.environ, "OCHAT_DESKTOP": "true", "OCAMLPATH": str(prefix / "lib")}
    env.pop("DUNE_BUILD_DIR", None)
    for library in ("gpuio", "gpuio.bonsai", "gpuio.eio", "gpuio.native.default", "bonsai"):
        resolved = Path(run("ocamlfind", "query", library, env=env, capture=True).strip())
        if not resolved.resolve().is_relative_to(prefix):
            raise ValueError(f"{library} must resolve inside the exact GPUIO prefix")
    targets = (TARGET,)
    if integrated:
        targets += (FIXTURE_TARGET, SESSION_FIXTURE_TARGET, STUDIO_SOURCE_KIND_CHECK,
                    DRAFT_CHECKPOINT_CHECK, EXECUTABLES_CHECK, CONVERSATION_DRAFT_CHECK)
    if check_local_catalog:
        targets += (LOCAL_CATALOG_CHECK,)
    run("dune", "build", "--build-dir", build_dir, "--no-config", "--cache=disabled", "-j", str(jobs),
        *targets, cwd=REPO, env=env, timeout=3600)
    executable = build_dir / "default" / TARGET
    check_arm64_executable(executable)
    build_version = run("/usr/bin/vtool", "-show-build", executable, capture=True)
    minimum = re.search(r"(?m)^\s*minos ([0-9.]+)$", build_version)
    if minimum is None:
        raise ValueError("Executable has no recorded macOS minimum")
    bundle = output / BUNDLE
    target = output / BINARY
    target.parent.mkdir(parents=True)
    shutil.copy2(executable, target)
    shutil.copytree(DESKTOP / "resources", bundle / "Contents/Resources")
    with (bundle / "Contents/Info.plist").open("xb") as stream:
        plistlib.dump({
            "CFBundleName": "OChat", "CFBundleDisplayName": "OChat Desktop",
            "CFBundleIdentifier": "com.ochatlabs.ochat", "CFBundleExecutable": "ochat-desktop",
            "CFBundlePackageType": "APPL", "CFBundleVersion": "1",
            "LSMinimumSystemVersion": minimum.group(1), "NSHighResolutionCapable": True,
        }, stream)
    files = {str(file.relative_to(output)): digest(file)
             for file in sorted(bundle.rglob("*")) if file.is_file()}
    archive = output / "OChat.app.zip"
    run("/usr/bin/ditto", "-c", "-k", "--norsrc", "--noextattr", "--noqtn", "--keepParent", bundle, archive, timeout=180)
    receipt = {
        "artifactSha256": digest(archive), "bridgeSha256": bridge, "sdkSha256": sdk,
        "gpuio": PINS["gpuio"]["commit"] if sdk is not None else None,
        "files": files, "minimumMacos": minimum.group(1),
        "nativeDependencies": run("/usr/bin/otool", "-L", target, capture=True).splitlines()[1:],
    }
    if integrated:
        (output / FIXTURE_CLI).parent.mkdir()
        for key, target, path in (("fixtureCli", FIXTURE_TARGET, FIXTURE_CLI),
                                  ("sessionFixture", SESSION_FIXTURE_TARGET, SESSION_FIXTURE)):
            fixture = build_dir / "default" / target
            check_arm64_executable(fixture)
            installed = output / path
            shutil.copy2(fixture, installed)
            receipt[key] = {"revision": candidate[0], "sha256": digest(installed)}
    revision, clean = source_identity()
    if integrated and (revision, clean) != candidate:
        raise ValueError("Integrated package source changed during the build")
    write_json(output / "package.json", {**receipt, "revision": revision, "sourceClean": clean})


def extract(package_dir, destination):
    manifest = json.loads((package_dir / "package.json").read_text())
    archive = package_dir / "OChat.app.zip"
    if not archive.is_file() or archive.is_symlink() or digest(archive) != manifest["artifactSha256"]:
        raise ValueError("Desktop archive digest/type mismatch")
    with zipfile.ZipFile(archive) as entries:
        seen = set()
        expected = set(manifest["files"])
        files = set()
        size = 0
        for entry in entries.infolist():
            path = PurePosixPath(entry.filename)
            size += entry.file_size
            if (not path.parts or path.is_absolute() or ".." in path.parts or "\\" in entry.filename
                    or path.parts[0] != BUNDLE or str(path) in seen or size > 1024**3
                    or stat.S_IFMT(entry.external_attr >> 16) not in (0, stat.S_IFDIR, stat.S_IFREG)):
                raise ValueError(f"Unsafe desktop archive entry: {entry.filename}")
            seen.add(str(path))
            if not entry.is_dir():
                files.add(str(path))
        if files != expected or BINARY not in files:
            raise ValueError("Desktop archive contents do not match the package manifest")
    run("/usr/bin/ditto", "-x", "-k", archive, destination, timeout=180)
    for file, sha256 in manifest["files"].items():
        candidate = destination / file
        if not candidate.is_file() or candidate.is_symlink() or digest(candidate) != sha256:
            raise ValueError(f"Extracted package digest/type mismatch: {file}")
    return manifest


def verified_fixture(package_dir, receipt, key, path):
    revision = receipt["revision"]
    fixture = receipt.get(key)
    if not isinstance(fixture, dict) or fixture.get("revision") != revision:
        raise ValueError(f"Integrated package lacks {path} for its source revision")
    file = package_dir / path
    if file.parent.is_symlink() or file.is_symlink() or not file.is_file() or not os.access(file, os.X_OK):
        raise ValueError(f"Integrated package lacks executable {path}")
    if digest(file) != fixture.get("sha256"):
        raise ValueError(f"Integrated {path} digest mismatch")
    return file


def run_installed_authoring(command, *, environment, timeout=900, cleanup_grace=25):
    """Leave time for signed-in input restoration within the native deadline."""
    if not 0 < cleanup_grace < timeout:
        raise ValueError("The installed authoring timeout must allow a cleanup window")

    child = None
    stopped = None
    waiting = False
    handlers = {}

    def interrupted(signum, _frame):
        nonlocal stopped
        if stopped is None:
            stopped = signum
            if waiting:
                raise SystemExit(128 + signum)

    hard_deadline = monotonic() + timeout
    try:
        for signum in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP):
            handlers[signum] = signal.signal(signum, interrupted)
        child = subprocess.Popen(command, env=environment)
        try:
            waiting = True
            if stopped is not None:
                raise SystemExit(128 + stopped)
            status = child.wait(timeout=max(0, hard_deadline - cleanup_grace - monotonic()))
        finally:
            waiting = False
        if stopped is not None:
            raise SystemExit(128 + stopped)
        if status:
            raise subprocess.CalledProcessError(status, command)
    except (subprocess.TimeoutExpired, KeyboardInterrupt, SystemExit):
        if child is None:
            raise
        for signum in handlers:
            signal.signal(signum, signal.SIG_IGN)
        child.terminate()
        remaining = max(0, min(cleanup_grace, hard_deadline - monotonic()))
        try:
            child.wait(timeout=remaining)
        except subprocess.TimeoutExpired:
            child.kill()
            child.wait()
        raise
    finally:
        for signum, handler in handlers.items():
            signal.signal(signum, handler)


def verify_provider_stdio(cli, output):
    """Exercise the packaged provider operator using only disposable local stores."""
    server_id = "srv_local_provider_operator"
    outcomes = {}
    with tempfile.TemporaryDirectory(prefix="provider-stdio-", dir=output) as temporary:
        for mode in ("pipe", "file", "null"):
            home = Path(temporary) / mode
            home.mkdir()
            environment = {"HOME": str(home), "TMPDIR": str(home), "LC_ALL": "C",
                           "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}

            def provider(*args, stdout=subprocess.PIPE):
                return subprocess.run((cli, "provider", *args), cwd=home, env=environment,
                                      stdout=stdout, stderr=subprocess.PIPE, timeout=15)

            def success(command, *args, destination="pipe"):
                if destination == "pipe":
                    result = provider(command, *args)
                    data = result.stdout
                else:
                    path = home / f"{command}.json" if destination == "file" else Path(os.devnull)
                    with path.open("wb") as stream:
                        result = provider(command, *args, stdout=stream)
                    data = path.read_bytes() if destination == "file" else None
                if result.returncode != 0:
                    raise ValueError(f"Packaged provider {command} with stdout to {destination} "
                                     f"exited {result.returncode}")
                return json.loads(data) if data is not None else None

            setup = success("setup", "-key", "ochat-fixture-stdout-setup", destination=mode)
            if setup is not None and (setup.get("server_id") != server_id
                                      or not isinstance(setup.get("revision"), str)
                                      or not setup["revision"]):
                raise ValueError(f"Unexpected packaged provider setup JSON via {mode}")
            status = success("status", destination=mode)
            readback = success("status")
            if (readback.get("server_id"), readback.get("setup_required")) != (server_id, False):
                raise ValueError(f"Packaged provider setup via {mode} did not persist")
            if status is not None and status != readback:
                raise ValueError(f"Unexpected packaged provider status JSON via {mode}")
            outcomes[mode] = {"setup": "pass", "status": "pass", "storeReadback": "pass"}

            if mode == "null":
                with open(os.devnull, "wb") as stream:
                    denied = provider("configure-environment", "-profile", "missing-profile",
                                      "-key", "ochat-fixture-stdout-denied", stdout=stream)
                if (denied.returncode != 1 or b"(Failure Denied)" not in denied.stderr
                        or success("status") != readback):
                    raise ValueError("Packaged provider did not preserve denied operation and store state")
    write_json(output / "provider-stdio.json",
               {"fixtureCliSha256": digest(cli), "stdout": outcomes, "denied": "pass"})


def run_scenarios(profile, package_dir, gpuio_source, prefix, output):
    scenarios = ["smoke"] if profile == "smoke" else ["smoke", "session", "authoring"]
    scripts = {scenario: DESKTOP / "acceptance" / f"{scenario}.py" for scenario in scenarios}
    package_receipt = json.loads((package_dir / "package.json").read_text())
    revision = package_receipt["revision"]
    artifact = package_receipt["artifactSha256"]
    cli = None
    session_fixture = None
    if profile == "integrated":
        if package_receipt.get("sourceClean") is not True:
            raise ValueError("Integrated qualification requires a clean worktree candidate")
        if source_identity() != (revision, True):
            raise ValueError("Integrated qualification requires the package's clean source revision")
        cli = verified_fixture(package_dir, package_receipt, "fixtureCli", FIXTURE_CLI)
        session_fixture = verified_fixture(package_dir, package_receipt, "sessionFixture", SESSION_FIXTURE)
        bridge = digest(prefix / BRIDGE)
        sdk = verified_sdk(prefix, bridge)
        if (sdk is None or package_receipt.get("sdkSha256") != sdk
                or package_receipt.get("gpuio") != PINS["gpuio"]["commit"]
                or package_receipt.get("bridgeSha256") != bridge):
            raise ValueError("Integrated qualification requires the matching pinned and staged GPUIO SDK")
    if digest(package_dir / "OChat.app.zip") != artifact:
        raise ValueError("Native candidate archive does not match its receipt")
    if any(not script.is_file() for script in scripts.values()):
        raise ValueError(f"Missing native {profile} scenario scripts")
    output.mkdir()
    if cli is not None:
        verify_provider_stdio(cli, output)
    for scenario, script in scripts.items():
        evidence = output / scenario
        fixture = []
        environment = None
        if cli is not None and scenario != "smoke":
            verified_fixture(package_dir, package_receipt, "fixtureCli", FIXTURE_CLI)
            fixture = ["--embedded-cli", cli]
            environment = {**os.environ, "PATH": "/usr/bin:/bin:/usr/sbin:/sbin"}
        if session_fixture is not None and scenario != "smoke":
            verified_fixture(package_dir, package_receipt, "sessionFixture", SESSION_FIXTURE)
            fixture.extend(["--runtime-fixture", session_fixture])
            if scenario == "session":
                fixture.append("--command-center")
        command = (sys.executable, "-B", script, "--package", package_dir,
                   "--gpuio-scripts", gpuio_source / "scripts", "--gpuio-prefix", prefix,
                   "--output", evidence, *fixture)
        if scenario == "authoring":
            run_installed_authoring(command, environment=environment)
        else:
            run(*command, env=environment, timeout=900)
        receipt = json.loads((evidence / f"{scenario}.json").read_text())
        if (receipt.get("outcome"), receipt.get("revision"), receipt.get("artifactSha256")) != (
                "pass", revision, artifact):
            raise ValueError(f"{scenario} did not qualify the exact candidate archive")
        if (cli is not None and scenario != "smoke"
                and receipt.get("fixtureCliSha256") != package_receipt["fixtureCli"]["sha256"]):
            raise ValueError(f"The {scenario} receipt did not identify the packaged OChat CLI")
        if session_fixture is not None and scenario != "smoke":
            workflow = "command-center" if scenario == "session" else AUTHORING_WORKFLOW
            if (receipt.get("workflow"), receipt.get("runtimeFixtureSha256")) != (
                    workflow, package_receipt["sessionFixture"]["sha256"]):
                raise ValueError(f"The {scenario} receipt did not qualify its installed workflow and runtime fixture")
    if digest(package_dir / "OChat.app.zip") != artifact:
        raise ValueError("Native candidate archive changed after qualification")
    outputs = {"profile": profile, "revision": revision, "artifactSha256": artifact,
               **{f"{scenario}Sha256": artifact for scenario in scenarios}}
    if cli is not None:
        verified_fixture(package_dir, package_receipt, "fixtureCli", FIXTURE_CLI)
        verified_fixture(package_dir, package_receipt, "sessionFixture", SESSION_FIXTURE)
        if source_identity() != (revision, True):
            raise ValueError("Integrated qualification source changed during the native scenarios")
        outputs["fixtureCliSha256"] = package_receipt["fixtureCli"]["sha256"]
    if os.environ.get("GITHUB_OUTPUT"):
        with open(os.environ["GITHUB_OUTPUT"], "a") as handle:
            for name, value in outputs.items():
                if name == "revision" and not re.fullmatch(r"[a-f0-9]{40}", value):
                    raise ValueError("Unexpected source revision")
                handle.write(f"{name}={value}\n")
    write_json(output / "qualification.json", outputs)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(required=True, dest="command")
    stage_command = commands.add_parser("stage-gpuio")
    stage_command.add_argument("--output", required=True, type=Path)
    stage_command.add_argument("--source-archive", type=Path)
    stage_command.add_argument("--rustup", required=True, type=Path)
    package_command = commands.add_parser("package")
    package_command.add_argument("--output", required=True, type=Path)
    package_command.add_argument("--prefix", required=True, type=Path)
    package_command.add_argument("--bridge-sha256", required=True)
    package_command.add_argument("--profile", choices=("smoke", "integrated"), default="smoke",
                                 help="Build the CLI and named-runtime fixtures with the integrated profile")
    package_command.add_argument("--check-local-catalog", action="store_true",
                                 help="Run the offline Desktop local-catalog check in the package build")
    package_command.add_argument("--build-dir", type=Path, default=REPO / "_build",
                                 help="Reuse the Dune build directory for this checkout")
    for producer in (stage_command, package_command):
        producer.add_argument("--jobs", type=int, default=2,
                              help="Maximum concurrent build jobs (default: 2)")
    qualify_command = commands.add_parser("qualify")
    qualify_command.add_argument("--profile", choices=("smoke", "integrated"), required=True)
    qualify_command.add_argument("--package", type=Path, required=True)
    qualify_command.add_argument("--gpuio-source", type=Path, required=True)
    qualify_command.add_argument("--prefix", type=Path, required=True)
    qualify_command.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    if args.command in ("stage-gpuio", "package") and args.jobs < 1:
        parser.error("--jobs must be positive")
    output = args.output.resolve()
    if args.command == "stage-gpuio":
        stage(output, args.source_archive and args.source_archive.resolve(strict=True), args.rustup.resolve(), args.jobs)
    elif args.command == "package":
        package(output, args.prefix.resolve(strict=True), args.bridge_sha256, args.build_dir.resolve(),
                args.jobs, profile=args.profile, check_local_catalog=args.check_local_catalog)
    else:
        run_scenarios(args.profile, args.package.resolve(strict=True),
                      args.gpuio_source.resolve(strict=True), args.prefix.resolve(strict=True), output)


if __name__ == "__main__":
    main()
