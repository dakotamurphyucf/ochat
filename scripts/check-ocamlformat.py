#!/usr/bin/env python3
"""Check the Jane Street formatting of OCaml sources against a Git base."""

import argparse
import hashlib
import os
from pathlib import Path
import re
import stat
import subprocess
import sys


ROOT = Path(__file__).resolve().parent.parent


class CheckError(Exception):
    pass


def run(arguments, *, env=None):
    result = subprocess.run(arguments, cwd=ROOT, env=env, capture_output=True)
    if result.returncode:
        details = result.stderr.decode(errors="replace").strip()
        raise CheckError(details or f"{arguments[0]} exited with status {result.returncode}")
    return result.stdout


def is_source(name):
    return name.endswith((b".ml", b".mli"))


def files_from_git(*arguments):
    return run(["git", *arguments]).split(b"\0")[:-1]


def source_bytes(name):
    path = ROOT / os.fsdecode(name)
    if not path.resolve().is_relative_to(ROOT) or not stat.S_ISREG(path.lstat().st_mode):
        raise CheckError(f"{os.fsdecode(name)!r} must be a regular source file")
    return path.read_bytes()


def same_formatting_context(old, new):
    if not is_source(old) or old.rpartition(b".")[2] != new.rpartition(b".")[2]:
        return False

    def settings(name):
        parents = (ROOT / os.fsdecode(name)).parents
        return tuple(
            directory / setting
            for directory in parents
            if directory.is_relative_to(ROOT)
            for setting in (".ocamlformat", ".ocamlformat-ignore", ".ocamlformat-enable")
            if (directory / setting).exists()
        )

    old_settings = settings(old)
    return old_settings == settings(new) and all(
        path.name == ".ocamlformat" for path in old_settings
    )


def changed_sources(base):
    revision = run(["git", "rev-parse", "--verify", "--end-of-options", f"{base}^{{commit}}"])
    entries = iter(files_from_git(
        "diff", "--raw", "-z", "--no-abbrev", "--no-ext-diff", "--ignore-submodules=dirty",
        "--find-renames=100%", "--diff-filter=AMRTU", revision.decode().strip(), "--",
    ))
    sources = set()
    for entry in entries:
        old_mode, new_mode, old_blob, _, status = entry[1:].split()
        old_name = next(entries)
        name = next(entries) if status.startswith(b"R") else old_name
        if not is_source(name):
            continue
        if status == b"U":
            raise CheckError(f"Resolve the Git conflict in {os.fsdecode(name)!r} first")
        if status == b"R100" and same_formatting_context(old_name, name):
            continue
        if status == b"M" and old_mode != new_mode:
            # An executable-bit change alone leaves the source contents unchanged.
            if source_bytes(name) == run(["git", "cat-file", "blob", old_blob]):
                continue
        sources.add(name)
    return sources


def check_formatting(formatter, sources, *, inventory):
    config = (ROOT / ".ocamlformat").read_text(encoding="utf-8")
    version = re.search(r"^version\s*=\s*(\S+)\s*$", config, re.MULTILINE)
    if version is None:
        raise CheckError(".ocamlformat must pin the formatter version")
    env = {key: value for key, value in os.environ.items() if key != "OCAMLFORMAT"}
    actual_version = run([formatter, "--version"], env=env).decode().strip()
    if actual_version != version[1]:
        raise CheckError(f"Expected ocamlformat {version[1]}, found {actual_version}")

    drift_count = 0
    drift_identity = hashlib.sha256()
    error_count = 0
    error_identity = hashlib.sha256()
    for name in sorted(sources):
        original = source_bytes(name)
        try:
            formatted = run([formatter, "--root", str(ROOT), "--", os.fsdecode(name)], env=env)
        except CheckError as error:
            print(f"Could not format {os.fsdecode(name)!r}: {error}", file=sys.stderr)
            error_count += 1
            error_identity.update(name + b"\0" + hashlib.sha256(original).digest())
            continue
        if original != formatted:
            print(f"Needs formatting: {os.fsdecode(name)!r}")
            drift_count += 1
            drift_identity.update(name + b"\0" + hashlib.sha256(original).digest())

    print(
        f"ocamlformat {actual_version} checked {len(sources)} files, "
        f"{drift_count} with drift, {error_count} could not be formatted"
    )
    if inventory:
        print(f"Drift SHA-256: {drift_identity.hexdigest()}")
        print(f"Formatter errors SHA-256: {error_identity.hexdigest()}")
    if error_count:
        return 2
    return int(drift_count > 0 and not inventory)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    selection = parser.add_mutually_exclusive_group(required=True)
    selection.add_argument("--base", metavar="COMMIT", help="compare the working tree to COMMIT")
    selection.add_argument("--inventory", action="store_true", help="report drift in all tracked sources")
    parser.add_argument("--formatter", default="ocamlformat", help="path to the pinned ocamlformat")
    options = parser.parse_args()
    try:
        formatter = options.formatter
        if os.sep in formatter:
            formatter = str(Path(formatter).absolute())
        sources = (
            {name for name in files_from_git("ls-files", "-z") if is_source(name)}
            if options.inventory
            else changed_sources(options.base)
        )
        return check_formatting(formatter, sources, inventory=options.inventory)
    except (CheckError, OSError) as error:
        print(f"check-ocamlformat: {error}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
