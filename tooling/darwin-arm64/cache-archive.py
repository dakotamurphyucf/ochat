"""Package only the installed Darwin environment. Receive authenticated ZIPs from CI."""

import os
from pathlib import Path, PurePosixPath
import shutil
import sys
import tarfile
import tempfile
import zipfile

STEM = "darwin-environment.tar.gz"
REPORTS = ("environment.json", "dependencies.json", "native.json", "install.json")
SWITCH = "switch/_opam/"
STATE = SWITCH + ".opam-switch/"
ROOTS = (
    *REPORTS, "source", "source.tar", "native",
    "root/config", "root/opam-init", "root/repo",
    *(SWITCH + name for name in ("bin", "doc", "lib", "man", "sbin", "share")),
    *(STATE + name for name in (
        "config", "environment", "install", "packages", "switch-config", "switch-state",
    )),
)
REQUIRED = {"root/config", "source", "source.tar", "native", SWITCH + "bin", *REPORTS}
MAX_BYTES = 4 * 1024**3
MAX_ENTRIES = 175_000


def selected(name):
    return any(name == root or name.startswith(root + "/") for root in ROOTS)


def canonical(name):
    parts = PurePosixPath(name).parts
    if (not parts or "/".join(parts) != name or name.startswith("/")
            or ".." in parts or "\\" in name or any(ord(c) < 32 for c in name)):
        raise ValueError("Invalid cache archive path")
    return name


def safe_alias(name, target):
    # Existing build inputs use relative link names. Normalize only for checking.
    if not target or target.startswith("/") or "\\" in target or any(ord(c) < 32 for c in target):
        raise ValueError(f"Unsafe cache alias {name}")
    resolved = os.path.normpath(os.path.join(os.path.dirname(name), target))
    if not selected(resolved):
        raise ValueError(f"Cache alias leaves the selected inventory: {name}")


def normalize(entry):
    canonical(entry.name)
    if not selected(entry.name) or not (entry.isdir() or entry.isreg() or entry.issym()):
        raise ValueError(f"Unexpected cache entry {entry.name}")
    if entry.issym():
        safe_alias(entry.name, entry.linkname)
    if entry.mode & ~0o777:
        raise ValueError(f"Unsupported cache permissions on {entry.name}")
    entry.uid = entry.gid = entry.mtime = 0
    entry.uname = entry.gname = ""
    return entry


def pack(directory, output):
    def file_mode(entry):
        entry.mode &= 0o7777
        return normalize(entry)

    with tarfile.open(output, "x:gz", compresslevel=3) as archive:
        for root in ROOTS:
            source = directory / root
            if source.exists() or source.is_symlink():
                # Store repeated inodes as regular files and never follow aliases.
                names = [source]
                if source.is_dir() and not source.is_symlink():
                    for parent, directories, files in os.walk(source, followlinks=False):
                        names.extend(Path(parent) / name for name in directories + files)
                for name in sorted(names):
                    archive.inodes.clear()
                    archive.add(name, name.relative_to(directory).as_posix(),
                                recursive=False, filter=file_mode)


def hydrate(payload, directory):
    directory = directory.parent.resolve(strict=True) / directory.name
    if directory.exists() or directory.is_symlink():
        raise ValueError("Cache destination already exists")
    with tempfile.TemporaryDirectory(prefix="hydrate-", dir=directory.parent) as stage:
        staged = Path(stage) / "environment"
        staged.mkdir(mode=0o700)
        entries = {}
        size = 0
        with zipfile.ZipFile(payload) as zipped:
            if zipped.namelist() != [STEM] or zipped.getinfo(STEM).file_size > MAX_BYTES:
                raise ValueError("Unexpected cache ZIP payload")
            with zipped.open(STEM) as compressed, tarfile.open(fileobj=compressed, mode="r|gz") as archive:
                for entry in archive:
                    normalize(entry)
                    size += entry.size
                    if len(entries) >= MAX_ENTRIES or size > MAX_BYTES or entry.name in entries:
                        raise ValueError("Duplicate or oversized cache inventory")
                    target = staged / entry.name
                    target.parent.mkdir(parents=True, exist_ok=True, mode=0o700)
                    entries[entry.name] = entry
                    if entry.isdir():
                        target.mkdir(exist_ok=True, mode=0o700)
                    elif entry.isreg():
                        with archive.extractfile(entry) as source, target.open("xb") as output:
                            shutil.copyfileobj(source, output)
                        target.chmod(entry.mode)
        if not REQUIRED.issubset(entries):
            raise ValueError("Incomplete cache inventory")
        # Files were materialized without symlinks. Add aliases only after all
        # other entries and require their final targets to be present in the pack.
        for entry in entries.values():
            if entry.issym():
                (staged / entry.name).symlink_to(entry.linkname)
        for entry in entries.values():
            if entry.issym():
                resolved = (staged / entry.name).resolve(strict=True)
                if str(resolved.relative_to(staged)) not in entries:
                    raise ValueError(f"Cache alias targets an unlisted entry: {entry.name}")
            elif entry.isdir():
                (staged / entry.name).chmod(entry.mode)
        for name in ("home", "tmp"):
            (staged / name).mkdir(mode=0o700)
        staged.rename(directory)


if __name__ == "__main__":
    mode, source, target = sys.argv[1:]
    if mode == "pack":
        pack(Path(source), Path(target))
    elif mode == "hydrate":
        hydrate(Path(source), Path(target))
    else:
        raise ValueError("Expected pack or hydrate")
