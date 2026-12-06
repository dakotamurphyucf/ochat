"""Package only the installed Darwin environment. Receive authenticated ZIPs from CI."""

import gzip
import os
from pathlib import Path, PurePosixPath
import stat
import struct
import sys
import tarfile
import tempfile
import zipfile

STEM = "darwin-environment.tar.gz"
REPORTS = ("environment.json", "dependencies.json", "native.json", "install.json")
SWITCH = "switch/_opam/"
STATE = SWITCH + ".opam-switch/"
FILES = frozenset((
    *REPORTS, "source.tar", "root/config",
    *(STATE + name for name in ("environment", "switch-config", "switch-state")),
))
DIRECTORIES = frozenset((
    "source", "native", "root/opam-init", "root/repo",
    *(SWITCH + name for name in ("bin", "doc", "lib", "man", "sbin", "share")),
    *(STATE + name for name in ("config", "install", "packages")),
))
ROOTS = tuple(sorted(FILES | DIRECTORIES))
REQUIRED = (FILES | DIRECTORIES) - {SWITCH + name for name in ("doc", "man", "sbin")}
MAX_BYTES = 4 * 1024**3
MAX_PACK_BYTES = 3 * 1024**3
MAX_ENTRY_BYTES = 128 * 1024**2
MAX_REPORT_BYTES = 4 * 1024**2
MAX_ENTRIES = 175_000
MAX_DIRECTORY_BYTES = 4096
ZIP_END = struct.Struct("<4s4H2LH")
REGULAR = (tarfile.REGTYPE, tarfile.AREGTYPE)
TAR_BLOCK = tarfile.BLOCKSIZE
TAR_END = bytes(TAR_BLOCK)


def validate_zip_directory(source):
    # Bound the directory before ZipFile reads it into memory. This handoff
    # contains one sub-4-GiB upload. The producer does not need ZIP64 or comments.
    total = source.seek(0, os.SEEK_END)
    if not ZIP_END.size <= total <= MAX_PACK_BYTES:
        raise ValueError("Unexpected cache ZIP size")
    start = total - ZIP_END.size
    source.seek(start)
    marker, disk, start_disk, local_count, count, size, offset, comment = ZIP_END.unpack(
        source.read(ZIP_END.size)
    )
    if (marker != b"PK\x05\x06" or disk or start_disk or local_count != 1 or count != 1
            or comment or not 0 < size <= MAX_DIRECTORY_BYTES or offset + size != start):
        raise ValueError("Unexpected cache ZIP directory")
    if start >= 20:
        source.seek(start - 20)
        if source.read(4) == b"PK\x06\x07":
            raise ValueError("ZIP64 cache directories are unsupported")
    return offset


def selected(name):
    return name in FILES or any(name == root or name.startswith(root + "/") for root in DIRECTORIES)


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
    regular = entry.type in REGULAR
    if (not selected(entry.name) or not (entry.isdir() or regular or entry.issym())
            or (entry.name in FILES and not regular)
            or (entry.name in DIRECTORIES and not entry.isdir())):
        raise ValueError(f"Unexpected cache entry {entry.name}")
    maximum = MAX_REPORT_BYTES if entry.name in REPORTS else MAX_ENTRY_BYTES
    if not 0 <= entry.size <= (maximum if regular else 0) or entry.sparse:
        raise ValueError(f"Unexpected cache entry size or sparse map: {entry.name}")
    if entry.issym():
        safe_alias(entry.name, entry.linkname)
    if entry.mode & ~0o777:
        raise ValueError(f"Unsupported cache permissions on {entry.name}")
    entry.uid = entry.gid = entry.mtime = 0
    entry.uname = entry.gname = ""
    return entry


def pack(directory, output):
    count = size = 0

    def file_mode(entry):
        nonlocal count, size
        entry.mode &= 0o7777
        normalize(entry)
        count += 1
        size += entry.size
        if count > MAX_ENTRIES or size > MAX_BYTES:
            raise ValueError("Oversized outgoing cache inventory")
        return entry

    with tarfile.open(output, "x:gz", compresslevel=3, format=tarfile.USTAR_FORMAT) as archive:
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
    if output.stat().st_size > MAX_PACK_BYTES:
        raise ValueError("Oversized outgoing cache archive")


def extract_tar(stream, staged, entries):
    size = 0
    while True:
        # Decode one header without letting the tarfile iterator follow
        # extension headers. Validate paths and sizes before staging any entry.
        header = stream.read(TAR_BLOCK)
        if header == TAR_END:
            # The second zero block and record padding end the USTAR stream.
            # Reading to EOF within this bound also verifies the gzip trailer.
            tail = stream.read(tarfile.RECORDSIZE + 1)
            if (not TAR_BLOCK <= len(tail) <= tarfile.RECORDSIZE
                    or len(tail) % TAR_BLOCK or any(tail)):
                raise ValueError("Invalid cache tar terminator")
            return
        entry = tarfile.TarInfo.frombuf(header, tarfile.ENCODING, "surrogateescape")
        if entry.type not in (*REGULAR, tarfile.DIRTYPE, tarfile.SYMTYPE):
            raise ValueError("Unexpected cache tar header (extension, sparse or special entry)")
        normalize(entry)
        size += entry.size
        if len(entries) >= MAX_ENTRIES or size > MAX_BYTES or entry.name in entries:
            raise ValueError("Duplicate or oversized cache inventory")
        target = staged / entry.name
        target.parent.mkdir(parents=True, exist_ok=True, mode=0o700)
        entries[entry.name] = entry
        if entry.isdir():
            target.mkdir(exist_ok=True, mode=0o700)
        elif entry.type in REGULAR:
            with target.open("xb") as output:
                remaining = entry.size
                while remaining:
                    chunk = stream.read(min(remaining, 1024**2))
                    if not chunk:
                        raise ValueError("Truncated cache tar entry")
                    output.write(chunk)
                    remaining -= len(chunk)
            target.chmod(entry.mode)
        padding = -entry.size % TAR_BLOCK
        if len(stream.read(padding)) != padding:
            raise ValueError("Truncated cache tar padding")


def hydrate(payload, directory):
    directory = directory.parent.resolve(strict=True) / directory.name
    if directory.exists() or directory.is_symlink():
        raise ValueError("Cache destination already exists")
    with tempfile.TemporaryDirectory(prefix="hydrate-", dir=directory.parent) as stage:
        staged = Path(stage) / "environment"
        staged.mkdir(mode=0o700)
        entries = {}
        with payload.open("rb") as source:
            directory_offset = validate_zip_directory(source)
            with zipfile.ZipFile(source) as zipped:
                members = zipped.infolist()
                if len(members) != 1:
                    raise ValueError("Unexpected cache ZIP inventory")
                member = members[0]
                if (member.filename != STEM or member.header_offset != 0
                        or not 0 < member.file_size <= MAX_PACK_BYTES
                        or not 0 < member.compress_size < directory_offset
                        or member.flag_bits & 1 or member.is_dir()
                        or stat.S_IFMT(member.external_attr >> 16) not in (0, stat.S_IFREG)
                        or member.compress_type not in (zipfile.ZIP_STORED, zipfile.ZIP_DEFLATED)):
                    raise ValueError("Unexpected cache ZIP payload")
                with zipped.open(member) as zipped_tar, gzip.GzipFile(fileobj=zipped_tar) as uncompressed:
                    extract_tar(uncompressed, staged, entries)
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
