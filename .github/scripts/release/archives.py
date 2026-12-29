"""Reproducible, single-member gzip archives for private release staging.

The caller owns stable, private input trees and destination parents. Only
accept our GNU tar subset. Never interpret extraction instructions or let a
tar reader follow extended headers, sparse maps, links or metadata overrides.
"""

import gzip
import hashlib
import io
from pathlib import Path
import re
import shutil
import stat
import tarfile
import zlib

MAX_COMPRESSED = 1 << 30
MAX_CONTENT = 3 << 30
MAX_ENTRIES = 100_000
MAX_METADATA = 128 << 20
MAX_PATH = 1023
CHUNK = 256 << 10
ZERO = bytes(512)


def _paths(*paths):
    if not all(isinstance(path, Path) for path in paths):
        raise ValueError("expected filesystem paths")


def _regular(info):
    if not stat.S_ISREG(info.st_mode) or info.st_nlink != 1:
        raise ValueError("expected a regular file with one link")
    return info.st_size


def size(path: Path) -> int:
    _paths(path)
    return _regular(path.lstat())


def digest(path: Path) -> str:
    size(path)
    with path.open("rb") as source:
        return hashlib.file_digest(source, "sha256").hexdigest()


def _epoch(value):
    if type(value) is not int or not 0 <= value < 2**32:
        raise ValueError("expected an unsigned 32-bit release epoch")


class _Tree:
    """Same path, metadata and resource checks going in and coming out."""

    def __init__(self):
        self.items = {}
        self.names = set()
        self.content = self.metadata = 0
        self.epoch = None

    def add(self, member):
        name, mode, size = member.name, member.mode, member.size
        parts = name.split("/")
        if (len(name) > MAX_PATH or len(parts) > 64 or not name.isascii()
                or not name.isprintable() or "\\" in name or ":" in name
                or any(not p or p in (".", "..") or len(p) > 255 or p.strip() != p
                       for p in parts)):
            raise ValueError("unsafe archive path")
        if name.lower() in self.names:
            raise ValueError("duplicate or case-aliased archive path")
        self.names.add(name.lower())
        parent = name.rpartition("/")[0]
        if parent and self.items.get(parent, {}).get("type") != "dir":
            raise ValueError("missing or non-directory archive parent")
        if member.type == tarfile.DIRTYPE and mode == 0o755 and size == 0:
            item = {"type": "dir", "mode": mode}
        elif member.type == tarfile.REGTYPE and mode in (0o644, 0o755) and size >= 0:
            item = {"type": "file", "mode": mode, "size": size}
        else:
            raise ValueError("invalid archive member type, mode or size")
        _epoch(member.mtime)
        if self.epoch is not None and self.epoch != member.mtime:
            raise ValueError("mixed archive epochs")
        self.epoch = member.mtime
        self.content += size
        if len(self.items) >= MAX_ENTRIES or self.content > MAX_CONTENT:
            raise ValueError("archive entry or content limit exceeded")
        canonical = tarfile.TarInfo(name)
        canonical.type, canonical.mode = member.type, mode
        canonical.size, canonical.mtime = size, member.mtime
        header = canonical.tobuf(tarfile.GNU_FORMAT, "ascii", "strict")
        self.metadata += len(header) + (-size % 512)
        if self.metadata > MAX_METADATA:
            raise ValueError("archive metadata limit exceeded")
        self.items[name] = item
        return header

    def finish(self):
        exe = self.items.get("bin/repoconductor")
        if not exe or exe["type"] != "file" or exe["mode"] != 0o755 or not exe["size"]:
            raise ValueError("missing or empty executable bin/repoconductor")
        return self.items


def validate_inventory(items: dict) -> None:
    """Apply the archive's names, types and bounds to a retained tree record."""
    if type(items) is not dict or len(items) > MAX_ENTRIES or any(type(k) is not str for k in items):
        raise ValueError("invalid inventory")
    tree = _Tree()
    for name in sorted(items):
        item = items[name]
        if type(item) is not dict or type(item.get("mode")) is not int:
            raise ValueError("invalid inventory member")
        member = tarfile.TarInfo(name)
        member.mode = item["mode"]
        if item.get("type") == "dir" and set(item) == {"type", "mode"}:
            member.type = tarfile.DIRTYPE
        elif item.get("type") == "file" and set(item) == {"type", "mode", "size", "sha256"}:
            if (type(item["size"]) is not int or type(item["sha256"]) is not str
                    or not re.fullmatch("[a-f0-9]{64}", item["sha256"])):
                raise ValueError("invalid inventory file")
            member.size = item["size"]
        else:
            raise ValueError("invalid inventory member type or fields")
        tree.add(member)
    tree.finish()


def _copy(source, output, item):
    remaining = item["size"]
    checksum = hashlib.sha256()
    while remaining:
        block = source.read(min(remaining, CHUNK))
        if not block:
            raise ValueError("truncated release file")
        remaining -= len(block)
        checksum.update(block)
        if output is not None:
            output.write(block)
    item["sha256"] = checksum.hexdigest()


def _scan(root, epoch, output):
    tree = _Tree()

    def visit(directory):
        for path in sorted(directory.iterdir()):
            info = path.lstat()
            name = path.relative_to(root).as_posix()
            member = tarfile.TarInfo(name)
            member.mode, member.mtime = stat.S_IMODE(info.st_mode), epoch
            if stat.S_ISDIR(info.st_mode):
                member.type = tarfile.DIRTYPE
            else:
                member.size = _regular(info)
            header = tree.add(member)
            if output is not None:
                output.write(header)
            if member.isdir():
                visit(path)
            else:
                with path.open("rb") as source:
                    _copy(source, output, tree.items[name])
                    if source.read(1):
                        raise ValueError("release file grew during packing")
                if output is not None:
                    output.write(bytes(-member.size % 512))

    if not stat.S_ISDIR(root.lstat().st_mode):
        raise ValueError("expected a release directory")
    visit(root)
    return tree.finish()


def inventory(root: Path) -> dict:
    _paths(root)
    return _scan(root, 0, None)


class _Output(io.BufferedWriter):
    def write(self, data):
        if self.tell() + len(data) > MAX_COMPRESSED:
            raise ValueError("compressed archive limit exceeded")
        return super().write(data)


def pack(root: Path, destination: Path, epoch: int) -> dict:
    _paths(root, destination)
    _epoch(epoch)
    # resolve() alone preserves alternate case spellings on Darwin.
    parent = destination.parent.resolve(strict=True)
    if any(directory.samefile(root) for directory in (parent, *parent.parents)):
        raise ValueError("archive output inside release tree")
    raw = destination.open("xb", buffering=0)
    try:
        with raw, _Output(raw) as sink:
            with gzip.GzipFile("", "wb", fileobj=sink, mtime=epoch, compresslevel=6) as output:
                items = _scan(root, epoch, output)
                output.write(ZERO + ZERO)
        return items
    except BaseException:
        destination.unlink()
        raise


class _Gzip(io.RawIOBase):
    """Hash the consumed bytes and reject concatenation or ignored tails."""

    def __init__(self, source):
        self.source = source
        self.decoder = zlib.decompressobj(wbits=31)
        self.checksum = hashlib.sha256()

    def readable(self):
        return True

    def readinto(self, buffer):
        while not self.decoder.eof:
            block = self.decoder.unconsumed_tail
            if not block:
                block = self.source.read(CHUNK)
                if not block:
                    raise ValueError("truncated gzip stream")
                self.checksum.update(block)
            try:
                data = self.decoder.decompress(block, len(buffer))
            except zlib.error as exc:
                raise ValueError("invalid gzip stream") from exc
            if data:
                buffer[:len(data)] = data
                return len(data)
        if self.decoder.unused_data or self.source.read(1):
            raise ValueError("trailing gzip data")
        return 0


def _parse(block):
    try:
        return tarfile.TarInfo.frombuf(block, "ascii", "strict")
    except tarfile.HeaderError as exc:
        raise ValueError("invalid tar header") from exc


def _extract(source, destination):
    tree = _Tree()
    while (header := source.read(512)) != ZERO:
        member = _parse(header)
        if member.type == tarfile.GNUTYPE_LONGNAME:
            # At most one bounded GNU name payload and one ordinary header.
            if not 1 <= member.size <= MAX_PATH + 2:
                raise ValueError("bad long name size")
            data = source.read(member.size + (-member.size % 512))
            block = source.read(512)
            header += data + block
            member = _parse(block)
            name = data.partition(b"\0")[0].decode("ascii")
            member.name = name.removesuffix("/") if member.isdir() else name
        if tree.add(member) != header:
            raise ValueError("noncanonical tar header")
        path = destination / member.name
        if member.isdir():
            path.mkdir()
        else:
            with path.open("xb") as output:
                _copy(source, output, tree.items[member.name])
            padding = -member.size % 512
            if source.read(padding) != bytes(padding):
                raise ValueError("invalid tar padding")
        path.chmod(member.mode)
    if source.read(512) != ZERO or source.read(1):
        raise ValueError("invalid tar terminator or trailing data")
    return tree.finish()


def unpack(archive: Path, destination: Path, expected_sha256: str) -> dict:
    _paths(archive, destination)
    if type(expected_sha256) is not str or not re.fullmatch("[a-f0-9]{64}", expected_sha256):
        raise ValueError("expected lowercase SHA-256")
    if _regular(archive.lstat()) > MAX_COMPRESSED:
        raise ValueError("compressed archive limit exceeded")
    # Refuse the wrong input before creating anything. The second check
    # below also binds the result to the stream actually decompressed.
    if digest(archive) != expected_sha256:
        raise ValueError("archive SHA-256 mismatch")
    destination.mkdir(mode=0o700)
    try:
        destination.chmod(0o700)
        with archive.open("rb") as raw:
            if raw.peek(4)[:4] != b"\x1f\x8b\x08\x00":
                raise ValueError("expected gzip without optional fields")
            decoder = _Gzip(raw)
            with io.BufferedReader(decoder, CHUNK) as source:
                items = _extract(source, destination)
            if decoder.checksum.hexdigest() != expected_sha256:
                raise ValueError("archive SHA-256 mismatch")
        return items
    except BaseException:
        shutil.rmtree(destination)
        raise
