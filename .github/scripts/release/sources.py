"""Acquire once, verify again where each source is consumed.

The repository lock covers upstream release digests including the initial
Hackage .cabal metadata inside each archive. The offline build accepts no
other package repository or Cabal revision. Source archives can have links;
the final executable archives use the stricter format in archives.py.
"""

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys
import tarfile
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parent))
import targets

LOCK = Path(__file__).with_name("sources.json")
LOCK_SHA256 = "b010477605910768f259b887662a0af99ce7dcb20f31ea0656750c1dd8c81a6e"
MAX_DOWNLOAD = 450 * 1024**2


def lock(target):
    if type(target) is not str or target not in targets.TARGETS:
        raise ValueError("unknown target")
    raw = LOCK.read_bytes()
    if hashlib.sha256(raw).hexdigest() != LOCK_SHA256:
        raise ValueError("unreviewed source lock")
    result = {}
    for name, spec in json.loads(raw).items():
        if (not re.fullmatch(r"[a-zA-Z0-9._+-]+\.tar\.(gz|xz|bz2)", name)
                or set(spec) != {"kind", "url", "scope", "sha256"}
                or not re.fullmatch("[0-9a-f]{64}", spec["sha256"])
                or not spec["url"].startswith("https://")
                or spec["kind"] not in {"haskell", "native", "boot", "tool", "reference"}
                or spec["scope"] not in {"all", "linux", *targets.TARGETS}):
            raise ValueError("invalid source lock entry")
        if spec["scope"] in {"all", target, target.partition("-")[0]}:
            result[name] = spec
    return result


def verified(path, sha256):
    info = path.lstat()
    if not stat.S_ISREG(info.st_mode) or not 0 < info.st_size <= MAX_DOWNLOAD:
        raise ValueError(f"invalid source file {path.name}")
    with path.open("rb") as f:
        if hashlib.file_digest(f, "sha256").hexdigest() != sha256:
            raise ValueError(f"source digest mismatch: {path.name}")


def fetch(target, directory, *, names=None):
    """Use a private per-build directory, never a shared build cache."""
    directory.mkdir(mode=0o700, exist_ok=True)
    if directory.is_symlink() or not directory.is_dir():
        raise ValueError("invalid input directory")
    selected = lock(target)
    if names is not None:
        if not names or not set(names) <= selected.keys():
            raise ValueError("unapproved download selection")
        selected = {name: selected[name] for name in sorted(set(names))}
    for name, spec in selected.items():
        download(name, spec, directory)


def download(name, spec, directory):
    """Acquire one entry of an authenticated lock in a stable private directory."""
    if type(name) is not str or not re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9._+-]+", name):
        raise ValueError("invalid pinned download")
    final = directory / name
    if final.exists() or final.is_symlink():
        verified(final, spec["sha256"])
        return
    if not isinstance(spec.get("url"), str) or not spec["url"].startswith("https://"):
        raise ValueError("invalid pinned download URL")
    with tempfile.TemporaryDirectory(dir=directory) as work:
        part = Path(work) / name
        subprocess.run(
            ["/usr/bin/curl", "-q", "--fail", "--silent", "--show-error", "--location",
             "--proto", "=https", "--proto-redir", "=https", "--max-redirs", "4",
             "--connect-timeout", "15", "--max-time", "180", "--max-filesize",
             str(MAX_DOWNLOAD), "--output", name, spec["url"]],
            check=True, timeout=185, cwd=work, stdin=subprocess.DEVNULL,
            env={"HOME": work, "TMPDIR": work, "PATH": "/usr/bin:/bin", "LC_ALL": "C"})
        verified(part, spec["sha256"])
        final.hardlink_to(part)


def extract(path: Path, destination: Path, sha256: str) -> None:
    """Extract authenticated upstream inputs into a new private directory."""
    verified(path, sha256)
    destination.mkdir(mode=0o700)
    try:
        root = destination.resolve(strict=True)
        seen = set()
        total = 0
        with tarfile.open(path, "r:*") as stream:
            for entry in stream:
                name = Path(entry.name)
                if (name.is_absolute() or ".." in name.parts or name in seen
                        or not (entry.isfile() or entry.isdir() or entry.issym() or entry.islnk())
                        or entry.size < 0 or len(seen) >= 250_000):
                    raise ValueError("invalid upstream member")
                seen.add(name)
                total += entry.size
                if total > 8 * 1024**3:
                    raise ValueError("upstream archive too large")
                out = root / name
                if out.resolve() != out:
                    raise ValueError("upstream member traverses a link")
                if entry.isdir():
                    out.mkdir(parents=True, exist_ok=True)
                    continue
                out.parent.mkdir(parents=True, exist_ok=True)
                if entry.issym() or entry.islnk():
                    link = Path(entry.linkname)
                    ref = (out.parent if entry.issym() else root) / link
                    if link.is_absolute() or not ref.resolve().is_relative_to(root):
                        raise ValueError("upstream link escapes the extraction root")
                    if entry.issym():
                        out.symlink_to(link)
                        continue
                    if (link not in seen or ".." in link.parts or ref.resolve() != ref
                            or not stat.S_ISREG(ref.lstat().st_mode)):
                        raise ValueError("unknown upstream hard link target")
                    # Materialize a tar hard link as an ordinary file. This
                    # preserves the declared containers/LICENSE path and bytes.
                    total += ref.stat().st_size
                    if total > 8 * 1024**3:
                        raise ValueError("upstream archive too large")
                    source = ref.open("rb")
                    mode = ref.stat().st_mode
                else:
                    source = stream.extractfile(entry)
                    mode = entry.mode
                with source, out.open("xb") as dest:
                    shutil.copyfileobj(source, dest)
                out.chmod(0o755 if mode & 0o111 else 0o644)
                # Preserve the upstream ordering of generator inputs and
                # generated files, independent of extraction speed.
                os.utime(out, (entry.mtime, entry.mtime))
        if not seen or any(p.is_symlink() and not p.resolve().is_relative_to(root)
                           for p in root.rglob("*")):
            raise ValueError("empty or invalid upstream archive")
    except BaseException:
        shutil.rmtree(destination)
        raise


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    for action in ("list", "fetch"):
        sub = commands.add_parser(action)
        sub.add_argument("target", choices=targets.TARGETS)
        if action == "fetch":
            sub.add_argument("directory", type=Path)
    args = parser.parse_args()
    if args.command == "list":
        print(json.dumps(lock(args.target), sort_keys=True))
    else:
        fetch(args.target, args.directory)


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, subprocess.SubprocessError) as error:
        sys.exit(f"release inputs failed: {error}")
