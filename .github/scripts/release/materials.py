"""Build notices and a source kit from pristine, authenticated inputs.

The verifier in provenance.py follows a separate path from the archive and
the reviewed evidence. This collector cannot authorize distribution.
"""

import hashlib
import json
from pathlib import Path
import re
import shutil
import stat
import tarfile

import archives
import embedded
from gmp import need
import hs_notices
import identity
import native
import native_notices
import rebuild
import references
import sources


HERE = Path(__file__).resolve().parent
TABLES = {"native": "native_components.json", "haskell": "hs_components.json",
          "embedded": "embedded.json", "references": "references.json"}
BOOT = "ghc-9.10.3-src.tar.xz"
GHC = "ghc-9.10.3/"
PROJECT = ("repoconductor.cabal", "CHANGELOG.md", "LICENSE")


def tables():
    return {key: json.loads((HERE / name).read_bytes()) for key, name in TABLES.items()}


def prep_refs(target, directory):
    directory.mkdir(mode=0o700)
    for name, spec in references.lock(target).items():
        sources.download(name, spec, directory)


def selection(path, digest, output, wanted):
    """Materialize only the selected evidence from a source-only archive.

    GHC includes an unrelated test tree with case aliases. That tree is
    neither built nor copied. Resolve declared tar hard links to earlier,
    selected regular files. Do not copy symlinks or metadata from the archive.
    """
    sources.verified(path, digest)
    need(output.is_dir() and output.resolve() == output, "unsafe evidence destination")
    for name in wanted:
        p = Path(name)
        need(name and p.parts and not p.is_absolute() and ".." not in p.parts
             and p.as_posix() == name, "unsafe evidence path")
    digests = {}
    with tarfile.open(path, "r|*") as archive:
        for member in archive:
            name = member.name
            if name not in wanted:
                continue
            file = output / name
            need(file.resolve() == file and not file.exists() and name not in digests,
                 "unsafe duplicate or linked evidence file")
            file.parent.mkdir(parents=True, exist_ok=True)
            if member.islnk():
                need(member.linkname in digests, "unexpected link in evidence")
                native.install(output / member.linkname, file, 0o644)
            else:
                need(member.isfile() and 0 < member.size <= 32 << 20, "unsafe evidence member")
                with archive.extractfile(member) as src, file.open("xb") as dest:
                    shutil.copyfileobj(src, dest)
            digests[name] = archives.digest(file)
    need(digests.keys() == wanted, "missing upstream evidence")
    return digests


def boot_evidence(rows):
    wanted = set()
    for entry in rows["haskell"]["packages"].values():
        for key in ("declaration", "notice", "actual_member"):
            if entry.get(key, "").startswith(GHC):
                wanted.add(entry[key])
    for entry in rows["embedded"].values():
        if entry["archive"] == BOOT:
            wanted.update(entry["root"] + "/" + n for n in entry["files"])
    for entry in rows["references"]["origins"].values():
        wanted.update(n for n in entry["sources"] if n.startswith(GHC))
    return wanted


def evidence(root, target):
    """Native sources are already under pristine/. Keep build changes separate."""
    directory = root / "pristine"
    pins = sources.lock(target)
    selection(root / "inputs" / BOOT, pins[BOOT]["sha256"], directory, boot_evidence(tables()))
    for name, pin in pins.items():
        if pin["kind"] not in ("haskell", "reference"):
            continue
        unpack = root / "unpacking"
        sources.extract(root / "inputs" / name, unpack, pin["sha256"])
        package, = unpack.iterdir()
        need(package.is_dir() and not package.is_symlink() and package.name == name.split(".tar.")[0],
             "unexpected source directory")
        package.rename(directory / package.name)
        unpack.rmdir()
    folder = directory / "references"
    for name, pin in references.lock(target).items():
        file = root / "references" / name
        sources.verified(file, pin["sha256"])
        native.install(file, folder / name, 0o644)
    return directory


def _write(path, blob):
    need(blob, "empty package material")
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("xb") as stream:
        stream.write(blob)
    path.chmod(0o644)


def project_files(source):
    for name in PROJECT:
        yield name
    for part in ("app", "test"):
        for path in sorted((source / part).rglob("*")):
            need(not path.is_symlink(), "linked project source")
            if path.is_file():
                need(path.suffix in (".c", ".hs"), "unexpected project source")
                yield path.relative_to(source).as_posix()


def supply(root, target, tag, epoch, plan):
    """Assemble deterministic materials. The build host and run IDs stay outside."""
    upstream = root / "pristine"
    directory = root / "stage/licenses"
    directory.mkdir()
    kit = directory / "source"
    data = {"target": target, "tag": tag, "epoch": epoch}
    _write(kit / "build.json", identity.encode(data))
    for name in rebuild.RECIPES:
        native.install(HERE / name, kit / "scripts" / name, 0o644)
    for name in project_files(root / "source"):
        native.install(root / "source" / name, kit / "project" / name, 0o644)
    for name in ("NOTICE.md", "REBUILD.md", *TABLES.values(), "credits.json"):
        native.install(HERE / name, directory / name, 0o644)
    native.install(root / "source/LICENSE", directory / "RepoConductor.LICENSE", 0o644)
    for name, pin in sources.lock(target).items():
        if pin["kind"] in ("haskell", "native"):
            file = root / "inputs" / name
            sources.verified(file, pin["sha256"])
            native.install(file, kit / "archives" / name, 0o644)
    for notices in (hs_notices.collect(upstream, plan), embedded.collect(upstream, target),
                    native_notices.collect(upstream, target), references.collect(upstream, target)):
        for path, data in notices.items():
            _write(directory / path, data)
    # Include the upstream template generator licences for source recipients.
    for name in ("alex-3.5.4.2", "happy-2.1.7"):
        native.install(upstream / name / "LICENSE", directory / "generators" / name / "LICENSE", 0o644)
    for folder in directory.rglob("*"):
        if folder.is_dir():
            folder.chmod(0o755)
    directory.chmod(0o755)
