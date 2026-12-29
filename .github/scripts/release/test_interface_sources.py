"""Small private fixtures for the pinned Unix source boundary."""

import copy
import hashlib
import io
from pathlib import Path
import tarfile
import tempfile
import unittest
from unittest.mock import patch

import identity
import interface_sources as boundary


def digest(data):
    return hashlib.sha256(data).hexdigest()


def write(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(data)
    path.chmod(0o644)


def bundle(path, name, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    with tarfile.open(path, "w:gz") as archive:
        entry = tarfile.TarInfo(name)
        entry.size = len(data)
        archive.addfile(entry, io.BytesIO(data))
    path.chmod(0o644)
    return digest(path.read_bytes())


class SourceEdges(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        home = Path(temp.name).resolve()
        self.tree = home / "tree"
        self.kit = self.tree / "licenses/source"
        self.source = "unix/System/Posix.hs"
        self.raw = b"module System.Posix (\n  module System.Posix.DynamicLinker\n) where\n"
        self.ghc = home / boundary.BOOT
        self.archive = self.kit / "archives/lib.tar.gz"
        self.pins = {
            boundary.BOOT: dict(kind="boot", sha256=bundle(self.ghc, boundary.BASE + self.source, self.raw)),
            self.archive.name: dict(kind="haskell", sha256=bundle(self.archive, "lib/Example.hs", b"module Example where")),
        }
        self.project = self.kit / "project"
        self.script = self.kit / "scripts/build.py"
        self.notice = self.tree / "licenses/credits.json"
        write(self.kit / "build.json", identity.encode(dict(target="macos-arm64", epoch=1, tag="v2.0.0")))
        write(self.project / "app/A.hs", b"module A where")
        write(self.project / "LICENSE", b"fixture")
        write(self.project / "CHANGELOG.md", b"fixture")
        write(self.script, b"fixture")
        write(home / "build.py", b"fixture")
        write(self.notice, b'["GModule.chs"]')
        for path in self.tree.rglob("*"):
            if path.is_dir():
                path.chmod(0o755)
        self.enterContext(patch.multiple(
            boundary, HERE=home, ANCHORS={self.source: digest(self.raw)},
            FACTS={self.source: [(2, 2, "reexport", "System.Posix.DynamicLinker")]},
            PROJECT=digest(identity.encode({"app/A.hs": digest(b"module A where")})),
            SCRIPTS=digest(identity.encode({"build.py": digest(b"fixture")})),
            RECIPES=("build.py",)))
        self.enterContext(patch.object(boundary, "_credits", return_value={"credits.json": digest(self.notice.read_bytes())}))
        self.enterContext(patch.object(boundary.sources, "lock", return_value=self.pins))

    def test_roundtrip_and_closed_projection(self):
        value = boundary.collect(self.ghc, self.tree)
        self.ghc.unlink()
        self.assertEqual(boundary.validate(identity.decode(identity.encode(value)), self.tree), "macos-arm64")
        for path, change in (
                (("schema",), True), (("ghc", "files", boundary.BASE + self.source), "d"*64),
                (("ghc", "facts", boundary.BASE + self.source), []),
                (("delivery", "archives"), {}), (("target",), "linux-x64")):
            malformed = copy.deepcopy(value)
            node = malformed
            for key in path[:-1]:
                node = node[key]
            node[path[-1]] = change
            with self.subTest(path=path), self.assertRaisesRegex(ValueError, "source evidence"):
                boundary.validate(malformed, self.tree)

    def test_edited_or_relocated_boot_sources(self):
        for name, body in ((self.source, self.raw.replace(b"Linker", b"Other")),
                           ("unix/Other.hs", self.raw)):
            self.pins[boundary.BOOT]["sha256"] = bundle(self.ghc, boundary.BASE + name, body)
            with self.assertRaisesRegex(ValueError, "boot source|upstream material"):
                boundary.collect(self.ghc, self.tree)

    def test_changed_marker_cannot_hide_in_a_different_file(self):
        value = boundary.collect(self.ghc, self.tree)
        for file, body, reason in (
                (self.notice, b'["GModule.chs","added"]', "credit"),
                (self.project / "app/A.hs", b"module A where\ncopy = 2", "project"),
                (self.project / "LICENSE", b"GModule.chs", "sensitive"),
                (self.script, b"different recipe", "recipe"),
                (self.kit / "renamed", b"hidden", "kit"),
                (self.kit / "archives/hidden", b"hidden", "archive")):
            previous = file.read_bytes() if file.exists() else None
            write(file, body)
            with self.subTest(file=file), self.assertRaisesRegex(ValueError, reason):
                boundary.validate(value, self.tree)
            if previous is None:
                file.unlink()
            else:
                write(file, previous)

    def test_changed_archive_and_copied_member_with_rewritten_pin(self):
        value = boundary.collect(self.ghc, self.tree)
        new = bundle(self.archive, "lib/harmless.txt", b"packRTLDFlags flags")
        with self.assertRaisesRegex(ValueError, "archive"):
            boundary.validate(value, self.tree)
        self.pins[self.archive.name]["sha256"] = new
        with self.assertRaisesRegex(ValueError, "sensitive"):
            boundary.collect(self.ghc, self.tree)


if __name__ == "__main__":
    unittest.main()
