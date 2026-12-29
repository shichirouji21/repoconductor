"""Public inputs are checked locally here. Tests never contact upstream."""
import hashlib
import io
import json
from pathlib import Path
import subprocess
import sys
import tarfile
import tempfile
import unittest
from unittest.mock import patch

import sources
from targets import TARGETS


class Sources(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name)

    def test_selection(self):
        for target in TARGETS:
            locked = sources.lock(target)
            self.assertEqual(len([s for s in locked.values() if s["kind"] == "haskell"]), 14)
            self.assertEqual(len([s for s in locked if s.startswith("ghc-")]), 2)
            self.assertIn("openssh-10.6p2.tar.gz", locked)
            linux = target.startswith("linux-")
            for prefix in ("p11-kit-", "keyutils-", "gnutls-", "curl-", "eudev-"):
                self.assertEqual(any(n.startswith(prefix) for n in locked), linux)
        with self.assertRaises(ValueError):
            sources.lock("macos-x64")

    def test_changed_anchor(self):
        local = self.root / "sources.json"
        raw = sources.LOCK.read_bytes()
        for bad in (raw + b"\n", raw[:-1], b"\xff", b"{}", raw.replace(b"linux", b"other")):
            local.write_bytes(bad)
            with patch.object(sources, "LOCK", local), self.assertRaisesRegex(ValueError, "source lock"):
                sources.lock("linux-arm64")

    def archive(self, members):
        p = self.root / "example-1.tar.gz"
        with tarfile.open(p, "w:gz") as archive:
            for name, kind, value in members:
                info = tarfile.TarInfo(name)
                info.type = kind
                if kind in (tarfile.SYMTYPE, tarfile.LNKTYPE):
                    info.linkname = value
                    archive.addfile(info)
                else:
                    info.size = len(value)
                    archive.addfile(info, io.BytesIO(value))
        return p, hashlib.sha256(p.read_bytes()).hexdigest()

    def test_checked_sources_and_links(self):
        p, digest = self.archive([("example-1/legal", tarfile.REGTYPE, b"copyright"),
                                  ("example-1/file", tarfile.LNKTYPE, "example-1/legal"),
                                  ("example-1/relative", tarfile.SYMTYPE, "legal")])
        output = self.root / "out"
        with self.assertRaisesRegex(ValueError, "source digest"):
            sources.extract(p, output, "0"*64)
        self.assertFalse(output.exists())
        sources.extract(p, output, digest)
        file = output / "example-1/file"
        self.assertEqual(file.read_bytes(), b"copyright")
        self.assertEqual(file.stat().st_nlink, 1)
        self.assertEqual((output / "example-1/relative").resolve(), output / "example-1/legal")
        with self.assertRaises(OSError):
            sources.extract(p, output, digest)

    def test_bad_member(self):
        for item in (("../outside", tarfile.REGTYPE, b"x"), ("/bad", tarfile.REGTYPE, b"x"),
                     ("root/link", tarfile.SYMTYPE, "../../wrong"),
                     ("root/link", tarfile.LNKTYPE, "../wrong"),
                     ("root/item", tarfile.FIFOTYPE, b""), ("root/file", tarfile.REGTYPE, b"other")):
            p, digest = self.archive([("root/file", tarfile.REGTYPE, b"ok"), item])
            dest = self.root / "bad"
            with self.assertRaises(ValueError):
                sources.extract(p, dest, digest)
            self.assertFalse(dest.exists())

    def test_bad_input_never_reused(self):
        directory = self.root / "pinned"
        directory.mkdir()
        (directory/"upstream").write_bytes(b"partial")
        with patch.object(sources, "lock", return_value={"upstream":{"sha256":"a"*64}}), \
                patch.object(subprocess, "run", side_effect=AssertionError("unexpected network")):
            with self.assertRaisesRegex(ValueError, "source digest"):
                sources.fetch("linux-arm64", directory)

    def test_selection_as_command(self):
        for target in [*TARGETS, "windows-x64"]:
            p = subprocess.run([sys.executable, "-IBS", sources.__file__, "list", target],
                               capture_output=True, timeout=5)
            if target in TARGETS:
                self.assertEqual(p.returncode, 0)
                self.assertEqual(json.loads(p.stdout), sources.lock(target))
            else:
                self.assertNotEqual(p.returncode, 0)
                self.assertFalse(p.stdout)


if __name__ == "__main__":
    unittest.main()
