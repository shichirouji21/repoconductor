"""Private mutation checks exercise the same paths used by native builds."""

import os
from pathlib import Path
import tempfile
import unittest
from unittest.mock import Mock

import archives
import package
import provenance
import test_bundle


class Packaging(unittest.TestCase):
    def setUp(self):
        self.bundle = test_bundle.BundleTests("test_round_trip")
        self.bundle.setUp()
        self.addCleanup(self.bundle.doCleanups)
        self.root = self.bundle.root
        self.row = self.bundle.rows[0]
        self.tree = self.root / self.row["target"]

    def test_native_mutations(self):
        before = archives.inventory(self.tree)
        cases = package.corruption(self.tree, self.row["target"], self.bundle.assets / self.row["asset"],
                                   self.bundle.scratch)
        self.assertIn("wrong CPU", cases)
        self.assertIn("right version, wrong program", cases)
        self.assertIn("forged checksum", cases)
        self.assertIn("tar traversal", cases)
        self.assertIn("missing Git helper", cases)
        self.assertEqual(archives.inventory(self.tree), before)

    def test_expected_reason_required(self):
        def unrelated():
            raise ValueError("unrelated")
        for operation in (unrelated, lambda:True):
            with self.assertRaises(ValueError):
                package.reject({}, "fixture", "expected reason", operation)

    def test_unavailable_build(self):
        files = []
        for name in ("source", "ghc", "dist", "cabal"):
            folder = self.root / name
            folder.mkdir()
            path = folder / "test"
            path.write_bytes(b"present")
            files.append(path)
        retained = self.root / "verification"
        retained.mkdir()
        with self.assertRaisesRegex(ValueError, "control"):
            with package.unavailable(self.root, retained, Mock()):
                self.assertTrue(all(not f.exists() for f in files))
                self.assertTrue(retained.is_dir())
                raise ValueError("control")
        for path in files:
            self.assertEqual(path.read_bytes(), b"present")

    def test_source_material_mutations(self):
        files = self.tree / "licenses"
        for name in ("haskell/bytestring/LICENSE", "haskell/rts/LICENSE", "native/git/ATTRIBUTIONS.txt",
                     "source/scripts/rebuild.py", "source/archives/git-2.56.1.tar.xz", "embedded/rts/ATTRIBUTIONS.txt",
                     "native/openssh/LICENCE", "REBUILD.md"):
            path = files / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(name)
            path.chmod(0o644)
        # Match the packaged directory modes even under a private umask.
        for directory in files.rglob("*"):
            if directory.is_dir():
                directory.chmod(0o755)
        expected = provenance._tree(files)
        report = package.material_mutations(files, expected)
        self.assertIn("compiler licence for bytestring", report)
        self.assertIn("missing relink implementation", report)
        self.assertIn("removed source", report)
        self.assertIn("changed source", report)
        provenance.compare(files, expected)

    def test_unsettled_owner_cannot_restore_over_active_work(self):
        for name in ("source", "ghc", "dist", "cabal"):
            (self.root / name).mkdir()
        retained = self.root / "verification"
        retained.mkdir()
        owner = Mock()
        owner.idle.side_effect = [None,ValueError("pending worker")]
        with self.assertRaisesRegex(ValueError,"pending worker"):
            with package.unavailable(self.root,retained,owner):
                self.assertFalse((self.root / "source").exists())
        self.assertTrue((retained / "unavailable/source").is_dir())
        self.assertFalse((self.root / "source").exists())

    def test_recreated_directory_is_not_overwritten(self):
        for name in ("source", "ghc", "dist", "cabal"):
            (self.root / name).mkdir()
        retained = self.root / "verification"
        retained.mkdir()
        with self.assertRaisesRegex(ValueError, "unexpected recreation"):
            with package.unavailable(self.root, retained, Mock()):
                (self.root / "source").mkdir()
                (self.root / "source/other").write_bytes(b"other")
        self.assertEqual((self.root / "source/other").read_bytes(), b"other")
        self.assertTrue((retained / "unavailable/source").is_dir())


if __name__ == "__main__":
    unittest.main()
