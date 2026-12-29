"""The distributed recipe must consume the exact kit in a fresh private root."""

import hashlib
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import rebuild
import targets


class Recipe(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name).resolve()
        self.cache, self.build = self.root / "tools", self.root / "build"
        self.target = targets.native(targets.platform.system(), targets.platform.machine())

    def test_required_tools(self):
        for target in targets.TARGETS:
            names = rebuild.tools(target, "relink")
            self.assertEqual(len([s for s in names if s.startswith("ghc-")]), 1)
            self.assertEqual(len([s for s in names if s.startswith("cabal-install-")]), 1)
            self.assertEqual(len(names), 2 if target == "macos-arm64" else 3)
            self.assertTrue(names < rebuild.tools(target, "all"))
            self.assertEqual(rebuild.tools(target, "gmp"), set())

    def test_private_work_directory(self):
        rebuild.fresh(self.build, self.root / "kit")
        self.assertEqual(self.build.stat().st_mode & 0o777, 0o700)
        invalid = [self.build, self.root / "two words", self.root / "kit", Path("relative")]
        for path in invalid:
            with self.assertRaises((ValueError, FileExistsError)):
                rebuild.fresh(path, self.root / "kit")
        other = self.root / "public"
        other.mkdir(mode=0o755)
        other.chmod(0o755)
        with self.assertRaises(ValueError):
            rebuild.fresh(other / "work", self.root / "kit")

    def test_verified_input_selection(self):
        kit = self.root / "kit"
        kit.mkdir()
        (kit / "archives").mkdir()
        self.cache.mkdir()
        digest = hashlib.sha256(b"untouched").hexdigest()
        pins = {"ghc-a": {"kind":"tool","sha256":digest},
                "x": {"kind":"haskell","sha256":digest}, "unused": {"kind":"native","sha256":"0"*64},
                rebuild.gmp.SOURCE: {"kind":"native","sha256":digest}}
        for name in ("ghc-a", "x", rebuild.gmp.SOURCE):
            folder = self.cache if name=="ghc-a" else kit / "archives"
            (folder / name).write_bytes(b"untouched")
        with patch.object(rebuild.sources, "lock", return_value=pins):
            rebuild.inputs(kit, self.cache, self.build, self.target, "relink")
            self.assertEqual({p.name for p in self.build.iterdir()}, {"ghc-a", "x", rebuild.gmp.SOURCE})
            (kit / "archives/x").write_bytes(b"replaced")
            with self.assertRaisesRegex(ValueError, "source digest"):
                rebuild.inputs(kit, self.cache, self.root / "bad", self.target, "relink")

    def test_cli_missing_and_invalid_environment(self):
        for raw in (None, b"{}", b"\xff", b'{"epoch":true}', b'{"epoch":-1}', b'{"epoch":NaN}'):
            kit = self.root / "copy"
            script = kit / "scripts"
            script.mkdir(parents=True, exist_ok=True)
            origin = Path(rebuild.__file__).parent
            for name in rebuild.RECIPES:
                (script / name).write_bytes((origin / name).read_bytes())
            if raw is not None:
                (kit / "build.json").write_bytes(raw)
            result = subprocess.run([sys.executable, "-IBS", script / "rebuild.py", "gmp", self.build],
                                    capture_output=True, timeout=5)
            self.assertNotEqual(result.returncode, 0)
            self.assertFalse(self.build.exists())
            self.assertIn(b"invalid source kit", result.stderr)


if __name__ == "__main__":
    unittest.main()
