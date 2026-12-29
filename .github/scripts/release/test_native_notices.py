"""Offline tests using private, deliberately tiny synthetic upstream trees."""

import hashlib
import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import native_notices as native


def write(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(data)
    return hashlib.sha256(data).hexdigest()


class RegistryTests(unittest.TestCase):
    def test_committed_inputs(self):
        reviewed = native._policy()
        self.assertIn("COPYING.LESSERv3", reviewed["gmp"]["documents"])
        self.assertIn("COPYINGv3", reviewed["gmp"]["documents"])
        self.assertIn("LGPL-2.1", reviewed["git"]["documents"])
        self.assertIn("src/LICENSE.chromium", reviewed["libpsl"]["documents"])
        self.assertIn("src/lib/krb5/unicode/UCD-Terms", reviewed["krb5"]["documents"])
        self.assertEqual(len(reviewed), 23)


class NativeTests(unittest.TestCase):
    def setUp(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        self.base = Path(private.name)
        self.files = self.base / "licenses"
        self.sources = self.base / "sources"
        self.rules = {"git": ("COPYING LGPL-2.1", "lib", "templates/description"),
                      "libpsl": ("LICENSE src/LICENSE.chromium", "src", "")}
        self.enterContext(patch.multiple(native, RULES=self.rules, EXCERPTS={"git": {"lib/a.c": [(1, 3)]}},
                                         LOCK=self.base / "sources.json", REGISTRY=self.base / "registry.json"))
        self.source = self.sources / "git-1/lib/a.c"
        write(self.source, b"/*\n * Copyright A\n */\nint x;\n")
        write(self.sources / "git-1/lib/b.h", b"/* SPDX-License-Identifier: MIT */\n")
        write(self.sources / "git-1/templates/description", b"fixture")
        write(self.sources / "libpsl-1/src/data.c", b"/* Public domain */\n")
        self.lock, self.registry = {}, {}
        for pkg, (documents, _, _) in self.rules.items():
            archive = pkg + "-1.tar.gz"
            for name in documents.split():
                write(self.sources / (pkg + "-1") / name, name.encode())
            self.lock[archive] = {"kind": "native", "scope": "all" if pkg == "git" else "linux",
                                  "sha256": "a" * 64, "url": "https://example.invalid/" + archive}
            proof, _ = native._inspect(self.sources / (pkg + "-1"), pkg)
            self.registry[pkg] = dict(proof, archive=archive, sha256="a" * 64, terms="test",
                                      url=self.lock[archive]["url"],
                                      scope=self.lock[archive]["scope"], source_only=[])
        native.LOCK.write_text(json.dumps(self.lock))
        native.REGISTRY.write_text(json.dumps(self.registry))
        self.output = native.collect(self.sources, "linux-x64")
        for path, data in self.output.items():
            write(self.files / path, data)

    def verify(self):
        return native.verify(self.sources, "linux-x64", self.files)

    def test_scope_and_exact_bytes(self):
        self.assertEqual(native.collect(self.sources, "linux-arm64"), self.output)
        mac = native.collect(self.sources, "macos-arm64")
        self.assertFalse(any("libpsl" in path for path in mac))
        self.assertEqual(mac["native/git/LGPL-2.1"], b"LGPL-2.1")
        self.assertIn(b"Copyright A", mac["native/git/ATTRIBUTIONS.txt"])
        self.assertIn(b"SPDX-License-Identifier: MIT", mac["native/git/ATTRIBUTIONS.txt"])
        with patch.object(native, "collect", side_effect=AssertionError):
            self.assertIsNone(self.verify())

    def test_joint_omissions(self):
        del self.registry["libpsl"]["documents"]["src/LICENSE.chromium"]
        native.REGISTRY.write_text(json.dumps(self.registry))
        (self.files / "native/libpsl/src/LICENSE.chromium").unlink()
        with self.assertRaisesRegex(ValueError, "libpsl"):
            self.verify()
        del self.registry["libpsl"]
        native.REGISTRY.write_text(json.dumps(self.registry))
        with self.assertRaisesRegex(ValueError, "component"):
            self.verify()

    def test_wrong_component_and_scope(self):
        self.registry["git"]["archive"] = "libpsl-1.tar.gz"
        native.REGISTRY.write_text(json.dumps(self.registry))
        with self.assertRaisesRegex(ValueError, "git"):
            self.verify()
        self.registry["git"]["archive"] = "git-1.tar.gz"
        self.registry["git"]["scope"] = self.lock["git-1.tar.gz"]["scope"] = "linux"
        native.LOCK.write_text(json.dumps(self.lock))
        native.REGISTRY.write_text(json.dumps(self.registry))
        with self.assertRaisesRegex(ValueError, "git"):
            native.collect(self.sources, "macos-arm64")

    def test_changes_to_input(self):
        for rel in ("lib/a.c", "lib/b.h", "COPYING", "templates/description"):
            path = self.sources / "git-1" / rel
            data = path.read_bytes()
            path.write_bytes(data + b"\n")
            with self.subTest(path=rel), self.assertRaisesRegex(ValueError, "git"):
                self.verify()
            path.write_bytes(data)
        write(self.sources / "git-1/lib/extra.h", b"/* additional work */")
        with self.assertRaisesRegex(ValueError, "git"):
            self.verify()

    def test_invalid_pins(self):
        for value in (None, "", "0", "b"*64, True, 0, -1, 2**64, [], {}, float("inf"),
                      float("-inf"), float("nan")):
            with self.subTest(target=value), self.assertRaises(ValueError):
                native.collect(self.sources, value)
            self.lock["git-1.tar.gz"]["sha256"] = value
            native.LOCK.write_text(json.dumps(self.lock))
            with self.subTest(value=value), self.assertRaises(ValueError):
                self.verify()
        for raw in (b"\xff", b'{"a":1,"a":2}', b'[]'):
            native.LOCK.write_bytes(raw)
            with self.assertRaises(ValueError):
                self.verify()

    def test_output_drift(self):
        for path in self.output:
            (self.files / path).write_bytes(b"other")
            with self.subTest(path=path), self.assertRaises(ValueError):
                self.verify()
            (self.files / path).write_bytes(self.output[path])
        (self.files / "native/unknown").mkdir()
        with self.assertRaises(ValueError):
            self.verify()

    def test_no_links(self):
        for path in (self.source, self.source.parent, self.files / "native/git/COPYING",
                     self.files / "native"):
            borrowed = path.rename(self.base / "borrowed")
            path.symlink_to(borrowed)
            with self.assertRaises(ValueError):
                self.verify()
            path.unlink()
            if borrowed.is_file():
                path.hardlink_to(borrowed)
                with self.assertRaises(ValueError):
                    self.verify()
                path.unlink()
            borrowed.rename(path)


if __name__ == "__main__":
    unittest.main()
