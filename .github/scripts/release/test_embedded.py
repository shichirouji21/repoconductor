"""Synthetic, offline embedded source and notice reconciliation."""

import hashlib
import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import embedded


def write(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(data)
    return hashlib.sha256(data).hexdigest()


class RegistryTests(unittest.TestCase):
    def test_pins_and_conditional_paths(self):
        release = embedded._registry("macos-arm64")
        self.assertIn("simdutf/simdutf.h", release["text"]["files"])
        self.assertIn("xxHash-0.8.3/xxhash.h", release["hashable"]["files"])
        self.assertIn("Hash.c", release["rts"]["files"])
        self.assertEqual(release["rts"]["files"]["xxhash.h"],
                         release["hashable"]["files"]["xxHash-0.8.3/xxhash.h"])
        self.assertIn("rts/xxhash.h", embedded.RANGES)
        self.assertIn("linker/ELFRelocs/LICENSE-LLVM.TXT", release["rts"]["files"])
        for target in ("linux-arm64", "linux-x64"):
            self.assertEqual(embedded._registry(target), release)
        arm = embedded._platform("macos-arm64")
        x64 = embedded._platform("linux-x64")
        self.assertEqual(arm["bytestring"], "cbits/aarch64/is-valid-utf8.c")
        self.assertEqual(x64["bytestring"], "cbits/is-valid-utf8.c")
        self.assertFalse(arm["elf"])
        self.assertTrue(x64["elf"])

    def test_unicode_fields(self):
        script = (b'VERIFY_CHECKSUM=y\nucd/DerivedCoreProperties.txt:' + b'a'*64
                  + b'\nucd/UnicodeData.txt:' + b'b'*64)
        self.assertEqual(embedded._unicode(script)["UnicodeData.txt"], "b"*64)
        for value in (b"", b"\xff", script[:-1], script + script, script.replace(b"=y", b"=n"),
                      script.replace(b"=y", b"=yes"), script + b"\nVERIFY_CHECKSUM=n"):
            with self.subTest(value=value), self.assertRaises(ValueError):
                embedded._unicode(value)

    def test_invalid_target(self):
        for target in (False, None, 2**64, -1, "", [], {}, b"\xff",
                       float("nan"), float("-inf"), float("inf")):
            with self.subTest(target=target), self.assertRaises(ValueError):
                embedded._registry(target)


class EmbeddedTests(unittest.TestCase):
    def setUp(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        self.home = Path(private.name)
        self.files = self.home / "licenses"
        self.src = self.home / "sources"
        root = self.src / "alex-3.5.4.2"
        self.decl = root / "alex.cabal"
        self.code = root / "data/AlexTemplate.hs"
        self.text = root / "LICENSE"
        archive = "alex-3.5.4.2.tar.gz"
        pin = embedded.upstream.lock("macos-arm64")[archive]
        self.record = {
            "root": root.name, "archive": archive, "sha256": pin["sha256"],
            "role": "fixture",
            "files": {"alex.cabal": write(self.decl, b"name: alex\n"),
                      "LICENSE": write(self.text, b"notice\n"),
                      "data/AlexTemplate.hs": write(self.code, b"-- notice\n-- PUBLIC DOMAIN\ncode")},
            "notices": {
                "LICENSE": hashlib.sha256(b"notice\n").hexdigest(),
                "ATTRIBUTIONS.txt": hashlib.sha256(
                    b"data/AlexTemplate.hs lines 1-2\n-- notice\n-- PUBLIC DOMAIN\n").hexdigest(),
            },
        }
        self.registry = self.home / "fixture.json"
        self.enterContext(patch.multiple(embedded, REGISTRY=self.registry,
                                         ROOTS={"alex": root.name}, EXTRA={},
                                         RANGES={"alex/data/AlexTemplate.hs": [(1, 2)]},
                                         DOCUMENTS={"alex/LICENSE"}, MARKERS={"alex/alex.cabal": [b"name: alex"]}))
        self.registry.write_text(json.dumps({"alex": self.record}))
        self.notices = embedded.collect(self.src, "macos-arm64")
        for name, data in self.notices.items():
            write(self.files / name, data)

    def verify(self):
        return embedded.verify(self.src, "macos-arm64", self.files)

    def test_verify_from_sources(self):
        self.assertEqual(self.notices["embedded/alex/LICENSE"], b"notice\n")
        self.assertIn(b"PUBLIC DOMAIN", self.notices["embedded/alex/ATTRIBUTIONS.txt"])
        with patch.object(embedded, "collect", side_effect=AssertionError):
            self.assertIsNone(self.verify())

    def test_joint_omission(self):
        del self.record["files"]["data/AlexTemplate.hs"]
        self.registry.write_text(json.dumps({"alex": self.record}))
        (self.files / "embedded/alex/ATTRIBUTIONS.txt").unlink()
        with self.assertRaisesRegex(ValueError, "alex"):
            self.verify()

    def test_incomplete_passage(self):
        embedded.RANGES["alex/data/AlexTemplate.hs"] = [(1, 1)]
        with self.assertRaisesRegex(ValueError, "attribution"):
            embedded.collect(self.src, "macos-arm64")

    def test_changed_declaration_even_with_updated_pin(self):
        self.record["files"]["alex.cabal"] = write(self.decl, b"name: another\n")
        self.registry.write_text(json.dumps({"alex": self.record}))
        with self.assertRaisesRegex(ValueError, "declaration"):
            embedded.collect(self.src, "macos-arm64")

    def test_changes_and_links(self):
        for path in (self.code, self.text, *(self.files / p for p in self.notices)):
            data = path.read_bytes()
            path.write_bytes(data + b"\n")
            with self.subTest(path=path), self.assertRaises(ValueError):
                self.verify()
            path.write_bytes(data)
            moved = path.rename(self.home / "borrowed")
            path.symlink_to(moved)
            with self.assertRaises(ValueError):
                self.verify()
            path.unlink()
            path.hardlink_to(moved)
            with self.assertRaises(ValueError):
                self.verify()
            path.unlink()
            moved.rename(path)
        (self.files / "embedded/extra").mkdir()
        with self.assertRaises(ValueError):
            self.verify()

    def test_generated_inputs(self):
        lexer, parser = self.home / "Lexer.hs", self.home / "Parser.hs"
        templates = {"Lexer": b"-- alex\n", "Parser": b"-- happy\n"}
        with patch.object(embedded, "_templates", return_value=templates):
            for name, path in (("Lexer", lexer), ("Parser", parser)):
                write(path, f"module Toml.Syntax.{name} where\n".encode() + templates[name])
            self.assertIsNone(embedded.check_generated(self.src, lexer, parser))
            for path in (lexer, parser):
                original = path.read_bytes()
                other = templates["Parser" if path == lexer else "Lexer"]
                for bad in (original[:-1], original * 2, original.replace(b"Toml", b"Other"),
                            original + other, original + b"module Extra where\n"):
                    path.write_bytes(bad)
                    with self.assertRaises(ValueError):
                        embedded.check_generated(self.src, lexer, parser)
                path.write_bytes(original)


if __name__ == "__main__":
    unittest.main()
