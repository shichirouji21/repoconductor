"""Offline tests. External inputs in these fixtures are synthetic."""

import hashlib
import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import references as refs


def write(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(data)
    return hashlib.sha256(data).hexdigest()


class ReferenceTests(unittest.TestCase):
    def test_scopes_and_pins(self):
        mac = refs.lock("macos-arm64")
        linux = refs.lock("linux-x64")
        self.assertEqual(refs.lock("linux-arm64"), linux)
        self.assertEqual((len(mac), len(linux)), (21, 26))
        self.assertEqual(mac["15.1.0-UnicodeData.txt"]["sha256"],
                         "2fc713e6a31a87c4850a37fe2caffa4218180fadb5de86b43a143ddb4581fb86")
        self.assertIn("3.2.0-UnicodeData.txt", linux)
        self.assertNotIn("3.2.0-UnicodeData.txt", mac)
        for value in (None, False, [], {}, 0, -1, 2**64, "", b"\xff", float("inf"),
                      float("-inf"), float("nan")):
            with self.subTest(target=value), self.assertRaises(ValueError):
                refs.lock(value)

    def test_registry_drift(self):
        with tempfile.TemporaryDirectory() as work:
            registry = Path(work) / "registry"
            original = refs.REGISTRY.read_bytes()
            altered = json.loads(original)
            del altered["inputs"]["filepath-1.4.2.2.LICENSE"]
            with patch.object(refs, "REGISTRY", registry):
                for data in (json.dumps(altered).encode(), b"", b"\xff", b"[]"):
                    registry.write_bytes(data)
                    with self.assertRaisesRegex(ValueError, "registry"):
                        refs.lock("linux-x64")

    def test_git_width_recipe(self):
        ucd = b"00AD;H;Cf;0\n0300;A;Mn;0\n0301;B;Me;0\n0302;C;Lo;0\n"
        widths = b"# comment\n0100 ; N\n3000 ; F # space\n3001..3005; W\n1F000;W\n"
        self.assertEqual(refs._git_width(ucd, widths),
                         b"static const struct interval zero_width[] = {\n"
                         b"{ 0x0300, 0x0301 },\n{ 0x1160, 0x11FF }\n};\n"
                         b"static const struct interval double_width[] = {\n"
                         b"{ 0x3000, 0x3005 },\n{ 0x1F000, 0x1F000 }\n};\n")
        for bad in (b"", b"\xff", b"1..0;W", b"0..110000;W", b"0..10;W\n1;W"):
            with self.subTest(data=bad), self.assertRaises(ValueError):
                refs._git_width(ucd, bad)

    def test_only_documented_transformations(self):
        self.assertEqual(refs._prefix(b"# UNICODE LICENSE V3\n# X\n\n123", b"123"),
                         b"# UNICODE LICENSE V3\n# X\n\n")
        for data in (b"123", b"# UNICODE LICENSE V3\nother\n123", b"# UNICODE LICENSE V3\n124"):
            with self.assertRaises(ValueError):
                refs._prefix(data, b"123")
        upstream = b"# http://www.unicode.org/unicode/reports/tr15/\nABC"
        package = upstream.replace(b"http:", b"https:")
        refs._exclusions(upstream, package)
        for invalid in (upstream, package + b"\n", package.replace(b"ABC", b"AB")):
            with self.assertRaises(ValueError):
                refs._exclusions(upstream, invalid)

    def test_amalgamated_origins(self):
        grants = {"simdutf-5.2.8.LICENSE-MIT": b"grant", "pytorch.LICENSE": b"full notice",
                  "simdutf-5.2.8.LICENSE-APACHE": b"Copyright 2020 The simdutf authors\n"}
        package = {refs.SIMD + "LICENSE-MIT": b"grant",
                   refs.SIMD + "LICENSE-APACHE": b"Copyright 2020 The simdutf authors \n"}
        originals = {}
        for ext, path, text in (("cpp", "src/scalar/utf8.h", b"credited source\n"),
                                ("h", "include/simdutf/internal/isadetection.h",
                                 b'/* Highly modified.\nfull    notice */\n\n#include "simdutf/portability.h"\n\n'
                                 b'// RISC-V ISA detection utilities\n')):
            originals["simdutf-5.2.8/" + path] = hashlib.sha256(text).hexdigest()
            package[refs.SIMD + "simdutf." + ext] = (
                f"/* begin file {path} */\n".encode() + text.replace(b'#include "simdutf/portability.h"\n', b'')
                + f"/* end file {path} */".encode())
        refs._simdutf(package, grants, originals)
        with self.assertRaisesRegex(ValueError, "PyTorch"):
            refs._simdutf(package, dict(grants, **{"pytorch.LICENSE": b"partial"}), originals)
        package[refs.SIMD + "simdutf.cpp"] *= 2
        with self.assertRaisesRegex(ValueError, "ambiguous"):
            refs._simdutf(package, grants, originals)


class ReconciliationTests(unittest.TestCase):
    def setUp(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        self.root = Path(private.name)
        self.files = self.root / "licenses"
        self.source = self.root / "pkg/header"
        self.ref = self.root / "references/sample.LICENSE"
        catalog = {
            "inputs": {"sample.LICENSE": {"sha256": write(self.ref, b"full notice\n")}},
            "origins": {"pkg": {"sources": {"pkg/header": write(self.source, b"header")}}},
        }
        self.enterContext(patch.object(refs, "_catalog", return_value=catalog))
        self.enterContext(patch.object(refs, "_reconcile", return_value={"EXTRA.txt": b"additional"}))
        self.notices = refs.collect(self.root, "linux-x64")
        for name, data in self.notices.items():
            write(self.files / name, data)

    def verify(self):
        refs.verify(self.root, "linux-x64", self.files)

    def test_inputs_and_verify(self):
        self.assertEqual(refs.inputs(self.root, "linux-x64"), {"sample.LICENSE": b"full notice\n"})
        self.assertEqual(self.notices["references/sample.LICENSE"], b"full notice\n")
        self.assertIn("references/ORIGINS.json", self.notices)
        with patch.object(refs, "collect", side_effect=AssertionError):
            self.verify()

    def test_drift_and_links(self):
        for path in (self.ref, self.source, *(self.files / name for name in self.notices)):
            data = path.read_bytes()
            path.write_bytes(data + b".")
            with self.subTest(name=path.name), self.assertRaises(ValueError):
                self.verify()
            path.write_bytes(data)
            old = path.rename(self.root / "old")
            path.symlink_to(old)
            with self.assertRaises(ValueError):
                self.verify()
            path.unlink()
            path.hardlink_to(old)
            with self.assertRaises(ValueError):
                self.verify()
            path.unlink()
            old.rename(path)
        (self.files / "references/extra").mkdir()
        with self.assertRaises(ValueError):
            self.verify()

    def test_joint_omission(self):
        (self.files / "references/sample.LICENSE").unlink()
        with self.assertRaisesRegex(ValueError, "missing"):
            self.verify()
        self.ref.unlink()
        with self.assertRaises(OSError):
            self.verify()


if __name__ == "__main__":
    unittest.main()
