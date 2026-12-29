"""Cross-check a retained manifest against a local bundle without executing it."""

from copy import deepcopy
from pathlib import Path
import struct
import subprocess
import sys
import tempfile
import unittest

import archives
import identity
import targets
from test_identity import receipt, run


def synthetic_header(target):
    # Just enough to discriminate the format and CPU in a record check.
    if target == "macos-arm64":
        return struct.pack("<IIIIIIII", 0xFEEDFACF, 0x0100000C, 0, 2, 0, 0, 0, 0)
    ident = b"\x7fELF\x02\x01\x01" + bytes(9)
    machine = 62 if target == "linux-x64" else 183
    return ident + struct.pack("<HHI", 3, machine, 1) + bytes(40)


class BundleTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.assets = self.root / "bundle"
        self.assets.mkdir()
        self.scratch = self.root / "temp"
        self.scratch.mkdir()
        self.run_info = run()
        self.rows = []
        for number, name in enumerate(targets.TARGETS, 101):
            row = receipt(self.run_info, name, number)
            tree = self.root / name
            tree.mkdir()
            for rel, item in row["files"].items():
                path = tree / rel
                if item["type"] == "dir":
                    path.mkdir(parents=True, exist_ok=True)
                elif item["mode"] == 0o644:
                    path.write_bytes(b"fixture notice")
                elif rel.endswith("git-submodule") or "git-merge-" in rel:
                    path.write_bytes(b"#!/bin/sh\nexit 1\n")
                else:
                    path.write_bytes(synthetic_header(name) + rel.encode())
                path.chmod(item["mode"])
            self.rows.append(row)
            self.pack(row)
        self.record = self.collect()

    def pack(self, row):
        output = self.assets / row["asset"]
        output.unlink(missing_ok=True)
        row["files"] = archives.pack(self.root / row["target"], output, 99)
        row.update(sha256=archives.digest(output), size=output.stat().st_size)

    def collect(self):
        record = identity.collect(self.run_info, self.rows)
        (self.assets / "SHA256SUMS").write_bytes(identity.sums(record))
        return record

    def reject(self, pattern, record=None):
        with self.assertRaisesRegex(ValueError, pattern):
            identity.verify_bundle(record or self.record, self.assets, self.scratch)
        self.assertEqual(list(self.scratch.iterdir()), [])

    def test_round_trip(self):
        identity.verify_bundle(self.record, self.assets, self.scratch)
        self.assertEqual(list(self.scratch.iterdir()), [])
        record, expected = self.root/"record", self.root/"run"
        record.write_bytes(identity.encode(self.record))
        expected.write_bytes(identity.encode(self.run_info))
        cmd = [sys.executable, "-IBS", identity.__file__, str(expected), str(record),
               archives.digest(record), "--bundle", str(self.assets), "--work", str(self.scratch)]
        def check(ok):
            p = subprocess.run(cmd, capture_output=True, stdin=subprocess.DEVNULL, timeout=5)
            self.assertEqual(p.returncode, 0 if ok else 1, p.stderr)
            self.assertEqual(p.stdout, identity.sums(self.record) if ok else b"")
        check(True)
        (self.assets/"SHA256SUMS").unlink()
        check(False)
        record.unlink()
        record.symlink_to(expected)
        check(False)

    def test_missing_extra_or_linked(self):
        extra = self.assets / "repoconductor"
        extra.write_bytes(b"old")
        self.reject("asset set")
        extra.unlink()
        file = self.assets / self.rows[0]["asset"]
        original = self.root/"original"
        file.rename(original)
        self.reject("asset set")
        file.symlink_to(original)
        self.reject("regular")
        self.assertEqual(archives.digest(original), self.rows[0]["sha256"])

    def test_ambiguous_checksums_and_tamper(self):
        sums = self.assets / "SHA256SUMS"
        expected = sums.read_bytes()
        first = expected.splitlines(keepends=True)[0]
        for wrong in [expected + first, expected.rstrip(), expected.replace(b"  ",b" *"),
                      b"\xff", expected.replace(b"linux-x64", b"macos-x64"), bytes(8192)]:
            sums.write_bytes(wrong)
            self.reject("SHA256SUMS")
        sums.write_bytes(expected)
        payload = self.assets / self.rows[-1]["asset"]
        raw = payload.read_bytes()
        payload.write_bytes(raw[:-1] + bytes([raw[-1] ^ 1]))
        self.reject("digest")
        payload.write_bytes(raw[:-1])
        self.reject("size")

    def test_archive_header_disagrees_even_if_hash_is_recomputed(self):
        row = self.rows[0]
        name = "libexec/git-core/git-remote-https"
        path = self.root / row["target"] / name
        for bad in [b"", b"#!/bin/sh\necho 'repoconductor 2.0.0'\n", synthetic_header("linux-x64"),
                    synthetic_header("macos-arm64"), b"\x7fELF", bytes(64)]:
            path.write_bytes(bad)
            self.pack(row)
            if bad:
                self.reject("platform", self.collect())
            else:
                with self.assertRaisesRegex(ValueError,"invalid release member"):
                    self.collect()

    def test_changed_tree_metadata(self):
        for rel, change in [("licenses/NOTICE.md", {"sha256":"a"*64}),
                            ("libexec/git-core/git-submodule", {"size":42})]:
            wrong = deepcopy(self.record)
            wrong["receipts"][1]["files"][rel].update(change)
            self.reject("tree", wrong)

    def test_substituted_script_and_separate_temp_root(self):
        with self.assertRaisesRegex(ValueError, "separate work"):
            identity.verify_bundle(self.record, self.assets, self.assets)
        row = self.rows[-1]
        script = self.root / row["target"] / "libexec/git-core/git-submodule"
        script.write_bytes(b"#!/bin/elsewhere\nexit 0\n")
        self.pack(row)
        self.reject("interpreter", self.collect())

    def test_host_platform(self):
        if sys.platform in ("darwin","linux"):
            import platform
            name = targets.native(platform.system(), platform.machine())
            targets.check_host(name)
            with self.assertRaises(ValueError):
                targets.check_host(next(x for x in targets.TARGETS if x!=name))


if __name__ == "__main__":
    unittest.main()
