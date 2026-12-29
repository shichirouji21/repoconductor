"""Reconstitute the actual original record after CI storage has expired."""

from copy import deepcopy
import hashlib
from pathlib import Path
import subprocess
import sys
import unittest

import identity
import test_bundle
import witness


def sha(record):
    return hashlib.sha256(identity.encode(record)).hexdigest()


class Envelope(unittest.TestCase):
    def setUp(self):
        fixture = test_bundle.BundleTests("test_round_trip")
        fixture.setUp()
        self.addCleanup(fixture.doCleanups)
        self.f = fixture
        self.original = fixture.record
        self.small = witness.compact(self.original)
        self.digest = sha(self.original)

    def restore(self, small=None, **changes):
        return witness.restore(self.small if small is None else small, self.digest,
                               self.original["run"] | changes, self.f.assets, self.f.scratch)

    def test_candidate_unchanged_under_reconstruction(self):
        raw = identity.encode(self.original)
        self.assertNotIn(b'"files":', identity.encode(self.small))
        self.assertLess(len(identity.encode(self.small)), 25000)
        self.assertEqual(identity.encode(self.restore()), raw)
        self.assertEqual(raw, identity.encode(self.original))
        self.assertFalse(any(self.f.scratch.iterdir()))

    def test_wrong_envelope_and_original_run(self):
        with self.assertRaisesRegex(ValueError, "run identity"):
            self.restore(run_id=1234)
        for key, value in [("job_id", 9), ("files_sha256", "9"*64), ("files", {}), ("size", 0),
                           ("sha256", None), ("host", False), ("schema", True)]:
            changed = deepcopy(self.small)
            changed["receipts"][0][key] = value
            with self.subTest(key=key), self.assertRaises(ValueError):
                self.restore(changed)
        for key in ["sums", "schema", "receipts", "run"]:
            with self.assertRaises(ValueError):
                self.restore({k:v for k,v in self.small.items() if k != key})
        for item in self.small["receipts"]:
            item["run"]["attempt"] = 2
        self.small["run"]["attempt"] = 2
        with self.assertRaisesRegex(ValueError, "attempt"):
            self.restore(attempt=2)

    def test_mixed_and_missing_proof(self):
        for key, value in [("job_id",111),("checks", {}),("run",self.original["run"] | {"run_id":999})]:
            wrong = deepcopy(self.small)
            wrong["receipts"][0][key] = value
            with self.assertRaises(ValueError):
                self.restore(wrong)
        changed = deepcopy(self.small)
        changed["receipts"][1]["checks"]["runtime"]["sha256"] = "b"*64
        with self.assertRaisesRegex(ValueError, "digest mismatch"):
            self.restore(changed)
        self.assertFalse(any(self.f.scratch.iterdir()))

    def test_payload_and_envelope_changed_together(self):
        row = self.f.rows[0]
        for name in ["libexec/git-core/git-submodule", "licenses/NOTICE.md"]:
            path = self.f.root / row["target"] / name
            path.write_bytes(path.read_bytes() + b"# altered\n")
            self.f.pack(row)
            new = witness.compact(self.f.collect())
            with self.assertRaisesRegex(ValueError, "retained release record digest mismatch"):
                self.restore(new)
            wrong = deepcopy(new)
            wrong["receipts"][0]["files_sha256"] = self.small["receipts"][0]["files_sha256"]
            with self.assertRaisesRegex(ValueError, "inventory"):
                self.restore(wrong)
        self.assertFalse(any(self.f.scratch.iterdir()))

    def test_cross_venue_and_recovery(self):
        def as_run(**changes):
            expected = self.original["run"] | changes
            rows = [r | {"run": expected} for r in self.original["receipts"]]
            record = identity.collect(expected, rows)
            return witness.restore(witness.compact(record), sha(record), expected, self.f.assets, self.f.scratch)

        scratch = self.original["run"]["repository"]
        attachment = as_run(mode="attach", repository=identity.PRODUCT, tag_object="a"*40, draft_id=9,
                            run_id=1234)
        identity.compare(self.restore(), attachment, final_scratch=scratch)
        with self.assertRaisesRegex(ValueError, "designated"):
            identity.compare(self.restore(), attachment, final_scratch="owner/other")
        with self.assertRaisesRegex(ValueError, "independent"):
            identity.compare(as_run(run_id=1234), attachment, final_scratch=scratch)
        recovery = as_run(repository=identity.PRODUCT, tag_object="a"*40, tooling="b"*40)
        renewed = as_run(**(attachment["run"] | {"tooling":"b"*40}))
        identity.compare(recovery, renewed)
        with self.assertRaisesRegex(ValueError, "tooling"):
            identity.compare(recovery, attachment)
        self.assertFalse(any(self.f.scratch.iterdir()))

    def test_mode_drift_with_matching_new_envelope(self):
        row = self.f.rows[0]
        path = self.f.root / row["target"] / "share/git-core/templates"
        (path / "extra").write_bytes(b"fixture")
        (path / "extra").chmod(0o644)
        self.f.pack(row)
        before = self.f.collect()
        (path / "extra").chmod(0o755)
        self.f.pack(row)
        changed = witness.compact(self.f.collect())
        with self.assertRaisesRegex(ValueError, "digest mismatch"):
            witness.restore(changed, sha(before), before["run"], self.f.assets, self.f.scratch)

    def test_cli_fresh_record_and_unavailable_source(self):
        reference = self.f.root / "run.json"
        reference.write_bytes(identity.encode(self.original["run"]))
        path = self.f.root / "input.json"
        path.write_bytes(identity.encode(self.original))
        cmd = [sys.executable, "-IBS", witness.__file__]

        def execute(action, digest=self.digest):
            args = [action, reference, path, digest]
            if action == "restore":
                args.extend([self.f.assets, self.f.scratch])
            return subprocess.run(cmd+args, capture_output=True, timeout=5)

        small = execute("compact")
        self.assertEqual(small.returncode, 0, small.stderr)
        self.assertEqual(small.stdout, identity.encode(self.small))
        path.write_bytes(small.stdout)
        restored = execute("restore")
        self.assertEqual(restored.returncode, 0, restored.stderr)
        self.assertEqual(restored.stdout, identity.encode(self.original))
        self.assertNotEqual(execute("restore", "0"*64).returncode, 0)
        path.write_bytes(small.stdout+b"\n")
        self.assertNotEqual(execute("restore").returncode, 0)
        path.unlink()
        self.assertNotEqual(execute("compact").returncode, 0)
        missing = execute("restore")
        self.assertNotEqual(missing.returncode, 0)
        self.assertFalse(missing.stdout)


if __name__ == "__main__":
    unittest.main()
