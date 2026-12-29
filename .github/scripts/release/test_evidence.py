"""Rechecks of native evidence must not depend on the producer's selectors."""

from copy import deepcopy
from pathlib import Path
import tempfile
import unittest

import evidence
import identity
import intent
from test_identity import receipt, run


class Proofs(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name).resolve()
        self.row = receipt(run(),"macos-arm64",555)

    def test_exact_native_scope_and_files(self):
        files = {"first.txt": b"a", "second.txt": b"other"}
        index = evidence.index(self.row, "runtime", files)
        evidence.verify_index(self.row, "runtime", files, index)
        for group in ({}, {"first.txt":b"a"}, files|{"extra.txt":b"x"}, files|{"first.txt":b"b"}):
            with self.assertRaises(ValueError):
                evidence.verify_index(self.row,"runtime",group,index)
        for name,value in (("job_id",554),("run",run(number=81)),("sha256","1"*64),
                           ("target","linux-x64"),("size",1),("job_id",True)):
            with self.assertRaises(ValueError):
                evidence.verify_index(self.row|{name:value},"runtime",files,index)
        with self.assertRaises(ValueError):
            evidence.verify_index(self.row,"linkage",files,index)

    def test_substitution_despite_matching_self_authored_digest(self):
        before = {"a":b"reviewed", "b":b"approved"}
        approved=evidence.index(self.row,"build",before)
        changed=evidence.index(self.row,"build",before|{"a":b"unreviewed"})
        with self.assertRaisesRegex(ValueError,"check"):
            evidence.check_binding(self.row,"build",identity.encode(changed),intent.digest(approved))
        evidence.check_binding(self.row,"build",identity.encode(approved),intent.digest(approved))

    def test_block_arbitrary_export_fields(self):
        for value in ("/Users/fixture/key", "secret\x00tail", "/home/runner/work/unspecified",
                      "https://example.invalid/?access_token=123", "Authorization: Bearer x",
                      "/private/var/folders/abc", "injected\n::warning::", "../outside",
                      "/tmp/other-build/file", "NUL\rdata"):
            with self.subTest(value=value), self.assertRaises(ValueError):
                evidence.guard({"approved":value},"macos-arm64")
        evidence.guard({"result":37,"files":{"lib/libgmp.10.dylib":"e"*64},
                        "path":"/private/tmp/repoconductor-build-macos-arm64/dist/x"},
                       "macos-arm64")

    def test_omitted_misclassified_and_wrong_reason(self):
        cases = dict(evidence.NEGATIVES)
        evidence.negatives(cases,"macos-arm64")
        for key in cases:
            changed=deepcopy(cases)
            del changed[key]
            with self.assertRaises(ValueError):
                evidence.negatives(changed,"macos-arm64")
            with self.assertRaises(ValueError):
                evidence.negatives(cases|{key:"other"},"macos-arm64")
        with self.assertRaises(ValueError):
            evidence.negatives(cases,"linux-arm64")

    def test_incomplete_or_invented_loader_result(self):
        for row in [None,{},{"changed":0},{"exit":0},{"hits":{"normal":0,"changed":36,"relinked":36}}]:
            with self.assertRaises(ValueError):
                evidence.replacement_cases(row,self.row)

if __name__ == "__main__":
    unittest.main()
