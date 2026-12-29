"""Checked transport joins and reviewable native observations."""

from pathlib import Path
import tempfile
import unittest

import evidence
import identity
import retained
import targets
from test_identity import receipt, run


class Retention(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name).resolve()
        self.row=receipt(run(),"macos-arm64",555)

    def test_exact_primary_members(self):
        for target in targets.TARGETS:
            names=evidence.filenames(target)
            self.assertIn("plan.json",names)
            self.assertIn("ssh.map",names)
            self.assertIn("relink.map",names)
            self.assertIn("app.symbols",names)
            self.assertIn("interfaces.json",names)
            self.assertEqual("libcurl.so.4.map" in names, target!="macos-arm64")
            self.assertFalse(any("/" in s for s in names))
            self.assertTrue(names.isdisjoint(targets.assets("v2.0.0")))

    def test_local_replay_rejects_bad_schema_and_bytes(self):
        path=self.root/"data.json"
        for raw in (b"",b"\xff",b"[]\n",b"{}\n",b'{"x":true,"x":1}\n',b'{"x":NaN}\n',
                    b'{"value":1}',b'{"value":1.5}\n'):
            path.write_bytes(raw)
            with self.assertRaises(ValueError):
                retained.document(path)
        path.write_bytes(b'{"source":"approved"}\n')
        self.assertEqual(retained.document(path),{"source":"approved"})

    def test_native_scope_not_deduced_from_receipt(self):
        value={"schema":1,"target":self.row["target"],"run":self.row["run"],
               "job":self.row["job_id"],"archive":self.row["sha256"],
               "files":identity.encode(self.row["files"]).hex()}
        for name,val in (("job",77),("target","linux-arm64"),("schema",True),("archive","f"*64)):
            with self.assertRaises(ValueError):
                retained.check_context(value|{name:val},self.row)
        with self.assertRaises(ValueError):
            retained.check_context({},self.row)

    def test_operation_forgery_or_missing_checks(self):
        for value in (None, {}, {"commands":[]}, {"commands":[dict(status=0,tool="/usr/bin/git")]}):
            with self.assertRaises(ValueError):
                retained.commands(value)

    def test_wide_application_line_data_rejected(self):
        for name in ("GitHub_Token", "HOME", "arbitrary", "parent_argv"):
            with self.assertRaises(ValueError):
                retained.check_context({name:"fixture"},self.row)


if __name__=="__main__":
    unittest.main()
