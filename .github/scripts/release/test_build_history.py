"""Private stage logs and the narrow public diagnostic vocabulary."""

import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

import build_history as history


class Stages(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()

    def test_single_process_captures_both_descriptors_and_restores(self):
        code = """
import os,sys
from pathlib import Path
sys.path.insert(0,sys.argv[1])
import build_history as log
with log.stage(Path(sys.argv[2]),"git"):
    print("first",flush=True)
    os.write(2,b"second\\n")
    os.write(1,b"third\\x80\\n")
print("outside")
"""
        result = subprocess.run([sys.executable,"-IBS","-c",code,str(Path(history.__file__).parent),self.root],
                                timeout=5,capture_output=True)
        self.assertEqual((result.returncode,result.stdout,result.stderr),(0,b"outside\n",b""))
        raw = (self.root/"git.log").read_bytes()
        self.assertEqual(raw,b"first\nsecond\nthird\x80\n")
        item = history.read(self.root,"git")
        self.assertEqual(item["log"],hashlib.sha256(raw).hexdigest())
        self.assertEqual(item["exit"],0)
        self.assertGreaterEqual(item["end_ns"],item["start_ns"])
        with self.assertRaises((FileExistsError,ValueError)):
            with history.stage(self.root,"git"):
                self.fail("overwrote a command log")

    def test_failures_preserved_before_reporting(self):
        for index, exception in enumerate([ValueError("private message"), subprocess.CalledProcessError(
                19,["private"]), subprocess.TimeoutExpired(["private"],2), KeyboardInterrupt()]):
            key=("crypto","ssh","tools","fido")[index]
            with self.assertRaises(type(exception)):
                with history.stage(self.root,key):
                    os.write(1,b"private log\n")
                    raise exception
            actual=history.read(self.root,key)
            self.assertNotEqual(actual["exit"],0)
            self.assertEqual(actual["timeout"],index==2)
            if index==1:
                self.assertEqual(actual["exit"],19)
            self.assertNotIn("private",json.dumps(actual))
            self.assertEqual((self.root/(key+".log")).read_bytes(),b"private log\n")
            with self.assertRaises(ValueError):
                history.sequence(self.root,[key])

    def test_public_failure_report_keeps_only_reviewed_facts(self):
        import native_job
        directory = self.root / "build-history"
        directory.mkdir()
        with self.assertRaises(ValueError):
            with history.stage(directory,"tools"):
                os.write(2,b"private path\n")
                raise ValueError("fixture secret")
        status=native_job.diagnostics(self.root,"macos-arm64","package",ValueError("private"))
        self.assertNotIn("private",json.dumps(status))
        self.assertNotIn("secret",json.dumps(status))
        self.assertEqual(status["phase"],"package")
        self.assertEqual(status["stages"][0]["stage"],"tools")
        self.assertEqual(status["stages"][0]["failure"],"ValueError")
        self.assertEqual(status["stages"][0]["log"],hashlib.sha256(b"private path\n").hexdigest())
        (directory/"tools.log").write_bytes(b"tamper")
        self.assertFalse(native_job.diagnostics(self.root,"macos-arm64","package",ValueError())["stages"])

    def test_order_and_tamper(self):
        for name in ("tools","git"):
            with history.stage(self.root,name):
                pass
        self.assertEqual([x["stage"] for x in history.sequence(self.root,["tools","git"])],["tools","git"])
        with self.assertRaises(ValueError):
            history.sequence(self.root,["git","tools"])
        (self.root/"tools.log").write_bytes(b"changed")
        with self.assertRaises(ValueError):
            history.read(self.root,"tools")

if __name__=="__main__":
    unittest.main()
