"""A native job does not choose its own clearance or bundle identities."""

from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import identity
import intent
import review
import targets
from test_intent import fixture


class Authority(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name).resolve()
        self.value = fixture()
        self.target = "linux-x64"

    def test_report_and_failed_cases_never_export(self):
        effects = []
        report = fixture("report")
        with self.assertRaisesRegex(ValueError, "report"):
            review.export(report, self.target, {}, lambda: effects.append(1))
        for bad in [None, {}, {"build":1}, {name: 0 for name in identity.CHECKS}]:
            with self.assertRaises(ValueError):
                review.export(self.value, self.target, bad, lambda: effects.append(1))
        self.assertEqual(effects, [])

    def test_review_anchored_to_inputs(self):
        value = self.value
        docs = self.root / "source"
        docs.mkdir()
        (docs / "LICENSE").write_text("own")
        with patch.object(review, "tool_files", return_value={"module.py": "a"*64}):
            context = {"source":value["source"], "tree":value["tree"], "tooling":value["tooling"]}
            expected = review.inputs(context, self.target)
            for key in context:
                self.assertNotEqual(review.inputs(context | {key:"d"*40}, self.target), expected)
            self.assertNotEqual(review.inputs(context, "linux-arm64"), expected)
            with self.assertRaisesRegex(ValueError, "review"):
                review.check(value, self.target)
            value["reviews"][self.target] = expected
            review.check(value, self.target)
        with patch.object(review, "tool_files", return_value={"module.py": "b"*64}):
            with self.assertRaises(ValueError):
                review.check(value, self.target)

    def test_hosted_python_pin_and_architecture(self):
        for target in targets.TARGETS:
            spec = targets.TARGETS[target]
            env = dict(RUNNER_OS="macOS" if target=="macos-arm64" else "Linux",
                       RUNNER_ARCH="X64" if target=="linux-x64" else "ARM64", RC_PYTHON_VERSION="3.13.17")
            version = dict(implementation="cpython", version="3.13.17", machine=spec.machine, system=spec.system,
                           bits=64, isolated=1, gil_disabled=False, executable="/approved/bin/python3.13")
            review.runtime(version, env, target)
            for key, bad in dict(version="3.13.18",machine="other",system="wrong",bits=32,isolated=0,
                                 implementation="pypy",gil_disabled=True).items():
                with self.assertRaises(ValueError):
                    review.runtime(version | {key:bad}, env, target)
            for key in env:
                with self.assertRaises(ValueError):
                    review.runtime(version, env | {key:"other"}, target)

    def test_real_private_interpreter_identity(self):
        import sys
        current = Path(sys.executable).resolve(strict=True)
        proof = review.python_identity(current)
        self.assertEqual(proof["version"],".".join(str(v) for v in sys.version_info[:3]))
        self.assertEqual(proof["executable"], str(current))
        self.assertEqual(proof["isolated"], 1)
        with self.assertRaisesRegex(ValueError,"interpreter"):
            review.python_identity(Path("/bin/sh"))

    def test_setup_action_paths_and_child_fingerprint(self):
        import sys
        import os
        import subprocess
        folder = self.root / "install/bin"
        folder.mkdir(parents=True)
        for name in ("python","python3.13"):
            (folder / name).symlink_to(sys.executable)
        spec = targets.TARGETS[self.target]
        env = dict(PATH=str(folder), HOME=str(self.root), TMPDIR=str(self.root),
                   pythonLocation=str(folder.parent), RC_PYTHON=str(folder / "python"),
                   RC_PYTHON_VERSION="3.13.17", RUNNER_ARCH="X64" if spec.machine=="x86_64" else "ARM64",
                   RUNNER_OS="macOS" if spec.system=="Darwin" else "Linux")
        code = ("import sys,os;sys.path.insert(0,sys.argv[1]);import review;"
                "proof=review.hosted(os.environ,sys.argv[2]);print(proof['sha256'])")
        argv = [sys.executable, "-IBS", "-c", code, str(Path(review.__file__).parent.resolve()), self.target]
        def child(**changes):
            return subprocess.run(argv, env=env | changes, capture_output=True, timeout=6)
        actual = child()
        if sys.version_info[:3] == (3,13,17):
            self.assertEqual(actual.returncode,0,actual.stderr)
            self.assertIn(review.python_identity(Path(sys.executable))["sha256"].encode(), actual.stdout)
        else:
            self.assertNotEqual(actual.returncode,0)
            self.assertIn(b"unreviewed workflow Python",actual.stderr)
        self.assertIn(b"wrong setup-python selection",child(RC_PYTHON="/bin/sh").stderr)
        self.assertIn(b"wrong setup-python selection",child(PATH=str(self.root)).stderr)

    def test_only_complete_records_transfer_once(self):
        ready = {k:dict(count=1,sha256=intent.digest(k)) for k in identity.CHECKS}
        effects=[]
        with patch.object(review, "check"):
            for name in ready:
                with self.assertRaises(ValueError):
                    review.export(self.value, self.target, ready | {name:ready[name] | {"count":False}},
                                  lambda: effects.append("bad"))
            review.export(self.value, self.target, ready, lambda: effects.append("once"))
        self.assertEqual(effects, ["once"])


if __name__ == "__main__":
    unittest.main()
