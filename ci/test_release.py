"""Audit the real workflow, its effective steps, shell adapters and proof boundaries."""

from copy import deepcopy
import json
import platform
import re
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
SCRIPTS = ROOT / ".github/scripts"
sys.path.insert(0, str(SCRIPTS / "release"))
import identity
import intent
import review
import targets
import wiring
import workflow


class Wiring(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.workflow = wiring.inspect(ROOT)

    def test_install_commands_and_names(self):
        wiring.documentation(ROOT)
        with tempfile.TemporaryDirectory() as name:
            build = Path(name).resolve()
            for page in ("README.md","docs/installation.md","docs/releasing.md"):
                dest=build/page
                dest.parent.mkdir(exist_ok=True)
                dest.write_bytes((ROOT/page).read_bytes())
            for page, marker in [("README.md","RepoConductor@2.0.0"), ("docs/installation.md","-xpf"),
                                 ("docs/installation.md","linux-x64.tar.gz"),
                                 ("docs/releasing.md","macos-arm64.tar.gz")]:
                dest=build/page
                before=dest.read_text()
                dest.write_text(before.replace(marker,marker+"9"))
                with self.assertRaises(ValueError):
                    wiring.documentation(build)
                dest.write_text(before)

    def test_manual_example_exactly_as_written(self):
        import archives
        target=targets.native(platform.system(),platform.machine())
        body=(ROOT/"docs/installation.md").read_text()
        block,=re.findall(r"```bash\n(set -eu\ncase .*?)```",body,re.S)
        with tempfile.TemporaryDirectory() as name:
            root=Path(name).resolve()
            tree=root/"input"
            (tree/"bin").mkdir(parents=True)
            (tree/"bin").chmod(0o755)
            app=tree/"bin/repoconductor"
            app.write_text("#!/bin/sh\ntest \"$1\" = --version || exit 1\necho checked\n")
            app.chmod(0o755)
            file=root/targets.asset("v2.0.0",target)
            entries=archives.pack(tree,file,1)
            rows="".join((archives.digest(file) if key==target else "1"*64)+"  "+
                         targets.asset("v2.0.0",key)+"\n" for key in targets.TARGETS)
            env=dict(HOME=str(root),PATH="/usr/bin:/bin",TMPDIR=name,LC_ALL="C")
            dest=root/".local/opt/repoconductor-2.0.0"
            for text in (rows+rows, rows.replace(archives.digest(file),"f"*64), "", rows):
                (root/"SHA256SUMS").write_text(text)
                result=subprocess.run(["/bin/bash","-c",block],env=env,cwd=root,
                                      stdin=subprocess.DEVNULL,capture_output=True,timeout=10)
                if text==rows:
                    self.assertEqual((result.returncode,result.stdout),(0,b"checked\n"),result.stderr)
                    self.assertEqual(archives.inventory(dest),entries)
                else:
                    self.assertNotEqual(result.returncode,0)
                    self.assertFalse(dest.exists())

    def test_expanded_jobs(self):
        for mode, count in (("report",4),("candidate",5),("attach",7),("public",4)):
            expected=workflow.expected_jobs(mode)
            self.assertEqual(list(expected.values()).count("success"),count)
            self.assertEqual({job["name"] for job in self.workflow["jobs"].values()},expected.keys())
        for role in ("draft","attach"):
            self.assertEqual(self.workflow["jobs"][role]["permissions"]["contents"],"write")
        self.assertEqual(len(review.tool_files()),len(set(review.tool_files())))

    def test_wrong_boundary_is_rejected(self):
        for role,key,value in (
            ("gate","if","success()"), ("draft","if","success()"), ("draft","needs",[]),
            ("linux_x64","runs-on","macos-15"), ("linux_arm64","permissions",{"contents":"write"}),
            ("collect","needs",["gate"]), ("attach","if","always()"),
            ("attach","permissions",{"contents":"write","id-token":"write"}),
            ("public_macos_arm64","env",{"RC_TARGET":"linux-x64"}),
        ):
            doc=deepcopy(self.workflow)
            doc["jobs"][role][key]=value
            with self.subTest(role=role,key=key),self.assertRaises(ValueError):
                wiring.audit(doc)
        for trigger in ("push","release","pull_request","pull_request_target"):
            doc=deepcopy(self.workflow)
            doc["on"][trigger]={}
            with self.assertRaises(ValueError):
                wiring.audit(doc)

    def test_no_automatic_transfer_or_download(self):
        for role,index,key,value in (
            ("linux_arm64",0,"persist-credentials",True), ("linux_x64",1,"cache","pip"),
            ("linux_x64",-1,"overwrite",True), ("collect",2,"skip-decompress",False),
            ("attach",2,"digest-mismatch","warn"),("collect",-1,"archive",True)):
            doc=deepcopy(self.workflow)
            doc["jobs"][role]["steps"][index]["with"][key]=value
            with self.subTest(role=role,key=key),self.assertRaises(ValueError):
                wiring.audit(doc)
        doc=deepcopy(self.workflow)
        doc["jobs"]["macos_arm64"]["steps"][-1]["if"]="success() && steps.verify.outputs.local_digest != ''"
        with self.assertRaisesRegex(ValueError,"report"):
            wiring.audit(doc)
        doc=deepcopy(self.workflow)
        doc["jobs"]["gate"]["steps"][0]["uses"]="actions/checkout@main"
        with self.assertRaisesRegex(ValueError,"unpinned"):
            wiring.audit(doc)

    def test_version_adapter_and_all_missing_commands(self):
        with tempfile.TemporaryDirectory() as name:
            root=Path(name).resolve()
            env=dict(PATH="/usr/bin:/bin", PYTHON=sys.executable, HOME=name, TMPDIR=name, LC_ALL="C")
            for adapter in wiring.ADAPTERS:
                helper=SCRIPTS/(adapter+".sh")
                result=subprocess.run(["/bin/bash",helper], cwd=root, env=env, stdin=subprocess.DEVNULL,
                                      capture_output=True,timeout=10)
                self.assertNotEqual(result.returncode,0,adapter)
            script=SCRIPTS/"release-version.sh"
            def invoke(folder):
                return subprocess.run(["/bin/bash",script,folder],cwd=root,env=env,
                                      capture_output=True,timeout=10)
            valid=invoke(ROOT)
            self.assertEqual((valid.returncode,valid.stdout),(0,b"2.0.0\n"))
            self.assertNotEqual(invoke(root).returncode,0)
            for raw in (b"version: 1.4.0",b"version: 2.0.0\nversion: 2.0.0",b"\xff"):
                (root/"repoconductor.cabal").write_bytes(raw)
                self.assertNotEqual(invoke(root).returncode,0)

    def test_review_and_event_commands_in_fresh_processes(self):
        with tempfile.TemporaryDirectory() as home:
            env=dict(PATH="/usr/bin:/bin",HOME=home,TMPDIR=home,LC_ALL="C")
            command=[sys.executable,"-IBS",SCRIPTS/"release/review.py","a"*40,"b"*40,"a"*40]
            result=subprocess.run(command,cwd=home,env=env,capture_output=True,timeout=8)
            self.assertEqual(result.returncode,0,result.stderr)
            hashes=identity.decode(result.stdout)
            self.assertEqual(set(hashes),set(targets.TARGETS))
            self.assertEqual(len(set(hashes.values())),3)
            for step in workflow.MODES:
                result=subprocess.run([sys.executable,"-IBS",SCRIPTS/"release/workflow.py","job",step],
                                      cwd=home, env=env, stdin=subprocess.DEVNULL,capture_output=True,timeout=8)
                self.assertNotEqual(result.returncode,0)
                self.assertFalse(result.stdout)
                self.assertIn(b"release operation stopped",result.stderr)


if __name__ == "__main__":
    unittest.main()
