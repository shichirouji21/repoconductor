"""Inert ownership fixtures. No release script, compiler or observed binary."""

import os
from pathlib import Path
import signal
import sys
import tempfile
import time
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import identity
import job_owner as jobs


class Reader:
    def __init__(self):
        self.steps = []

    def preflight(self, deadline):
        self.steps.append("preflight")
        return time.monotonic() < deadline

    def register(self, pid, birth):
        self.steps.append("register")
        self.pid = pid
        return birth <= time.time_ns()

    def poll(self, deadline):
        self.steps.append("poll")
        return True

    def drained(self, deadline):
        self.steps.append("drained")
        return True

    def evidence(self):
        return dict(steps=self.steps)


class WaitEvidence(unittest.TestCase):
    def test_worker_requires_exact_wait_pairs(self):
        for result in ((42, False), (42, True), (42, 0x7f), (0, 256), (False, 0),
                       (0, False), (42., 0), (42, None), [42, 0], (42,), None,
                       (42, -1), (42, 65536), (42, float("-inf")), (42, 2**80)):
            child = SimpleNamespace(pid=42, returncode=None)
            with self.subTest(result=result), patch.object(os, "waitpid", return_value=result):
                with self.assertRaises(ValueError):
                    jobs._wait(child)
                self.assertIsNone(child.returncode)
        for raw, code in ((0, 0), (256, 1), (15, -15)):
            child = SimpleNamespace(pid=42, returncode=None)
            with patch.object(os, "waitpid", side_effect=[(0, 0), (42, raw)]):
                self.assertIsNone(jobs._wait(child))
                self.assertEqual(jobs._wait(child), code)
                self.assertEqual(child.returncode, code)

    def test_lost_observation_and_wait_cannot_advance(self):
        for failure in ("parse", "malformed wait", "residual", "no leader"):
            with self.subTest(failure=failure):
                events = []
                owner = SimpleNamespace(deadline=100., interrupted=None, lease=None,
                                        _stop=lambda *args: events.append("stop"))
                child = SimpleNamespace(pid=42, returncode=None)
                monitor = Reader()
                monitor.drained = lambda deadline: failure != "residual"

                def reply():
                    if failure == "parse":
                        raise ValueError("invalid Darwin row")
                    return failure != "no leader"

                task = SimpleNamespace(read=reply, done=SimpleNamespace(is_set=lambda: True))
                waits = [(0, 0), (0, 0)]
                if failure == "no leader":
                    waits.append((0, 0))
                waits.append((42, False if failure == "malformed wait" else 0))
                with patch.object(os, "waitpid", side_effect=waits) as observed, \
                        patch.object(jobs.time, "monotonic", return_value=10.), \
                        patch.object(jobs.time, "sleep"), \
                        patch.object(jobs, "Observation", return_value=task), \
                        patch.object(jobs, "_bounded", side_effect=lambda op, end: op(end)):
                    with self.assertRaises(ValueError):
                        jobs.Owner._wait_and_observe(owner, "relink", child, monitor, 1)
                        events.append("advance")
                self.assertEqual(observed.call_count, len(waits))
                self.assertNotIn("advance", events)
                if failure != "residual":
                    self.assertIn("stop", events)
                if failure == "malformed wait":
                    self.assertIsNone(child.returncode)
                else:
                    self.assertEqual(child.returncode, 0)


class Enrollment(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()
        self.log = self.root / "job.log"
        self.owner = jobs.Owner(self.root, "1"*64, time.monotonic()+18)
        self.reader = Reader()
        self.enterContext(patch.object(jobs.process_table, "Monitor", return_value=self.reader))
        self.python = str(Path(sys.executable).resolve())
        self.env = dict(PATH="/usr/bin:/bin", HOME=str(self.root), TMPDIR=str(self.root))
        self.calls = []

    def execute(self, script="pass", role="relink"):
        result = self.owner.run(role, [self.python, "-IBS", "-c", script], self.root, self.log, self.env)
        self.owner.check()
        self.calls.append("advance")
        return result

    def blocked(self):
        self.assertEqual(self.calls, [])
        with self.assertRaises(ValueError):
            self.owner.check()
        self.assertTrue(self.root.is_dir())

    def test_wait_then_observer_and_immutable_readback(self):
        result = self.execute()
        self.assertGreater(result["pid"], 1)
        self.assertEqual(self.calls, ["advance"])
        self.assertEqual(self.reader.steps[:2], ["preflight", "register"])
        self.assertEqual(self.reader.steps[-1], "drained")
        path = self.root / ".native-relink-done.json"
        value = identity.decode(path.read_bytes())
        self.assertEqual(value["pid"], result["pid"])
        self.assertEqual(value["exit"], 0)
        self.assertEqual(value["start"], result["owner"])
        path.write_bytes(b"{}")
        with self.assertRaisesRegex(ValueError, "generation"):
            self.owner.check()

    def test_durable_claim_precedes_even_an_unsuccessful_spawn(self):
        def fail(*args, **kwargs):
            self.assertTrue((self.root / ".native-relink-start.json").is_file())
            self.assertEqual(self.owner.pending,"relink")
            raise OSError("no launch")
        with patch.object(jobs.subprocess, "Popen", fail), self.assertRaises(OSError):
            self.execute()
        self.blocked()
        self.assertFalse((self.root / ".native-relink-done.json").exists())

    def test_no_launch_without_observation_capability(self):
        with patch.object(self.reader, "preflight", return_value=False), \
                patch.object(jobs.subprocess, "Popen") as start, self.assertRaises(ValueError):
            self.execute()
        start.assert_not_called()
        self.blocked()

    def test_deadline_before_launch(self):
        self.owner.deadline = time.monotonic()-1
        with patch.object(jobs.subprocess, "Popen") as start, self.assertRaises(ValueError):
            self.execute()
        start.assert_not_called()
        self.blocked()

    def test_missing_acknowledgement_after_real_exit(self):
        with self.assertRaises(FileNotFoundError):
            self.execute(role="verify")
        self.assertEqual(self.reader.steps[-1], "drained")
        self.blocked()

    def test_malformed_or_other_generation_acknowledgement(self):
        with self.assertRaisesRegex(ValueError, "generation"):
            self.execute("open('.native-verify-ack.json','wb').write(b'{}')",role="verify")
        self.blocked()

    def test_swapped_pending_record_with_identical_contents(self):
        command = """from pathlib import Path
p=Path('.native-relink-start.json')
p.rename('stale')
p.write_bytes(Path('stale').read_bytes())"""
        with self.assertRaisesRegex(ValueError, "generation"):
            self.execute(command)
        self.blocked()

    def test_cancellation_record_not_a_completion(self):
        with self.assertRaisesRegex(ValueError, "lost native claim"):
            self.execute("from pathlib import Path; Path('.native-relink-stop.json').touch()")
        self.blocked()

    def test_failed_registration_cannot_suppress_wait(self):
        with patch.object(self.reader, "register", return_value=False), self.assertRaisesRegex(ValueError, "enrollment"):
            self.execute()
        self.assertEqual(self.reader.steps[-1],"drained")
        self.blocked()

    def test_poll_failure_while_running_is_latched(self):
        with patch.object(self.reader, "poll", side_effect=ValueError("incomplete")), \
                self.assertRaisesRegex(ValueError, "incomplete"):
            self.execute("import time; time.sleep(.12)")
        self.assertEqual(self.reader.steps[-1],"drained")
        self.blocked()

    def test_inert_interrupt_during_observation_cannot_advance(self):
        # Exercise the actual owner interrupt handler. No signal is sent.
        def interrupt(deadline):
            signal.getsignal(signal.SIGINT)(signal.SIGINT, None)
            return True
        with patch.object(self.reader, "poll", interrupt), self.assertRaisesRegex(ValueError, "interrupted"):
            self.execute("import time; time.sleep(.15)")
        self.assertEqual(self.reader.steps[-1], "drained")
        self.assertTrue((self.root/".native-relink-stop.json").exists())
        self.blocked()

    def test_failed_or_nonterminal_direct_wait_never_discharges_claim(self):
        fake = type("Child", (), {"pid": 42, "returncode": None})()
        for result in ((43, 0), (42, 0x7f), (0, 256), (42,-1)):
            with self.subTest(result=result), patch.object(os, "waitpid", return_value=result), self.assertRaises(ValueError):
                jobs._wait(fake)
        with patch.object(os, "waitpid", side_effect=ChildProcessError), self.assertRaises(ChildProcessError):
            jobs._wait(fake)
        self.assertIsNone(fake.returncode)

    def test_surviving_work_rejects_successful_direct_wait(self):
        with patch.object(self.reader, "drained", return_value=False), \
                self.assertRaisesRegex(ValueError, "not drained"):
            self.execute()
        self.blocked()

    def test_failed_completion_write_prevents_further_work(self):
        original = jobs._write
        def fail_after(path, value):
            result = original(path,value)
            if path.name.endswith("-done.json"):
                raise KeyboardInterrupt
            return result
        with patch.object(jobs, "_write", fail_after), self.assertRaises(KeyboardInterrupt):
            self.execute()
        self.blocked()
        self.assertTrue((self.root / ".native-relink-done.json").exists())

    def test_prior_receipt_replay_prevents_launch(self):
        self.execute()
        fresh = jobs.Owner(self.root, self.owner.scope, time.monotonic()+18)
        with patch.object(jobs.subprocess,"Popen") as start, self.assertRaisesRegex(ValueError,"occupied"):
            fresh.run("relink",[self.python,"-IBS","-c","pass"], self.root,self.log,self.env)
        start.assert_not_called()

    def test_false_absence_does_not_replace_wait(self):
        with patch.object(self.reader,"poll",return_value=False), self.assertRaisesRegex(ValueError,"lost native worker"):
            self.execute("import time; time.sleep(.12)")
        self.assertEqual(self.reader.steps[-1],"drained")
        self.blocked()

    def test_claimed_lease_and_owner_must_match(self):
        path = self.root / ".native-package-start.json"
        argv = [self.python, "-IBS", "-c", "pass"]
        now=time.monotonic_ns()
        claim = dict(role="package", root=jobs._identity(self.root,True), owner=os.getppid(),
                     scope=self.owner.scope, generation="3"*64, start=now, deadline=now+20*10**9,
                     control=jobs._control(argv))
        _, stamp=jobs._write(path,claim)
        with patch.dict(os.environ,{jobs.TICKET:"1"*64}),self.assertRaises(ValueError):
            jobs.Lease(self.root,"package",argv)
        with patch.dict(os.environ,{jobs.TICKET:stamp}):
            lease=jobs.Lease(self.root,"package",argv)
            lease.check()
            with patch.object(os,"getppid",return_value=claim["owner"]+1),self.assertRaises(ValueError):
                lease.complete()
            self.assertFalse((self.root/".native-package-ack.json").exists())
            path.unlink()
            with self.assertRaises(OSError):
                lease.check()


ACK = """
import os,json
from pathlib import Path
assert os.getpid()==os.getpgrp()==os.getsid(0)
claim=os.environ['RC_NATIVE_GENERATION']
with Path('.native-'+ROLE+'-ack.json').open('x') as out:
    out.write(json.dumps(dict(start=claim,pid=os.getpid()),sort_keys=True,separators=(',',':'))+'\\n')
"""


class EnclosingJob(unittest.TestCase):
    def setUp(self):
        import native_job as job
        tmp=tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root=Path(tmp.name).resolve()
        self.job=job
        self.build=self.root/"build"
        self.effects=[]
        self.fault=None
        self.output=self.root/"output"
        self.output.mkdir()
        self.deadlines=[]
        self.enterContext(patch.object(jobs.process_table,"Monitor",Reader))
        self.enterContext(patch.object(job.targets,"check_host"))
        self.enterContext(patch.object(job.review,"check"))
        self.enterContext(patch.object(job.intent,"build_run",return_value={
            "source":"a"*40,"tree":"b"*40,"tag":"v2.0.0"}))
        self.enterContext(patch.object(job.review,"checkout",return_value={"files":{}}))
        self.enterContext(patch.object(job,"_version"))
        self.enterContext(patch.object(job,"build_root",return_value=self.build))
        self.enterContext(patch.object(job.package,"prepare"))
        self.enterContext(patch.object(job,"private_run",self.adapter))
        self.enterContext(patch.object(job.package,"unpack",self.unpack))
        self.enterContext(patch.object(job,"checked_json",return_value={"sha256":"a"*64,"files":{}}))
        self.enterContext(patch.object(job,"report",return_value={}))
        self.enterContext(patch.object(job.transfers,"receipt",return_value={"checks":{}}))
        self.enterContext(patch.object(job.retained,"verify"))
        self.enterContext(patch.object(job,"_safe_summary",return_value={}))
        self.enterContext(patch.object(job.review,"export",lambda *a:self.effects.append("export")))
        self.enterContext(patch.object(job.transfers,"name",return_value="fixture"))

    def unpack(self,*args):
        self.effects.append("unpack")
        directory=self.build/"verification"
        directory.mkdir()
        (directory/"repoconductor-v2.0.0-macos-arm64.tar.gz").write_bytes(b"fixture")
        return directory

    def adapter(self,step,root,target,tag,destination,logs,owner):
        self.effects.append(step)
        self.deadlines.append(owner.deadline)
        if self.fault==step:
            owner.pending=step
            raise KeyboardInterrupt
        if self.fault=="missing" and step=="verify":
            return
        command=[str(Path(sys.executable).resolve()),"-IBS","-c","ROLE="+repr(step)+"\n"+ACK]
        info=owner.run(step,command,root,logs/(step+".log"),dict(PATH="/usr/bin:/bin",HOME=str(root),TMPDIR=str(root)))
        self.assertIn("completion",info)
        if self.fault=="receipt" and step=="verify":
            (root/".native-package-done.json").unlink()

    def run_job(self):
        return self.job.execute(dict(mode="report"),10,"macos-arm64",22,self.root,self.output)

    def test_both_positive_waits_allow_private_removal(self):
        self.run_job()
        self.assertEqual(self.effects,["package","unpack","verify"])
        self.assertEqual(len(set(self.deadlines)),1)
        self.assertFalse(self.build.exists())

    def test_outer_pending_package_never_extracts(self):
        self.fault="package"
        with self.assertRaises(KeyboardInterrupt):
            self.run_job()
        self.assertEqual(self.effects,["package"])
        self.assertTrue(self.build.is_dir())

    def test_outer_pending_verifier_never_exports_or_cleans(self):
        self.fault="verify"
        with self.assertRaises(KeyboardInterrupt):
            self.run_job()
        self.assertEqual(self.effects,["package","unpack","verify"])
        self.assertTrue(self.build.is_dir())
        self.assertFalse(any(self.output.iterdir()))

    def test_missing_completion_never_counts_as_an_inert_success(self):
        self.fault="missing"
        with self.assertRaisesRegex(ValueError,"incomplete native"):
            self.run_job()
        self.assertTrue(self.build.exists())

    def test_lost_prior_wait_blocks_reuse(self):
        self.fault="receipt"
        with self.assertRaises(FileNotFoundError):
            self.run_job()
        self.assertTrue(self.build.exists())
