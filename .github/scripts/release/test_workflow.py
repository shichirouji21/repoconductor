"""Workflow preconditions and effect counts with all network operations replaced."""

from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import identity
import intent
import review
import targets
from test_intent import fixture, attach, context
import workflow


class Workflow(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name).resolve()

    def test_adapter_boundaries(self):
        for mode, step in (("report","public"),("public","build"),("candidate","draft"),
                           ("report","collect"),("public","attach"),("candidate","attach"),
                           ("attach","public"),("report","export")):
            with self.assertRaises(ValueError):
                workflow.permitted(step, mode)
        for mode in ("candidate","report","attach","public"):
            workflow.permitted("gate",mode)
            self.assertEqual(len([s for s in workflow.expected_jobs(mode).values() if s=="success"]),
                             {"candidate":5,"report":4,"attach":7,"public":4}[mode])

    def test_visible_output_and_no_newlines(self):
        path = self.root / "output"
        workflow.outputs(path, {"mode":"attach","source":"1"*40})
        self.assertIn("mode=attach\n",path.read_text())
        for injection in ("a\nb","x\rname","", "'\n", "a::", "$GITHUB_TOKEN"):
            with self.assertRaises(ValueError):
                workflow.outputs(path, {"mode":injection})

    def test_authority_must_precede_reads(self):
        value = fixture()
        env, webhook = context(value)
        with patch.object(workflow.dispatch, "run") as api:
            for field in ("GITHUB_RUN_ATTEMPT","GITHUB_ACTOR","GITHUB_REF","GITHUB_WORKFLOW_REF"):
                with self.assertRaises(ValueError):
                    workflow.authenticate("gate", env | {field:"unapproved"}, webhook, "offline")
            with self.assertRaises(ValueError):
                workflow.authenticate("draft",env,webhook,"offline")
            api.assert_not_called()

    def test_draft_never_writes(self):
        value=attach()
        with patch.object(workflow.release_control, "draft_state",return_value={
                "release_id":value["release_id"],"fingerprint":"f"*64}) as observe, \
                patch.object(workflow.release_control, "attach") as effect:
            self.assertEqual(workflow.draft(value,"offline"),"f"*64)
            with self.assertRaises(ValueError):
                workflow.draft(value | {"release_id":93},"offline")
            self.assertEqual(observe.call_count,2)
            effect.assert_not_called()

    def test_exact_native_job_and_upload(self):
        stage = {"name":"Export verified native bytes","status":"completed","conclusion":"success"}
        jobs = {k:dict(id=i,labels=[v.runner],steps=[stage]) for i,(k,v) in enumerate(targets.TARGETS.items(),1)}
        expected = {k:v["id"] for k,v in jobs.items()}
        self.assertEqual(workflow.producers(jobs),expected)
        for change in (dict(labels=["other"]),dict(steps=[]),dict(steps=[stage,stage]),
                       dict(steps=[stage | {"conclusion":"skipped"}]),dict(id=True),dict(id=1)):
            with self.assertRaises(ValueError):
                workflow.producers(jobs | {"linux-x64":jobs["linux-x64"] | change})

    def test_missing_approval_cannot_attach(self):
        with patch.object(workflow.release_control, "attach") as effect:
            with self.assertRaises((ValueError,FileNotFoundError)):
                workflow.attach(attach(),190,"offline",self.root/"absent",self.root,"b"*64,"a"*64)
            effect.assert_not_called()


if __name__ == "__main__":
    unittest.main()
