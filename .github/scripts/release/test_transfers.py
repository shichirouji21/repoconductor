"""Offline inter-job data controls. No action, installer or API request."""

from copy import deepcopy
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch
import zipfile

import archives
import identity
import intent
import review
import targets
import test_bundle
import transfers
from test_intent import fixture
import witness


class Transfers(unittest.TestCase):
    def setUp(self):
        # Small non-runnable images. Exercise the real transport, proof
        # inventory and binding checks with a single member per category.
        self.layout = {k:{k+".proof"} for k in identity.CHECKS}
        for mocked in (patch("evidence.layout", return_value=self.layout),
                       patch("retained.verify", return_value=None)):
            mocked.start()
            self.addCleanup(mocked.stop)
        self.f = test_bundle.BundleTests("test_round_trip")
        self.f.setUp()
        self.addCleanup(self.f.doCleanups)
        self.value = fixture()
        self.run = intent.build_run(self.value, 70)
        self.dir = self.f.root / "transfers"
        self.dir.mkdir()
        self.jobs = {}
        self.artifacts = {}
        self.rows = []
        for i, original in enumerate(self.f.rows):
            row = original | {"run":self.run}
            target = row["target"]
            files = self.f.root / ("native-" + target)
            files.mkdir()
            evidence = {k: {"evidence":{k+".proof":k.encode()}, "count":2} for k in identity.CHECKS}
            native = transfers.receipt(self.run, target, row["job_id"], row["files"],
                                       self.f.assets / row["asset"], evidence, files)
            self.rows.append(native)
            path = self.dir / transfers.name(self.run, target)
            transfers.native_file(path, files, self.f.assets, native)
            self.jobs[target] = row["job_id"]
            self.artifacts[path.name] = dict(id=i+201, sha256=archives.digest(path), size=archives.size(path))

    def collect(self, path, value=None, number=70):
        return transfers.collect(value or self.value, number, self.jobs, self.artifacts, self.dir, path)

    def test_exact_record_recovery(self):
        stage = self.f.root / "assembled"
        record = self.collect(stage)
        self.assertEqual(record, identity.collect(self.run,self.rows))
        bundle = self.dir / transfers.name(self.run,"bundle")
        transfers.bundle_file(bundle, stage, record)
        out = self.f.root / "restored"
        result = transfers.restore(bundle, out, intent.digest(record), self.run)
        self.assertEqual(record,result)
        self.assertEqual((out / "record.json").read_bytes(),identity.encode(record))
        self.assertEqual((out / "run.json").read_bytes(),identity.encode(self.run))
        self.assertEqual({p.name for p in (out / "assets").iterdir()},targets.assets(self.run["tag"]))
        with self.assertRaises(ValueError):
            transfers.restore(bundle, self.f.root / "bad", "a"*64, self.run)
        self.assertFalse((self.f.root / "bad").exists())

    def test_job_or_artifact_changes(self):
        for key in ("sha256","size","id"):
            entry = next(iter(self.artifacts.values()))
            before = entry[key]
            entry[key] = "a"*64 if key=="sha256" else -2
            with self.assertRaises(ValueError):
                self.collect(self.f.root / ("changed-"+key))
            entry[key] = before
        with self.assertRaises(ValueError):
            self.collect(self.f.root / "report", fixture("report"))
        with self.assertRaises(ValueError):
            self.collect(self.f.root / "changed", number=71)
        self.jobs["linux-x64"]=123
        with self.assertRaisesRegex(ValueError, "job"):
            self.collect(self.f.root / "wrong")
        self.assertFalse((self.f.root / "wrong").exists())

    def test_archive_has_no_control_over_extraction(self):
        for i, member in enumerate(["../outside", "absolute/path", "/tmp/file", "file", "META.json"]):
            file = self.f.root / str(i)
            with zipfile.ZipFile(file,"w") as archive:
                archive.writestr(member,b"bad")
            with self.assertRaises(ValueError):
                transfers.restore(file, self.f.root / "wrong", "b"*64,self.run)
            self.assertFalse((self.f.root / "wrong").exists())

    def test_each_gate_has_real_bytes(self):
        row=self.rows[0]
        audit=self.f.root/("native-"+row["target"])
        for key in identity.CHECKS:
            path=audit/(key+".json")
            original=path.read_bytes()
            path.write_bytes(b"{}")
            with self.assertRaisesRegex(ValueError,"report"):
                transfers.native_file(self.f.root / ("bad-"+key),audit,self.f.assets,row)
            path.write_bytes(original)

    def test_proof_file_loss_or_joint_replacement(self):
        row = self.rows[0]
        audit = self.f.root / ("native-" + row["target"])
        key = "replacement.proof"
        original = (audit / key).read_bytes()
        for change in (None, b"", b"forged"):
            if change is not None:
                (audit / key).write_bytes(change)
            else:
                (audit / key).unlink()
            with self.assertRaises((ValueError, FileNotFoundError)):
                transfers.native_file(self.f.root / transfers.name(self.run,row["target"]),
                                      audit,self.f.assets,row)
            (audit / key).write_bytes(original)
        (audit / "unexpected.txt").write_text("extra")
        with self.assertRaises(ValueError):
            transfers.native_file(self.f.root / transfers.name(self.run,row["target"]),audit,self.f.assets,row)

    def test_all_three_originals_required_after_expiry(self):
        import workflow
        stage=self.f.root/"collect"
        record=self.collect(stage)
        archive=self.f.root/transfers.name(self.run,"bundle")
        transfers.bundle_file(archive,stage,record)
        original=self.f.root/"retained"
        artifacts=self.artifacts|{archive.name:dict(id=878,size=archives.size(archive),sha256=archives.digest(archive))}
        steps=[dict(name="Export verified native bytes",status="completed",conclusion="success")]
        observed=dict(run=dict(run_id=70,attempt=1,conclusion="success",status="completed"),
                      jobs={key:dict(id=n,labels=[targets.TARGETS[key].runner],steps=steps)
                            for key,n in self.jobs.items()},artifacts=artifacts)
        from types import SimpleNamespace
        args=SimpleNamespace(folder=original,bundle=archive,native=self.dir,bundle_id="878",
                             bundle_digest=archives.digest(archive),record_digest=intent.digest(record))
        with patch.object(review,"check"):
            result=workflow.retain(args,self.value,observed)
            trusted=result["retention"]
            self.assertEqual(workflow.offline(original,trusted)["record"],args.record_digest)
            with self.assertRaises(ValueError):
                workflow.offline(original,"1"*64)
            file=original/"native"/next(iter(self.artifacts))
            data=file.read_bytes()
            for change in (None,data[:-2],data+b"x"):
                if change is None:
                    file.unlink()
                else:
                    file.write_bytes(change)
                with self.assertRaises((ValueError, FileNotFoundError)):
                    workflow.offline(original,trusted)
            file.write_bytes(data)
            (original/"assets/extra").write_bytes(b"extra")
            with self.assertRaises(ValueError):
                workflow.offline(original,trusted)
            (original/"assets/extra").unlink()
            (original/"intent.json").write_bytes(identity.encode(self.value|{"approval":"d"*64}))
            with self.assertRaises(ValueError):
                workflow.offline(original,trusted)

    def test_artifact_output_must_match_api_evidence(self):
        ids={k:dict(id=str(v["id"]),sha256=v["sha256"]) for k,v in self.artifacts.items()}
        transfers.match(ids,self.artifacts)
        for key,bad in [("id",1),("id","0201"),("sha256","c"*64),("extra","other")]:
            changed=deepcopy(ids)
            next(iter(changed.values()))[key]=bad
            with self.assertRaises(ValueError):
                transfers.match(changed,self.artifacts)


if __name__ == "__main__":
    unittest.main()
