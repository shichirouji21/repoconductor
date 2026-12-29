"""Small release-record fixtures. No network, builds, or installed programs."""

from copy import deepcopy
import hashlib
import math
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

import archives
import identity
import targets


def sha(data):
    return hashlib.sha256(data).hexdigest()


def run(mode="candidate", repository="fixture/candidate", number=11):
    return dict(repository=repository, repository_id=101, owner_id=202, intent="8"*64, event="workflow_dispatch", mode=mode,
                ref="refs/heads/master", run_id=number, attempt=1, tag="v2.0.0",
                source="1"*40, tree="2"*40, tooling="3"*40, inputs="4"*64,
                tag_object="a"*40 if mode == "attach" else None,
                draft_id=124 if mode == "attach" else None)


def entries():
    items = {}
    helpers = ("git git-http-fetch git-http-push git-merge-octopus git-merge-one-file "
               "git-merge-resolve git-receive-pack git-remote-ftp git-remote-ftps git-remote-http "
               "git-remote-https git-sh-i18n git-sh-i18n--envsubst git-sh-setup git-submodule "
               "git-upload-archive git-upload-pack").split()
    for path in ["bin/repoconductor", "libexec/ssh/ssh", "libexec/ssh/ssh-sk-helper",
                 "libexec/toybox", "licenses/NOTICE.md", "share/git-core/templates/description",
                 "share/git-core/templates/info/exclude", *("libexec/git-core/"+f for f in helpers)]:
        for folder in Path(path).parents:
            if folder != Path("."):
                items[str(folder)] = dict(type="dir", mode=0o755)
        data = path.encode()
        data_file = path.startswith(("share/", "licenses/")) or path.endswith(("git-sh-setup","git-sh-i18n"))
        items[path] = dict(type="file", mode=0o644 if data_file else 0o755,
                           sha256=sha(data), size=len(data))
    return items


def receipt(context, target, job):
    return dict(schema=1, run=deepcopy(context), target=target,
                job_id=job, host=targets.TARGETS[target].host,
                asset=targets.asset(context["tag"], target), sha256=sha(target.encode()),
                size=123, files=entries(),
                checks={name: dict(count=1, sha256=sha((name+target).encode()))
                        for name in identity.CHECKS})


def receipts(context):
    return [receipt(context, target, job) for job, target in enumerate(targets.TARGETS, 101)]


def record(context):
    return identity.collect(context, receipts(context))


INVALID = [True, False, None, 0, -1, 2**1000, 1.0, math.nan, math.inf, -math.inf,
           "", " ", "01", [], {}, b"\xff", "1\n", "\udcff"]


class IdentityTests(unittest.TestCase):
    def setUp(self):
        self.first = run()
        self.second = run("attach", number=12)

    def test_exact_target_set(self):
        self.assertEqual(targets.assets("v2.0.0"), {
            "repoconductor-v2.0.0-linux-x64.tar.gz",
            "repoconductor-v2.0.0-linux-arm64.tar.gz",
            "repoconductor-v2.0.0-macos-arm64.tar.gz",
            "SHA256SUMS"})
        for bad in [*INVALID, "v2.0", "v2.0.0-rc", "2.0.0", "v02.0.0", "v2.0.0\n", "v１.0.0"]:
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                targets.assets(bad)
        for bad in [*INVALID, "macos-x64", "linux-x86-64"]:
            with self.assertRaises(ValueError):
                targets.asset("v2.0.0", bad)
        for system, machine, key in [("Darwin", "arm64", "macos-arm64"),
                                     ("Linux", "aarch64", "linux-arm64"),
                                     ("Linux", "x86_64", "linux-x64")]:
            self.assertEqual(targets.native(system, machine), key)
        for names in [("Darwin", "x86_64"), ("Windows", "ARM64"), (None, "amd64")]:
            with self.assertRaises(ValueError):
                targets.native(*names)

    def test_invalid_context(self):
        for key in ["run_id", "attempt", "repository", "source", "tree", "tooling",
                    "inputs", "ref", "tag", "mode", "event"]:
            for bad in INVALID:
                with self.subTest(key=key, bad=bad), self.assertRaises(ValueError):
                    identity.validate_run(self.first | {key: bad})
        for delta in [{"repository": "a/.."}, {"repository": "ab/.git"}, {"event": "push"},
                      {"mode": "attach"}, {"mode": "public"}, {"mode": "report", "draft_id": 1},
                      {"attempt": 0}, {"extra": "ok"}, {"source": "0"*40}, {"ref": "refs/tags/v2.0.0"}]:
            with self.assertRaises(ValueError):
                identity.validate_run(self.first | delta)
        for key in ("run_id", "tag_object", "inputs"):
            with self.assertRaises(ValueError):
                identity.validate_run({k: v for k,v in self.first.items() if k != key})

    def test_exact_product_and_default_branch(self):
        context = run(repository=identity.PRODUCT)
        identity.validate_run(context)
        for bad in [{"ref": "refs/heads/main"}, {"repository": identity.PRODUCT.lower()}]:
            with self.assertRaisesRegex(ValueError, "production"):
                identity.validate_run(context | bad)

    def test_json_and_binding(self):
        data = identity.encode(record(self.first))
        self.assertEqual(identity.decode(data), record(self.first))
        for bad in [b"\xff", b"[]", b'{"a":1,"a":2}', b'{"a":1.0}', b'{"a":1e3000}',
                    b'{"a":NaN}', b'{"a":Infinity}', b'{"a":-Infinity}', b'{"a":"\\udc80"}',
                    b"{" * 10000, b'{"a":' + b"1"*5000 + b'}', data+b"\n"]:
            with self.subTest(bad=bad[:24]), self.assertRaises(ValueError):
                identity.decode(bad)
        self.assertEqual(identity.read_record(data, sha(data), self.first), record(self.first))
        with self.assertRaisesRegex(ValueError, "digest"):
            identity.read_record(data, "b"*64, self.first)
        with self.assertRaises(ValueError):
            identity.read_record(data, sha(data), self.second)

    def test_record_contract(self):
        original = receipts(self.first)
        for key in ("schema", "target", "job_id", "size", "host", "asset", "sha256", "checks", "files"):
            for bad in INVALID:
                with self.subTest(key=key, bad=bad), self.assertRaises(ValueError):
                    identity.collect(self.first, [original[0] | {key:bad}, *original[1:]])
        for key in identity.CHECKS:
            batch = deepcopy(original)
            batch[0]["checks"].pop(key)
            with self.assertRaisesRegex(ValueError, "checks"):
                identity.collect(self.first, batch)
            for bad in INVALID:
                batch = deepcopy(original)
                batch[0]["checks"][key]["count"] = bad
                with self.assertRaises(ValueError):
                    identity.collect(self.first, batch)
        for broken in (original[:2], original + [original[0]], [original[0], *original[:2]],
                       [original[1] | {"target":original[0]["target"]}, *original[1:]],
                       [original[0] | {"job_id":original[1]["job_id"]}, *original[1:]]):
            with self.assertRaises(ValueError):
                identity.collect(self.first, broken)
        for key, value in [("run_id",21),("attempt",2),("tooling","c"*40),("source","c"*40),
                           ("tree","c"*40),("inputs","c"*64),("repository","other/repo")]:
            batch = deepcopy(original)
            batch[0]["run"][key] = value
            with self.assertRaisesRegex(ValueError, "run"):
                identity.collect(self.first, batch)
        for mode in ["report", "public"]:
            with self.assertRaises(ValueError):
                record(self.first | {"mode":mode})

    def test_entries(self):
        for missing, item in entries().items():
            if item["type"] == "dir":
                continue
            batch=receipts(self.first)
            del batch[0]["files"][missing]
            with self.subTest(missing=missing), self.assertRaises(ValueError):
                identity.collect(self.first,batch)
        for path in ("../escape","/unsafe","bin/..","bin/repoconductor/child","bin/REPOCONDUCTOR",
                     "no-parent/item","bad\nname","bin\\evil","bin/:value"):
            items=entries()
            items[path]=items["bin/repoconductor"]
            with self.assertRaises(ValueError):
                archives.validate_inventory(items)
        for field in ("size","mode","type","sha256"):
            for bad in INVALID:
                items=entries()
                items["bin/repoconductor"][field]=bad
                with self.assertRaises(ValueError):
                    archives.validate_inventory(items)

    def test_attachment_and_recovery(self):
        old=record(self.first)
        new=record(self.second)
        identity.compare(old, new)
        for field,value in (("job_id",True),("sha256","c"*64),("size",456)):
            wrong=deepcopy(new)
            wrong["receipts"][0][field]=value
            with self.assertRaises(ValueError):
                identity.compare(old,wrong)
        for key in ("source", "tree", "inputs", "tooling"):
            changed=record(self.second | {key:"a"*len(self.first[key])})
            with self.assertRaisesRegex(ValueError, key):
                identity.compare(old,changed)
        for path in ("bin/repoconductor","libexec/git-core/git-submodule","licenses/NOTICE.md"):
            different=deepcopy(new)
            different["receipts"][1]["files"][path]["sha256"]="f"*64
            with self.assertRaisesRegex(ValueError,"payload"):
                identity.compare(old,different)
        with self.assertRaisesRegex(ValueError,"independent"):
            identity.compare(record(self.first | {"run_id":12,"attempt":3}),new)
        for pair in [(new,new),(old,old)]:
            with self.assertRaises(ValueError):
                identity.compare(*pair)
        corrected=self.second | {"tooling":"d"*40}
        witness=self.first | {"tooling":"d"*40,"tag_object":corrected["tag_object"]}
        identity.compare(record(witness),record(corrected))
        with self.assertRaisesRegex(ValueError,"tag object"):
            identity.compare(record(witness | {"tag_object":"e"*40}),record(corrected))

    def test_venue(self):
        initial=run(repository="fixture/final-rehearsal")
        production=record(run("attach",identity.PRODUCT,22))
        for origin in [None,"fixture/early-rehearsal",identity.PRODUCT]:
            with self.assertRaises(ValueError):
                identity.compare(record(initial),production,final_scratch=origin)
        identity.compare(record(initial),production,final_scratch=initial["repository"])
        with self.assertRaises(ValueError):
            identity.compare(record(initial),record(self.second),final_scratch=initial["repository"])
        with self.assertRaises(ValueError):
            identity.compare(record(run(repository=identity.PRODUCT)),production)

    def test_candidate_cannot_be_a_different_attempt_of_the_same_run(self):
        changed = run("attach", number=11) | {"attempt": 2}
        with self.assertRaisesRegex(ValueError, "independent"):
            identity.compare(record(self.first), record(changed))

    def test_job_evidence_is_required_and_not_interchangeable(self):
        batch = receipts(self.first)
        batch[1]["checks"]["linkage"] = batch[1]["checks"]["build"]
        with self.assertRaisesRegex(ValueError, "evidence"):
            identity.collect(self.first, batch)
        batch = receipts(self.first)
        batch[1]["checks"]["runtime"]["skipped"] = 1
        with self.assertRaisesRegex(ValueError, "check"):
            identity.collect(self.first, batch)

    def test_native_reports_are_bound_to_actual_inputs(self):
        batches = receipts(self.first)
        proofs = {}
        for row in batches:
            reports = {}
            for name in identity.CHECKS:
                body = dict(schema=1, run=self.first, target=row["target"], job_id=row["job_id"],
                            archive=row["sha256"], check=name, count=1, status="passed",
                            evidence_sha256=sha(name.encode()))
                reports[name] = identity.encode(body)
                row["checks"][name]["sha256"] = sha(reports[name])
            proofs[row["target"]] = reports
        self.assertEqual(identity.collect_verified(self.first, batches, proofs),
                         identity.collect(self.first, batches))
        missing = deepcopy(proofs)
        name = batches[0]["target"]
        del missing[name]["runtime"]
        with self.assertRaisesRegex(ValueError, "evidence"):
            identity.collect_verified(self.first, batches, missing)
        wrong = deepcopy(proofs)
        wrong[name]["runtime"] = proofs[name]["build"]
        with self.assertRaisesRegex(ValueError, "digest"):
            identity.collect_verified(self.first, batches, wrong)
        for field in ({"run": self.first | {"attempt": 2}}, {"schema": True},
                      {"status":"skipped"}, {"count":True}, {"job_id":True},
                      {"job_id":999}, {"target":"unknown"}, {"archive":"e"*64},
                      {"count":2}, {"check":"build"}, {"evidence_sha256":None}):
            with self.subTest(field=field):
                wrong = deepcopy(proofs)
                rows = deepcopy(batches)
                raw = identity.encode(identity.decode(proofs[name]["runtime"]) | field)
                wrong[name]["runtime"] = raw
                rows[0]["checks"]["runtime"]["sha256"] = sha(raw)
                with self.assertRaises(ValueError):
                    identity.collect_verified(self.first, rows, wrong)

    def test_bound_and_ordered(self):
        data=record(self.first)
        rows=receipts(self.first)
        self.assertEqual(identity.collect(self.first,list(reversed(rows))),data)
        rows[0]["files"].clear()
        self.assertTrue(data["receipts"][0]["files"])
        for bad in [data | {"schema":True}, data | {"extra":{}},
                    data | {"receipts":data["receipts"][::-1]},
                    data | {"sums":"0"*64}]:
            blob=identity.encode(bad)
            with self.assertRaises(ValueError):
                identity.read_record(blob,sha(blob),self.first)
        expected="".join(f"{r['sha256']}  {r['asset']}\n" for r in sorted(data["receipts"], key=lambda r:r["asset"]))
        self.assertEqual(identity.sums(data),expected.encode())
        self.assertEqual(sha(expected.encode()),data["sums"])

    def test_fresh_record_check(self):
        with tempfile.TemporaryDirectory() as place:
            d=Path(place)
            witness,expected=d/"record.json",d/"run.json"
            expected.write_bytes(identity.encode(self.first))
            witness.write_bytes(identity.encode(record(self.first)))
            cmd=[sys.executable,"-IBS",str(Path(identity.__file__)),str(expected),str(witness),
                 archives.digest(witness)]
            def check(ok):
                p=subprocess.run(cmd,cwd=d,capture_output=True,stdin=subprocess.DEVNULL,timeout=4)
                self.assertEqual(p.returncode,0 if ok else 1,p.stderr)
                if ok:
                    self.assertEqual(p.stdout,identity.sums(record(self.first)))
                else:
                    self.assertEqual(p.stdout,b"")
                    self.assertIn(b"invalid release record",p.stderr)
            check(True)
            witness.write_bytes(witness.read_bytes()+b" ")
            check(False)
            witness.unlink()
            check(False)


if __name__=="__main__":
    unittest.main()
