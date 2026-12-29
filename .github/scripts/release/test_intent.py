"""Authority, workflow inputs and independent record binding. Offline only."""
from copy import deepcopy
import hashlib
from pathlib import Path
import tempfile
import unittest

import identity
import intent
import targets
from test_identity import record
import witness


def fixture(mode="candidate"):
    return dict(schema=1, mode=mode, repository="shichirouji21/repoconductor-trial-abc123",
                repository_id=101, owner_id=202, actor="shichirouji21", actor_id=202,
                default_branch="main", source="1"*40, tree="2"*40, tooling="1"*40, tag="v2.0.0",
                tag_object=None, release_id=None, approval="3"*64,
                reviews={t: hashlib.sha256(t.encode()).hexdigest() for t in targets.TARGETS},
                clearance=None if mode=="report" else {t:"4"*64 for t in targets.TARGETS},
                correlation="a"*32, not_before="2026-12-29T11:00:00Z", not_after="2026-12-29T11:10:00Z",
                baseline=None, override=False, deferred=False)


def anchor(run):
    document = record(run)
    return dict(record=witness.compact(document), digest=intent.digest(document))


def attach():
    value = fixture()
    prior = intent.build_run(value, 120)
    value.update(mode="attach", tag_object="a"*40, release_id=42,
                 baseline=anchor(prior), correlation="b"*32)
    return value


def context(value):
    name = value["repository"]
    ref = "refs/heads/" + value["default_branch"]
    env = dict(GITHUB_REPOSITORY=name, GITHUB_REPOSITORY_ID="101", GITHUB_REPOSITORY_OWNER="shichirouji21",
               GITHUB_REPOSITORY_OWNER_ID="202", GITHUB_ACTOR=value["actor"], GITHUB_ACTOR_ID="202",
               GITHUB_TRIGGERING_ACTOR=value["actor"], GITHUB_SHA=value["tooling"], GITHUB_REF=ref,
               GITHUB_WORKFLOW_REF=name+"/.github/workflows/release-binaries.yml@"+ref, GITHUB_RUN_ID="190",
               GITHUB_WORKFLOW_SHA=value["tooling"], GITHUB_RUN_ATTEMPT="1", GITHUB_EVENT_NAME="workflow_dispatch",
               GITHUB_SERVER_URL="https://github.com", GITHUB_API_URL="https://api.github.com")
    actor = dict(id=202,login=value["actor"])
    webhook = dict(ref=ref, inputs=intent.payload(value)["inputs"], sender=actor,
                   repository=dict(id=101,full_name=name,owner=actor,default_branch="main",
                                   fork=False, private=False, archived=False, disabled=False))
    return env, webhook


class Approval(unittest.TestCase):
    def test_manual_modes_and_input_digest(self):
        for value in [fixture(), fixture("report"), attach()]:
            meta, webhook = context(value)
            self.assertEqual(intent.event(meta, webhook), value)
            self.assertEqual(intent.expectation(value)["digest"], intent.digest(value))
            self.assertEqual(intent.expectation(value)["display_title"],
                             "release " + value["mode"] + " " + value["correlation"] + " " + intent.digest(value))
            self.assertEqual(intent.build_run(value,190)["intent"], intent.digest(value))
        now = attach()
        later = now | dict(mode="public", baseline=anchor(intent.build_run(now,190)),
                           correlation="c"*32, deferred=True, tooling="e"*40)
        intent.validate(later)
        with self.assertRaises(ValueError):
            intent.build_run(later,222)
        with self.assertRaises(ValueError):
            intent.validate(later | {"deferred":False})

    def test_bad_dispatch_and_event(self):
        value = attach()
        meta, event = context(value)
        for key in meta:
            with self.subTest(key=key), self.assertRaises(ValueError):
                intent.event(meta | {key:"other"}, event)
        for key,bad in (("fork",True),("private",True),("id","101"),("default_branch","master"),
                        ("owner",{"id":True}),("full_name","other/project")):
            with self.assertRaises(ValueError):
                intent.event(meta, event | {"repository":event["repository"] | {key:bad}})
        for key in ("intent","correlation","mode","digest","extra"):
            with self.assertRaises(ValueError):
                intent.event(meta,event | {"inputs":event["inputs"] | {key:"wrong"}})
        for bad in (None, {}, {"i":1}):
            with self.assertRaises(ValueError):
                intent.event(meta,event | {"inputs":bad})

    def test_refusals_before_effects(self):
        value = fixture()
        for key in value:
            with self.subTest(key=key), self.assertRaises(ValueError):
                intent.validate({k:v for k,v in value.items() if k != key})
        for change in (dict(actor="other"),dict(actor_id=True),dict(owner_id=201),dict(tag="v1.4.0"),
                       dict(extra=False),dict(source="2"*40),dict(correlation="x"*32),dict(override=1),
                       dict(repository="shichirouji21/other"),dict(repository_id=False),dict(clearance={}),
                       dict(mode="report"),dict(approval=None),dict(not_after=value["not_before"]),
                       dict(reviews={"linux-x64":"f"*64}),dict(release_id=1),dict(deferred=True)):
            with self.subTest(change=change), self.assertRaises(ValueError):
                intent.validate(value|change)
        for bad in (True, None, [], {}, 0, -1, 2**80, float("nan"), float("inf"), float("-inf")):
            with self.assertRaises(ValueError):
                intent.validate(value | {"repository_id": bad})

    def test_venue_substitution_and_recovery(self):
        value = attach()
        production = value | dict(repository=identity.PRODUCT,repository_id=303,default_branch="master")
        with self.assertRaises(ValueError):
            intent.validate(production)
        correct = fixture() | {"repository":"shichirouji21/repoconductor-final-abc123"}
        production.update(baseline=anchor(intent.build_run(correct,120)))
        intent.validate(production)
        with self.assertRaises(ValueError):
            intent.validate(production | {"repository_id":101})
        recovery = fixture() | {"tag_object":value["tag_object"], "tooling":"d"*40}
        intent.validate(recovery)
        next_run = value | {"tooling":"d"*40, "baseline":anchor(intent.build_run(recovery,121))}
        intent.validate(next_run)
        with self.assertRaises(ValueError):
            intent.validate(next_run | {"tag_object":"e"*40})
        with self.assertRaises(ValueError):
            intent.build_run(next_run,121)

    def test_canonical_limits(self):
        raw = identity.encode(fixture())
        for data in [b"",b"\xff",raw[:-1],raw+b" ",raw+b"a"*65536,
                     raw.replace(b'"schema":1',b'"schema":1,"schema":1')]:
            with self.assertRaises(ValueError):
                intent.parse(data,hashlib.sha256(data).hexdigest())
        with self.assertRaises(ValueError):
            intent.parse(raw,"5"*64)
        self.assertEqual(intent.parse(raw,intent.digest(fixture())),fixture())
        with self.assertRaises(ValueError):
            intent.bounds({"inputs":{"x":"\\" * 34000}})
        with self.assertRaises(ValueError):
            intent.bounds({"inputs":{"x":"日" * 25000}})
        with self.assertRaises(ValueError):
            intent.bounds({"inputs":{str(n):"z" for n in range(26)}})


if __name__ == "__main__":
    unittest.main()
