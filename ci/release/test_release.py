#!/usr/bin/env python3
"""Tests of the release steps that need neither a compiler nor GitHub: python3 -B ci/release/test_release.py"""

import argparse
import contextlib
import datetime
import hashlib
import io
import json
import os
import pathlib
import re
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

sys.dont_write_bytecode = True
import common  # noqa: E402
import build  # noqa: E402
import check  # noqa: E402
import check_notices  # noqa: E402
import collect  # noqa: E402
import public  # noqa: E402
import publish  # noqa: E402
import session  # noqa: E402
import verify  # noqa: E402

COMMIT, OTHER = "c" * 40, "d" * 40
VERSION = common.version()
TAG = f"v{VERSION}"


class StandIn(publish.GitHub):
    """GitHub as far as the publisher uses it. It counts what is written and can lose an answer after a write."""

    def __init__(self):
        super().__init__("someone/scratch")
        self.head, self.push, self.refs, self.objects, self.rows, self.data = COMMIT, True, {}, {}, [], {}
        self.writes, self.lose, self.numbers = [], None, iter(range(100, 1000))

    def tag(self, commit=COMMIT, message=None):
        number = f"{next(self.numbers):040x}"
        self.objects[number] = {"sha": number, "tag": TAG, "message": message, "object": {"type": "commit", "sha": commit}}
        self.refs[f"refs/tags/{TAG}"] = {"type": "tag", "sha": number}
        return number

    def call(self, method, path, body=None, headers=(), file=None):
        answer = self.answer(method, path.replace(self.base, "", 1).lstrip("/"), body, file)
        if method != "GET":
            self.writes.append((method, path))
            if self.lose == len(self.writes):
                raise common.Refused("the answer was lost")
        return answer if isinstance(answer, bytes) else json.dumps(answer).encode()

    def answer(self, method, path, body, file):
        def row(number):
            found = [row for row in self.rows if row["id"] == int(number)]
            common.need(found, "404")
            return found[0]
        if method == "GET" and path == "":
            return {"full_name": self.repository, "default_branch": "master", "permissions": {"push": self.push}}
        if path == "git/ref/heads/master":
            return {"ref": "refs/heads/master", "object": {"type": "commit", "sha": self.head}}
        if path.startswith("git/matching-refs/"):
            return [{"ref": name, "object": value} for name, value in self.refs.items()]
        if path.startswith("git/ref/tags/"):
            common.need(f"refs/{path[8:]}" in self.refs, "404")
            return {"ref": f"refs/{path[8:]}", "object": self.refs[f"refs/{path[8:]}"]}
        if method == "GET" and path.startswith("git/tags/"):
            return self.objects[path[9:]]
        if path.startswith("releases?"):  # the newest rows on the last page
            page, size = int(path.split("page=")[-1]), 2
            return self.rows[(page - 1) * size:page * size]
        if method == "GET" and path.startswith("releases/assets/"):
            return self.data[int(path.split("/")[-1])]
        if method == "GET" and path.startswith("releases/"):
            return row(path.split("/")[1])
        if (method, path) == ("POST", "git/tags"):
            number = self.tag(body["object"], body["message"])
            del self.refs[f"refs/tags/{TAG}"]
            return self.objects[number]
        if (method, path) == ("POST", "git/refs"):
            common.need(body["ref"] not in self.refs, "422 exists")
            self.refs[body["ref"]] = {"type": "tag", "sha": body["sha"]}
            return {}
        if (method, path) == ("POST", "releases"):
            self.rows.append({**body, "id": next(self.numbers), "assets": []})
            return self.rows[-1]
        if method == "POST" and "uploads.github.com" in path:
            number, name = next(self.numbers), path.split("name=")[1]
            release = row(re.search(r"releases/(\d+)/assets", path)[1])
            common.need(name not in [item["name"] for item in release["assets"]], "422 exists")
            self.data[number] = pathlib.Path(file).read_bytes()
            release["assets"].append({"id": number, "name": name, "state": "uploaded"})
            return {}
        if method == "PATCH":
            row(path.split("/")[1]).update(draft=body["draft"])
            return {}
        raise AssertionError((method, path))


class Publisher(unittest.TestCase):
    def setUp(self):
        self.github = StandIn()
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.files = pathlib.Path(directory.name)
        for name in publish.FILES[1:]:
            (self.files / name).write_bytes(name.encode() * 3)
        (self.files / "SHA256SUMS").write_text("".join(f"{common.sha256(self.files / name)}  {name}\n" for name in publish.FILES[1:]))
        self.digest = common.sha256(self.files / "SHA256SUMS")
        self.checkout = {"rev-parse": COMMIT + "\n", "status": "", "show": "# Changelog\r\n\r\n## Unreleased\r\n\r\n## %s\r\n\r\n- New.\r\n\r\n## 1.4.0\r\n\r\n- Old.\r\n" % VERSION}
        patch = mock.patch.object(publish, "run", lambda *command, cwd: self.checkout[command[1]])
        patch.start()
        self.addCleanup(patch.stop)

    def step(self, name, **changes):
        given = argparse.Namespace(version=VERSION, commit=COMMIT, digest=self.digest, tag_object=getattr(self, "tag", None),
                                   release=getattr(self, "release", None), files=self.files)
        vars(given).update(changes)
        return publish.perform(name, self.github, given)

    def until(self, name):
        for step in ("tag", "draft", "attach", "publish"):
            if step == name:
                break
            answer = self.step(step)
            self.tag, self.release = answer.get("tag object", getattr(self, "tag", None)), answer.get("release", getattr(self, "release", None))
        self.github.writes.clear()

    def refuses(self, name, reason, writes=0, **changes):
        with self.assertRaisesRegex(common.Refused, reason) as caught:
            self.step(name, **changes)
        self.assertEqual(len(self.github.writes), writes)
        return str(caught.exception)

    def test_the_whole_sequence_and_what_each_step_writes(self):
        for name, writes in (("tag", 2), ("draft", 1), ("attach", 4), ("publish", 1)):
            before = len(self.github.writes)
            answer = self.step(name)
            self.tag, self.release = answer.get("tag object", getattr(self, "tag", None)), answer.get("release", getattr(self, "release", None))
            self.assertEqual(len(self.github.writes) - before, writes, name)
        row, = self.github.rows
        self.assertEqual((row["draft"], row["id"], row["body"], row["tag_name"]), (False, self.release, "- New.", TAG))
        self.assertEqual(self.github.objects[self.tag]["message"], f"RepoConductor {VERSION}\n\nSHA256SUMS {self.digest}\n")
        self.assertEqual({self.github.data[item["id"]] for item in row["assets"]}, {path.read_bytes() for path in self.files.iterdir()})

    def test_no_step_starts_from_another_checkout_or_with_half_an_identity(self):
        for key, value, reason in (("rev-parse", OTHER + "\n", "another commit"), ("status", "?? file\n", "not clean")):
            with self.subTest(key), mock.patch.dict(self.checkout, {key: value}):
                self.refuses("tag", reason)
        for changes, reason in (({"version": "9.9.9"}, "and not 9.9.9"), ({"commit": COMMIT[:12]}, "40 hexadecimal"), ({"digest": "x" * 64}, "64 hexadecimal")):
            with self.subTest(reason):
                self.refuses("tag", reason, **changes)

    def test_a_tag_needs_an_unused_version_at_the_head_of_the_default_branch(self):
        self.github.head = OTHER
        self.refuses("tag", "master is at")
        self.github.head, self.github.push = COMMIT, False
        self.refuses("tag", "cannot see drafts")
        self.github.push = True
        self.github.rows = [{"id": number, "tag_name": f"v0.{number}", "name": None, "draft": False, "assets": []} for number in range(5)]
        self.github.rows.append({"id": 9, "tag_name": TAG, "name": None, "draft": True, "assets": []})  # on the third page
        self.refuses("tag", "has a release")
        self.github.rows.pop()
        self.github.tag()
        self.refuses("tag", f"the tag {TAG} exists")

    def test_a_draft_needs_the_given_tag_object_and_no_release(self):
        self.until("draft")
        original = self.tag
        self.github.tag(message=self.github.objects[original]["message"])  # another annotation on the same commit
        self.refuses("draft", "not the given object")
        self.github.refs[f"refs/tags/{TAG}"]["sha"] = original
        self.github.objects[original]["object"]["sha"] = OTHER
        self.refuses("draft", "another commit or message")
        self.github.objects[original]["object"]["sha"] = COMMIT
        self.github.refs[f"refs/tags/{TAG}"] = {"type": "commit", "sha": COMMIT}  # a light tag
        self.refuses("draft", "not the given object")

    def test_files_go_only_to_the_given_untouched_draft(self):
        self.until("attach")
        row, = self.github.rows
        self.github.rows.append({**row, "id": 1})  # the same content in another draft
        self.refuses("attach", "not only")
        self.refuses("attach", "not only", release=1)
        self.github.rows.pop()
        for change, reason in (({"body": "other"}, "was changed"), ({"draft": False}, "was changed"), ({"prerelease": True}, "was changed"),
                               ({"assets": [{"id": 5, "name": "SHA256SUMS", "state": "uploaded"}]}, "has the files")):
            with self.subTest(change), mock.patch.dict(row, change):
                self.refuses("attach", reason)

    def test_files_have_to_be_the_approved_ones(self):
        self.until("attach")
        archive = self.files / publish.FILES[1]
        original = archive.read_bytes()
        archive.write_bytes(b"other")
        self.refuses("attach", "not those of SHA256SUMS")
        archive.write_bytes(original)
        sums = self.files / "SHA256SUMS"
        listed = sums.read_text()
        sums.write_text(listed.replace("linux", "Linux"))
        self.refuses("attach", "SHA256SUMS is not the approved file")
        sums.write_text(listed)
        (self.files / "extra").touch()
        self.refuses("attach", "has other files")

    def test_a_partial_upload_stops_and_is_named(self):
        self.until("attach")
        self.github.lose = 2
        said = self.refuses("attach", "the answer was lost", writes=2)
        self.assertIn("The upload may have happened", said)
        self.assertIn('"files": ["SHA256SUMS", "%s"]' % publish.FILES[1], said)
        self.github.lose = None
        self.refuses("attach", "has the files", writes=2)  # a second try does not go on
        self.refuses("publish", "has the files", writes=2)

    def test_a_lost_answer_after_the_first_write_is_named(self):
        self.github.lose = 1
        self.assertIn('GitHub shows: {"tag": [], "releases": []}', self.refuses("tag", "the answer was lost", writes=1))
        self.github.lose = None
        self.until("draft")
        self.github.lose = 1
        self.assertIn('"draft": true', self.refuses("draft", "creation of the draft may have happened", writes=1))
        self.github.lose = None
        self.refuses("draft", "has a release", writes=1)

    def test_only_the_complete_draft_with_the_approved_files_is_published(self):
        self.until("publish")
        row, = self.github.rows
        item = row["assets"][1]
        for change, reason in (({"state": "starter"}, "not completely uploaded"), ({"name": "other"}, "has the files")):
            with self.subTest(change), mock.patch.dict(item, change):
                self.refuses("publish", reason)
        with mock.patch.dict(self.github.data, {item["id"]: b"replaced"}):
            self.refuses("publish", "not those of SHA256SUMS")
        self.refuses("publish", "another commit or message", digest="0" * 64)

    def test_an_unclear_answer_is_a_refusal(self):
        for wrong in (b"", b"{}", b"not json"):
            with self.subTest(wrong), mock.patch.object(self.github, "call", lambda *_, **__: wrong), self.assertRaises((common.Refused, KeyError)):
                self.step("tag")


class Collected(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.place = pathlib.Path(directory.name)
        for target in common.TARGETS.values():
            place = self.place / "in" / target
            (place / "record").mkdir(parents=True)
            (place / common.asset(target)).write_bytes(target.encode())
            self.built(target)
            for number in (1, 2):
                self.part(target, number)

    def built(self, platform, **changes):
        values = {"commit": COMMIT, "clean": "True", "version": VERSION, "target": platform, **changes}
        (self.place / "in" / platform / "record/build.txt").write_text("".join(f"{key} {value}\n" for key, value in values.items()))

    def part(self, target, number, **changes):
        place = self.place / "in" / target
        record = {"outcome": "verified", "problems": [], "part": f"{number}/2", "program": {"sha256": "p"}, "terminal": {"passed": 5, "expected": 5},
                  "archive": {"name": common.asset(target), "sha256": common.sha256(place / common.asset(target))},
                  "counterexamples": {("a library from another source", "a changed source pin")[number - 1]: ""}, **changes}
        path = place / "evidence" / str(number) / "record.json"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(json.dumps(record))
        return path

    def collect(self):
        with contextlib.redirect_stdout(io.StringIO()):
            collect.collect(self.place / "in", self.place / f"out-{len(list(self.place.iterdir()))}", COMMIT)

    def test_three_complete_checks_give_the_four_files(self):
        self.collect()
        out = self.place / "out-1"
        self.assertEqual(sorted(path.name for path in (out / "release").iterdir()), publish.FILES)
        listed = [line.split("  ") for line in (out / "release/SHA256SUMS").read_text().splitlines()]
        self.assertEqual(listed, [[common.sha256(out / "release" / name), name] for name in publish.FILES[1:]])
        self.assertEqual(json.loads((out / "record.json").read_text())["SHA256SUMS"], common.sha256(out / "release/SHA256SUMS"))

    def test_what_does_not_fit_together_is_refused(self):
        target = "linux-x64"

        def archive():
            return self.place / "in" / target / common.asset(target)
        changes = (
            ("about another archive", lambda: archive().write_bytes(b"changed after the check")),
            ("no complete check", lambda: self.part(target, 2).unlink()),
            ("part 1/2 twice", lambda: self.part(target, 2, part="1/2")),
            ("not a success", lambda: self.part(target, 1, outcome="failed", problems=["x"])),
            ("not a success", lambda: self.part(target, 1, problems=["x"])),
            ("counterexamples are missing", lambda: self.part(target, 2, counterexamples={})),
            ("terminal cases are missing", lambda: self.part(target, 2, terminal={"passed": 4, "expected": 5})),
            ("terminal cases are missing", lambda: self.part(target, 2, terminal={"passed": 0, "expected": 0})),
            ("built from", lambda: self.built(target, commit=OTHER)), ("built from", lambda: self.built(target, clean="False")),
            ("built from", lambda: self.built(target, target="linux-arm64")),
            ("archives", lambda: archive().rename(archive().with_name("other.tar.gz"))),
            ("other platforms", lambda: (self.place / "in/macos-x64").mkdir()),
            ("other platforms", lambda: (self.place / "in" / target).rename(self.place / "elsewhere")))
        for reason, change in changes:
            with self.subTest(reason):
                self.setUp()
                change()
                self.assertRaisesRegex(common.Refused, reason, self.collect)


class PublicCheck(unittest.TestCase):
    given = argparse.Namespace(repository="someone/scratch", version=VERSION, commit=COMMIT, digest="e" * 64, tag_object="a" * 40, release=7, check_commit=COMMIT)
    published = datetime.datetime(2026, 12, 30, 17, 0, tzinfo=datetime.timezone.utc)

    def answers(self, **changes):
        release = {"id": 7, "draft": False, "prerelease": False, "tag_name": TAG, "published_at": "2026-12-30T17:00:00Z",
                   "assets": [{"name": name} for name in publish.FILES]}
        base = {f"git/ref/tags/{TAG}": {"object": {"type": "tag", "sha": "a" * 40}},
                "git/tags/" + "a" * 40: {"tag": TAG, "object": {"type": "commit", "sha": COMMIT}},
                "releases/7": release, "releases/latest": release, f"releases/tags/{TAG}": release, **changes}
        return lambda path: base[path.replace("repos/someone/scratch/", "", 1)]

    def test_the_published_objects_are_recognized(self):
        self.assertEqual(public.identity(self.answers(), self.given), self.published)

    def test_every_substitution_is_refused_whatever_the_files_are(self):
        other = {"id": 8, "draft": False, "prerelease": False, "tag_name": TAG, "published_at": "2026-12-30T17:00:00Z", "assets": [{"name": name} for name in publish.FILES]}
        same = {**other, "id": 7}
        for reason, changes in (
                ("not the published object", {f"git/ref/tags/{TAG}": {"object": {"type": "tag", "sha": "b" * 40}}}),
                ("not the published object", {f"git/ref/tags/{TAG}": {"object": {"type": "commit", "sha": COMMIT}}}),
                ("names another commit", {"git/tags/" + "a" * 40: {"tag": TAG, "object": {"type": "commit", "sha": OTHER}}}),
                ("not the public release", {"releases/7": {**same, "draft": True}}), ("not the public release", {"releases/7": other}),
                ("has the files", {"releases/7": {**same, "assets": same["assets"][1:]}}),
                ("the latest one", {"releases/latest": other}), ("another release", {f"releases/tags/{TAG}": other})):
            with self.subTest(changes), self.assertRaisesRegex(common.Refused, reason):
                public.identity(self.answers(**changes), self.given)

    def test_another_check_commit_is_refused_before_anything_is_asked(self):
        subject = mock.Mock(given=argparse.Namespace(**{**vars(self.given), "check_commit": OTHER}), record={})
        head = common.run("git", "rev-parse", "HEAD", cwd=common.ROOT).strip()
        with self.assertRaisesRegex(common.Refused, f"from {head} and not from the reviewed"):
            public.Public.check(subject)
        subject.given.check_commit = head
        with mock.patch.dict(os.environ, {"GITHUB_SHA": OTHER}), self.assertRaisesRegex(common.Refused, "not from the reviewed"):
            public.Public.check(subject)
        subject.api.assert_not_called()

    def test_only_the_age_rule_makes_the_command_without_a_version_pending(self):
        tool, soon, late = "github:someone/scratch", self.published + datetime.timedelta(hours=1), self.published + datetime.timedelta(hours=25)
        reason = (f"mise ERROR no versions found for {tool} matching minimum_release_age (24h): it hid 1 release, the newest\n being "
                  f"{VERSION} (released 2026-12-30, eligible 2026-12-31 17:00 UTC)")

        def judged(status, installed, said, now=soon):
            return public.without_version(status, installed, VERSION, said, tool, self.published, now)
        self.assertEqual(judged(0, VERSION, ""), "installed")
        for status, installed in ((1, ""), (0, "1.4.0")):
            self.assertEqual(judged(status, installed, reason), "pending until 2026-12-31 17:00 UTC")
        for status, installed, said, now in ((1, "", "error sending request: timed out", soon), (0, "1.4.0", "", soon), (1, "", reason, late), (1, VERSION, "", soon),
                                             (1, "", reason.replace(VERSION, "1.4.0"), soon), (1, "", reason.replace("scratch", "other"), soon), (0, "", "", soon)):
            with self.subTest(said=said, installed=installed), self.assertRaisesRegex(common.Refused, "not because of its age rule"):
                judged(status, installed, said, now)

    def test_the_documented_commands_are_there_once(self):
        text = (common.ROOT / "docs/installation.md").read_text()
        self.assertIn(f"repoconductor-v{VERSION}-$target.tar.gz", public.blocks(text, "set -eu\ncase "))
        exact = public.blocks(text, f"mise use -g github:{public.DOCUMENTED}@")
        self.assertTrue(exact.startswith(f"mise use -g github:{public.DOCUMENTED}@{VERSION}\n"))
        self.assertEqual(public.blocks(text, f"mise use -g github:{public.DOCUMENTED}\n"), f"mise use -g github:{public.DOCUMENTED}\n")
        self.assertRaises(common.Refused, public.blocks, text, "nothing like this")


class Sessions(unittest.TestCase):
    def setUp(self):
        verify.take_signals()

    def drive(self, script, steps, limit=20):
        return session.drive(["/bin/sh", "-c", script], "/", {"PATH": "/usr/bin:/bin"}, steps, limit)

    def test_a_key_is_pressed_after_its_text_and_the_program_ends(self):
        script = "stty -icanon -echo; printf 'ready>'; key=$(dd bs=1 count=1 2>/dev/null); printf '\\033[2J\\033[Hgot %s, more>' \"$key\"; dd bs=1 count=1 2>/dev/null; exit 0"
        self.assertEqual(self.drive(script, [("ready>", "a"), ("more>", "b")]), ["ready>", "got a, more>"])

    def test_every_other_end_is_a_refusal_and_leaves_no_process(self):
        for script, steps, limit, reason in (("echo early; exit 3", [("never", "q")], 20, "ended early with status 3"), ("exec sleep 60", [("never", "q")], 1, "no 'never' on the screen"),
                                             ("exit 4", [], 20, "ended with status 4"), ("exec sleep 60", [], 1, "did not end")):
            children, start = [], verify.start

            def noted(*given):
                children.append(start(*given))
                return children[0]
            with self.subTest(reason), mock.patch.object(verify, "start", noted):
                self.assertRaisesRegex(common.Refused, reason, self.drive, script, steps, limit)
                self.assertIsNotNone(children[0].returncode)  # waited for


class Wiring(unittest.TestCase):
    workflow = (common.ROOT / ".github/workflows/release.yml").read_text()
    verification = (common.ROOT / ".github/workflows/verify.yml").read_text()

    def test_no_job_may_write_and_only_a_person_starts_one(self):
        self.assertEqual(re.findall(r"^ *permissions:.*\n(?: +.*\n)*", self.workflow, re.M), ["permissions:\n  contents: read\n"])
        self.assertNotRegex(self.workflow, r"\bwrite\b(?!s nothing)|secrets\.")
        self.assertEqual(re.findall(r"^on:\n((?: +.*\n)+)", self.workflow, re.M)[0].splitlines()[0].strip(), "workflow_dispatch:")
        self.assertEqual(len(re.findall(r"^  \w+:$", self.workflow.split("\non:\n")[1].split("\npermissions:")[0], re.M)), 1)
        self.assertIn("options: [candidate, public]", self.workflow)

    def test_every_action_is_pinned_and_no_checkout_keeps_credentials(self):
        for text in (self.workflow, self.verification):
            for used in re.findall(r"uses: (\S+)", text):
                self.assertRegex(used, r"^[\w-]+/[\w-]+@[0-9a-f]{40}$")
            self.assertEqual(text.count("uses: actions/checkout@"), text.count("persist-credentials: false"))

    def test_the_platforms_are_the_three(self):
        self.assertEqual(sorted(re.findall(r"- platform: (\S+)", self.workflow)), sorted(common.TARGETS.values()))
        self.assertEqual(self.workflow.count("strategy: *platforms"), 1)
        runners = dict(re.findall(r"- platform: (\S+)\n +runner: (\S+)", self.workflow))
        self.assertEqual(sorted(runners.values()), sorted(dict(re.findall(r"- platform: (\S+)\n +runner: (\S+)", self.verification)).values()))

    def test_every_script_that_is_named_is_there(self):
        named = set()
        for path in subprocess.run(["git", "ls-files", ".github", "ci", "docs", "README.md"], cwd=common.ROOT, capture_output=True, text=True, check=True).stdout.splitlines():
            text = (common.ROOT / path).read_text() if (common.ROOT / path).exists() else ""
            named |= {(path, name) for name in re.findall(r"(?<![\w/])(?:ci|\.github)/[\w./-]+\.(?:py|sh|yml|md|json|nix)", text)}
        self.assertGreater(len(named), 10)
        self.assertEqual({item for item in named if not (common.ROOT / item[1]).exists()}, set())

    def test_only_the_checked_archive_and_its_records_leave_a_build_job(self):
        steps = self.workflow.split("\n  collect:")[0].split("- name: Check the archive")[1]
        self.assertEqual(re.findall(r"^ +mv (.*)", steps, re.M), ['"$RUNNER_TEMP"/work/out/*.tar.gz "$RUNNER_TEMP/work/out/record" "$RUNNER_TEMP/evidence" "$RUNNER_TEMP/checked/"'])
        self.assertEqual(re.findall(r"^ +path: (?!\|)(.*)", steps, re.M), ["${{ runner.temp }}/checked"])
        failed = steps.split("if: failure()")[1]
        self.assertEqual(re.findall(r"^ +(\$\{\{ runner.temp \}\}\S*)", failed, re.M), ["${{ runner.temp }}/evidence", "${{ runner.temp }}/work/out/record"])

    def test_verify_and_the_release_use_the_same_packages(self):
        self.assertEqual(sorted(re.findall(r"--cabal-option=--constraint=(\S+)", self.verification)), sorted(build.pins()))
        self.assertIn(f"INDEX_STATE: {build.INDEX_STATE}\n", self.verification)

    def test_the_reviewed_data_is_complete(self):
        reviewed = common.components()
        for name, entry in reviewed["sources"].items():
            self.assertRegex(entry["sha256"], "^[0-9a-f]{64}$", name)
            self.assertTrue(entry["url"].startswith("https://"), name)
        self.assertEqual(sorted(reviewed["mise"]["sha256"]), sorted(common.TARGETS.values()))
        for part in ("packages", "generators", "origins"):
            for name, entry in reviewed[part].items():
                self.assertIn(entry["source"], reviewed["sources"], name)


class Statements(unittest.TestCase):
    def test_what_counts_as_a_statement(self):
        for text, found in (
                ("/* (c) Lennart Augustsson\n * (c) The GHC Team, 1998-2000\n */", ["(c) Lennart Augustsson", "(c) The GHC Team, 1998-2000"]),
                ("-- Copyright   :  (c) A Person 2001,\n--                    Another Person\n-- License     :  BSD-style (see the file LICENSE)", ["Copyright : (c) A Person 2001, Another Person"]),
                ("-- Borrowed from the cereal package.\nf = g", ["Borrowed from the cereal package."]),
                ("-- a table inspired by\n-- the code in 'other' by Someone. More\n-- text.", ["a table inspired by the code in 'other' by Someone. More text."]),
                ("/* borrowed from the MUSL libc project */\nchar *f(void)", ["borrowed from the MUSL libc project"]),
                ("-- HBC version (stolen)\nunlines = f", ["HBC version (stolen)"]), ("-- License : MIT\n-- Maintainer : x", ["License : MIT"]),
                ("// where (a) one, (b) two, (c) three", []), ("-- License : BSD3 (see LICENSE)", [])):
            with self.subTest(text):
                self.assertEqual([said for _, _, said in check_notices.statements(text)], found)

    def test_a_grant_counts_with_its_whole_comment(self):
        text = "int a;\n/*\n * Copyright 2001 X\n * Permission is hereby granted, free\n * of charge\n */\nint b;"
        self.assertEqual(list(check_notices.statements(text)), [("grant", 4, "\n".join(text.splitlines()[1:6]))])


if __name__ == "__main__":
    unittest.main()
