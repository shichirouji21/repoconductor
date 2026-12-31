#!/usr/bin/env python3
"""Tests of the release steps that need neither a compiler nor GitHub: python3 -B ci/release/test_release.py"""

import argparse
import contextlib
import datetime
import http.server
import io
import json
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import time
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
    """GitHub as far as the publisher uses it. It counts what is written, can lose an answer after a write, and can show
    what was written only after some pauses: late is (what, how many)."""

    def __init__(self):
        super().__init__("someone/scratch")
        self.head, self.push, self.refs, self.objects, self.rows, self.data = COMMIT, True, {}, {}, [], {}
        self.writes, self.lose, self.numbers = [], None, iter(range(100, 1000))
        self.late, self.pauses, self.then = (None, 0), 0, {}

    def pause(self, _seconds):
        self.pauses += 1

    def lags(self, what):
        return bool(self.writes) and self.late[0] == what and self.pauses < self.late[1]

    def tag(self, commit=COMMIT, message=None):
        number = f"{next(self.numbers):040x}"
        self.objects[number] = {"sha": number, "tag": TAG, "message": message, "object": {"type": "commit", "sha": commit}}
        self.refs[f"refs/tags/{TAG}"] = {"type": "tag", "sha": number}
        return number

    def call(self, method, path, body=None, headers=(), file=None):
        answer = self.answer(method, path.replace(self.base, "", 1).lstrip("/"), body, file)
        if method != "GET":
            self.writes.append((method, path))
            self.then.get(len(self.writes), lambda row: None)(self.rows and self.rows[0])
            if self.lose == len(self.writes):
                raise common.Refused("the answer was lost")
        return answer if isinstance(answer, bytes) else json.dumps(answer).encode()

    def answer(self, method, path, body, file):
        def row(number):
            found = [row for row in self.rows if row["id"] == int(number)]
            if not found or self.lags("release"):
                raise publish.Missing("404")
            hidden = {"assets": found[0]["assets"][:2]} if self.lags("files") else {"draft": True} if self.lags("publication") else {}
            return {**found[0], **hidden} if method == "GET" else found[0]
        if method == "GET" and path == "":
            return {"full_name": self.repository, "default_branch": "master", "permissions": {"push": self.push}}
        if path == "git/ref/heads/master":
            return {"ref": "refs/heads/master", "object": {"type": "commit", "sha": self.head}}
        if path.startswith("git/matching-refs/"):
            return [{"ref": name, "object": value} for name, value in self.refs.items()]
        if path.startswith("git/ref/tags/"):
            if f"refs/{path[8:]}" not in self.refs or self.lags("tag"):
                raise publish.Missing("404")
            return {"ref": f"refs/{path[8:]}", "object": self.refs[f"refs/{path[8:]}"]}
        if method == "GET" and path.startswith("git/tags/"):
            return self.objects[path[9:]]
        if path.startswith("releases?"):  # the newest rows on the last page
            page, size = int(path.split("page=")[-1]), 2
            return [] if self.lags("list") else self.rows[(page - 1) * size:page * size]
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
            release, = [row for row in self.rows if row["id"] == int(re.search(r"releases/(\d+)/assets", path)[1])]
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
        self.said = io.StringIO()
        self.checkout = {"rev-parse": COMMIT + "\n", "status": "", "show": "# Changelog\r\n\r\n## Unreleased\r\n\r\n## %s\r\n\r\n- New.\r\n\r\n## 1.4.0\r\n\r\n- Old.\r\n" % VERSION}
        patch = mock.patch.object(publish, "run", lambda *command, cwd: self.checkout[command[1]])
        guard = mock.patch.object(publish, "patient", self.only_reads)
        for one in (patch, guard):
            one.start()
            self.addCleanup(one.stop)

    def only_reads(self, attempt, pauses, sleep):
        """What the publisher may repeat, in every test here: reads, and only after its own write."""
        self.assertTrue(self.github.writes, "a repeat before the write")

        def reading():
            before = len(self.github.writes)
            try:
                return attempt()
            finally:
                self.assertEqual(len(self.github.writes), before, "a write that could be repeated")
        return common.patient(reading, pauses, sleep)

    def step(self, name, **changes):
        given = argparse.Namespace(version=VERSION, commit=COMMIT, digest=self.digest, tag_object=getattr(self, "tag", None),
                                   release=getattr(self, "release", None), files=self.files)
        vars(given).update(changes)
        with contextlib.redirect_stderr(self.said), contextlib.redirect_stdout(io.StringIO()):
            return publish.perform(name, self.github, given)

    def until(self, name):
        for step in ("tag", "draft", "attach", "publish"):
            if step == name:
                break
            answer = self.step(step)
            self.tag, self.release = answer.get("tag object", getattr(self, "tag", None)), answer.get("release", getattr(self, "release", None))
        self.github.writes.clear()
        self.said = io.StringIO()

    def refuses(self, name, reason, writes=0, **changes):
        with self.assertRaisesRegex(common.Refused, reason) as caught:
            self.step(name, **changes)
        self.assertEqual(len(self.github.writes), writes)
        self.assertTrue(writes or not (self.github.pauses or self.said.getvalue()))  # before a write nothing is waited for or announced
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
        self.github.refs.clear()
        self.refuses("draft", "404")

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

    def test_no_way_out_after_a_write_lacks_the_warning(self):
        faults = (subprocess.TimeoutExpired("gh", 900), OSError("gh cannot be started"), common.Refused("status 1"), KeyboardInterrupt(), AttributeError("a null"))
        for name in publish.WRITES:
            for fault in faults:
                for looks in (True, False):
                    with self.subTest(name=name, fault=fault, looks=looks):
                        self.setUp()
                        self.until(name)
                        original, after = self.github.call, 2 if name == "tag" else 1

                        def call(method, *given, **named):
                            if len(self.github.writes) >= after and not looks:
                                raise fault
                            answer = original(method, *given, **named)
                            if method != "GET" and len(self.github.writes) == after:
                                raise fault
                            return answer
                        with mock.patch.object(self.github, "call", call):
                            said = self.refuses(name, "may have happened, in part or as a whole", writes=after)
                        self.assertRegex(said, r"GitHub shows: \{" if looks else r"GitHub shows: nothing certain")

    def test_the_warning_is_there_before_the_write_and_until_the_answer_is_out(self):
        for name in publish.WRITES:
            with self.subTest(name):
                self.setUp()
                self.until(name)
                self.github.then = {1: lambda _: self.assertRegex(self.said.getvalue(), f"^The {publish.WRITES[name]} begins\\. .* may have happened")}
                self.step(name)
                self.setUp()
                self.until(name)
                with mock.patch("builtins.print", side_effect=[None, BrokenPipeError()]):  # the answer has nowhere to go
                    self.refuses(name, "may have happened", writes={"tag": 2, "attach": 4}.get(name, 1))

    def test_the_program_says_refused_only_if_it_changed_nothing(self):
        self.github.lose = 1
        for self.github.push, start in ((False, "publish: refused: "), (True, "publish: stopped: ")):
            with self.subTest(start), mock.patch.object(publish, "GitHub", lambda _: self.github), contextlib.redirect_stderr(self.said), \
                    mock.patch.object(sys, "argv", ["publish.py", "tag", "someone/scratch", VERSION, COMMIT, self.digest]), self.assertRaises(SystemExit) as end:
                publish.main()
            said, changed = end.exception.code, bool(self.github.writes)
            self.assertEqual((said.startswith(start), changed, "may have happened" in said), (True, self.github.push, self.github.push))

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

    def test_what_github_shows_late_is_waited_for_about_a_minute_and_never_written_twice(self):
        for name, what, writes in (("tag", "tag", 2), ("draft", "list", 1), ("draft", "release", 1), ("attach", "files", 4), ("publish", "publication", 1), ("publish", "list", 1)):
            for pauses in (3, 1000):
                with self.subTest(name=name, what=what, pauses=pauses):
                    self.setUp()
                    self.until(name)
                    self.github.late = (what, pauses)
                    if pauses == 3:
                        self.step(name)
                    else:
                        self.assertIn("may have happened", self.refuses(name, ".", writes=writes))
                    self.assertEqual((self.github.pauses, len(self.github.writes)), (min(pauses, 12), writes))

    def test_a_contradiction_after_a_write_is_refused_at_once(self):
        for name, writes, reason, change in (
                ("draft", 1, "not only", lambda row: self.github.rows.append({**row, "id": 1})), ("draft", 1, "was changed", lambda row: row.update(body="other")),
                *((name, writes, "not the given object", lambda _: self.github.tag()) for name, writes in (("draft", 1), ("attach", 4), ("publish", 1))),
                ("attach", 4, "was changed", lambda row: row.update(draft=False)),
                ("attach", 4, "has the files", lambda row: row["assets"].append({"id": 5, "name": "extra", "state": "uploaded"})),
                ("publish", 1, "has the files", lambda row: row["assets"].pop()), ("publish", 1, "404", lambda _: self.github.rows.clear())):
            with self.subTest(name=name, reason=reason):
                self.setUp()
                self.until(name)
                self.github.then = {writes: change}
                self.refuses(name, reason, writes=writes)
                self.assertEqual(self.github.pauses, 0)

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
        values = {"commit": COMMIT, "clean": "True", "version": VERSION, "target": platform, "run": "7/1", **changes}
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
            collect.collect(self.place / "in", self.place / f"out-{len(list(self.place.iterdir()))}", COMMIT, "7/1")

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
            ("built from", lambda: self.built(target, target="linux-arm64")), ("built from", lambda: self.built(target, run="6/1")),
            ("built from", lambda: self.built(target, run="7/2")), ("built from", lambda: self.built(target, run="none")),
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
        self.assertEqual(public.identity(self.answers(), self.given), (self.published, VERSION))

    def test_only_a_newer_release_supersedes_this_one(self):
        def latest(tag):
            return public.identity(self.answers(**{"releases/latest": {"id": 8, "tag_name": tag}}), self.given)
        self.assertEqual(latest("v2.0.10"), (self.published, "2.0.10"))
        for tag in ("v1.4.0", TAG, "nightly", "v3"):
            with self.subTest(tag), self.assertRaisesRegex(common.Refused, "the latest release is"):
                latest(tag)

    def test_every_substitution_is_refused_whatever_the_files_are(self):
        other = {"id": 8, "draft": False, "prerelease": False, "tag_name": TAG, "published_at": "2026-12-30T17:00:00Z", "assets": [{"name": name} for name in publish.FILES]}
        same = {**other, "id": 7}
        for reason, changes in (
                ("not the published object", {f"git/ref/tags/{TAG}": {"object": {"type": "tag", "sha": "b" * 40}}}),
                ("not the published object", {f"git/ref/tags/{TAG}": {"object": {"type": "commit", "sha": COMMIT}}}),
                ("names another commit", {"git/tags/" + "a" * 40: {"tag": TAG, "object": {"type": "commit", "sha": OTHER}}}),
                ("not the public release", {"releases/7": {**same, "draft": True}}), ("not the public release", {"releases/7": other}),
                ("has the files", {"releases/7": {**same, "assets": same["assets"][1:]}}),
                ("the latest release is", {"releases/latest": other}), ("another release", {f"releases/tags/{TAG}": other})):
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

        def judged(status, installed, own, extra="", now=soon):
            return public.without_version(status, installed, VERSION, own, lambda: extra, tool, self.published, now)
        self.assertEqual(judged(0, [VERSION], ""), "installed")
        for given in ((1, [], reason), (0, ["1.4.0"], "", reason)):  # by its own words, or by a success with an older version
            self.assertEqual(judged(*given), "pending until 2026-12-31 17:00 UTC")
        for given in (*((1, [], own, reason) for own in ("error sending request: timed out", "403 Forbidden", "checksum mismatch", "")), (137, ["1.4.0"], "", reason),
                      (0, [], "", reason), (0, ["1.4.0"], reason, "timed out"), (0, ["9.0.0"], "", reason), (0, ["nightly"], "", reason), (0, ["1.3.0", "1.4.0"], "", reason),
                      (1, [], reason, "", late), (1, [VERSION], ""), (1, [], reason.replace(VERSION, "1.4.0")), (1, [], reason.replace("scratch", "other"))):
            with self.subTest(given), self.assertRaisesRegex(common.Refused, "not because of its age rule"):
                judged(*given)

    def whole(self, extra="nowhere", latest=VERSION, approved=True, sums=None, client=None, changed=False):
        """The whole check: its real order, shell and documented commands. GitHub, the downloads, mise and the program are
        stand-ins, so this shows nothing about the real mise, its words or GitHub. The rehearsal does."""
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        place, target, published = pathlib.Path(directory.name), common.native(), datetime.datetime.now(datetime.timezone.utc) - datetime.timedelta(hours=1)
        eligible, stage, archive = published + datetime.timedelta(hours=24), place / "stage", place / common.asset(target)
        for name, text in ((check.PROGRAM, f"env >> {place}/seen; case $0 in {extra}) : > ${{0%/bin/*}}/extra;; esac\ncase $1 in --version) echo repoconductor {VERSION};;"
                            f" --help) echo '{' '.join(verify.OPTIONS_SHOWN)}';; *) echo \"Invalid option \\`$1'\" >&2; exit 1;; esac"), (f"lib/{common.LIBRARY[target]}", "")):
            (stage / name).parent.mkdir(parents=True)
            (stage / name).write_text(f"#!/bin/sh\n{text}\n")
            (stage / name).chmod(0o755)
        build.pack(stage, archive, 0)
        (place / "mise").write_text(f"""#!/bin/sh
env >> {place}/seen
put() {{ at="$HOME/.local/share/mise"; mkdir -p "$at/$1" "$at/shims"; tar -xf {archive} -C "$at/$1"; case $HOME in {extra}) : > "$at/$1/extra";; esac
  ln -s "$at/$1/bin/repoconductor" "$at/shims/"; echo "$at/$1/bin/repoconductor" > "$HOME/which"; echo '{{"github:someone/scratch": [{{"version": "'$1'", "installed": true}}]}}' > "$HOME/ls"; }}
case "$*" in "use -g github:someone/scratch@{VERSION}") put {VERSION};; "which repoconductor") cat "$HOME/which";; "ls --json") cat "$HOME/ls" 2>/dev/null || echo '{{}}';;
"use -g github:someone/scratch") [ '{latest}' ] || {{ echo 403 Forbidden; exit 1; }}; put '{latest}';;
"install --dry-run github:someone/scratch@prefix:{VERSION}") echo "no versions found for github:someone/scratch matching minimum_release_age (24h): it hid 1 release, the newest being {VERSION} \\
(released {published:%Y-%m-%d}, eligible {eligible:%Y-%m-%d %H:%M} UTC)"; exit 1;; *) echo "unexpected: $*"; exit 99;; esac
""")
        (place / "SHA256SUMS").write_text(sums or f"{common.sha256(archive)}  {archive.name}\n")
        files = {f"https://github.com/someone/scratch/releases/download/{TAG}/{name}": place / name for name in ("SHA256SUMS", archive.name)}
        files[f"https://github.com/jdx/mise/releases/download/v0/mise-v0-{target}"] = place / "mise"
        head = common.run("git", "rev-parse", "HEAD", cwd=common.ROOT).strip()
        given = {**vars(self.given), "check_commit": head, "evidence": place / "evidence", "digest": common.sha256(place / "SHA256SUMS") if approved else "e" * 64}
        moments = iter([published, published + datetime.timedelta(seconds=int(changed))])

        def api(_, path):
            answer = self.answers()(path)
            return {**answer, "published_at": f"{next(moments):%Y-%m-%dT%H:%M:%SZ}"} if path.endswith("releases/7") else answer
        verify.take_signals()
        with mock.patch.dict(os.environ, {"GH_TOKEN": "planted", "GITHUB_SHA": head}), mock.patch.object(public, "download", lambda url, path, _: shutil.copyfile(files[url], path)), \
                mock.patch.object(public, "components", lambda: {"mise": {"version": "0", "sha256": {target: client or common.sha256(place / "mise")}}}), \
                mock.patch.object(session, "dashboard", lambda program, _place, _git, env: common.run(program, "--version", cwd=place, env=env)), \
                mock.patch.object(public.Public, "api", api), contextlib.redirect_stdout(io.StringIO()):
            subject = public.Public(argparse.Namespace(**given))
            try:
                subject.check()
            finally:
                self.assertTrue(subject.close())
        seen = (place / "seen").read_text()  # the environments of mise, of the program and so of the documented scripts
        self.assertEqual((seen.count("\nHOME=") > 9, "planted" in seen), (True, False))
        return subject.record

    def test_the_whole_check_with_stand_ins(self):
        for latest, result in ((VERSION, "^as approved, and works$"), ("1.4.0", "^pending until ")):
            record = self.whole(latest=latest)
            self.assertEqual((record["by hand"], record["mise"], record["program"]["version"]), ("as approved, and works",) * 2 + (f"repoconductor {VERSION}",))
            self.assertRegex(record["mise without a version"], result)
        for reason, change in (("SHA256SUMS is not the approved", {"approved": False}), ("not that of SHA256SUMS", {"sums": f"{'0' * 64}  x\n"}), ("mise is not the pinned", {"client": "0" * 64}),
                               ("by hand: other files", {"extra": "*/opt/*"}), ("mise: other files", {"extra": "*/mise-exact"}), ("without a version: other files", {"extra": "*/mise-latest"}),
                               ("changed during the check", {"changed": True}), ("status 1.*403 Forbidden", {"latest": ""})):
            with self.subTest(reason), self.assertRaisesRegex(common.Refused, reason):
                self.whole(**change)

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

    def test_a_key_waits_until_echo_is_off_too(self):
        script = "stty -icanon echo; printf 'ready>'; sleep 1; stty -echo; dd bs=1 count=1 2>/dev/null >&2; printf 'more>'; dd bs=1 count=1 2>/dev/null >&2"
        self.assertEqual(self.drive(script, [("ready>", "a"), ("more>", "b")])[1], "more>")  # and no "a" before it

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


class Transfers(unittest.TestCase):
    def test_what_may_pass_is_tried_again_a_few_times_and_shown(self):
        for answers, asked in (((), 1), ((429, 503), 3), ((404,), 1), ((403,), 1), ((500,) * 9, 4)):
            waiting, pauses, log = [*answers, 200], [], io.StringIO()

            class Server(http.server.BaseHTTPRequestHandler):
                def do_GET(self):
                    self.send_response(waiting.pop(0))
                    self.send_header("Content-Length", "0")
                    self.end_headers()

                def log_message(self, *_):
                    pass
            with self.subTest(answers), http.server.HTTPServer(("127.0.0.1", 0), Server) as server, contextlib.redirect_stderr(log):
                threading.Thread(target=server.serve_forever, daemon=True).start()
                try:
                    common.download(f"http://127.0.0.1:{server.server_port}/file", "/dev/null", time.monotonic() + 20, "=http", pauses.append)
                    self.assertEqual(waiting, [])
                except common.Refused as problem:
                    self.assertIn(f"error: {answers[0]}", str(problem))
                finally:
                    server.shutdown()
                self.assertEqual((len(answers) + 1 - len(waiting), pauses), (asked, [5, 20, 60][:asked - 1]))
                self.assertEqual(re.findall(r"error: (\d+)", log.getvalue()), [str(answer) for answer in answers[:asked - 1]])

    def test_all_downloads_together_have_one_time_limit(self):
        def busy(*_, **__):
            return subprocess.CompletedProcess([], 22, "", "error: 503")
        with mock.patch.object(common.subprocess, "run", side_effect=busy) as tried, contextlib.redirect_stderr(io.StringIO()):
            until = time.monotonic() + 0.3
            for number in range(3):
                self.assertRaisesRegex(common.Refused, "no time left", common.download, f"https://x.invalid/{number}", "/dev/null", until, sleep=lambda _: time.sleep(0.4))
        self.assertEqual(tried.call_count, 1)  # neither a repeat nor another file after it


class Wiring(unittest.TestCase):
    workflow = (common.ROOT / ".github/workflows/release.yml").read_text()
    verification = (common.ROOT / ".github/workflows/verify.yml").read_text()

    def test_no_job_may_write_and_only_a_person_starts_one(self):
        self.assertEqual(re.findall(r"^ *permissions:.*\n(?: +.*\n)*", self.workflow, re.M), ["permissions:\n  contents: read\n"])
        self.assertNotRegex(self.workflow, r"\bwrite\b(?!s nothing)|secrets\.")
        self.assertNotIn("continue-on-error", self.workflow + self.verification)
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

    def test_every_check_ends_and_reports_before_its_step_is_stopped(self):
        limits = [int(number) for number in re.findall(r"timeout-minutes: (\d+)", self.workflow.split("\n  collect:")[0])]
        own = int(re.search(r"--total-limit=(\d+)", (common.HERE / "check.py").read_text())[1])
        self.assertLessEqual(own / 60 + 5, limits[-1])  # the look for processes and the report come after the limit
        self.assertGreaterEqual(limits[0], sum(limits[1:]))
        fetching, = re.findall(r"timeout-minutes: (\d+)\n +run: python3 -B ci/release/build.py fetch", self.workflow)
        self.assertLess(build.FETCH + 60, int(fetching) * 60)  # the last pause can begin just before the limit
        self.assertLess(public.LIMIT + 120, int(re.findall(r"timeout-minutes: (\d+)", self.workflow)[-1]) * 60)
        self.assertTrue(all("sudo locale-gen en_US.UTF-8" in text for text in (self.workflow, self.verification)))  # the suite needs it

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


GCC, C = "/usr/lib/gcc/aarch64-linux-gnu/13", "/usr/lib/aarch64-linux-gnu"


class Linux(unittest.TestCase):
    """What the checks read on Linux, on any machine. RECORD has lines of the linker's record of RepoConductor for ARM64,
    hosted run 52828562442, with shorter paths and with our GMP. SAID is what readelf and nm 2.42 said about another program,
    linked from the same libraries. The loader's lines have the form of the hosted run 52838464084."""
    RECORD = f"""Archive member included to satisfy reference by file (symbol)

/ghc/rts-1.0.2/libHSrts-1.0.2_thr.a(RtsMain.thr_o)
                              /b/repoconductor-tmp/Main.o (hs_main)
/ghc/rts-1.0.2/libCffi.a(ffi.o)
                              /ghc/rts-1.0.2/libHSrts-1.0.2_thr.a(Interpreter.thr_o) (ffi_call)
{GCC}/libgcc.a(cas_8_4.o)
                              /ghc/rts-1.0.2/libHSrts-1.0.2_thr.a(Capability.thr_o) (__aarch64_cas8_acq_rel)
{C}/libc_nonshared.a(atexit.oS)
                              /ghc/libHSghc-internal-9.1003.0-1.a(consUtils.o) (atexit)
LOAD {C}/crt1.o
LOAD {GCC}/crtbegin.o
LOAD /b/repoconductor-tmp/app/digits.o
START GROUP
LOAD /ghc/rts-1.0.2/libHSrts-1.0.2_thr.a
LOAD /ghc/rts-1.0.2/libCffi.a
END GROUP
LOAD /b/linked/libgmp.so
LOAD {C}/libm.so
LOAD {C}/librt.a
LOAD {GCC}/libgcc.a
LOAD /lib/aarch64-linux-gnu/libc.so.6
LOAD {C}/libc_nonshared.a
LOAD {GCC}/crtend.o
LOAD linker stubs
"""
    PACKAGES = {f"{C}/{name}": ("libc6-dev", "2.39-0ubuntu8.14") for name in ("crt1.o", "librt.a", "libc_nonshared.a")} | \
        {f"{GCC}/{name}": ("libgcc-13-dev", "13.3.0-6ubuntu2~24.04.2") for name in ("crtbegin.o", "crtend.o", "libgcc.a")}
    SAID = {
        "nm repoconductor": "                 U __gmpn_add\n000000000041b86c T _hs_bytestring_int_dec\n000000000041bf30 T hs_main\n",
        "readelf -lW repoconductor": "      [Requesting program interpreter: /lib/ld-linux-aarch64.so.1]\n",
        "readelf -dW repoconductor": """ 0x0000000000000001 (NEEDED)             Shared library: [libgmp.so.10]
 0x0000000000000001 (NEEDED)             Shared library: [libm.so.6]
 0x0000000000000001 (NEEDED)             Shared library: [libc.so.6]
 0x000000000000000f (RPATH)              Library rpath: [$ORIGIN/../lib]
 0x000000000000000c (INIT)               0x410000
 0x000000000000001b (INIT_ARRAYSZ)       16 (bytes)
""",
        "readelf -VW repoconductor": """Version needs section '.gnu.version_r' contains 2 entries:
 Addr: 0x0000000000402df8  Offset: 0x00002df8  Link: 6 (.dynstr)
  000000: Version: 1  File: libm.so.6  Cnt: 3
  0x0010:   Name: GLIBC_2.27  Flags: none  Version: 9
  0x0070:   Name: GLIBC_2.34  Flags: none  Version: 5
""",
        "nm -D repoconductor": "                 w __gmon_start__\n                 U __gmpn_add\n                 U __assert_fail@GLIBC_2.17\n",
        "readelf -dW libgmp.so.10": """ 0x0000000000000001 (NEEDED)             Shared library: [libc.so.6]
 0x000000000000000e (SONAME)             Library soname: [libgmp.so.10]
""",
        "readelf -VW libgmp.so.10": "Version needs section '.gnu.version_r' contains 1 entry:\n  0x0010:   Name: GLIBC_2.17  Flags: none  Version: 2\n",
        "nm -D libgmp.so.10": "                 U abort@GLIBC_2.17\n0000000000045094 T __gmpn_add\n",
        "nm -D --defined-only libgmp.so.10": "0000000000045094 T __gmpn_add\n"}

    def elf(self, said):
        subject = mock.Mock(target="linux-arm64", tool=lambda *command: said[" ".join(getattr(word, "name", word) for word in command)])
        return check.Check.elf(subject, pathlib.Path("bin/repoconductor"), pathlib.Path("lib/libgmp.so.10"))

    def test_the_two_files_as_they_should_be(self):
        self.assertIn("1 functions from libgmp.so.10: __gmpn_add", self.elf(self.SAID))

    def test_every_other_answer_of_the_tools_is_refused(self):
        program = "readelf -dW repoconductor"
        for reason, where, old, new in (
                ("tells the loader .*RUNPATH", program, "(RPATH)  ", "(RUNPATH)"), ("tells the loader .*'/usr/lib'", program, "$ORIGIN/../lib", "/usr/lib"),
                ("tells the loader .*AUDIT", program, "(RPATH)              Library rpath", "(AUDIT)              Audit library"),
                ("asks the loader for .*libgcc_s", program, "libm.so.6", "libgcc_s.so.1"), ("does not ask for the library", program, "libgmp.so.10", "libc.so.6"),
                ("tells the loader .*other", "readelf -dW libgmp.so.10", "[libgmp.so.10]", "[other]"),
                ("another loader", "readelf -lW repoconductor", "/lib/ld-linux-aarch64.so.1", "/nix/store/x/ld-linux-aarch64.so.1"),
                ("demands GLIBC_2.35 and not", "readelf -VW repoconductor", "GLIBC_2.34", "GLIBC_2.35"),
                ("libgmp.so.10 demands GLIBC_2.38 and not", "readelf -VW libgmp.so.10", "GLIBC_2.17", "GLIBC_2.38"),
                ("demands .*GLIBC_ABI_DT_RELR", "readelf -VW repoconductor", "GLIBC_2.34", "GLIBC_ABI_DT_RELR"), ("no version of glibc", "readelf -VW libgmp.so.10", "needs", "x"),
                ("contains GMP itself", "nm repoconductor", " U __gmpn_add", "41b86c T __gmpn_add"), ("has no symbols", "nm repoconductor", "hs_main", "main"),
                ("lacks: .*gmpn_sub", "nm -D repoconductor", "U __gmpn_add", "U __gmpn_sub"), ("libgmp.so.10 lacks .*missing", "nm -D libgmp.so.10", "abort@GLIBC_2.17", "missing")):
            with self.subTest(reason), self.assertRaisesRegex(common.Refused, reason):
                self.assertIn(old, self.SAID[where])
                self.elf({**self.SAID, where: self.SAID[where].replace(old, new)})

    def owners(self, record, packages=None):
        return check_notices.owners({"rts-1.0.2"}, check_notices.linked(record + "LOAD /b/repoconductor-tmp/M.o\n" * 30, "linux-arm64"),
                                    self.PACKAGES if packages is None else packages, common.components()["runtime"])

    def test_everything_in_the_linkers_record_has_an_owner(self):
        used, said, problems = self.owners(self.RECORD)
        self.assertEqual((used, problems), ({"gcc", "glibc", "libffi"}, []))
        self.assertIn("gcc: libgcc.a(cas_8_4.o) libgcc-13-dev 13.3.0-6ubuntu2~24.04.2", said)

    def test_what_nobody_reviewed_is_a_problem(self):
        for old, new, problem in (("cas_8_4.o", "_divtc3.o", r"nobody reviewed libgcc.a\(_divtc3.o\)"), ("crtend.o", "crtfastmath.o", "nobody reviewed crtfastmath.o"),
                                  ("librt.a", "librt.a(timer.o)", r"nobody reviewed librt.a\(timer.o\)"), ("libHSrts-1.0.2_thr.a", "libHSother-1.a", "nobody reviewed libHSother-1.a"),
                                  ("/b/linked/libgmp.so", f"{C}/libgmp.so", f"another GMP than the pinned one: {C}/libgmp.so")):
            with self.subTest(new):
                self.assertRegex("\n".join(self.owners(self.RECORD.replace(old, new))[2]), problem)
        for packages in ({}, {path: (name, version.replace("2.39", "2.41").replace("13.3", "14.2")) for path, (name, version) in self.PACKAGES.items()}):
            problems = self.owners(self.RECORD, packages)[2]
            self.assertEqual({problem.split("the review is about ")[1] for problem in problems}, {"glibc 2.39", "gcc 13.3.0"})
            self.assertEqual(len(problems), 8)  # each file and each member

    def test_a_start_with_the_lowest_glibc_has_to_be_one(self):
        lowest = common.components()["lowest glibc"]
        self.assertEqual(lowest["version"], check.GLIBC)
        with tempfile.TemporaryDirectory() as directory:
            place = pathlib.Path(directory).resolve()
            old, own = place / "work/oldest/lib/aarch64-linux-gnu", place / "tree/lib/libgmp.so.10"
            old.mkdir(parents=True)
            (old / "ld-linux-aarch64.so.1").touch()

            def started(banner=f"GNU C Library (Ubuntu GLIBC) stable release version {check.GLIBC}.\n", libraries=(own, old / "libc.so.6", old / "libm.so.6", "/lib/ld-linux-aarch64.so.1")):
                said = "".join(f"      1234:\tcalling init: {library}\n" for library in libraries)
                subject = mock.Mock(target="linux-arm64", clean={}, place=place, tree=place / "tree", sources=place, tool=lambda *command: banner, ask=lambda *_, **__: "help",
                                    loaded=lambda *_: ([], said))
                with mock.patch.object(check, "pinned", lambda _, name: place / name), mock.patch.object(check.session, "dashboard", lambda *_: "screens"):
                    check.Check.oldest(subject, place / "tree/bin/repoconductor")
                return subject.keep.call_args[0]
            self.assertIn("calling init: " + str(own), started()[1])
            for reason, change in (("is not glibc", {"banner": "GNU C Library stable release version 2.39.\n"}),
                                   ("took .*'/runner/libc.so.6'", {"libraries": (own, "/runner/libc.so.6", old / "libm.so.6")}),
                                   ("took .*'/runner/libgmp.so.10'", {"libraries": ("/runner/libgmp.so.10", old / "libc.so.6", old / "libm.so.6")}), ("took", {"libraries": ()})):
                with self.subTest(reason), self.assertRaisesRegex(common.Refused, reason):
                    started(**change)

    def test_the_loaders_own_report_names_the_library(self):
        said = "    1234:\tfind library=libgmp.so.10 [0]; searching\n    1234:\t  trying file=/t/bin/../lib/libgmp.so.10\n    1234:\tcalling init: /t/bin/../lib/libgmp.so.10\n"
        subject = mock.Mock(clean={}, build={"version": VERSION}, answer=lambda *_, **__: (0, f"repoconductor {VERSION}\n", said))
        self.assertEqual(check.Check.loaded(subject, "program")[0], ["/t/bin/../lib/libgmp.so.10"])


class OneRun(unittest.TestCase):
    """How the archive check goes through its steps, which are stand-ins here."""
    FIRST = ["layout", "recorded", "files", "loads", "notices"]
    THEN = ["program_itself", "loader", "replacement", "rebuilt", "short", "archives", "programs", "texts", "terminal"]  # and without or oldest

    def run_with(self, *broken):
        """What ran, the exit status, the record, and whether the private directory was kept."""
        ran, said = [], io.StringIO()

        def step(name):
            def run(*_):
                ran.append(name)
                if name in broken:
                    raise common.Refused(f"{name} is wrong")
                return ""
            return run
        with tempfile.TemporaryDirectory() as directory:
            place, archive = pathlib.Path(directory), common.asset(common.native())
            (place / "record").mkdir()
            (place / archive).touch()
            (place / "record/build.txt").write_text(f"commit x\nclean True\nversion {VERSION}\ntarget {common.native()}\nrun 7/1\nprogram x\nlibrary x\nprivate /none\nsystem x\nindex x\n")
            with mock.patch.multiple(check.Check, without=lambda *_: None, oldest=lambda *_: None, **{name: step(name) for name in self.FIRST[1:] + self.THEN}), \
                    mock.patch.multiple(check, members=lambda _: {}, layout=step("layout"), unpack=lambda *_: None, inventory=lambda _: {}), \
                    mock.patch.object(sys, "argv", ["check.py", str(place / archive), "--out", directory, "--sources", directory, "--evidence", str(place / "evidence")]), \
                    contextlib.redirect_stdout(said), self.assertRaises(SystemExit) as end:
                check.main()
            kept = re.findall(r"^Kept: (.*)$", said.getvalue(), re.M)
            for path in kept:
                shutil.rmtree(path)
            return ran, end.exception.code, json.loads((place / "evidence/record.json").read_text()), bool(kept)

    def test_without_a_problem_every_step_runs_and_it_is_a_success(self):
        ran, status, record, kept = self.run_with()
        self.assertEqual((ran, status, record["outcome"], kept), (self.FIRST + self.THEN, 0, "verified", False))

    def test_independent_problems_are_reported_together_and_nothing_is_a_success(self):
        for broken, expected in ((("layout", "files", "notices"), self.FIRST), (("loader", "texts"), self.FIRST + self.THEN), (("terminal",), self.FIRST + self.THEN)):
            with self.subTest(broken):
                ran, status, record, kept = self.run_with(*broken)
                self.assertEqual((ran, status, record["outcome"], kept), (expected, 1, "failed", True))
                self.assertEqual(record["problems"], [f"{name} is wrong" for name in broken])


    def test_a_counterexample_has_to_be_refused_for_its_own_reason(self):
        def refusing():
            raise common.Refused("the mode is wrong")
        subject = mock.Mock(place="/p", record={})
        check.Check.refused(subject, "mode", "mode is wrong", refusing)
        self.assertEqual(subject.record, {"counterexamples": {"mode": "the mode is wrong"}})
        for reason, action, problem in ((".", lambda: None, "was accepted"), ("another", refusing, "for another reason")):
            self.assertRaisesRegex(common.Refused, problem, check.Check.refused, subject, "x", reason, action)
        self.assertEqual(list(subject.record["counterexamples"]), ["mode"])

    def test_the_start_through_a_link_is_judged_like_the_other_one(self):
        for wrong in ("neither", "link", "repoconductor"):
            with self.subTest(wrong), tempfile.TemporaryDirectory() as directory:
                place = pathlib.Path(directory).resolve()
                (place / "work").mkdir()
                own = place / "tree/lib" / common.LIBRARY[common.native()]
                subject = mock.Mock(place=place, tree=place / "tree", target=common.native(), loaded=lambda start: (["/usr/lib/libgmp.so.10" if start.name == wrong else own], ""))
                with contextlib.nullcontext() if wrong == "neither" else self.assertRaisesRegex(common.Refused, "the loader took"):
                    check.Check.loader(subject, place / "tree/bin/repoconductor")


    def test_a_function_from_nowhere_is_refused_on_macos(self):
        for origin, reason in ((" (from libSystem)", "does not ask for the library"), (" (dynamically looked up)", "from nowhere"), ("", "from nowhere")):
            symbols = f"1 (__TEXT,__text) external _hs_main\n  (undefined) external _f{origin}\n"  # the first one goes on to the next check
            subject = mock.Mock(target="macos-arm64", tool=lambda *command, said=symbols: said if command[0] == "nm" else "")
            with self.subTest(origin):
                self.assertRaisesRegex(common.Refused, reason, check.Check.macho, subject, pathlib.Path("program"), pathlib.Path("libgmp.10.dylib"))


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
