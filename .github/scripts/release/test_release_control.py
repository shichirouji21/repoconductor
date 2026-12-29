"""Offline GitHub state machine. HTTP, receiver and loss of replies are local doubles."""
from dataclasses import replace
import io
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch
from urllib.parse import parse_qs, urlsplit

import identity
import release_control as control
import test_identity as fixtures
from witness import compact


REPO = "fixture/candidate"
BASE = "/repos/" + REPO
TAG = "v2.0.0"
RELEASE = 124
REVIEW = control.Review(REPO, 101, 202, "master", "3" * 40, TAG, "a" * 40, "1" * 40)
MARKER = "offline-authorization-marker"
TIME = "2026-12-29T15:00:00Z"


def record():
    context = fixtures.run("attach")
    rows = fixtures.receipts(context)
    for row in rows:
        row["size"] = len(row["target"])
    return identity.collect(context, rows)


def contents(retained):
    return {r["asset"]: r["target"].encode() for r in retained["receipts"]} | {
        "SHA256SUMS": identity.sums(retained)}


class Response(io.BytesIO):
    def __init__(self, value, status=200, **headers):
        super().__init__(value if isinstance(value, bytes) else json.dumps(value).encode())
        self.status = status
        self.headers = headers

    def getheader(self, name):
        return self.headers.get(name)


def receiver():
    """State is independent of request/response transport."""
    return dict(id=RELEASE, tag_name=TAG, draft=True, prerelease=False, immutable=False,
                target_commitish=REVIEW.source, created_at=TIME, published_at=None,
                name=TAG, body="reviewed text", author=dict(id=202), assets=[],
                url=f"https://api.github.com{BASE}/releases/{RELEASE}",
                assets_url=f"https://api.github.com{BASE}/releases/{RELEASE}/assets",
                upload_url=f"https://uploads.github.com{BASE}/releases/{RELEASE}/assets{{?name,label}}")


class Server:
    def __init__(self):
        self.repo = dict(id=101, full_name=REPO, owner=dict(id=202, login="fixture"),
                         fork=False, private=False, disabled=False, archived=False, default_branch="master")
        self.tip = REVIEW.tooling
        self.tag_type = "tag"
        self.annotation = REVIEW.tag_object
        self.peeled = REVIEW.source
        self.draft = receiver()
        self.latest = None
        self.more = []
        self.failure = None
        self.redirect = "https://release-assets.githubusercontent.com/github-production-release-asset/101/test?signed=hidden"
        self.calls, self.writes, self.data = [], [], {}
        self.after = None
        self.lost = self.delayed = self.damaged = False
        self.extra_page = False
        self.awaiting = None
        self.link = '<https://api.github.com/repositories/101/releases?page=2&per_page=100>; rel="next"'

    def connection(self, host, timeout):
        outer = self

        class Connection:
            def request(self, method, path, *, body, headers):
                outer.calls.append((method, host, path, headers))
                if host == "uploads.github.com":
                    if method != "POST" or path.split("?")[0] != f"{BASE}/releases/{RELEASE}/assets":
                        raise AssertionError("unexpected mutation")
                    name = parse_qs(urlsplit(path).query)["name"][0]
                    raw = body.read()
                    if headers["Content-Length"] != str(len(raw)):
                        raise AssertionError("wrong upload size")
                    outer.writes.append(name)
                    if outer.delayed:
                        outer.awaiting = name, raw
                        raise TimeoutError("transport diagnostic " + MARKER)
                    if outer.failure == "upload":
                        self.reply = Response({"error": MARKER}, 502)
                        return
                    asset = outer.store(name, raw)
                    self.reply = Response(asset, 201)
                    if outer.after:
                        outer.after()
                else:
                    if method != "GET" or body is not None:
                        raise AssertionError("unexpected API write")
                    self.reply = outer.read(host, path, headers)

            def getresponse(self):
                if outer.lost and host == "uploads.github.com":
                    raise TimeoutError("lost reply " + MARKER)
                return self.reply

            def close(self):
                pass

        return Connection()

    def store(self, name, data):
        number = 300 + len(self.data)
        self.data[number] = data
        new = dict(id=number, name=name, size=len(data), digest="sha256:" + fixtures.sha(data),
                   url=f"https://api.github.com{BASE}/releases/assets/{number}",
                   state="uploaded", browser_download_url=f"https://github.com/{REPO}/releases/download/{TAG}/{name}")
        self.draft["assets"].append(new)
        return new

    def published(self, retained):
        self.draft.update(draft=False, immutable=True, published_at=TIME)
        for name, value in contents(retained).items():
            self.store(name, value)

    def read(self, host, path, headers):
        if host == "release-assets.githubusercontent.com":
            return Response(self.redirect_data)
        if host != "api.github.com" or not path.startswith(BASE):
            raise AssertionError("unapproved API host or path")
        route = path.removeprefix(BASE)
        if route == self.failure:
            return Response(b"unsafe body " + MARKER.encode(), 403)
        if not route:
            return Response(self.repo)
        if route == "/git/ref/heads/master":
            return Response(dict(ref="refs/heads/master", object=dict(type="commit", sha=self.tip)))
        if route == "/git/ref/tags/" + TAG:
            return Response(dict(ref="refs/tags/" + TAG, object=dict(type=self.tag_type, sha=self.annotation)))
        if route == "/git/tags/" + self.annotation:
            return Response(dict(tag=TAG, sha=self.annotation, object=dict(type="commit", sha=self.peeled)))
        if route == "/releases?per_page=100&page=1":
            return Response([self.draft], Link=self.link)
        if route == "/releases?per_page=100&page=2":
            return Response([dict(id=22, tag_name="v1.4.0"), *self.more])
        if route == "/releases/latest":
            return Response(self.latest or self.draft)
        if route in (f"/releases/{RELEASE}", "/releases/tags/" + TAG):
            return Response(self.draft)
        if route == f"/releases/{RELEASE}/assets?per_page=100&page=1":
            if self.extra_page:
                return Response(self.draft["assets"], Link=self.link.replace(
                    "/releases?", f"/releases/{RELEASE}/assets?"))
            return Response(self.draft["assets"])
        if route == f"/releases/{RELEASE}/assets?per_page=100&page=2" and self.extra_page:
            return Response(self.draft["assets"])
        if route.startswith("/releases/assets/"):
            if headers["Accept"] != "application/octet-stream":
                raise AssertionError("did not request raw data")
            number = int(route.split("/")[-1])
            data = self.data[number]
            if self.damaged:
                data = b"x" * len(data)
            if number % 2:
                return Response(data)
            self.redirect_data = data
            return Response(b"", 302, Location=self.redirect)
        raise AssertionError("unexpected read")


def isolated(case):
    server = Server()
    if case == "invalid":
        server.tag_type = "commit"
    elif case == "unavailable":
        server.failure = "/releases?per_page=100&page=2"
    with patch.object(control.http.client, "HTTPSConnection", server.connection):
        try:
            print(control.draft(REVIEW, token=MARKER))
        except control.Refused as error:
            print(str(error), file=sys.stderr)
            return 1
        finally:
            print("posts", len(server.writes))
    return 0


class ReleaseControl(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name).resolve()
        self.journal = self.root / "intent"
        self.bundle = self.root / "trusted"
        self.destination = self.root / "public"
        self.bundle.mkdir()
        self.retained = record()
        self.files = contents(self.retained)
        for name, data in self.files.items():
            (self.bundle / name).write_bytes(data)
        self.server = Server()
        self.events = []
        mock = patch.object(control.http.client, "HTTPSConnection",
                            side_effect=lambda *a, **k: self.server.connection(*a, **k))
        mock.start()
        self.addCleanup(mock.stop)

    def attach(self, **kwargs):
        return control.attach(REVIEW, self.retained, self.bundle, self.journal,
                              token=MARKER, events=self.events, **kwargs)

    def reconcile(self):
        return control.reconcile(REVIEW, self.retained, self.journal, token=MARKER, events=self.events)

    def public(self, **kwargs):
        return control.public(REVIEW, self.retained, self.destination, events=self.events, **kwargs)

    def test_isolated_results(self):
        code = ("import sys; sys.path.insert(0,sys.argv[1]); import test_release_control as t; "
                "sys.exit(t.isolated(sys.argv[2]))")
        for case, status, message in (("valid", 0, "124\n"), ("invalid", 1, "unannotated tag"),
                                      ("unavailable", 1, "got 403")):
            child = subprocess.run([sys.executable, "-IB", "-c", code, str(Path(__file__).parent.resolve()), case],
                                   env={"HOME": str(self.root), "TMPDIR": str(self.root), "PATH": "/usr/bin:/bin"},
                                   cwd=self.root, capture_output=True, text=True, timeout=15)
            self.assertEqual(child.returncode, status, child.stderr)
            self.assertIn("posts 0", child.stdout)
            self.assertIn(message, child.stderr + child.stdout)
            self.assertNotIn(MARKER, child.stderr + child.stdout)

    def test_tag_and_draft(self):
        self.assertEqual(control.resolve_tag(REPO, TAG), REVIEW)
        self.assertTrue(all("Authorization" not in headers for _, _, _, headers in self.server.calls))
        self.assertEqual(control.draft(REVIEW, token=MARKER), RELEASE)
        for token in (None, "", "line\nbreak", object()):
            with self.assertRaises(control.Refused):
                control.draft(REVIEW, token=token)
        for changes in (dict(repository_id=102), dict(owner_id=203), dict(tag_object="b" * 40),
                        dict(source="4" * 40), dict(tooling="8" * 40), dict(default_branch="main")):
            with self.assertRaisesRegex(control.Refused, "moved"):
                control.draft(replace(REVIEW, **changes), token=MARKER)
        self.assertEqual(self.server.writes, [])

    def test_preflight_refusals(self):
        for delta in (dict(fork=True), dict(id=True), dict(owner={"login": "wrong", "id": 202}),
                      dict(full_name="another/repo"), dict(disabled=True), dict(private=True)):
            self.server = Server()
            self.server.repo.update(delta)
            with self.assertRaises(ValueError):
                self.attach()
            self.assertFalse(self.server.writes)
        for delta in (dict(draft=False), dict(prerelease=True), dict(immutable=True), dict(immutable=None),
                      dict(target_commitish="4" * 40), dict(id=1234), dict(tag_name="v2.1.0"),
                      dict(assets=[dict(id=475, name="partial")]), dict(upload_url="https://else.invalid")):
            self.server = Server()
            self.server.draft.update(delta)
            with self.assertRaises(ValueError):
                self.attach()
            self.assertFalse(self.server.writes)
        self.server = Server()
        self.server.more.append(receiver() | dict(id=333, draft=False))
        with self.assertRaisesRegex(control.Refused, "exactly one"):
            self.attach()
        self.server.more.clear()
        for link in ("broken", self.server.link.replace("page=2", "page=4"),
                     self.server.link.replace("/101/", "/102/"), self.server.link.replace("api.", "fake.")):
            self.server.link = link
            with self.assertRaisesRegex(control.Refused, "pagination"):
                self.attach()
        self.assertFalse(self.server.writes)
        self.assertFalse(self.journal.exists())

    def test_bundle_and_manifest_drift(self):
        sums = self.bundle / "SHA256SUMS"
        for damage in ("extra", "removed", "changed", "symlink"):
            original = sums.read_bytes()
            if damage == "extra":
                (self.bundle / "unexpected").write_bytes(b"fixture")
            else:
                sums.unlink()
                if damage == "changed":
                    sums.write_bytes(original[::-1])
                elif damage == "symlink":
                    alternate = self.root / "alternative"
                    alternate.write_bytes(original)
                    sums.symlink_to(alternate)
            with self.assertRaises(ValueError):
                self.attach()
            (self.bundle / "unexpected").unlink(missing_ok=True)
            sums.unlink(missing_ok=True)
            sums.write_bytes(original)
        self.retained = compact(self.retained)
        with self.assertRaises(ValueError):
            self.attach()
        self.assertFalse(self.server.calls)

    def test_preapproval_and_first_attempt(self):
        state = control.draft_state(REVIEW, token=MARKER)
        self.server.draft["body"] = "post-review edit"
        with self.assertRaisesRegex(control.Refused, "draft review changed"):
            self.attach(fingerprint=state["fingerprint"])
        self.retained["run"]["attempt"] = 2
        for row in self.retained["receipts"]:
            row["run"]["attempt"] = 2
        with self.assertRaisesRegex(control.Refused, "record does not match"):
            self.attach()
        self.assertFalse(self.server.writes)
        self.assertFalse(self.journal.exists())

    def test_exact_attachment_and_isolation(self):
        initial = control.draft_state(REVIEW, token=MARKER)
        result = self.attach(fingerprint=initial["fingerprint"])
        self.assertEqual(result["status"], "complete")
        self.assertEqual(self.server.writes, sorted(set(self.files) - {"SHA256SUMS"}) + ["SHA256SUMS"])
        self.assertEqual({name: self.server.data[n] for name, n in result["assets"].items()}, self.files)
        self.assertEqual(sum(event["operation"] == "download" for event in self.events), 16)
        for _, host, _, headers in self.server.calls:
            if host == "release-assets.githubusercontent.com":
                self.assertNotIn("Authorization", headers)
            else:
                self.assertEqual(headers["Authorization"], "Bearer " + MARKER)
        self.assertEqual([e["status"] for e in self.events if e["method"] == "POST"], [201] * 4)
        self.assertNotIn(MARKER, self.journal.read_text() + str(result) + str(self.events))
        self.assertNotIn("signed=", str(self.events))
        saved = self.journal.read_bytes()
        self.assertEqual(self.reconcile()["status"], "complete")
        self.assertEqual(saved, self.journal.read_bytes())
        with self.assertRaisesRegex(control.Refused, "fresh external"):
            self.attach()
        self.assertEqual(len(self.server.writes), 4)

    def test_stop_after_changed_state_or_failed_readback(self):
        for issue in ("tag", "head", "repo", "draft", "id", "digest", "state", "download",
                      "collision", "assets_page", "api", "redirect", "bundle"):
            with self.subTest(issue=issue):
                self.server = s = Server()
                self.journal = self.root / issue

                def mutate():
                    asset = s.draft["assets"][0]
                    if issue == "tag":
                        s.annotation = "f" * 40
                    elif issue == "head":
                        s.tip = "9" * 40
                    elif issue == "repo":
                        s.repo["id"] += 1
                    elif issue == "draft":
                        s.draft["body"] = "changed"
                    elif issue == "id":
                        asset["id"] += 1
                        asset["url"] = asset["url"][:-3] + str(asset["id"])
                    elif issue == "digest":
                        asset["digest"] = "sha256:" + "5" * 64
                    elif issue == "state":
                        asset["state"] = "starter"
                    elif issue == "download":
                        s.damaged = True
                    elif issue == "collision":
                        s.store(asset["name"], s.data[asset["id"]])
                    elif issue == "assets_page":
                        s.extra_page = True
                    elif issue == "api":
                        s.failure = "/releases?per_page=100&page=2"
                    elif issue == "redirect":
                        s.redirect = "https://release-assets.githubusercontent.com@untrusted.invalid/leak?secret"
                    elif issue == "bundle":
                        (self.bundle / "SHA256SUMS").write_bytes(b"unexpected")

                s.after = mutate
                with self.assertRaises(ValueError):
                    self.attach()
                self.assertEqual(len(s.writes), 1)
                self.assertEqual(identity.decode(self.journal.read_bytes())["pending"], s.writes[0])
                self.assertTrue(all("untrusted" not in host for _, host, _, _ in s.calls))

    def test_durable_intent_before_request_and_drift_between_writes(self):
        original = control._save

        def before_send(path, state, previous=None):
            original(path, state, previous)
            if state["pending"]:
                raise OSError("stop before first request")

        with patch.object(control, "_save", side_effect=before_send), self.assertRaises(OSError):
            self.attach()
        self.assertEqual(self.server.writes, [])
        self.assertEqual(self.reconcile()["status"], "uncertain")

        def after_record(path, state, previous=None):
            original(path, state, previous)
            if state["completed"] and state["pending"] is None:
                self.server.draft["body"] = "changed between calls"

        self.server = Server()
        self.journal = self.root / "other-job"
        with patch.object(control, "_save", side_effect=after_record), self.assertRaisesRegex(
                control.Refused, "draft or partial"):
            self.attach()
        self.assertEqual(len(self.server.writes), 1)
        self.assertIsNone(identity.decode(self.journal.read_bytes())["pending"])
        with self.assertRaisesRegex(control.Refused, "unexpected state"):
            self.reconcile()
        self.assertEqual(len(self.server.writes), 1)

    def test_before_effect_and_delayed_delivery(self):
        self.server.delayed = True
        with self.assertRaisesRegex(control.Refused, "transport failed") as caught:
            self.attach()
        self.assertNotIn(MARKER, str(caught.exception))
        self.assertEqual(self.events[-1], dict(method="POST", operation="upload", status=None))
        self.assertEqual(self.server.data, {})
        self.assertEqual(self.reconcile()["status"], "uncertain")
        self.server.store(*self.server.awaiting)
        self.assertEqual(self.reconcile()["status"], "matching_pending")
        self.assertEqual(len(self.server.writes), 1)
        self.assertEqual(len(self.server.data), 1)

    def test_lost_reply_and_no_retry(self):
        self.server.lost = True
        with self.assertRaisesRegex(control.Refused, "transport"):
            self.attach()
        saved = self.journal.read_bytes()
        self.assertEqual(self.reconcile()["status"], "matching_pending")
        self.assertEqual(self.journal.read_bytes(), saved)
        with self.assertRaisesRegex(control.Refused, "fresh external"):
            self.attach()
        self.journal = self.root / "new"
        with self.assertRaisesRegex(control.Refused, "release asset"):
            self.attach()
        self.assertEqual(len(self.server.writes), 1)

    def test_failed_response_and_recording_failure(self):
        self.server.failure = "upload"
        with self.assertRaisesRegex(control.Refused, "got 502"):
            self.attach()
        self.assertEqual(len(self.server.writes), 1)
        self.assertEqual(self.reconcile()["status"], "uncertain")
        self.journal = self.root / "independent-fixture"
        self.server = Server()
        original = control._save

        def interrupted(path, state, previous=None):
            if state["completed"] and state["pending"] is None:
                raise OSError("test interruption")
            original(path, state, previous)

        with patch.object(control, "_save", side_effect=interrupted), self.assertRaises(OSError):
            self.attach()
        self.assertEqual(self.reconcile()["status"], "matching_pending")
        retained = identity.decode(self.journal.read_bytes())
        self.assertEqual(retained["pending_id"], 300)
        replacement = self.server.draft["assets"][0]
        replacement.update(id=350, url=f"https://api.github.com{BASE}/releases/assets/350")
        self.server.data[350] = self.server.data[300]
        with self.assertRaisesRegex(control.Refused, "pending asset ID changed"):
            self.reconcile()
        self.assertEqual(len(self.server.writes), 1)

    def test_anonymous_download_and_compact_record(self):
        self.server.published(self.retained)
        self.server.tip = "e" * 40
        result = self.public()
        self.assertEqual(result["release_id"], RELEASE)
        self.assertEqual(result["published_at"], TIME)
        self.assertEqual({f.name: f.read_bytes() for f in self.destination.iterdir()}, self.files)
        self.destination = self.root / "second"
        self.retained = compact(self.retained)
        self.assertEqual(self.public(), result)
        for method, host, _, headers in self.server.calls:
            self.assertEqual(method, "GET")
            self.assertNotIn("Authorization", headers)

    def test_public_disagreement_and_later_latest(self):
        self.server.published(self.retained)
        self.server.latest = self.server.draft | dict(id=333, tag_name="v2.0.1")
        with self.assertRaisesRegex(control.Refused, "latest"):
            self.public()
        self.assertFalse(self.destination.exists())
        self.assertEqual(self.public(require_latest=False)["latest_tag"], "v2.0.1")
        self.destination = self.root / "new"
        self.server.latest = None
        self.server.damaged = True
        with self.assertRaisesRegex(control.Refused, "wrong downloaded bytes"):
            self.public()
        self.assertFalse(self.destination.exists())
        self.server.damaged = False
        self.server.draft["id"] += 1
        with self.assertRaisesRegex(control.Refused, "release ID"):
            self.public()
        self.assertFalse(self.destination.exists())
        self.assertEqual(self.server.writes, [])


if __name__ == "__main__":
    unittest.main()
