"""Private, non-runnable bundles and a local recording double for every request."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import archives
import identity
import publisher
import targets
import test_identity
from test_bundle import synthetic_header
from test_release_control import Response


REPO = "shichirouji21/repoconductor-trial-abc123"
BASE = "/repos/" + REPO
TAG = "v2.0.0"
OWNER = dict(login="shichirouji21", id=202)
COMMIT = "1" * 40
OBJECT = "a" * 40
WHEN = "2026-12-29T19:31:00Z"
CREATED = "2026-12-10T09:30:00Z"
CREDENTIAL = "inert-offline-test-marker"
BODY = "Release note.\n\n### Compatibility\n\nTest text"
LOG = ("## Unreleased\n\n## 2.0.0\n\n" + BODY + "\n\n## 1.4.0\n\nOld.\n").replace("\n", "\r\n").encode()


def request(action):
    data = dict(action=action, repository=REPO, repository_id=101, owner_id=202, actor_id=202,
                default_branch="master", source=COMMIT, tooling=COMMIT, tag=TAG,
                correlation=publisher._sha(action.encode())[:32], not_before="2026-12-29T19:30:00Z",
                not_after="2026-12-29T19:40:00Z")
    if action == "tag":
        data["tagger"] = dict(name="Fixture Only", email="test@example.invalid", date=WHEN)
    else:
        data["tag_object"] = OBJECT
    if action in ("draft", "inspect", "publish"):
        data["body_sha256"] = publisher._sha(BODY.encode())
    if action in ("inspect", "publish"):
        data.update(release_id=124, created_at=CREATED, run_id=41)
    if action == "publish":
        data["latest"] = True
    return data


def package(root, *, tooling=COMMIT):
    """Match identity's independent inventory, including CPU and script headers."""
    context = test_identity.run("attach", REPO, 41) | dict(tooling=tooling)
    rows, files = [], {}
    for number, name in enumerate(targets.TARGETS, 101):
        row = test_identity.receipt(context, name, number)
        tree = root / name
        tree.mkdir()
        for rel, item in row["files"].items():
            path = tree / rel
            if item["type"] == "dir":
                path.mkdir(exist_ok=True, parents=True)
            elif rel in identity.BINARIES:
                path.write_bytes(synthetic_header(name) + rel.encode())
            else:
                path.write_bytes(b"#!/bin/sh\nexit 1\n")
            path.chmod(item["mode"])
        output = root / row["asset"]
        row["files"] = archives.pack(tree, output, 99)
        files[row["asset"]] = output.read_bytes()
        row.update(sha256=archives.digest(output), size=output.stat().st_size)
        rows.append(row)
    record = identity.collect(context, rows)
    files["SHA256SUMS"] = identity.sums(record)
    return files, identity.encode(record)


class Receiver:
    def __init__(self):
        self.repo = dict(id=101, owner=OWNER, full_name=REPO, default_branch="master",
                         fork=False, private=False, disabled=False, archived=False)
        self.head = COMMIT
        self.actor = OWNER
        self.lost = self.fail = self.wrong_latest = self.collision = False
        self.tag = self.ref = self.release = None
        self.files, self.effects, self.calls = {}, [], []

    def store(self, files):
        for number, (name, data) in enumerate(files.items(), 200):
            self.release["assets"].append(dict(
                id=number, name=name, size=len(data), digest="sha256:" + publisher._sha(data),
                state="uploaded", url=f"https://api.github.com{BASE}/releases/assets/{number}",
                browser_download_url=f"https://github.com/{REPO}/releases/download/{TAG}/{name}"))
            self.files[number] = data

    def connection(self, host, timeout):
        model = self

        class Stub:
            def request(self, method, path, *, headers, body):
                if host != "api.github.com":
                    raise AssertionError("unapproved host")
                authorized = headers.get("Authorization") == "Bearer " + CREDENTIAL
                model.calls.append((method, path, authorized))
                if method == "GET":
                    self.response = model.read(path, authorized)
                else:
                    if not authorized or headers["X-GitHub-Api-Version"] != "2026-03-10":
                        raise AssertionError("wrong authorization")
                    self.response = model.write(method, path, json.loads(body))
                    if model.lost:
                        raise TimeoutError("lost reply " + CREDENTIAL)

            def getresponse(self):
                return self.response

            def close(self):
                pass

        return Stub()

    def read(self, path, authorized):
        if not authorized and not (self.release and not self.release["draft"]):
            raise AssertionError("anonymous draft access")
        if path == "/user":
            return Response(self.actor)
        if not path.startswith(BASE):
            raise AssertionError("wrong repository")
        route = path[len(BASE):]
        if route == "":
            return Response(self.repo)
        if route == "/git/ref/heads/master":
            return Response(dict(ref="refs/heads/master", object=dict(sha=self.head, type="commit")))
        if route == "/git/matching-refs/tags/" + TAG:
            if self.fail:
                return Response({"private": CREDENTIAL}, 404)
            return Response([self.ref] if self.ref else [])
        if route == "/git/tags/" + OBJECT:
            return Response(self.tag, 200 if self.tag else 404)
        if route == "/git/ref/tags/" + TAG:
            return Response(self.ref, 200 if self.ref else 404)
        if route == "/releases?per_page=100&page=1":
            if self.collision:
                return Response([dict(id=22, tag_name="v1.4.0")],
                                Link=f'<https://api.github.com{BASE}/releases?page=2&per_page=100>; rel="next"')
            return Response([self.release] if self.release else [])
        if route == "/releases?per_page=100&page=2":
            return Response([dict(id=555, tag_name=TAG)])
        if route == "/releases/latest" and self.wrong_latest:
            return Response(self.release | dict(id=100, tag_name="v1.4.0"))
        if route in ("/releases/124", "/releases/tags/" + TAG, "/releases/latest"):
            return Response(self.release)
        if route == "/releases/124/assets?per_page=100&page=1":
            return Response(self.release["assets"])
        if route.startswith("/releases/assets/"):
            return Response(self.files[int(route.rsplit("/", 1)[1])])
        raise AssertionError("unexpected read")

    def write(self, method, path, data):
        self.effects.append((method, path))
        if (method, path) == ("POST", BASE + "/git/tags"):
            if data != dict(tag=TAG, message="RepoConductor " + TAG, object=COMMIT,
                            type="commit", tagger=request("tag")["tagger"]):
                raise AssertionError("wrong tag payload")
            self.tag = dict(tag=TAG, message=data["message"], tagger=data["tagger"], sha=OBJECT,
                            object=dict(type="commit", sha=COMMIT))
            return Response(self.tag, 201)
        if (method, path) == ("POST", BASE + "/git/refs"):
            if self.ref or not self.tag or data != dict(ref="refs/tags/" + TAG, sha=OBJECT):
                raise AssertionError("ref not a new annotated tag")
            self.ref = dict(ref=data["ref"], object=dict(sha=OBJECT, type="tag"))
            return Response(self.ref, 201)
        if (method, path) == ("POST", BASE + "/releases"):
            if (not self.ref or self.release or data != dict(tag_name=TAG, target_commitish=COMMIT,
                    name=TAG, body=BODY, draft=True, prerelease=False, generate_release_notes=False)):
                raise AssertionError("wrong draft payload")
            base = f"https://api.github.com{BASE}/releases/124"
            self.release = data | dict(id=124, immutable=False, assets=[], author=OWNER, published_at=None,
                                       created_at=CREATED, url=base, assets_url=base + "/assets",
                                       upload_url="https://uploads.github.com" + BASE +
                                       "/releases/124/assets{?name,label}")
            return Response(self.release, 201)
        if (method, path) == ("PATCH", BASE + "/releases/124"):
            if not self.release["draft"] or data != dict(draft=False, make_latest="true"):
                raise AssertionError("wrong publication payload")
            self.release.update(draft=False, published_at=WHEN, immutable=True)
            return Response(self.release)
        raise AssertionError("unapproved effect")


def isolated(case):
    model = Receiver()
    if case == "invalid":
        model.actor = OWNER | dict(id=999)
    if case == "unavailable":
        model.fail = True
    with patch.object(publisher.http.client, "HTTPSConnection", model.connection), \
            patch.object(publisher.dispatch, "_now", return_value=WHEN):
        status = publisher.main()
    print("effects", len(model.effects), file=sys.stderr)
    return status


class PublisherTests(unittest.TestCase):
    def setUp(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        self.root = Path(private.name).resolve()
        self.model = Receiver()
        self.downloads = self.root / "downloaded"
        self.changelog = self.root / "CHANGELOG.md"
        self.changelog.write_bytes(LOG)
        self.record = self.root / "record"
        self.events = []
        for mock in (patch.object(publisher.http.client, "HTTPSConnection", self.model.connection),
                     patch.object(publisher.dispatch, "_now", return_value=WHEN)):
            mock.start()
            self.addCleanup(mock.stop)

    def perform(self, step, *, recover=False, **changes):
        spec = request(step) | changes
        kwargs = dict(changelog=self.changelog) if "body_sha256" in spec else {}
        if step in ("inspect", "publish"):
            spec.setdefault("record_sha256", archives.digest(self.record))
            kwargs.update(record=self.record, downloads=self.downloads)
        if step == "publish":
            spec.setdefault("inspection_sha256", self.inspection["inspection_sha256"])
        return publisher.execute("reconcile" if recover else step, spec, publisher._sha(identity.encode(spec)),
                                 self.root / step, token=CREDENTIAL, events=self.events, **kwargs)

    def attached(self):
        self.perform("tag")
        self.perform("ref")
        self.perform("draft")
        files, retained = package(self.root)
        self.record.write_bytes(retained)
        self.model.store(files)

    def test_isolated_manual_command(self):
        code = ("import sys; sys.path.insert(0,sys.argv.pop(1)); case=sys.argv.pop(1); "
                "import test_publisher as t; sys.exit(t.isolated(case))")
        req = self.root / "request"
        req.write_bytes(identity.encode(request("tag")))
        for case, status in (("ready", 0), ("invalid", 1), ("unavailable", 1)):
            journal = self.root / case
            command = [sys.executable, "-IB", "-c", code, str(Path(__file__).parent.resolve()), case,
                       "tag", str(req), archives.digest(req), str(journal)]
            child = subprocess.run(command, env={"HOME": str(self.root), "TMPDIR": str(self.root),
                                                "PATH": "/usr/bin:/bin"}, cwd=self.root, timeout=15,
                                   input=(CREDENTIAL + "\n").encode(), capture_output=True)
            self.assertEqual(child.returncode, status, child.stderr)
            self.assertIn(b"effects 0" if status else b"effects 1", child.stderr)
            self.assertNotIn(CREDENTIAL.encode(), child.stdout + child.stderr)
            self.assertEqual(journal.exists(), not status)
            if not status:
                self.assertEqual(identity.decode(child.stdout)["result"]["tag_object"], OBJECT)
                self.assertNotIn(b"example.invalid", journal.read_bytes())

    def test_manual_sequence(self):
        self.attached()
        self.inspection = self.perform("inspect")
        self.assertEqual(len(self.model.effects), 3)
        self.assertEqual(set(self.inspection["assets"]), targets.assets(TAG))
        self.assertEqual(self.inspection["created_at"], CREATED)
        result = self.perform("publish")
        self.assertEqual(result["published_at"], WHEN)
        self.assertEqual(result["latest_id"], 124)
        for observed in (self.inspection, result):
            self.assertEqual(observed["repository_id"], 101)
            self.assertEqual(observed["owner_id"], 202)
            self.assertEqual(observed["attachment_intent"], "8" * 64)
        self.assertEqual(self.model.effects, [
            ("POST", BASE + "/git/tags"), ("POST", BASE + "/git/refs"),
            ("POST", BASE + "/releases"), ("PATCH", BASE + "/releases/124")])
        self.assertEqual(sum(not auth and "/releases/assets/" in path for _, path, auth in self.model.calls), 4)
        self.assertEqual(self.perform("publish", recover=True), result)
        with self.assertRaisesRegex(ValueError, "original journal"):
            self.perform("publish")
        self.assertEqual(len(self.model.effects), 4)

    def test_no_implicit_creation_or_wrong_revision(self):
        for step in ("draft", "ref"):
            with self.assertRaises(ValueError):
                self.perform(step)
        self.model.collision = True
        with self.assertRaisesRegex(ValueError, "collision"):
            self.perform("tag")
        self.model.collision = False
        self.model.head = "7" * 40
        with self.assertRaisesRegex(ValueError, "head moved"):
            self.perform("tag")
        with self.assertRaisesRegex(ValueError, "tooling correction"):
            self.perform("tag", tooling=self.model.head)
        self.assertFalse(self.model.effects)

    def test_wrong_approval_and_materials(self):
        for fields in (dict(actor_id=203), dict(tagger=None), dict(repository_id=102),
                       dict(tag="v1.4.0"), dict(repository="shichirouji21/other"),
                       dict(not_after="2026-12-29T19:30:03Z"), dict(correlation="invalid")):
            with self.assertRaises(ValueError):
                self.perform("tag", **fields)
        with self.assertRaisesRegex(ValueError, "request digest"):
            publisher.execute("tag", request("tag"), "0a" * 32, self.root / "tag", token=CREDENTIAL)
        with self.assertRaisesRegex(ValueError, "digest"):
            self.perform("draft", body_sha256="b" * 64)
        self.changelog.write_bytes(LOG + LOG)
        with self.assertRaisesRegex(ValueError, "version section"):
            self.perform("draft")
        self.assertFalse(self.model.effects)

    def test_tag_motion_and_reviewed_tooling(self):
        self.perform("tag")
        self.perform("ref")
        self.model.ref["object"]["type"] = "commit"
        with self.assertRaises(ValueError):
            self.perform("draft")
        self.model.ref["object"]["type"] = "tag"
        self.model.tag["object"]["sha"] = "7" * 40
        with self.assertRaisesRegex(ValueError, "source"):
            self.perform("draft")
        self.model.tag["object"]["sha"] = COMMIT
        self.model.head = "8" * 40
        self.assertEqual(self.perform("draft", tooling=self.model.head)["release_id"], 124)
        self.assertEqual(len(self.model.effects), 3)

    def test_wrong_attachments_or_changed_inspection(self):
        self.attached()
        self.model.files[200] = self.model.files[200][::-1]
        with self.assertRaisesRegex(ValueError, "downloaded bytes"):
            self.perform("inspect")
        self.assertFalse(self.downloads.exists())
        self.model.files[200] = self.model.files[200][::-1]
        self.inspection = self.perform("inspect")
        for fields in (dict(record_sha256="2"*64), dict(created_at=WHEN), dict(release_id=333),
                       dict(latest=False), dict(inspection_sha256="f"*64), dict(run_id=44)):
            with self.assertRaises(ValueError):
                self.perform("publish", **fields)
        self.model.release["body"] = "different notes"
        with self.assertRaisesRegex(ValueError, "notes changed"):
            self.perform("publish")
        self.model.release["body"] = BODY
        self.model.release["assets"][0].update(id=499, url=f"https://api.github.com{BASE}/releases/assets/499")
        with self.assertRaisesRegex(ValueError, "inspection changed"):
            self.perform("publish")
        self.assertEqual(len(self.model.effects), 3)

    def test_trusted_inventory_and_venue_are_checked(self):
        self.attached()
        retained = self.record.read_bytes()
        for field in ("owner_id", "repository_id"):
            altered = identity.decode(retained)
            for run in (altered["run"], *(row["run"] for row in altered["receipts"])):
                run[field] += 1
            self.record.write_bytes(identity.encode(altered))
            with self.assertRaisesRegex(ValueError, "record does not match"):
                self.perform("inspect")
        altered = identity.decode(retained)
        altered["receipts"][0]["files"]["bin/repoconductor"]["sha256"] = "9" * 64
        self.record.write_bytes(identity.encode(altered))
        with self.assertRaisesRegex(ValueError, "extracted tree differs"):
            self.perform("inspect")
        self.assertFalse(self.downloads.exists())
        self.assertEqual(len(self.model.effects), 3)

    def test_lost_unreferenced_object_is_unresolved(self):
        self.model.lost = True
        with self.assertRaisesRegex(ValueError, "transport"):
            self.perform("tag")
        with self.assertRaisesRegex(ValueError, "unreferenced"):
            self.perform("tag", recover=True)
        self.assertTrue(identity.decode((self.root / "tag").read_bytes())["pending"])
        self.assertIsNone(self.model.ref)
        self.assertEqual(len(self.model.effects), 1)

    def test_lost_ref_and_draft_replies(self):
        self.perform("tag")
        self.model.lost = True
        for step in ("ref", "draft"):
            with self.assertRaisesRegex(ValueError, "transport"):
                self.perform(step)
            before = (self.root / step).read_bytes()
            self.perform(step, recover=True)
            self.assertEqual((self.root / step).read_bytes(), before)
        self.assertEqual(len(self.model.effects), 3)

    def test_lost_publication_and_failed_public_check(self):
        self.attached()
        self.inspection = self.perform("inspect")
        self.model.lost = True
        with self.assertRaisesRegex(ValueError, "transport"):
            self.perform("publish")
        self.assertFalse(self.model.release["draft"])
        self.model.wrong_latest = True
        with self.assertRaisesRegex(ValueError, "latest"):
            self.perform("publish", recover=True)
        self.model.wrong_latest = False
        self.assertEqual(self.perform("publish", recover=True)["published_at"], WHEN)
        self.assertEqual(len(self.model.effects), 4)

    def test_interruption_after_publication_before_final_record(self):
        self.attached()
        self.inspection = self.perform("inspect")
        save = publisher.rest._save

        def interrupted(path, state, previous=None):
            if not state["pending"]:
                raise OSError("fixture stopped during local update")
            save(path, state, previous)

        with patch.object(publisher.rest, "_save", side_effect=interrupted), self.assertRaises(OSError):
            self.perform("publish")
        before = (self.root / "publish").read_bytes()
        self.assertEqual(identity.decode(before)["received"]["published_at"], WHEN)
        self.assertEqual(self.perform("publish", recover=True)["published_at"], WHEN)
        self.assertEqual((self.root / "publish").read_bytes(), before)
        self.assertEqual(len(self.model.effects), 4)


if __name__ == "__main__":
    unittest.main()
