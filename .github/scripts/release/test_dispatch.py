"""Offline receiver, delayed delivery and exact attempt readback controls."""
from copy import deepcopy
import hashlib
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import dispatch
import identity
from test_release_control import Response


REPO = "shichirouji21/offline-fixture"
BASE = "/repos/" + REPO
FLOW = "/actions/workflows/release-binaries.yml"
RUN = "/actions/runs/188"
PATH = ".github/workflows/release-binaries.yml"
OWNER = dict(id=202, login="shichirouji21")
TIME = "2026-12-29T19:31:00Z"
HEAD = "1" * 40
AUTH = "inert-offline-authorization"
CORRELATION = "a" * 32
RAW = identity.encode(dict(mode="candidate", marker="test payload")).decode()
DIGEST = hashlib.sha256(RAW.encode()).hexdigest()
EXPECTED = dict(repository_id=101, owner_id=202, default_branch="main", tooling=HEAD,
                mode="candidate", correlation=CORRELATION, digest=DIGEST,
                display_title=f"release candidate {CORRELATION} {DIGEST}",
                not_before="2026-12-29T19:30:00Z", not_after="2026-12-29T19:40:00Z")
BODY = dict(ref="main", inputs=dict(mode="candidate", correlation=CORRELATION, digest=DIGEST, intent=RAW))
JOB = dict(id=304, name="linux", run_id=188, head_sha=HEAD, head_branch="main",
           status="completed", conclusion="success", labels=["ubuntu-24.04"],
           steps=[dict(name="check", status="completed", conclusion="success", number=1)])
ART = dict(id=91, name="receipt", size_in_bytes=345, expired=False, digest="sha256:" + "2" * 64,
           workflow_run=dict(id=188, repository_id=101, head_repository_id=101,
                             head_branch="main", head_sha=HEAD))
PIN = dict(id=91, size=345, sha256="2" * 64)


class Service:
    def __init__(self):
        self.repo = dict(id=101, full_name=REPO, owner=OWNER, private=False, fork=False,
                         default_branch="main", archived=False, disabled=False)
        self.actor = OWNER
        self.workflow = dict(path=PATH, id=44, state="active")
        self.tip = HEAD
        self.receipt = dict(workflow_run_id=188, run_url="https://api.github.com" + BASE + RUN,
                            html_url=f"https://github.com/{REPO}{RUN}")
        self.row = dict(id=188, workflow_id=44, event="workflow_dispatch", path=PATH,
                        run_attempt=1, head_branch="main", head_sha=HEAD,
                        display_title=EXPECTED["display_title"], created_at=TIME,
                        actor=OWNER, triggering_actor=OWNER, repository=self.repo, head_repository=self.repo,
                        url=self.receipt["run_url"], html_url=self.receipt["html_url"],
                        status="completed", conclusion="success")
        self.attempt = {}
        self.job_rows = [deepcopy(JOB), JOB | dict(name="attach", id=305, conclusion="skipped")]
        self.artifact_rows = [deepcopy(ART)]
        self.visible = []
        self.failure = None
        self.response_status = 200
        self.delay = self.lost = self.truncate = False
        self.detail = {}
        self.calls, self.writes = [], []

    def connection(self, host, timeout):
        model = self

        class Stub:
            def request(self, method, path, *, body, headers):
                if (host != "api.github.com" or headers["Authorization"] != "Bearer " + AUTH
                        or headers["X-GitHub-Api-Version"] != "2026-03-10"):
                    raise AssertionError("unexpected outbound destination or authorization")
                model.calls.append((method, path))
                if method == "POST":
                    if path != BASE + FLOW + "/dispatches" or json.loads(body) != BODY:
                        raise AssertionError("unapproved request")
                    model.writes.append(body)
                    if not model.delay:
                        model.visible.append(model.row)
                    if model.lost:
                        raise TimeoutError(AUTH)
                    self.reply = Response(model.receipt, model.response_status)
                elif method == "GET" and body is None:
                    self.reply = model.read(path)
                else:
                    raise AssertionError("unexpected operation")

            def getresponse(self):
                return self.reply

            def close(self):
                pass

        return Stub()

    def read(self, path):
        if self.failure == path:
            return Response(AUTH.encode(), 403)
        if path == "/user":
            return Response(self.actor)
        route = path.removeprefix(BASE)
        if route == "":
            return Response(self.repo)
        if route == FLOW:
            return Response(self.workflow)
        if route == "/git/ref/heads/main":
            return Response(dict(ref="refs/heads/main", object=dict(type="commit", sha=self.tip)))
        if route == RUN:
            return Response(self.row)
        if route == RUN + "/attempts/1":
            return Response(self.row | self.attempt)
        if route == "/actions/artifacts/91":
            return Response(self.artifact_rows[0] | self.detail)
        endpoints = {"/actions/workflows/44/runs": ("workflow_runs", self.visible),
                     RUN + "/attempts/1/jobs": ("jobs", self.job_rows),
                     RUN + "/artifacts": ("artifacts", self.artifact_rows)}
        suffix, _, n = route.partition("?per_page=100&page=")
        key, rows = endpoints[suffix]
        i = int(n)
        headers = {}
        if i < len(rows) and not self.truncate:
            headers["Link"] = (f"<https://api.github.com/repositories/101{suffix}"
                               f'?per_page=100&page={i + 1}>; rel="next"')
        return Response({"total_count": len(rows), key: rows[i-1:i]}, **headers)


def isolated(case):
    server = Service()
    if case == "invalid":
        server.actor = OWNER | dict(id=204)
    if case == "unavailable":
        server.failure = BASE + FLOW
    if case == "lost":
        server.lost = True
    if case == "restart":
        server.visible = [server.row]
    journal = Path.cwd() / "journal"
    operation = dispatch.reconcile if case == "restart" else dispatch.dispatch
    with patch.object(dispatch.http.client, "HTTPSConnection", server.connection), \
            patch.object(dispatch, "_now", return_value=TIME):
        try:
            print(operation(REPO, BODY, EXPECTED, journal, token=AUTH)["run_id"])
        except ValueError as error:
            print(str(error), file=sys.stderr)
            return 1
        finally:
            print("posts", len(server.writes))
    return 0


class DispatchTests(unittest.TestCase):
    def setUp(self):
        storage = tempfile.TemporaryDirectory()
        self.addCleanup(storage.cleanup)
        self.journal = Path(storage.name).resolve() / "intent"
        self.model = Service()
        self.events = []
        for mock in (patch.object(dispatch.http.client, "HTTPSConnection",
                                  side_effect=lambda *a, **k: self.model.connection(*a, **k)),
                     patch.object(dispatch, "_now", return_value=TIME)):
            mock.start()
            self.addCleanup(mock.stop)

    def send(self, body=BODY, expected=EXPECTED):
        return dispatch.dispatch(REPO, body, expected, self.journal, token=AUTH, events=self.events)

    def read(self):
        return dispatch.reconcile(REPO, BODY, EXPECTED, self.journal, token=AUTH, events=self.events)

    def jobs(self, required=None, live=False):
        return dispatch.jobs(REPO, EXPECTED, 188, required or {"linux": "success", "attach": "skipped"},
                             token=AUTH, in_flight=live)

    def artifacts(self, value=PIN, live=False):
        return dispatch.artifacts(REPO, EXPECTED, 188, {"receipt": value}, token=AUTH, in_flight=live)

    def test_isolated_results_and_restart(self):
        code = ("import sys; sys.path.insert(0,sys.argv[1]); import test_dispatch as t; "
                "sys.exit(t.isolated(sys.argv[2]))")
        for case, status, posts, message in (("ready", 0, 1, "188"), ("invalid", 1, 0, "actor"),
                                             ("unavailable", 1, 0, "403"), ("lost", 1, 1, "transport"),
                                             ("restart", 0, 0, "188")):
            root = self.journal.parent / ("lost" if case == "restart" else case)
            root.mkdir(exist_ok=True)
            journal = root / "journal"
            previous = journal.read_bytes() if case == "restart" else None
            child = subprocess.run([sys.executable, "-IB", "-c", code, str(Path(__file__).parent.resolve()), case],
                                   cwd=root, env={"HOME": str(root), "TMPDIR": str(root), "PATH": "/usr/bin:/bin"},
                                   capture_output=True, text=True, timeout=15)
            self.assertEqual(child.returncode, status, child.stderr)
            self.assertIn(f"posts {posts}", child.stdout)
            self.assertIn(message, child.stdout + child.stderr)
            self.assertNotIn(AUTH, child.stdout + child.stderr)
            if previous:
                self.assertEqual(journal.read_bytes(), previous)
            elif posts:
                self.assertEqual(identity.decode(journal.read_bytes())["pending"], case == "lost")
            else:
                self.assertFalse(journal.exists())

    def test_owner_dispatch_and_replay_refusal(self):
        self.model.visible.append(dict(id=9, display_title="other"))
        result = self.send()
        self.assertEqual(result["run_id"], 188)
        self.assertEqual(result["attempt"], 1)
        self.assertFalse(result["inputs_observed"])
        self.assertIn(("GET", BASE + RUN + "/attempts/1"), self.model.calls)
        state = identity.decode(self.journal.read_bytes())
        self.assertFalse(state["pending"])
        self.assertEqual(state["intent"]["body_sha256"], hashlib.sha256(self.model.writes[0]).hexdigest())
        self.assertNotIn("test payload", str(state))
        self.assertNotIn(AUTH, str(state) + str(self.events))
        self.assertEqual(self.read(), result)
        with self.assertRaisesRegex(ValueError, "fresh"):
            self.send()
        self.journal = self.journal.with_name("second")
        with self.assertRaisesRegex(ValueError, "already exists"):
            self.send()
        self.assertEqual(len(self.model.writes), 1)

    def test_unapproved_or_malformed_dispatch(self):
        for delta in (dict(mode="attach"), dict(intent=RAW.rstrip()), dict(digest="3" * 64),
                      dict(correlation="X"), dict(unexpected=True)):
            with self.assertRaises(ValueError):
                self.send(body=BODY | dict(inputs=BODY["inputs"] | delta))
        for delta in (dict(default_branch="master"), dict(owner_id=True), dict(display_title="title"),
                      dict(not_after="2026-12-29T19:30:01Z"), dict(mode="typo")):
            with self.assertRaises(ValueError):
                self.send(expected=EXPECTED | delta)
        self.assertEqual(self.model.calls, [])
        self.assertFalse(self.journal.exists())

    def test_refusal_precedes_any_effect(self):
        for item, delta in (("actor", dict(id=501)), ("repo", dict(fork=True)), ("repo", dict(id=102)),
                            ("repo", dict(default_branch="master")), ("workflow", dict(state="disabled")),
                            ("workflow", dict(path="other.yml"))):
            self.model = Service()
            setattr(self.model, item, getattr(self.model, item) | delta)
            with self.assertRaises(ValueError):
                self.send()
            self.assertEqual(self.model.writes, [])
        self.model = Service()
        self.model.tip = "9" * 40
        with self.assertRaisesRegex(ValueError, "head moved"):
            self.send()
        self.model.tip = HEAD
        self.model.failure = BASE + FLOW
        with self.assertRaisesRegex(ValueError, "403"):
            self.send()
        self.assertEqual(self.model.writes, [])
        self.assertFalse(self.journal.exists())

    def test_run_metadata_drift(self):
        for change in (dict(run_attempt=2), dict(workflow_id=88), dict(triggering_actor=OWNER | dict(id=4)),
                       dict(actor=OWNER | dict(login="another")), dict(head_branch="dev"),
                       dict(event="push"), dict(path=PATH + "@dev"), dict(head_sha="a" * 40),
                       dict(created_at="2026-12-29T19:41:00Z"), dict(head_repository=self.model.repo | dict(id=88)),
                       dict(head_commit=dict(id="4"*40)),
                       dict(display_title=EXPECTED["display_title"].replace("candidate", "public")),
                       dict(inputs=BODY["inputs"] | dict(mode="report"))):
            self.model = Service()
            self.model.visible.append(self.model.row)
            self.model.attempt = change
            with self.subTest(fields=list(change)), self.assertRaises(ValueError):
                dispatch.run(REPO, EXPECTED, 188, token=AUTH)
            self.assertFalse(self.model.writes)
        self.model.attempt = dict(inputs=BODY["inputs"], path=PATH + "@main")
        self.assertTrue(dispatch.run(REPO, EXPECTED, 188, token=AUTH)["inputs_observed"])

    def test_lost_response_and_delayed_delivery(self):
        self.model.lost = self.model.delay = True
        with self.assertRaisesRegex(ValueError, "transport failure") as error:
            self.send()
        self.assertNotIn(AUTH, str(error.exception))
        self.assertEqual(self.events[-1], dict(method="POST", operation="dispatch", status=None))
        saved = self.journal.read_bytes()
        with self.assertRaisesRegex(ValueError, "missing or ambiguous"):
            self.read()
        with self.assertRaisesRegex(ValueError, "fresh"):
            self.send()
        self.model.visible.append(self.model.row)
        self.assertEqual(self.read()["run_id"], 188)
        self.model.visible.append(self.model.row | dict(id=189))
        with self.assertRaisesRegex(ValueError, "ambiguous"):
            self.read()
        self.assertEqual(self.journal.read_bytes(), saved)
        self.assertEqual(len(self.model.writes), 1)

    def test_malformed_and_uncertain_responses(self):
        for index, (status, data) in enumerate(((204, {}), (200, {"workflow_run_id": 188}),
                                                (200, self.model.receipt | dict(workflow_run_id=999)),
                                                (200, self.model.receipt | dict(html_url="wrong")))):
            self.journal = self.journal.with_name(str(index))
            self.model = Service()
            self.model.receipt, self.model.response_status = data, status
            with self.assertRaises(ValueError):
                self.send()
            self.assertTrue(identity.decode(self.journal.read_bytes())["pending"])
            if data.get("workflow_run_id") == 999:
                with self.assertRaisesRegex(ValueError, "wrong run"):
                    self.read()
            else:
                self.assertEqual(self.read()["run_id"], 188)
            self.assertEqual(len(self.model.writes), 1)

    def test_kill_before_send_after_effect_and_recording(self):
        original = dispatch.rest._save
        for stage in ("before", "effect", "record"):
            self.journal = self.journal.with_name(stage)
            self.model = Service()
            self.model.lost = stage == "effect"

            def interrupted(path, state, previous=None):
                if stage == "record" and not state["pending"]:
                    raise OSError("interrupted final record")
                original(path, state, previous)
                if stage == "before":
                    raise OSError("interrupted before send")

            with patch.object(dispatch.rest, "_save", side_effect=interrupted), self.assertRaises((OSError, ValueError)):
                self.send()
            if stage == "before":
                with self.assertRaisesRegex(ValueError, "missing"):
                    self.read()
            else:
                self.assertEqual(self.read()["run_id"], 188)
            self.assertEqual(len(self.model.writes), int(stage != "before"))
            self.assertTrue(identity.decode(self.journal.read_bytes())["pending"])

    def test_jobs_and_artifacts(self):
        self.model.visible.append(self.model.row)
        self.assertEqual(self.jobs()["linux"]["steps"], JOB["steps"])
        self.assertEqual(self.artifacts(), {"receipt": PIN})
        self.assertIn(("GET", BASE + RUN + "/attempts/1/jobs?per_page=100&page=2"), self.model.calls)
        with self.assertRaisesRegex(ValueError, "unexpected final job"):
            self.jobs({"linux": "success"})
        self.model.truncate = True
        with self.assertRaisesRegex(ValueError, "incomplete"):
            self.jobs()
        self.assertFalse(self.model.writes)

    def test_artifact_read_interrupted_by_rerun(self):
        self.model.visible.append(self.model.row)
        original = self.model.read

        def mutate(path):
            result = original(path)
            if path == BASE + "/actions/artifacts/91":
                self.model.row["run_attempt"] = 2
            return result

        with patch.object(self.model, "read", side_effect=mutate), self.assertRaisesRegex(ValueError, "attempt"):
            self.artifacts()
        self.assertFalse(self.model.writes)

    def test_active_discovery_is_distinct(self):
        self.model.visible.append(self.model.row)
        self.model.row.update(status="in_progress", conclusion=None)
        self.model.job_rows[0].update(status="in_progress", conclusion=None)
        self.assertEqual(self.jobs({"linux": "in_progress"}, True)["linux"]["id"], 304)
        self.assertEqual(self.artifacts(None, True), {"receipt": PIN})
        with self.assertRaises(ValueError):
            self.jobs()
        with self.assertRaises(ValueError):
            self.artifacts()
        self.model.artifact_rows.append(ART | dict(id=93))
        with self.assertRaisesRegex(ValueError, "duplicate"):
            self.artifacts(None, True)

    def test_invalid_job_or_artifact_evidence(self):
        for change in (dict(head_sha="9" * 40), dict(run_attempt=2), dict(name="attach"),
                       dict(run_id=222), dict(conclusion="failure"), dict(steps=[{}]), dict(id=True)):
            self.model = Service()
            self.model.visible.append(self.model.row)
            self.model.job_rows[0].update(change)
            with self.assertRaises(ValueError):
                self.jobs()
        for change in (dict(expired=True), dict(name="bundle"), dict(size_in_bytes=444),
                       dict(digest="sha256:" + "0" * 64), dict(id=999), dict(workflow_run=None), dict(run_attempt=2),
                       dict(workflow_run=ART["workflow_run"] | dict(head_repository_id=202))):
            self.model = Service()
            self.model.visible.append(self.model.row)
            self.model.artifact_rows[0].update(change)
            with self.assertRaises(ValueError):
                self.artifacts()
        self.model.artifact_rows = [deepcopy(ART)]
        self.model.detail = dict(size_in_bytes=555)
        with self.assertRaisesRegex(ValueError, "detail"):
            self.artifacts()
        self.model.artifact_rows.clear()
        with self.assertRaisesRegex(ValueError, "missing"):
            self.artifacts()


if __name__ == "__main__":
    unittest.main()
