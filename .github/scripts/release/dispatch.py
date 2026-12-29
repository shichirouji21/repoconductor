"""One owner dispatch and read-only workflow evidence for RepoConductor.

The caller supplies a separately approved canonical intent, reviewed scope,
authority and time window. A run title correlates a request. It cannot prove
inputs GitHub did not return. Artifact metadata similarly does not establish
a producer job. The caller must corroborate both with approved job evidence.
"""
from datetime import datetime, timezone
import http.client
import os
from pathlib import Path
import re

import identity
import release_control as rest
from release_control import Refused, _id, _need, _sha, _utc

OWNER = "shichirouji21"
WORKFLOW = "release-binaries.yml"
PATH = ".github/workflows/" + WORKFLOW
ROUTE = "/actions/workflows/" + WORKFLOW
MODES = ("report", "candidate", "attach", "public")
ACTIVE = ("requested", "waiting", "pending", "queued", "in_progress")
TERMINAL = ("success", "failure", "cancelled", "timed_out", "skipped", "neutral",
            "action_required", "stale", "startup_failure")


def _now():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def _window(expected, instant):
    _need(expected["not_before"] <= _utc(instant) <= expected["not_after"],
          "outside the approved dispatch window")


def _client(repository, expected, token, events):
    identity._repository(repository)
    _need(repository.partition("/")[0] == OWNER, "wrong release owner")
    identity._fields(expected, ("repository_id", "owner_id", "default_branch", "tooling", "mode",
                                "correlation", "digest", "display_title", "not_before", "not_after"),
                     "dispatch expectation")
    _id(expected["repository_id"])
    _id(expected["owner_id"])
    identity._hex(expected["tooling"], 40)
    identity._hex(expected["digest"])
    correlation = expected["correlation"]
    _need(type(correlation) is str and re.fullmatch("[a-f0-9]{32}", correlation),
          "invalid dispatch correlation")
    _need(expected["default_branch"] in ("main", "master") and expected["mode"] in MODES
          and expected["display_title"] == f"release {expected['mode']} {correlation} {expected['digest']}",
          "wrong workflow mode, branch or title")
    _need(_utc(expected["not_before"]) < _utc(expected["not_after"]), "invalid dispatch window")
    _need(bool(token), "explicit workflow authorization required")
    return rest._Client(repository, token, events)


def _inputs(inputs, expected):
    identity._fields(inputs, ("mode", "correlation", "digest", "intent"), "dispatch inputs")
    _need(all(inputs[k] == expected[k] for k in ("mode", "correlation", "digest"))
          and type(inputs["intent"]) is str, "wrong workflow inputs")
    raw = inputs["intent"].encode()
    _need(_sha(raw) == expected["digest"], "dispatch intent digest changed")
    decoded = identity.decode(raw)
    if "mode" in decoded:
        _need(decoded["mode"] == expected["mode"], "intent mode changed")


def _payload(body, expected):
    identity._fields(body, ("ref", "inputs"), "dispatch body")
    _need(body["ref"] == expected["default_branch"], "dispatch must select the default branch")
    _inputs(body["inputs"], expected)
    return identity.encode(body)


def _owner_request(client, payload=None):
    """The only write is this exact endpoint, with no redirects or retries."""
    method = "POST" if payload is not None else "GET"
    path = client.base + ROUTE + "/dispatches" if payload is not None else "/user"
    headers = {"Authorization": "Bearer " + client._token, "X-GitHub-Api-Version": rest.VERSION,
               "Accept": "application/vnd.github+json", "User-Agent": "RepoConductor-dispatch",
               "Accept-Encoding": "identity"}
    if payload is not None:
        headers["Content-Type"] = "application/json"
    event = dict(method=method, operation="dispatch" if payload is not None else "owner", status=None)
    client.events.append(event)
    connection = http.client.HTTPSConnection(rest.API, timeout=60)
    try:
        connection.request(method, path, body=payload, headers=headers)
        response = connection.getresponse()
        event["status"] = response.status
        _need(response.status == 200, f"{event['operation']} expected 200, got {response.status}")
        _need(response.getheader("Content-Encoding") in (None, "identity"), "encoded workflow response")
        result = rest._remote_json(response)
        _need(type(result) is dict, "malformed workflow response")
        return result
    except Refused:
        raise
    except (OSError, http.client.HTTPException, ValueError):
        raise Refused(f"{event['operation']} transport failure") from None
    finally:
        connection.close()


def _actor(value, expected):
    _need(type(value) is dict and value.get("login") == OWNER and
          value.get("type", "User") == "User" and
          _id(value.get("id")) == expected["owner_id"], "wrong workflow actor or owner")


def _repo(row, repository, expected):
    _need(type(row) is dict and _id(row.get("id")) == expected["repository_id"]
          and row.get("full_name") == repository and row.get("fork") is False
          and row.get("private") is False and row.get("visibility", "public") == "public",
          "wrong workflow repository")
    _actor(row.get("owner"), expected)


def _scope(client, repository, expected):
    repo = client.get("repository", "")
    _repo(repo, repository, expected)
    branch = expected["default_branch"]
    _need(repo.get("default_branch") == branch and repo.get("disabled") is False
          and repo.get("archived") is False, "repository or default branch changed")
    workflow = client.get("workflow", ROUTE)
    _need(workflow.get("path") == PATH and workflow.get("state") == "active",
          "wrong or disabled release workflow")
    head = client.get("default ref", "/git/ref/heads/" + branch)
    obj = head.get("object")
    _need(head.get("ref") == "refs/heads/" + branch and type(obj) is dict
          and obj.get("type") == "commit" and obj.get("sha") == expected["tooling"],
          "reviewed default head moved")
    return _id(workflow.get("id"))


def _pages(client, expected, suffix, key):
    """Unfiltered listings avoid the 1,000-result limit on run searches."""
    path = client.base + suffix
    total, ids = None, set()
    for page in range(1, 1001):
        with client.request(key, rest.API, f"{path}?per_page=100&page={page}") as response:
            _need(response.status == 200, f"{key} expected 200, got {response.status}")
            data = rest._remote_json(response)
            _need(type(data) is dict and type(data.get(key)) is list and len(data[key]) <= 100,
                  f"invalid {key} listing")
            count = data.get("total_count")
            _need(type(count) is int and count >= 0 and total in (None, count), f"inconsistent {key} count")
            total = count
            more = rest._next(response.getheader("Link"), path, expected["repository_id"], page)
        for row in data[key]:
            _need(type(row) is dict and _id(row.get("id")) not in ids, f"invalid or repeated {key} ID")
            ids.add(row["id"])
            yield row
        _need((data[key] and len(ids) < total) if more else len(ids) == total,
              f"incomplete or excessive {key} listing")
        if not more:
            return
    raise Refused("excessive workflow pagination")


def _matches(client, expected, workflow_id):
    hits = []
    for row in _pages(client, expected, f"/actions/workflows/{workflow_id}/runs", "workflow_runs"):
        title = row.get("display_title")
        _need(type(title) is str, "missing run title")
        if expected["correlation"] in title:
            hits.append(row)
    return hits


def _urls(repository, run_id):
    route = f"{repository}/actions/runs/{run_id}"
    return dict(run_url="https://api.github.com/repos/" + route, html_url="https://github.com/" + route)


def _status(row):
    status = row.get("status")
    _need("conclusion" in row and ((status in ACTIVE and row["conclusion"] is None) or
          (status == "completed" and row["conclusion"] in TERMINAL)), "invalid workflow status")


def _run_row(row, repository, expected, workflow_id, run_id):
    branch = expected["default_branch"]
    urls = _urls(repository, run_id)
    _need(_id(row.get("id")) == run_id and _id(row.get("workflow_id")) == workflow_id
          and _id(row.get("run_attempt")) == 1 and row.get("event") == "workflow_dispatch"
          and row.get("path") in (PATH, PATH + "@" + branch, PATH + "@refs/heads/" + branch)
          and row.get("head_branch") == branch and row.get("head_sha") == expected["tooling"]
          and row.get("display_title") == expected["display_title"]
          and row.get("url") == urls["run_url"] and row.get("html_url") == urls["html_url"],
          "wrong run, attempt, workflow, head or correlation")
    for key in ("actor", "triggering_actor"):
        _actor(row.get(key), expected)
    for key in ("repository", "head_repository"):
        _repo(row.get(key), repository, expected)
    if "head_commit" in row:
        _need(type(row["head_commit"]) is dict and row["head_commit"].get("id") == expected["tooling"],
              "inconsistent run commit")
    _window(expected, row.get("created_at"))
    _status(row)
    if "inputs" in row:
        _inputs(row["inputs"], expected)
    return dict(run_id=run_id, attempt=1, workflow_id=workflow_id, created_at=row["created_at"],
                status=row["status"], conclusion=row["conclusion"], inputs_observed="inputs" in row, **urls)


def _read_run(client, repository, expected, workflow_id, run_id):
    """Join the unique correlated run, the exact attempt and the current run."""
    matches = _matches(client, expected, workflow_id)
    _need(len(matches) == 1, "missing or ambiguous dispatch result")
    if run_id is None:
        run_id = matches[0]["id"]
    path = f"/actions/runs/{_id(run_id)}"
    listed = _run_row(matches[0], repository, expected, workflow_id, run_id)
    attempt = _run_row(client.get("attempt", path + "/attempts/1"), repository, expected, workflow_id, run_id)
    current = _run_row(client.get("run", path), repository, expected, workflow_id, run_id)
    for view in (listed, attempt):
        _need(view["created_at"] == current["created_at"] and
              (view["status"] != "completed" or (current["status"] == "completed"
               and current["conclusion"] == view["conclusion"])), "inconsistent run or attempt")
        current["inputs_observed"] |= view["inputs_observed"]
    return current


def run(repository, expected, run_id, *, token, events=None):
    client = _client(repository, expected, token, events)
    workflow_id = _scope(client, repository, expected)
    return _read_run(client, repository, expected, workflow_id, _id(run_id))


def _intent(repository, expected, payload, workflow_id):
    # The caller retains the original approved body separately. Bind every
    # byte while keeping the inputs and any caller credentials out of logs.
    return dict(repository=repository, expected=expected, workflow=PATH, workflow_id=workflow_id,
                event="workflow_dispatch", attempt=1, actor=OWNER, body_sha256=_sha(payload))


def dispatch(repository, body, expected, journal: Path, *, token, events=None):
    """Never re-enter with a new journal after a failed or uncertain send."""
    client = _client(repository, expected, token, events)
    payload = _payload(body, expected)
    _need(isinstance(journal, Path) and journal.parent.resolve(strict=True) == journal.parent
          and not os.path.lexists(journal), "need a fresh external dispatch journal")
    _window(expected, _now())
    _actor(_owner_request(client), expected)
    workflow_id = _scope(client, repository, expected)
    _need(not _matches(client, expected, workflow_id), "dispatch correlation already exists")
    _need(_scope(client, repository, expected) == workflow_id, "workflow changed before dispatch")
    state = dict(intent=_intent(repository, expected, payload, workflow_id),
                 pending=True, received_id=None, observed=None)
    rest._save(journal, state)
    _window(expected, _now())
    receipt = _owner_request(client, payload)
    run_id = _id(receipt.get("workflow_run_id"))
    received = dict(state, received_id=run_id)
    rest._save(journal, received, state)
    _need(receipt == dict(workflow_run_id=run_id, **_urls(repository, run_id)), "wrong dispatch response")
    _need(_scope(client, repository, expected) == workflow_id, "workflow changed after dispatch")
    observed = _read_run(client, repository, expected, workflow_id, run_id)
    rest._save(journal, dict(received, pending=False, observed=observed), received)
    return observed


def reconcile(repository, body, expected, journal: Path, *, token, events=None):
    """Read only, even when no response or visible run has been recorded."""
    client = _client(repository, expected, token, events)
    payload = _payload(body, expected)
    state = rest._read(journal)
    identity._fields(state, ("intent", "pending", "received_id", "observed"), "dispatch journal")
    _need(type(state["pending"]) is bool and state["pending"] == (state["observed"] is None),
          "inconsistent dispatch journal")
    run_id = state["received_id"]
    if run_id is not None:
        _id(run_id)
    workflow_id = _scope(client, repository, expected)
    wanted = _intent(repository, expected, payload, workflow_id)
    _need(identity.encode(state["intent"]) == identity.encode(wanted), "wrong dispatch intent")
    current = _read_run(client, repository, expected, workflow_id, run_id)
    if not state["pending"]:
        previous = state["observed"]
        identity._fields(previous, current, "recorded run")
        _status(previous)
        _need(run_id is not None and type(previous["inputs_observed"]) is bool and
              _id(previous["attempt"]) == 1 and
              all(previous[k] == current[k] for k in
                  ("run_id", "workflow_id", "created_at", "run_url", "html_url")) and
              (previous["status"] != "completed" or previous["conclusion"] == current["conclusion"]),
              "recorded dispatch result changed")
    return current


def _readback(repository, expected, run_id, required, token, events, in_flight, kind):
    _need(type(in_flight) is bool and type(required) is dict and
          all(type(name) is str and name for name in required), "invalid job or artifact request")
    client = _client(repository, expected, token, events)
    workflow_id = _scope(client, repository, expected)
    path = f"/actions/runs/{_id(run_id)}"

    def check_run():
        live = _read_run(client, repository, expected, workflow_id, run_id)
        _need(live["status"] == "in_progress" if in_flight else
              live["status"] == "completed" and live["conclusion"] == "success",
              "unexpected active or completed run state")
        return live["created_at"]

    started = check_run()
    result = {}
    endpoint = path + ("/attempts/1/jobs" if kind == "jobs" else "/artifacts")
    for row in _pages(client, expected, endpoint, kind):
        name = row.get("name")
        _need(type(name) is str and name and name not in result, f"missing or duplicate {kind} name")
        if kind == "jobs":
            _need(in_flight or name in required, "unexpected final job")
            result[name] = _job(row, expected, run_id, required.get(name))
        else:
            _need(name in required, "unexpected artifact")
            value = _artifact(row, expected, run_id)
            _need((in_flight and required[name] is None) or
                  identity.encode(value) == identity.encode(required[name]), "artifact evidence changed")
            direct = client.get("artifact", "/actions/artifacts/" + str(value["id"]))
            _need(direct.get("name") == name and _artifact(direct, expected, run_id) == value,
                  "inconsistent artifact detail")
            result[name] = value
    _need(required.keys() <= result.keys(), f"missing required {kind}")
    _need(_scope(client, repository, expected) == workflow_id and check_run() == started,
          "workflow changed during readback")
    return result


def _job(row, expected, run_id, required):
    # GitHub's attempt-scoped endpoint can omit run_attempt from a job.
    _need(_id(row.get("run_id")) == run_id and _id(row.get("run_attempt", 1)) == 1
          and row.get("head_sha") == expected["tooling"]
          and row.get("head_branch", expected["default_branch"]) == expected["default_branch"],
          "job run, head or attempt changed")
    _status(row)
    if required is not None:
        _need((row["status"] if required == "in_progress" else row["conclusion"]) == required,
              "wrong job state")
    fields = ("id", "name", "run_id", "status", "conclusion", "started_at", "completed_at",
              "labels", "runner_id", "runner_name", "runner_group_id", "runner_group_name")
    result = {k: row[k] for k in fields if k in row}
    if "steps" in row:
        steps = row["steps"]
        _need(type(steps) is list, "invalid job steps")
        result["steps"] = []
        seen = set()
        for step in steps:
            _need(type(step) is dict and _id(step.get("number")) not in seen
                  and type(step.get("name")) is str and step["name"], "inconsistent job steps")
            _status(step)
            seen.add(step["number"])
            result["steps"].append({k: step[k] for k in
                                    ("number", "name", "status", "conclusion", "started_at", "completed_at")
                                    if k in step})
    return result


def jobs(repository, expected, run_id, required, *, token, events=None, in_flight=False):
    """Exact name to outcome map. Only live views admit other job names."""
    _need(type(required) is dict and required and
          all(v in ("success", "skipped") or (in_flight and v == "in_progress")
              for v in required.values()), "invalid required job outcomes")
    return _readback(repository, expected, run_id, required, token, events, in_flight, "jobs")


def _artifact(row, expected, run_id):
    scope = row.get("workflow_run")
    _need(type(scope) is dict and _id(scope.get("id")) == run_id
          and _id(scope.get("repository_id")) == _id(scope.get("head_repository_id")) == expected["repository_id"]
          and scope.get("head_branch") == expected["default_branch"] and scope.get("head_sha") == expected["tooling"]
          and _id(scope.get("run_attempt", 1)) == _id(row.get("run_attempt", 1)) == 1
          and row.get("expired") is False,
          "expired or unbound artifact")
    digest = row.get("digest")
    _need(type(digest) is str and digest.startswith("sha256:"), "missing artifact SHA-256")
    identity._hex(digest[7:])
    return dict(id=_id(row.get("id")), size=_id(row.get("size_in_bytes")), sha256=digest[7:])


def artifacts(repository, expected, run_id, required, *, token, events=None, in_flight=False):
    """Exact name to {id, size, sha256} map. Only live views allow None for discovery."""
    return _readback(repository, expected, run_id, required, token, events, in_flight, "artifacts")
