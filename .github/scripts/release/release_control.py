"""GitHub Release observations and one bounded attachment pass.

Call only from the reviewed workflow adapter after its independent dispatch,
repository, run/attempt, candidate and record checks. The review is supplied
by that adapter, never inferred from the destination in the write job.
No ambient credentials, shell, checkout, unpacking or product execution.
"""
from contextlib import contextmanager
from dataclasses import asdict, dataclass, replace
from datetime import datetime
import hashlib
import http.client
import json
import os
from pathlib import Path
import re
import secrets
import tempfile
from urllib.parse import parse_qsl, urlsplit

import archives
import identity
import targets

API = "api.github.com"
UPLOAD = "uploads.github.com"
DOWNLOAD = {"release-assets.githubusercontent.com", "objects.githubusercontent.com"}
VERSION = "2026-03-10"
MAX_JSON = 16 << 20
CHUNK = 1 << 20


class Refused(ValueError):
    """Sanitized failure. A pending journal entry must be reconciled separately."""


def _need(ok, message):
    if not ok:
        raise Refused(message)


def _id(value):
    _need(type(value) is int and 0 < value < 2**63, "invalid GitHub ID")
    return value


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _utc(value):
    _need(type(value) is str and re.fullmatch(r"\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ", value, re.ASCII),
          "invalid GitHub timestamp")
    try:
        datetime.fromisoformat(value)
    except ValueError:
        raise Refused("invalid GitHub timestamp") from None
    return value


@dataclass(frozen=True)
class Review:
    repository: str
    repository_id: int
    owner_id: int
    default_branch: str
    tooling: str
    tag: str
    tag_object: str
    source: str

    def __post_init__(self):
        identity._repository(self.repository)
        targets.version(self.tag)
        _id(self.repository_id)
        _id(self.owner_id)
        _need(self.default_branch in ("main", "master"), "unexpected default branch")
        for value in (self.tooling, self.source, self.tag_object):
            identity._hex(value, 40)
        _need(self.source != self.tag_object, "tag must be annotated")


def _remote_json(response):
    body = response.read(MAX_JSON + 1)
    _need(0 < len(body) <= MAX_JSON, "missing or excessive GitHub metadata")
    size = response.getheader("Content-Length")
    _need(size in (None, str(len(body))), "truncated GitHub metadata")
    try:
        return json.loads(body.decode("utf-8"), object_pairs_hook=identity._object,
                          parse_constant=identity._reject_float)
    except (ValueError, RecursionError):
        raise Refused("invalid GitHub JSON") from None


def _next(link, path, repository_id, page):
    """Validate Link pagination, then reconstruct the request locally."""
    if link is None:
        return False
    seen = {}
    paths = (path, re.sub(r"^/repos/[^/]+/[^/]+", f"/repositories/{repository_id}", path))
    for chunk in link.split(","):
        match = re.fullmatch(r'\s*<https://api\.github\.com(/[^>]+)>;\s*rel="(prev|next|first|last)"\s*',
                             chunk)
        _need(match and match[2] not in seen, "malformed pagination")
        route, _, query = match[1].partition("?")
        pairs = parse_qsl(query, keep_blank_values=True)
        args = dict(pairs)
        _need(route in paths and len(pairs) == len(args) and set(args) == {"page", "per_page"}
              and args["per_page"] == "100" and re.fullmatch(r"[1-9][0-9]{0,5}", args["page"]),
              "unexpected pagination destination")
        seen[match[2]] = int(args["page"])
    _need(("next" not in seen or seen["next"] == page + 1)
          and ("last" not in seen or seen["last"] <= page or "next" in seen),
          "inconsistent pagination")
    return "next" in seen


class _Client:
    def __init__(self, repository, token, events):
        identity._repository(repository)
        _need(token is None or (type(token) is str and re.fullmatch(r"[!-~]{1,8192}", token)),
              "invalid GitHub authorization")
        self.base = "/repos/" + repository
        self._token = token
        self.events = events if events is not None else []

    @contextmanager
    def request(self, operation, host, path, *, binary=False, body=None, size=None):
        method = "POST" if body is not None else "GET"
        headers = {"User-Agent": "RepoConductor-release", "Accept-Encoding": "identity"}
        if host in (API, UPLOAD):
            _need(path == self.base or path.startswith(self.base + "/"), "unexpected repository path")
            _need((host == UPLOAD) == (method == "POST"), "unexpected API method")
            headers["Accept"] = "application/octet-stream" if binary else "application/vnd.github+json"
            headers["X-GitHub-Api-Version"] = VERSION
            if self._token:
                headers["Authorization"] = "Bearer " + self._token
            if host == UPLOAD:
                _need(self._token and size, "missing upload authority or payload")
                headers.update({"Content-Type": "application/octet-stream", "Content-Length": str(size)})
        else:
            _need(host in DOWNLOAD and method == "GET" and binary, "unexpected download destination")
        event = dict(operation=operation, method=method, status=None)
        self.events.append(event)
        # http.client performs one request. It does not consult .netrc,
        # proxy configuration or cookies, or automatically follow redirects.
        connection = http.client.HTTPSConnection(host, timeout=120)
        try:
            connection.request(method, path, body=body, headers=headers)
            response = connection.getresponse()
            event["status"] = response.status
            _need(response.getheader("Content-Encoding") in (None, "identity"), "encoded GitHub response")
            yield response
        except Refused:
            raise
        except (OSError, http.client.HTTPException, ValueError):
            # In particular don't propagate signed redirect URLs, response
            # bodies or low-level errors containing arbitrary remote bytes.
            raise Refused(f"{operation} transport failed") from None
        finally:
            connection.close()

    def get(self, operation, suffix):
        with self.request(operation, API, self.base + suffix) as response:
            _need(response.status == 200, f"{operation} expected 200, got {response.status}")
            value = _remote_json(response)
            _need(type(value) is dict, f"invalid {operation} metadata")
            return value

    def pages(self, review, suffix):
        seen = set()
        path = self.base + suffix
        for page in range(1, 1001):
            with self.request("list", API, f"{path}?per_page=100&page={page}") as response:
                _need(response.status == 200, f"list expected 200, got {response.status}")
                rows = _remote_json(response)
                _need(type(rows) is list and len(rows) <= 100, "invalid GitHub page")
                more = _next(response.getheader("Link"), path, review.repository_id, page)
                _need(rows or not more, "empty non-final GitHub page")
            for row in rows:
                _need(type(row) is dict and _id(row.get("id")) not in seen, "duplicate GitHub listing ID")
                seen.add(row["id"])
                yield row
            if not more and len(rows) < 100:
                return
        raise Refused("excessive pagination")

    def upload(self, release_id, name, size, body):
        # Both the template and name have already been checked. There is
        # deliberately no clobber option, retry, delete, publish or create.
        path = f"{self.base}/releases/{release_id}/assets?name={name}"
        with self.request("upload", UPLOAD, path, body=body, size=size) as response:
            _need(response.status == 201, f"upload expected 201, got {response.status}")
            return _remote_json(response)

    def download(self, asset_id, expected, *, compare=None, destination=None):
        path = f"{self.base}/releases/assets/{asset_id}"
        with self.request("download", API, path, binary=True) as response:
            if response.status == 200:
                return _bytes(response, expected, compare, destination)
            _need(response.status == 302, f"download expected 200 or 302, got {response.status}")
            location = response.getheader("Location")
            _need(type(location) is str and re.fullmatch(r"https://[!-~]+", location)
                  and "\\" not in location and "#" not in location, "invalid download redirect")
            url = urlsplit(location)
            _need(url.netloc in DOWNLOAD and url.path.startswith("/github-production-release-asset")
                  and url.query and not (self._token and self._token in location),
                  "untrusted download redirect")
        with self.request("asset storage", url.netloc, url.path + "?" + url.query, binary=True) as response:
            _need(response.status == 200, f"storage expected 200, got {response.status}")
            _bytes(response, expected, compare, destination)


def _bytes(response, expected, compare, destination):
    size, digest = expected
    _need(response.getheader("Content-Length") in (None, str(size)), "wrong download length")
    remaining, actual = size, hashlib.sha256()
    while remaining:
        block = response.read(min(CHUNK, remaining))
        _need(0 < len(block) <= remaining, "incomplete download")
        if compare is not None:
            _need(block == compare.read(len(block)), "download differs from trusted bytes")
        if destination is not None:
            _need(destination.write(block) == len(block), "incomplete local download")
        actual.update(block)
        remaining -= len(block)
    _need(not response.read(1) and (compare is None or not compare.read(1))
          and actual.hexdigest() == digest, "wrong downloaded bytes")


def _resolve(client, repository, tag):
    targets.version(tag)
    repo = client.get("repository", "")
    owner = repo.get("owner")
    branch = repo.get("default_branch")
    _need(repo.get("full_name") == repository and type(owner) is dict
          and owner.get("login") == repository.partition("/")[0] and repo.get("fork") is False
          and repo.get("private") is False and repo.get("archived") is False
          and repo.get("disabled") is False and branch in ("master", "main"), "wrong repository")

    def ref(name, kind):
        data = client.get("reference", "/git/ref/" + name)
        obj = data.get("object")
        _need(data.get("ref") == "refs/" + name and type(obj) is dict and obj.get("type") == kind,
              "wrong Git reference or unannotated tag")
        identity._hex(obj.get("sha"), 40)
        return obj["sha"]

    tooling = ref("heads/" + branch, "commit")
    tag_object = ref("tags/" + tag, "tag")
    data = client.get("tag", "/git/tags/" + tag_object)
    obj = data.get("object")
    _need(data.get("sha") == tag_object and data.get("tag") == tag and type(obj) is dict
          and obj.get("type") == "commit", "wrong annotated tag object")
    return Review(repository, repo.get("id"), owner.get("id"), branch, tooling, tag, tag_object, obj.get("sha"))


def resolve_tag(repository, tag, *, token=None, events=None) -> Review:
    return _resolve(_Client(repository, token, events), repository, tag)


def _release(row, review, *, published):
    release_id = _id(row.get("id"))
    root = f"/repos/{review.repository}/releases/{release_id}"
    _need(row.get("tag_name") == review.tag and row.get("draft") is (not published)
          and row.get("prerelease") is False and type(row.get("immutable")) is bool
          and (published or row["immutable"] is False)
          and row.get("target_commitish") in (review.source, review.default_branch)
          and row.get("url") == f"https://{API}{root}"
          and row.get("assets_url") == f"https://{API}{root}/assets"
          and row.get("upload_url") == f"https://{UPLOAD}{root}/assets{{?name,label}}"
          and type(row.get("assets")) is list and "published_at" in row
          and type(row.get("author")) is dict and "name" in row and type(row["name"]) in (str, type(None))
          and type(row.get("body")) is str and row["body"].strip(), "unexpected release identity or state")
    if published:
        _utc(row["published_at"])
    else:
        _need(row["published_at"] is None, "draft already published")
    # updated_at and asset download counts change during normal operation.
    return _sha(identity.encode(dict(id=release_id, author=_id(row["author"].get("id")),
                                    created=_utc(row.get("created_at")), immutable=row["immutable"],
                                    published=row["published_at"], target=row["target_commitish"],
                                    name=row["name"], body=row["body"])))


def _assets(rows, expected, *, review, published):
    ids = {}
    for item in rows:
        _need(type(item) is dict, "malformed release asset")
        name, asset_id = item.get("name"), _id(item.get("id"))
        _need(type(name) is str and name in expected and name not in ids and asset_id not in ids.values(),
              "unexpected or repeated release asset")
        size, digest = expected[name]
        _need(item.get("state") == "uploaded" and item.get("label") in (None, "")
              and type(item.get("size")) is int
              and item["size"] == size and item.get("digest") == "sha256:" + digest
              and item.get("url") == f"https://{API}/repos/{review.repository}/releases/assets/{asset_id}",
              "incorrect release asset state, size or digest")
        if published:
            _need(item.get("browser_download_url") ==
                  f"https://github.com/{review.repository}/releases/download/{review.tag}/{name}",
                  "wrong public asset URL")
        ids[name] = asset_id
    return ids


def _observe(client, review, release_id, expected, *, published=False):
    live = _resolve(client, review.repository, review.tag)
    if published:
        # The default branch can advance between publication and the later
        # age-filter check. The original source and tooling stay in the record.
        live = replace(live, tooling=review.tooling)
    _need(live == review, "repository, default branch or tag moved")
    matches = []
    for row in client.pages(review, "/releases"):
        _need(type(row.get("tag_name")) is str, "missing release tag")
        if row["tag_name"] == review.tag:
            matches.append(row)
    _need(len(matches) == 1, "expected exactly one matching release")
    listed = matches[0]
    _need(release_id is None or listed["id"] == release_id, "release ID changed")
    release_id = listed["id"]
    path = f"/releases/{release_id}"
    direct = client.get("release", path)
    fingerprint = _release(listed, review, published=published)
    ids = _assets(client.pages(review, path + "/assets"), expected, review=review, published=published)
    views = [listed, direct]
    if published:
        views.append(client.get("published tag", "/releases/tags/" + review.tag))
    for row in views:
        _need(_release(row, review, published=published) == fingerprint and
              _assets(row["assets"], expected, review=review, published=published) == ids,
              "inconsistent release observations")
    return dict(release_id=release_id, fingerprint=fingerprint, published_at=direct["published_at"], assets=ids)


def draft_state(review: Review, *, token, events=None) -> dict:
    _need(bool(token), "authenticated draft discovery required")
    return _observe(_Client(review.repository, token, events), review, None, {})


def draft(review: Review, *, token, events=None) -> int:
    return draft_state(review, token=token, events=events)["release_id"]


def _manifest(review, record, *, allow_compact=False):
    """The outer caller authenticates the record, including compact inputs."""
    identity._fields(record, ("schema", "run", "receipts", "sums"), "record")
    rows = record["receipts"]
    compact = allow_compact and type(rows) is list and all(
        type(row) is dict and "files_sha256" in row for row in rows)
    identity._validate_record(record, compact=compact)
    run = record["run"]
    _need(run["mode"] == "attach" and run["attempt"] == 1 and run["repository"] == review.repository
          and run["ref"] == "refs/heads/" + review.default_branch
          and all(run[k] == getattr(review, k) for k in ("tag", "tag_object", "source", "tooling",
                                                           "repository_id", "owner_id")),
          "attachment record does not match review")
    sums = identity.sums(record)
    _need(record["sums"] == _sha(sums), "wrong retained manifest digest")
    expected = {r["asset"]: (r["size"], r["sha256"]) for r in sorted(rows, key=lambda x: x["asset"])}
    expected["SHA256SUMS"] = (len(sums), record["sums"])
    _need(set(expected) == targets.assets(review.tag), "wrong attachment set")
    return expected


def _check_bundle(bundle, expected):
    _need(isinstance(bundle, Path) and bundle.resolve(strict=True) == bundle and bundle.is_dir()
          and {p.name for p in bundle.iterdir()} == set(expected), "wrong local bundle")
    for name, (size, digest) in expected.items():
        path = bundle / name
        _need(archives.size(path) == size and archives.digest(path) == digest, "changed local bundle")


def _intent(review, record, expected):
    run = record["run"]
    return dict(review=asdict(review), record_sha256=_sha(identity.encode(record)),
                release_id=run["draft_id"], run_id=run["run_id"], attempt=run["attempt"],
                order=list(expected),
                files={name: dict(size=s, sha256=h) for name, (s, h) in expected.items()})


def _read(journal):
    _need(journal.resolve(strict=True) == journal and archives.size(journal) < 65536,
          "invalid attachment journal")
    return identity.decode(journal.read_bytes())


def _save(journal, state, previous=None):
    """One local writer owns this journal. Never reopen it to resume writes."""
    with tempfile.NamedTemporaryFile(dir=journal.parent, delete=False) as stream:
        temp = Path(stream.name)
        try:
            stream.write(identity.encode(state))
            stream.flush()
            os.fsync(stream.fileno())
            if previous is None:
                os.link(temp, journal)  # exclusive creation, including against a dangling link
            else:
                _need(identity.encode(_read(journal)) == identity.encode(previous), "attachment journal changed")
                temp.replace(journal)
        finally:
            temp.unlink(missing_ok=True)
    fd = os.open(journal.parent, os.O_RDONLY | os.O_DIRECTORY)
    try:
        os.fsync(fd)
    finally:
        os.close(fd)


def _readback(client, review, snapshot, expected, *, bundle=None, destination=None, published=False):
    for name, asset_id in snapshot["assets"].items():
        if bundle:
            with (bundle / name).open("rb") as source:
                client.download(asset_id, expected[name], compare=source)
        elif destination:
            with (destination / name).open("xb") as output:
                client.download(asset_id, expected[name], destination=output)
        else:
            client.download(asset_id, expected[name])
    # Downloads are not atomic with the preceding listing. Inspect again
    # after transferring bytes, including immediately before the next write.
    if snapshot["assets"]:
        _need(snapshot == _observe(client, review, snapshot["release_id"], expected, published=published),
              "release changed during download")


def _partial(client, review, record, state, expected, bundle):
    intent = state["intent"]
    _check_bundle(bundle, expected)
    snapshot = _observe(client, review, intent["release_id"], expected)
    _need(snapshot["fingerprint"] == state["fingerprint"] and snapshot["assets"] == state["completed"],
          "draft or partial attachment set changed")
    _readback(client, review, snapshot, expected, bundle=bundle)
    _need(_sha(identity.encode(record)) == intent["record_sha256"], "attachment record changed")
    _check_bundle(bundle, expected)


def attach(review: Review, record: dict, bundle: Path, journal: Path, *, token, events=None,
           fingerprint=None) -> dict:
    """One attempt against an empty draft. Every exception stops the pass.

    The caller must retain the journal even on failure. If its pending field
    is set, perform only read-only reconciliation under the original identity.
    """
    _need(bool(token), "authenticated attachment required")
    expected = _manifest(review, record)
    _check_bundle(bundle, expected)
    _need(isinstance(journal, Path) and journal.parent.resolve(strict=True) == journal.parent
          and not journal.is_relative_to(bundle) and not os.path.lexists(journal),
          "need a fresh external attachment journal")
    client = _Client(review.repository, token, events)
    intent = _intent(review, record, expected)
    initial = _observe(client, review, intent["release_id"], {})
    _need(fingerprint is None or initial["fingerprint"] == fingerprint, "draft review changed")
    state = dict(intent=intent, correlation=secrets.token_hex(16), fingerprint=initial["fingerprint"],
                 completed={}, pending=None, pending_id=None)
    _save(journal, state)
    for name, (size, digest) in expected.items():
        # A private copy fixes the bytes actually sent even if the source
        # is replaced while a network operation is in flight.
        with tempfile.TemporaryFile(dir=journal.parent) as body:
            with (bundle / name).open("rb") as source:
                actual = hashlib.sha256()
                while block := source.read(CHUNK):
                    _need(body.tell() + len(block) <= size, "unexpected local file size")
                    body.write(block)
                    actual.update(block)
            _need(body.tell() == size and actual.hexdigest() == digest, "changed attachment input")
            body.seek(0)
            _partial(client, review, record, state, expected, bundle)
            pending = dict(state, pending=name)
            _save(journal, pending, state)
            result = client.upload(intent["release_id"], name, size, body)
        uploaded = _assets([result], {name: expected[name]}, review=review, published=False)
        _need(uploaded[name] not in state["completed"].values(), "reused asset ID")
        # A reply is evidence, not the postcondition. Retain its exact ID
        # so recovery cannot accept a subsequent same-name substitution.
        acknowledged = dict(pending, pending_id=uploaded[name])
        _save(journal, acknowledged, pending)
        updated = dict(state, completed=state["completed"] | uploaded)
        _partial(client, review, record, updated, expected, bundle)
        _save(journal, updated, acknowledged)
        state = updated
    return dict(status="complete", release_id=intent["release_id"], correlation=state["correlation"],
                assets=state["completed"])


def reconcile(review: Review, record: dict, journal: Path, *, token, events=None) -> dict:
    """Observe a stopped pass. Neither clear intent nor send a request again.

    A matching pending asset establishes visible state, not the cause. Absence
    cannot establish that an interrupted upload will never arrive.
    """
    _need(bool(token), "authenticated reconciliation required")
    expected = _manifest(review, record)
    intent = _intent(review, record, expected)
    state = _read(journal)
    identity._fields(state, ("intent", "correlation", "fingerprint", "completed", "pending", "pending_id"),
                     "journal")
    _need(identity.encode(state["intent"]) == identity.encode(intent), "wrong attachment intent")
    identity._hex(state["fingerprint"])
    identity._hex(state["correlation"], 32)
    complete, pending = state["completed"], state["pending"]
    _need(type(complete) is dict and set(complete) == set(list(expected)[:len(complete)])
          and len({_id(v) for v in complete.values()}) == len(complete), "invalid completed uploads")
    _need(pending is None or (len(complete) < len(expected) and pending == list(expected)[len(complete)]),
          "invalid pending upload")
    received = state["pending_id"]
    _need(received is None or (pending and _id(received) not in complete.values()), "invalid pending ID")
    client = _Client(review.repository, token, events)
    snapshot = _observe(client, review, intent["release_id"], expected)
    observed = snapshot["assets"]
    _need(received is None or pending not in observed or observed[pending] == received,
          "pending asset ID changed")
    _need(snapshot["fingerprint"] == state["fingerprint"] and
          (observed == complete or (pending and pending in observed and
                                    observed == complete | {pending: observed[pending]})),
          "unexpected state during reconciliation")
    _readback(client, review, snapshot, expected)
    if pending:
        status = "matching_pending" if pending in observed else "uncertain"
    else:
        status = "complete" if len(complete) == len(expected) else "stopped"
    return dict(status=status, release_id=intent["release_id"], correlation=state["correlation"],
                pending=pending, assets=observed)


def public(review: Review, record: dict, destination: Path, *, require_latest=True, events=None) -> dict:
    """Anonymous verification and download only. Never unpack or execute here."""
    _need(type(require_latest) is bool, "expected a latest policy")
    expected = _manifest(review, record, allow_compact=True)
    _need(isinstance(destination, Path) and destination.parent.resolve(strict=True) == destination.parent
          and not os.path.lexists(destination), "expected a fresh public download path")
    release_id = record["run"]["draft_id"]
    client = _Client(review.repository, None, events)
    snapshot = _observe(client, review, release_id, expected, published=True)
    _need(set(snapshot["assets"]) == set(expected), "incomplete public release")

    def latest():
        row = client.get("latest release", "/releases/latest")
        current = _id(row.get("id"))
        tag = row.get("tag_name")
        targets.version(tag)
        _need(row.get("draft") is False and row.get("prerelease") is False and
              ((current == release_id) == (tag == review.tag)) and
              (not require_latest or current == release_id), "unexpected latest release")
        if current == release_id:
            _need(_release(row, review, published=True) == snapshot["fingerprint"] and
                  _assets(row["assets"], expected, review=review, published=True) == snapshot["assets"],
                  "inconsistent latest release")
        return current, tag, _utc(row.get("published_at"))

    selected = latest()
    with tempfile.TemporaryDirectory(dir=destination.parent) as root:
        work = Path(root) / "assets"
        work.mkdir(mode=0o700)
        _readback(client, review, snapshot, expected, destination=work, published=True)
        _check_bundle(work, expected)
        _need(selected == latest(), "latest release changed")
        _need(not os.path.lexists(destination), "public download collision")
        work.rename(destination)
    return dict(status="verified", **snapshot, latest_id=selected[0], latest_tag=selected[1],
                latest_published_at=selected[2])
