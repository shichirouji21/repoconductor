"""Explicit, separately authorized owner operations. Never a workflow step.

A request digest identifies an approval. It cannot grant that approval. The
publisher must hold the integration, handoff, source review and venue checks
independently, and exclude concurrent writers. GitHub has no transactional
check-tag-and-create-draft operation. Keep every journal, even on failure.
"""
import argparse
import http.client
import os
from pathlib import Path
import re
import sys
import tempfile
from types import SimpleNamespace

sys.path.insert(0, str(Path(__file__).resolve().parent))
import dispatch
import identity
from intent import venue
import release_control as rest
import targets
from release_control import Refused, _id, _need, _sha, _utc

BASE = {"action", "repository", "repository_id", "owner_id", "actor_id", "default_branch",
        "source", "tooling", "tag", "correlation", "not_before", "not_after"}
NOTES = {"tag_object", "body_sha256"}
ATTACHED = NOTES | {"release_id", "created_at", "run_id", "record_sha256"}
FIELDS = {"tag": {"tagger"}, "ref": {"tag_object"}, "draft": NOTES,
          "inspect": ATTACHED, "publish": ATTACHED | {"inspection_sha256", "latest"}}


def section(changelog: bytes, tag: str) -> str:
    """Return precisely the version section without its heading or surrounding blank lines."""
    text = changelog.decode("utf-8").replace("\r\n", "\n")
    _need("\r" not in text and "\x00" not in text, "unexpected changelog encoding")
    heading = "## " + targets.version(tag)
    lines = text.split("\n")
    _need(lines.count(heading) == 1, "missing or repeated version section")
    start = lines.index(heading) + 1
    end = next((i for i in range(start, len(lines)) if lines[i].startswith("## ")), len(lines))
    body = "\n".join(lines[start:end]).strip("\n")
    _need(body.strip(), "empty version section")
    return body


def _validate(action, spec, sha256):
    identity._hex(sha256)
    _need(type(spec) is dict and _sha(identity.encode(spec)) == sha256, "wrong publication request digest")
    step = spec.get("action")
    _need(type(step) is str and step in FIELDS and action in (step, "reconcile"),
          "wrong authorized action")
    identity._fields(spec, BASE | FIELDS[step], "publication request")
    production = venue(spec["repository"]) == "production"
    _need(spec["repository"].partition("/")[0] == dispatch.OWNER
          and _id(spec["actor_id"]) == _id(spec["owner_id"]), "wrong publication owner")
    _id(spec["repository_id"])
    _need(spec["tag"] == "v2.0.0" and spec["default_branch"] in ("main", "master")
          and (not production or spec["default_branch"] == "master"), "unexpected tag or default branch")
    identity._hex(spec["correlation"], 32)
    _need(_utc(spec["not_before"]) < _utc(spec["not_after"]), "invalid publication window")
    for key in {"tag_object", "source", "tooling"}.intersection(spec):
        identity._hex(spec[key], 40)
    for key in {"body_sha256", "record_sha256", "inspection_sha256"}.intersection(spec):
        identity._hex(spec[key])
    if step in ("tag", "ref"):
        _need(spec["source"] == spec["tooling"], "cannot tag a tooling correction")
    if step == "tag":
        tagger = spec["tagger"]
        identity._fields(tagger, ("name", "email", "date"), "approved tagger")
        for value in (tagger["name"], tagger["email"]):
            _need(type(value) is str and value and value.isprintable() and value.strip() == value
                  and "<" not in value and ">" not in value, "invalid approved tagger")
        _need(re.fullmatch(r"[^\s@]+@[^\s@]+", tagger["email"]), "invalid approved email")
        dispatch._window(spec, tagger["date"])
    if step in ("inspect", "publish"):
        _id(spec["release_id"])
        _id(spec["run_id"])
        _utc(spec["created_at"])
    if step == "publish":
        _need(spec["latest"] is True, "latest designation not approved")
    return step


def _review(spec):
    return rest.Review(*(spec[k] for k in ("repository", "repository_id", "owner_id", "default_branch",
                                          "tooling", "tag", "tag_object", "source")))


def _default(client, spec):
    repo = client.get("repository", "")
    dispatch._repo(repo, spec["repository"], spec)
    branch = spec["default_branch"]
    _need(repo.get("default_branch") == branch and repo.get("archived") is False
          and repo.get("disabled") is False, "wrong publisher repository state")
    head = client.get("default branch", "/git/ref/heads/" + branch)
    _need(head.get("ref") == "refs/heads/" + branch and type(head.get("object")) is dict
          and head["object"].get("type") == "commit" and head["object"].get("sha") == spec["tooling"],
          "reviewed default head moved")


def _absent(client, spec, *, tag):
    # A missing lookup (including 404) never establishes absence. Both
    # list operations must succeed under authenticated owner access.
    for row in client.pages(SimpleNamespace(repository_id=spec["repository_id"]), "/releases"):
        _need(type(row.get("tag_name")) is str and row["tag_name"] != spec["tag"],
              "release collision or missing release tag")
    if tag:
        name = "tags/" + spec["tag"]
        with client.request("matching refs", rest.API, client.base + "/git/matching-refs/" + name) as reply:
            _need(reply.status == 200 and not reply.getheader("Link"), "incomplete tag listing")
            refs = rest._remote_json(reply)
            _need(type(refs) is list, "invalid matching refs")
            for row in refs:
                ref = row.get("ref") if type(row) is dict else None
                _need(type(ref) is str and ref.startswith("refs/" + name)
                      and ref != "refs/" + name and not ref.startswith("refs/" + name + "/"),
                      "tag collision or invalid matching ref")


def _tag_object(row, spec, sha):
    identity._hex(sha, 40)
    commit = row.get("object")
    _need(row.get("tag") == spec["tag"] and row.get("sha") == sha and type(commit) is dict
          and commit.get("type") == "commit" and commit.get("sha") == spec["source"]
          and row.get("message") == "RepoConductor " + spec["tag"], "wrong annotation or target")
    if "tagger" in spec:
        _need(row.get("tagger") == spec["tagger"], "tagger differs from approval")


def _tagged(client, spec):
    _need(rest._resolve(client, spec["repository"], spec["tag"]) == _review(spec),
          "tag, source, venue or default changed")


def _request(spec, body):
    """Fixed method, path and contents for each independent authorization."""
    step = spec["action"]
    if step == "tag":
        return "POST", "/git/tags", dict(tag=spec["tag"], message="RepoConductor " + spec["tag"],
                                         object=spec["source"], type="commit", tagger=spec["tagger"])
    if step == "ref":
        return "POST", "/git/refs", dict(ref="refs/tags/" + spec["tag"], sha=spec["tag_object"])
    if step == "draft":
        return "POST", "/releases", dict(tag_name=spec["tag"], target_commitish=spec["source"],
                                         name=spec["tag"], body=body, draft=True, prerelease=False,
                                         generate_release_notes=False)
    _need(step == "publish", "no mutation for inspection")
    return "PATCH", f"/releases/{spec['release_id']}", dict(draft=False, make_latest="true")


def _send(client, spec, body):
    method, suffix, payload = _request(spec, body)
    headers = {"Accept": "application/vnd.github+json", "Content-Type": "application/json",
               "Accept-Encoding": "identity", "X-GitHub-Api-Version": rest.VERSION,
               "Authorization": "Bearer " + client._token, "User-Agent": "RepoConductor-publisher"}
    event = dict(operation=spec["action"], method=method, status=None)
    client.events.append(event)
    connection = http.client.HTTPSConnection(rest.API, timeout=90)
    try:
        connection.request(method, client.base + suffix, body=identity.encode(payload), headers=headers)
        reply = connection.getresponse()
        event["status"] = reply.status
        _need(reply.status == (200 if method == "PATCH" else 201), "unexpected publication HTTP status")
        _need(reply.getheader("Content-Encoding") in (None, "identity"), "encoded publication response")
        result = rest._remote_json(reply)
        _need(type(result) is dict, "malformed publication response")
        return result
    except Refused:
        raise
    except (OSError, http.client.HTTPException, ValueError):
        raise Refused("publication transport failure") from None
    finally:
        connection.close()


def _details(row, spec, body, published):
    fingerprint = rest._release(row, _review(spec), published=published)
    _need(row["name"] == spec["tag"] and row["body"] == body and row["author"]["id"] == spec["actor_id"],
          "release author, title or notes changed")
    if "release_id" in spec:
        _need(row["id"] == spec["release_id"] and row["created_at"] == spec["created_at"],
              "release ID or creation date changed")
    if published:
        dispatch._window(spec, row["published_at"])
    return fingerprint


def _details_by_id(client, spec, body, snapshot, expected, published=False):
    row = client.get("review release", f"/releases/{snapshot['release_id']}")
    _need(_details(row, spec, body, published) == snapshot["fingerprint"], "release changed during inspection")
    _need(rest._assets(row["assets"], expected, review=_review(spec), published=published)
          == snapshot["assets"], "release assets changed during inspection")
    return row


def _attachment(spec, record):
    raw = identity._read(record)
    _need(_sha(raw) == spec["record_sha256"], "wrong retained attachment record")
    retained = identity.decode(raw)
    expected = rest._manifest(_review(spec), retained)
    run = retained["run"]
    _need(run["draft_id"] == spec["release_id"] and run["run_id"] == spec["run_id"],
          "wrong retained attachment run or draft")
    return retained, expected


def _origin(retained):
    run = retained["run"]
    return dict(repository_id=run["repository_id"], owner_id=run["owner_id"], run_id=run["run_id"],
                attempt=run["attempt"], attachment_intent=run["intent"])


def _inspection(spec, row, assets, retained):
    # Stable across the separately authorized publish transition. Date here
    # is the observed created_at, which can reflect the tag commit's time.
    return _sha(identity.encode(dict(**_origin(retained), tag_object=spec["tag_object"], release_id=row["id"],
                                    created_at=row["created_at"], target=row["target_commitish"],
                                    name=row["name"], body_sha256=spec["body_sha256"],
                                    record_sha256=spec["record_sha256"], assets=assets)))


def _inspect(client, spec, body, retained, expected, downloads):
    review = _review(spec)
    publish = spec["action"] == "publish"
    if publish:
        identity.verify_bundle(retained, downloads, downloads.parent)
    snapshot = rest._observe(client, review, spec["release_id"], expected)
    _need(set(snapshot["assets"]) == set(expected), "wrong draft attachments")
    row = _details_by_id(client, spec, body, snapshot, expected)
    digest = _inspection(spec, row, snapshot["assets"], retained)
    if publish:
        _need(digest == spec["inspection_sha256"], "approved inspection changed")
        rest._readback(client, review, snapshot, expected, bundle=downloads)
        rest._check_bundle(downloads, expected)
    else:
        _need(not os.path.lexists(downloads), "inspection destination exists")
        with tempfile.TemporaryDirectory(dir=downloads.parent) as temp:
            bundle = Path(temp) / "assets"
            bundle.mkdir(mode=0o700)
            rest._readback(client, review, snapshot, expected, destination=bundle)
            identity.verify_bundle(retained, bundle, Path(temp))
            _need(not os.path.lexists(downloads), "inspection destination changed")
            bundle.rename(downloads)
    return dict(**snapshot, **_origin(retained), inspection_sha256=digest,
                created_at=row["created_at"], record_sha256=spec["record_sha256"])


def _public(spec, body, retained, downloads, events):
    # A published release is never edited to fix a failed postcondition.
    with tempfile.TemporaryDirectory(dir=downloads.parent) as temp:
        destination = Path(temp) / "public"
        result = rest.public(_review(spec), retained, destination, events=events)
        anonymous = rest._Client(spec["repository"], None, events)
        row = _details_by_id(anonymous, spec, body, result, rest._manifest(_review(spec), retained), True)
        _need(_inspection(spec, row, result["assets"], retained) == spec["inspection_sha256"],
              "published release differs from inspection")
        identity.verify_bundle(retained, destination, Path(temp))
        return dict(**result, **_origin(retained), inspection_sha256=spec["inspection_sha256"],
                    record_sha256=spec["record_sha256"])


def _received(spec, row):
    action = spec["action"]
    if action == "tag":
        identity._hex(row.get("sha"), 40)
        return {"tag_object": row["sha"]}
    if action == "ref":
        obj = row.get("object")
        _need(row.get("ref") == "refs/tags/" + spec["tag"] and type(obj) is dict
              and obj.get("type") == "tag" and obj.get("sha") == spec["tag_object"], "wrong ref reply")
        return {"tag_object": spec["tag_object"]}
    result = dict(release_id=_id(row.get("id")), created_at=_utc(row.get("created_at")))
    if action == "publish":
        result["published_at"] = _utc(row.get("published_at"))
    return result


def _postcondition(client, spec, body, retained, downloads, received, *, recovering):
    step = spec["action"]
    if step == "tag":
        _need(received is not None, "lost annotation ID, unreferenced tag object remains uncertain")
        sha = received["tag_object"]
        identity._hex(sha, 40)
        _tag_object(client.get("annotation", "/git/tags/" + sha), spec, sha)
        if not recovering:
            _absent(client, spec, tag=True)
            _default(client, spec)
        result = dict(tag_object=sha, source=spec["source"])
    elif step == "ref":
        _tagged(client, spec)
        if not recovering:
            _absent(client, spec, tag=False)
        result = dict(tag_object=spec["tag_object"], source=spec["source"])
    elif step == "draft":
        release_id = None if received is None else _id(received["release_id"])
        snapshot = rest._observe(client, _review(spec), release_id, {})
        row = _details_by_id(client, spec, body, snapshot, {})
        _need(row["assets"] == [], "expected empty draft")
        result = dict(**snapshot, created_at=row["created_at"])
    else:
        _need(step == "publish", "no inspection write to reconcile")
        result = _public(spec, body, retained, downloads, client.events)
        if not recovering:
            _default(client, spec)
        result["created_at"] = spec["created_at"]
    if received is not None:
        _need(all(k in result and result[k] == v for k, v in received.items()),
              "readback disagrees with write receipt")
    return result


def _private(path):
    _need(isinstance(path, Path) and path.parent.resolve(strict=True) == path.parent
          and path.parent.is_dir() and path.parent.stat().st_uid == os.getuid()
          and not path.parent.stat().st_mode & 0o077 and not path.is_symlink(),
          "use an absolute path under a private directory")


def execute(action, request, request_sha256, journal: Path, *, token, changelog=None,
            record=None, downloads=None, events=None):
    """Use one externally retained journal per independent approval.

    Never switch to a new journal to retry an unresolved effect. A missing
    tag object reply can leave an object that ref discovery cannot identify.
    """
    spec = identity.decode(identity.encode(request))
    step = _validate(action, spec, request_sha256)
    recovering = action == "reconcile"
    _private(journal)
    _need(os.path.lexists(journal) == recovering, "need the original journal only for reconciliation")
    _need(bool(token), "explicit owner credential required")
    _need((changelog is not None) == (step in ("draft", "inspect", "publish")) and
          (record is not None) == (downloads is not None) == (step in ("inspect", "publish")),
          "wrong publication materials")
    body = retained = None
    if changelog is not None:
        body = section(identity._read(changelog), spec["tag"])
        _need(_sha(body.encode()) == spec["body_sha256"], "wrong changelog section digest")
    if record is not None:
        _private(downloads)
        _need(downloads != journal and not journal.is_relative_to(downloads),
              "keep journal separate from downloads")
        retained, expected = _attachment(spec, record)
    client = rest._Client(spec["repository"], token, events)
    intent = dict(action=step, repository=spec["repository"], repository_id=spec["repository_id"],
                  actor_id=spec["actor_id"], source=spec["source"], tooling=spec["tooling"],
                  tag=spec["tag"], correlation=spec["correlation"], request_sha256=request_sha256)
    if step != "inspect":
        method, suffix, payload = _request(spec, body)
        intent.update(method=method, suffix=suffix, payload_sha256=_sha(identity.encode(payload)))
    if recovering:
        _need(step != "inspect", "inspection has no remote effect")
        state = rest._read(journal)
        identity._fields(state, ("intent", "pending", "received", "observed"), "publisher journal")
        _need(identity.encode(state["intent"]) == identity.encode(intent)
              and type(state["pending"]) is bool and state["pending"] == (state["observed"] is None),
              "wrong or incomplete publication intent")
        dispatch._actor(dispatch._owner_request(client), spec)
        result = _postcondition(client, spec, body, retained, downloads, state["received"], recovering=True)
        if not state["pending"]:
            _need(identity.encode(state["observed"]) == identity.encode(result), "observed state changed")
        return result

    dispatch._window(spec, dispatch._now())
    dispatch._actor(dispatch._owner_request(client), spec)
    _default(client, spec)
    if step in ("tag", "ref"):
        if step == "ref":
            sha = spec["tag_object"]
            _tag_object(client.get("annotation", "/git/tags/" + sha), spec, sha)
        _absent(client, spec, tag=True)
        _default(client, spec)
    elif step == "draft":
        _absent(client, spec, tag=False)
        _tagged(client, spec)
    else:
        result = _inspect(client, spec, body, retained, expected, downloads)
        if step == "inspect":
            rest._save(journal, dict(intent=intent, pending=False, received=None, observed=result))
            return result
        _tagged(client, spec)

    pending = dict(intent=intent, pending=True, received=None, observed=None)
    rest._save(journal, pending)
    dispatch._window(spec, dispatch._now())
    reply = _send(client, spec, body)
    received = _received(spec, reply)
    acknowledged = dict(pending, received=received)
    rest._save(journal, acknowledged, pending)
    if step == "tag":
        _tag_object(reply, spec, received["tag_object"])
    elif step == "draft":
        _details(reply, spec, body, False)
        _need(reply["assets"] == [], "draft creation returned unexpected assets")
    elif step == "publish":
        _details(reply, spec, body, True)
        _need(rest._assets(reply["assets"], expected, review=_review(spec), published=True) == result["assets"],
              "published asset IDs changed")
    result = _postcondition(client, spec, body, retained, downloads, received, recovering=False)
    rest._save(journal, dict(acknowledged, pending=False, observed=result), acknowledged)
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=(*FIELDS, "reconcile"))
    parser.add_argument("request", type=Path)
    parser.add_argument("request_sha256")
    parser.add_argument("journal", type=Path)
    parser.add_argument("--changelog", type=Path)
    parser.add_argument("--record", type=Path)
    parser.add_argument("--downloads", type=Path)
    args = parser.parse_args()
    events = []
    try:
        # The manual publisher supplies one line over a private pipe. Never
        # discover credentials, read them from arguments, or echo them.
        _need(not sys.stdin.isatty(), "expected a private credential pipe")
        line = sys.stdin.buffer.read(8194)
        _need(1 < len(line) <= 8193 and line.endswith(b"\n"), "invalid credential input")
        request = identity.decode(identity._read(args.request))
        result = execute(args.action, request, args.request_sha256, args.journal,
                         token=line[:-1].decode("ascii"), changelog=args.changelog,
                         record=args.record, downloads=args.downloads, events=events)
    except (OSError, ValueError, TypeError, KeyError) as error:
        reason = str(error) if isinstance(error, Refused) else "unavailable or invalid publication evidence"
        effects = [event for event in events if event["method"] in ("PATCH", "POST")]
        status = "outcome_unresolved" if effects else "stopped"
        if args.action == "publish" and effects and effects[-1]["status"] == 200:
            status = "publication_acknowledged_verification_incomplete"
        sys.stderr.buffer.write(identity.encode(dict(action=args.action, events=events,
                                                    status=status, reason=reason)))
        return 1
    sys.stdout.buffer.write(identity.encode(dict(action=args.action, events=events, result=result)))
    return 0


if __name__ == "__main__":
    sys.exit(main())
