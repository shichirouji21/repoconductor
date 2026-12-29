"""Bind a previously approved dispatch to the actual GitHub event.

The caller must check the independent authorization and the retained digest.
This module can deny a mismatch. A matching account or digest cannot by
itself confer authority to spend an attempt, transfer files or attach assets.
"""

import hashlib
from pathlib import Path
import re

import dispatch
import identity
import release_control
import targets
import witness
from gmp import need

MODES = dispatch.MODES
OWNER = dispatch.OWNER
LIMIT = 65535
SHA_FIELDS = ("source", "tree", "tooling")
INPUT_FIELDS = ("repository_id", "owner_id", "default_branch", "tooling", "mode", "correlation",
                "not_before", "not_after")


def digest(value):
    return hashlib.sha256(identity.encode(value)).hexdigest()


def bounds(body):
    encoded = identity.encode(body)
    need(len(body["inputs"]) <= 25 and len(encoded) <= LIMIT and len(encoded.decode()) <= LIMIT,
         "workflow payload exceeds dispatch limits")


def venue(repository):
    identity._repository(repository)
    if repository == identity.PRODUCT:
        return "production"
    match = re.fullmatch(OWNER + r"/repoconductor-(trial|final)-[0-9a-f]{6}", repository)
    need(match, "unexpected release repository")
    return match[1]


def _prior(value):
    baseline = value["baseline"]
    identity._fields(baseline, ("record", "digest"), "retained baseline")
    identity._hex(baseline["digest"])
    rec = baseline["record"]
    need(type(rec) is dict and "run" in rec, "missing original record")
    run = rec["run"]
    witness.validate(rec, run)
    need(run["owner_id"] == value["owner_id"] and
         all(run[k] == value[k] for k in ("tag", "source", "tree")), "wrong baseline source or owner")
    same = run["repository"] == value["repository"]
    need(same == (run["repository_id"] == value["repository_id"]), "wrong repository ID")
    if same:
        need(run["ref"] == "refs/heads/" + value["default_branch"], "wrong original branch")
    if value["mode"] == "public":
        need(same and run["mode"] == "attach" and run["draft_id"] == value["release_id"]
             and run["tag_object"] == value["tag_object"], "wrong published evidence")
        need(value["deferred"] or run["tooling"] == value["tooling"], "unreviewed verification tooling")
    else:
        need(run["mode"] == "candidate" and run["tooling"] == value["tooling"]
             and run["inputs"] == digest(value["reviews"]), "wrong candidate or approval scope")
        if value["repository"] == identity.PRODUCT and run["tag_object"] is None:
            need(venue(run["repository"]) == "final", "only the designated final rehearsal may cross venues")
        else:
            need(same, "unapproved cross-venue witness")
        if run["tag_object"] is not None:
            need(run["tag_object"] == value["tag_object"], "changed recovery tag")
        else:
            need(value["tooling"] == value["source"], "tooling correction requires a recovery witness")


def validate(value):
    identity._fields(value, ("schema", "repository", "actor", "actor_id", "source", "tree", "tag",
                             "tag_object", "release_id", "approval", "reviews", "clearance", "baseline",
                             "deferred", "override", *INPUT_FIELDS), "dispatch intent")
    identity._number(value["schema"], "schema", 1)
    for key in ("repository_id", "owner_id", "actor_id"):
        identity._number(value[key], key)
    need(value["actor"] == OWNER and value["actor_id"] == value["owner_id"], "owner dispatch required")
    mode = value["mode"]
    production = venue(value["repository"]) == "production"
    need(mode in MODES and value["tag"] == "v2.0.0" and value["default_branch"] in ("main", "master")
         and (not production or value["default_branch"] == "master"), "wrong release mode, tag or branch")
    need(type(value["deferred"]) is bool and type(value["override"]) is bool and
         (mode == "public" or not (value["deferred"] or value["override"])), "wrong public policy flags")
    for key in SHA_FIELDS:
        identity._hex(value[key], 40)
    identity._hex(value["approval"])
    identity._hex(value["correlation"], 32)
    need(release_control._utc(value["not_before"]) < release_control._utc(value["not_after"]),
         "invalid dispatch window")
    for key in ("reviews", "clearance"):
        if key == "clearance" and mode == "report":
            need(value[key] is None, "report must not authorize bundle export")
            continue
        identity._fields(value[key], targets.TARGETS, key)
        for sha in value[key].values():
            identity._hex(sha)
    if value["tag_object"] is not None:
        identity._hex(value["tag_object"], 40)
        need(value["tag_object"] != value["source"], "lightweight tag")
    if mode in ("attach", "public"):
        identity._number(value["release_id"], "release ID")
        need(value["tag_object"] is not None, "missing annotated tag identity")
        _prior(value)
    else:
        need(value["release_id"] is None and value["baseline"] is None, "unexpected draft or witness")
        need(value["tag_object"] is not None or value["tooling"] == value["source"],
             "untagged source is not the reviewed default")
    return value


def payload(value):
    validate(value)
    data = identity.encode(value)
    body = dict(ref=value["default_branch"], inputs=dict(
        mode=value["mode"], correlation=value["correlation"],
        digest=hashlib.sha256(data).hexdigest(), intent=data.decode()))
    bounds(body)
    return body


def parse(raw, expected):
    identity._hex(expected)
    need(type(raw) is bytes and len(raw) <= LIMIT and hashlib.sha256(raw).hexdigest() == expected,
         "wrong intent digest or size")
    value = identity.decode(raw)
    payload(value)
    return value


def expectation(value):
    payload(value)
    title = f"release {value['mode']} {value['correlation']} {digest(value)}"
    return {k:value[k] for k in INPUT_FIELDS} | dict(digest=digest(value), display_title=title)


def build_run(value, number):
    validate(value)
    identity._number(number, "release run")
    need(value["mode"] != "public", "public verification never builds")
    if value["baseline"]:
        need(number != value["baseline"]["record"]["run"]["run_id"], "self-witness")
    run = {k:value[k] for k in ("repository", "repository_id", "owner_id", "mode", "tag", "tag_object",
                                 "source", "tree", "tooling")}
    run.update(event="workflow_dispatch", ref="refs/heads/" + value["default_branch"],
               inputs=digest(value["reviews"]), intent=digest(value), attempt=1, run_id=number,
               draft_id=value["release_id"])
    identity.validate_run(run)
    return run


def event(env, webhook):
    need(type(webhook) is dict, "missing event")
    inputs = webhook.get("inputs")
    identity._fields(inputs, ("mode", "digest", "correlation", "intent"), "workflow event inputs")
    need(all(type(v) is str for v in inputs.values()), "invalid workflow event input type")
    value = parse(inputs["intent"].encode(), inputs["digest"])
    need(inputs == payload(value)["inputs"], "changed event inputs")
    repo, branch = value["repository"], value["default_branch"]
    ref = "refs/heads/" + branch
    expected = dict(GITHUB_REPOSITORY=repo, GITHUB_REPOSITORY_ID=str(value["repository_id"]),
                    GITHUB_REPOSITORY_OWNER=OWNER, GITHUB_REPOSITORY_OWNER_ID=str(value["owner_id"]),
                    GITHUB_ACTOR=OWNER, GITHUB_ACTOR_ID=str(value["actor_id"]), GITHUB_TRIGGERING_ACTOR=OWNER,
                    GITHUB_REF=ref, GITHUB_SHA=value["tooling"], GITHUB_WORKFLOW_SHA=value["tooling"],
                    GITHUB_WORKFLOW_REF=repo + "/" + dispatch.PATH + "@" + ref,
                    GITHUB_EVENT_NAME="workflow_dispatch", GITHUB_RUN_ATTEMPT="1",
                    GITHUB_SERVER_URL="https://github.com", GITHUB_API_URL="https://api.github.com")
    for name, actual in expected.items():
        need(env.get(name) == actual, "mismatched release context " + name)
    number = env.get("GITHUB_RUN_ID")
    need(type(number) is str and re.fullmatch("[1-9][0-9]{0,18}", number), "wrong workflow run ID")
    identity._number(int(number), "run ID")
    if value["baseline"]:
        need(value["baseline"]["record"]["run"]["run_id"] != int(number), "self-witness")
    repository = webhook.get("repository")
    need(type(repository) is dict and repository.get("full_name") == repo
         and type(repository.get("id")) is int and repository["id"] == value["repository_id"]
         and repository.get("default_branch") == branch and webhook.get("ref") in (ref, branch)
         and all(repository.get(k) is False for k in ("fork", "private", "archived", "disabled")),
         "unapproved workflow repository")
    for who in (repository.get("owner"), webhook.get("sender")):
        need(type(who) is dict and type(who.get("id")) is int and who["id"] == value["owner_id"]
             and who.get("login") == OWNER, "workflow actor mismatch")
    return value
