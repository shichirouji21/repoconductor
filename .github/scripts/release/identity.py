"""Bind a complete native build to a retained, independently identified run.

This module does not authorize or perform a transfer. Its callers must obtain
the expected event, source, runs and digests independently of the payload.
Only local record bytes enter the command-line checker.
"""

import argparse
from copy import deepcopy
import hashlib
import json
from pathlib import Path
import re
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parent))
import archives
import targets

PRODUCT = "shichirouji21/RepoConductor"
CHECKS = frozenset({"build", "linkage", "runtime", "provenance", "replacement", "negative"})
MAX_RECORD = 64 << 20

# A missing Git program can resolve through PATH. Validate the entire minimum
# set even when comparing two records that both claim the same incomplete tree.
CORE = "libexec/git-core/"
BINARIES = (
    "bin/repoconductor", "libexec/ssh/ssh", "libexec/ssh/ssh-sk-helper", "libexec/toybox",
    *(CORE + name for name in (
        "git", "git-http-fetch", "git-http-push", "git-receive-pack", "git-upload-pack",
        "git-upload-archive", "git-sh-i18n--envsubst", "git-remote-ftp", "git-remote-ftps",
        "git-remote-http", "git-remote-https",
    )),
)
SCRIPTS = tuple(CORE + name for name in (
    "git-submodule", "git-merge-one-file", "git-merge-octopus", "git-merge-resolve",
))
DATA = (
    "licenses/NOTICE.md", CORE + "git-sh-setup", CORE + "git-sh-i18n",
    "share/git-core/templates/description", "share/git-core/templates/info/exclude",
)


def _fields(value, names, context):
    if type(value) is not dict or set(value) != set(names):
        raise ValueError(f"invalid {context} fields")


def _number(value, context, maximum=2**63 - 1):
    if type(value) is not int or not 1 <= value <= maximum:
        raise ValueError(f"invalid {context}")


def _hex(value, length=64):
    if (type(value) is not str or len(value) != length or not re.fullmatch("[0-9a-f]+", value)
            or not value.strip("0")):
        raise ValueError("invalid digest or object identifier")


def _repository(value):
    if (type(value) is not str or
            not re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9-]{0,38}/[a-zA-Z0-9_-][a-zA-Z0-9_.-]{0,99}", value)
            or value.lower().endswith(".git")):
        raise ValueError("invalid repository")


def encode(value: dict) -> bytes:
    return (json.dumps(value, ensure_ascii=False, sort_keys=True, separators=(",", ":"),
                       allow_nan=False) + "\n").encode("utf-8")


def _reject_float(_):
    raise ValueError("a release record cannot contain a floating-point value")


def _object(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError("duplicate key in release record")
        result[key] = value
    return result


def decode(raw: bytes) -> dict:
    if type(raw) is not bytes or len(raw) > MAX_RECORD:
        raise ValueError("invalid release record size or type")
    try:
        data = json.loads(raw.decode("utf-8"), object_pairs_hook=_object,
                          parse_constant=_reject_float, parse_float=_reject_float)
        if type(data) is not dict or encode(data) != raw:
            raise ValueError("noncanonical release record")
    except RecursionError as exc:
        raise ValueError("excessive nesting in release record") from exc
    return data


def validate_run(run: dict) -> None:
    _fields(run, ("repository", "event", "ref", "mode", "tag", "source", "tree",
                  "tooling", "inputs", "run_id", "attempt", "tag_object", "draft_id",
                  "owner_id", "repository_id", "intent"), "run")
    _repository(run["repository"])
    if run["event"] != "workflow_dispatch" or run["ref"] not in ("refs/heads/main", "refs/heads/master"):
        raise ValueError("unexpected release event or branch")
    if run["repository"].lower() == PRODUCT.lower():
        if run["repository"] != PRODUCT or run["ref"] != "refs/heads/master":
            raise ValueError("wrong production repository or branch")
    targets.version(run["tag"])
    for key in ("source", "tree", "tooling"):
        _hex(run[key], 40)
    _hex(run["inputs"])
    _hex(run["intent"])
    _number(run["repository_id"], "repository ID")
    _number(run["owner_id"], "owner ID")
    _number(run["run_id"], "run ID")
    _number(run["attempt"], "attempt")
    mode = run["mode"]
    if mode not in ("candidate", "report", "attach"):
        raise ValueError("unexpected build mode")
    if mode == "attach":
        _number(run["draft_id"], "draft ID")
        _hex(run["tag_object"], 40)
    elif run["draft_id"] is not None:
        raise ValueError("unexpected draft in read-only run")
    elif run["tag_object"] is not None:
        # A non-attaching recovery build can target an existing annotated tag.
        _hex(run["tag_object"], 40)


def _receipt(row, run, compact):
    _fields(row, ("schema", "run", "target", "job_id", "host", "asset", "sha256", "size",
                  "files_sha256" if compact else "files", "checks"), "receipt")
    _number(row["schema"], "receipt schema", 1)
    validate_run(row["run"])
    if row["run"] != run:
        raise ValueError("receipt is from another run, attempt or input set")
    target = row["target"]
    if (row["asset"] != targets.asset(run["tag"], target)
            or row["host"] != targets.TARGETS[target].host):
        raise ValueError("wrong archive name or host")
    _hex(row["sha256"])
    _number(row["size"], "archive size", archives.MAX_COMPRESSED)
    _number(row["job_id"], "job ID")
    _fields(row["checks"], CHECKS, "checks")
    for result in row["checks"].values():
        _fields(result, ("sha256", "count"), "check")
        _hex(result["sha256"])
        _number(result["count"], "verified check count")
    # Each evidence digest covers a separate, named report.
    if len({r["sha256"] for r in row["checks"].values()}) != len(CHECKS):
        raise ValueError("one piece of evidence reused across checks")
    if compact:
        _hex(row["files_sha256"])
        return
    entries = row["files"]
    archives.validate_inventory(entries)
    for name in (*BINARIES, *SCRIPTS, *DATA):
        item = entries.get(name)
        mode = 0o644 if name in DATA else 0o755
        if not item or item["type"] != "file" or not item["size"] or item["mode"] != mode:
            raise ValueError(f"missing or invalid release member {name}")


def sums(record: dict) -> bytes:
    rows = sorted(record["receipts"], key=lambda row: row["asset"])
    return "".join(f"{r['sha256']}  {r['asset']}\n" for r in rows).encode("ascii")


def collect(expected_run: dict, rows: list) -> dict:
    """Reconstruct the record structure. Fresh native jobs also need collect_verified."""
    return _collect(expected_run, rows, compact=False)


def _collect(expected_run: dict, rows: list, *, compact: bool):
    validate_run(expected_run)
    if expected_run["mode"] == "report":
        raise ValueError("report-only runs cannot produce a candidate or attachment")
    if type(rows) is not list or len(rows) != len(targets.TARGETS):
        raise ValueError("need exactly three native receipts")
    for row in rows:
        _receipt(row, expected_run, compact)
    if {r["target"] for r in rows} != set(targets.TARGETS):
        raise ValueError("missing or duplicate target")
    if len({r["job_id"] for r in rows}) != len(rows):
        raise ValueError("duplicate job")
    if len({r["sha256"] for r in rows}) != len(rows):
        raise ValueError("repeated archive for distinct targets")
    ordered = sorted(rows, key=lambda row: row["target"])
    record = dict(schema=1, run=deepcopy(expected_run), receipts=deepcopy(ordered))
    record["sums"] = hashlib.sha256(sums(record)).hexdigest()
    return record


def collect_verified(expected_run: dict, rows: list, reports: dict) -> dict:
    """Bind the original, successful per-job reports before retaining a candidate.

    The producer checks the underlying evidence in the native job. Retain the
    hashes of those full logs, not just a successful process exit. This is
    separate from authenticating the jobs and checking the local bundle.
    """
    record = collect(expected_run, rows)
    _fields(reports, targets.TARGETS, "target evidence")
    for row in record["receipts"]:
        evidence = reports[row["target"]]
        _fields(evidence, CHECKS, "native evidence")
        for check, summary in row["checks"].items():
            raw = evidence[check]
            if (type(raw) is not bytes or len(raw) > MAX_RECORD
                    or hashlib.sha256(raw).hexdigest() != summary["sha256"]):
                raise ValueError(f"{check} report digest mismatch")
            log_hash = decode(raw).get("evidence_sha256")
            _hex(log_hash)
            expected = dict(schema=1, run=expected_run, target=row["target"], job_id=row["job_id"],
                            archive=row["sha256"], check=check, count=summary["count"],
                            status="passed", evidence_sha256=log_hash)
            if encode(expected) != raw:
                raise ValueError(f"{check} report does not match the successful native job")
    return record


def _validate_record(record, *, compact=False):
    _fields(record, ("schema", "run", "receipts", "sums"), "record")
    _number(record["schema"], "record schema", 1)
    if _collect(record["run"], record["receipts"], compact=compact) != record:
        raise ValueError("inconsistent receipt order or checksum manifest")


def read_record(raw: bytes, trusted_sha256: str, expected_run: dict) -> dict:
    _hex(trusted_sha256)
    if type(raw) is not bytes or len(raw) > MAX_RECORD or hashlib.sha256(raw).hexdigest() != trusted_sha256:
        raise ValueError("retained release record digest mismatch")
    validate_run(expected_run)
    result = decode(raw)
    _validate_record(result)
    if result["run"] != expected_run:
        raise ValueError("retained record has the wrong run identity")
    return result


def compare(candidate: dict, attachment: dict, *, final_scratch: str | None = None) -> None:
    """Compare every payload byte. Call only with independently authenticated records."""
    _validate_record(candidate)
    _validate_record(attachment)
    prior, current = candidate["run"], attachment["run"]
    if prior["mode"] != "candidate" or current["mode"] != "attach":
        raise ValueError("expected independent candidate and attachment records")
    if prior["run_id"] == current["run_id"]:
        raise ValueError("candidate must be independent of all attempts of the attaching run")
    if prior["tag_object"] is not None and prior["tag_object"] != current["tag_object"]:
        raise ValueError("recovery candidate targeted a different tag object")
    if current["repository"] == PRODUCT:
        if prior["tag_object"] is None:
            _repository(final_scratch)
            if final_scratch.lower() == PRODUCT.lower() or prior["repository"] != final_scratch:
                raise ValueError("production requires the designated final rehearsal")
        elif prior["repository"] != PRODUCT:
            raise ValueError("recovery candidate must use the original tagged repository")
    elif prior["repository"] != current["repository"]:
        raise ValueError("unapproved witness venue change")
    for field in ("tag", "source", "tree", "tooling", "inputs"):
        if prior[field] != current[field]:
            raise ValueError(f"candidate {field} mismatch")
    for old, new in zip(candidate["receipts"], attachment["receipts"], strict=True):
        for key in ("target", "host", "asset", "files", "sha256", "size"):
            if old[key] != new[key]:
                raise ValueError(f"changed {new['target']} payload ({key})")


def _read(path):
    if archives.size(path) > MAX_RECORD:
        raise ValueError("record size exceeded")
    with path.open("rb") as stream:
        return stream.read(MAX_RECORD + 1)


def verify_bundle(record: dict, directory: Path, work: Path) -> None:
    """Match an already bound manifest against a local, immutable bundle."""
    _validate_record(record)
    _check_bytes(record, directory, work, compact=False)


def _check_bytes(record, directory, work, *, compact):
    full = deepcopy(record)
    expected = targets.assets(record["run"]["tag"])
    if (directory.is_symlink() or not directory.is_dir()
            or {p.name for p in directory.iterdir()} != expected):
        raise ValueError("wrong release asset set")
    checksums = directory / "SHA256SUMS"
    contents = sums(record)
    if archives.size(checksums) != len(contents) or checksums.read_bytes() != contents:
        raise ValueError("SHA256SUMS disagrees with the retained record")
    for row in record["receipts"]:
        archive = directory / row["asset"]
        if archives.size(archive) != row["size"]:
            raise ValueError("wrong archive size")
        if archives.digest(archive) != row["sha256"]:
            raise ValueError("wrong archive digest")
    if work.is_symlink() or not work.is_dir() or work.resolve().is_relative_to(directory.resolve()):
        raise ValueError("separate work directory required")
    for row in full["receipts"]:
        with tempfile.TemporaryDirectory(dir=work) as private:
            tree = Path(private) / "tree"
            items = archives.unpack(directory / row["asset"], tree, row["sha256"])
            if compact:
                if hashlib.sha256(encode(items)).hexdigest() != row.pop("files_sha256"):
                    raise ValueError("archive disagrees with the original inventory")
                row["files"] = items
            if items != row["files"] or archives.inventory(tree) != items:
                raise ValueError("extracted tree differs from the retained inventory")
            for path in BINARIES:
                targets.check_header(tree / path, row["target"])
            for path in SCRIPTS:
                with (tree / path).open("rb") as stream:
                    if stream.readline(256) != b"#!/bin/sh\n":
                        raise ValueError("wrong release script interpreter")

    return full


def main():
    parser = argparse.ArgumentParser(description="Check a retained record against a known run and SHA-256.")
    parser.add_argument("expected_run", type=Path)
    parser.add_argument("record", type=Path)
    parser.add_argument("sha256")
    parser.add_argument("--bundle", type=Path)
    parser.add_argument("--work", type=Path)
    args = parser.parse_args()
    try:
        record = read_record(_read(args.record), args.sha256, decode(_read(args.expected_run)))
        if (args.bundle is None) != (args.work is None):
            raise ValueError("supply both --bundle and --work")
        if args.bundle is not None:
            verify_bundle(record, args.bundle, args.work)
    except (OSError, ValueError) as problem:
        print(f"invalid release record: {problem}", file=sys.stderr)
        return 1
    sys.stdout.buffer.write(sums(record))
    return 0


if __name__ == "__main__":
    sys.exit(main())
