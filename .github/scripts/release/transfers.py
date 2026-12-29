"""Private, flat, data-only transport between proven native jobs.

Upload each file as a single raw artifact. Never unpack GitHub artifacts into
the checkout. Only this restricted reader accepts an explicit set of names.
"""

import hashlib
import os
from pathlib import Path
import shutil
import stat
import tempfile
import zipfile

import archives
import evidence as proofs
import identity
import intent
import targets
import witness
from gmp import need

LIMIT = 4 << 30


def name(run, target):
    identity.validate_run(run)
    need(run["attempt"] == 1 and run["mode"] in ("candidate", "attach")
         and (target == "bundle" or target in targets.TARGETS), "no artifact for this mode, attempt or platform")
    return f"release-{run['run_id']}-1-{target}.zip"


def match(outputs, observed):
    identity._fields(outputs, observed, "artifact observations")
    ids = set()
    for key, value in observed.items():
        identity._fields(outputs[key], ("id", "sha256"), "artifact output")
        identity._fields(value, ("id", "size", "sha256"), "artifact metadata")
        identity._hex(value["sha256"])
        identity._number(value["id"], "artifact ID")
        identity._number(value["size"], "artifact size", LIMIT)
        need(outputs[key] == {"id":str(value["id"]), "sha256":value["sha256"]}
             and value["id"] not in ids, "artifact ID or SHA-256 disagrees with producing job")
        ids.add(value["id"])


def receipt(run, target, job_id, inventory, archive, evidence, out):
    """Emit only reviewed summaries. Raw logs and negative fixtures remain private."""
    identity.validate_run(run)
    identity._fields(evidence, identity.CHECKS, "gate evidence")
    identity._number(job_id, "native job ID")
    archives.validate_inventory(inventory)
    filename = targets.asset(run["tag"], target)
    need(archive.name == filename, "wrong native asset")
    digest = archives.digest(archive)
    checks = {}
    row = dict(schema=1, run=run, job_id=job_id, target=target, host=targets.TARGETS[target].host,
               asset=filename, sha256=digest, size=archives.size(archive), files=inventory, checks=checks)
    for key, summary in sorted(evidence.items()):
        identity._fields(summary, ("count", "evidence"), "private evidence")
        identity._number(summary["count"], "verified count")
        need(summary["evidence"], "no underlying native evidence")
        document = dict(schema=1, run=run, target=target, job_id=job_id, archive=digest,
                        check=key, count=summary["count"], status="passed",
                        evidence_sha256=proofs.write_group(out,row,key,summary["evidence"]))
        checks[key] = dict(count=summary["count"], sha256=intent.digest(document))
        with (out / (key + ".json")).open("xb") as file:
            file.write(identity.encode(document))
    identity._receipt(row, run, False)
    with (out / "receipt.json").open("xb") as file:
        file.write(identity.encode(row))
    return row


def _write(path, files):
    need(not os.path.lexists(path), "artifact already exists")
    with zipfile.ZipFile(path, "x", compression=zipfile.ZIP_STORED) as output:
        for key, file in sorted(files.items()):
            need(Path(key).name == key, "nested transport member")
            info = zipfile.ZipInfo(key)
            info.create_system = 3
            info.external_attr = 0o100644 << 16
            info.file_size = archives.size(file)
            need(0 < info.file_size <= archives.MAX_COMPRESSED, "wrong artifact member size")
            with output.open(info, "w") as dest, file.open("rb") as src:
                shutil.copyfileobj(src, dest, length=1 << 20)
    need(archives.size(path) < LIMIT, "oversize transport")


def _read(path, directory, expected):
    need(0 < archives.size(path) < LIMIT, "wrong transport size")
    with zipfile.ZipFile(path, "r") as source:
        entries = source.infolist()
        need(not source.comment and len(entries) == len(expected) and
             {item.filename for item in entries} == set(expected), "wrong artifact member list")
        for item in entries:
            need(item.filename == item.orig_filename == Path(item.filename).name and not item.flag_bits
                 and not item.extra and not item.comment and item.create_system == 3
                 and item.external_attr == 0o100644 << 16 and item.compress_type == zipfile.ZIP_STORED
                 and 0 < item.file_size == item.compress_size <= expected[item.filename],
                 "unsupported or ambiguous artifact member")
            with source.open(item) as src, (directory / item.filename).open("xb") as dest:
                shutil.copyfileobj(src, dest, length=1 << 20)
                need(dest.tell() == item.file_size, "truncated transport member")


def native_file(destination, reports, assets, row):
    identity._receipt(row, row["run"], False)
    files = {"receipt.json":reports / "receipt.json", row["asset"]:assets / row["asset"]}
    need(identity._read(files["receipt.json"]) == identity.encode(row), "changed receipt")
    need(archives.digest(files[row["asset"]]) == row["sha256"] and
         archives.size(files[row["asset"]]) == row["size"], "changed native archive")
    for key in identity.CHECKS:
        file = reports / (key + ".json")
        need(archives.digest(file) == row["checks"][key]["sha256"], "changed native report")
        files[file.name] = file
    proofs.bound(reports,row)
    files.update({key:reports/key for key in proofs.filenames(row["target"])})
    need({f.name for f in reports.iterdir()} == set(files)-{row["asset"]},
         "unreviewed or missing export file")
    need(name(row["run"], row["target"]) == destination.name, "wrong artifact name")
    _write(destination, files)


def _members(tag):
    return {key: archives.MAX_COMPRESSED if key.endswith(".tar.gz") else identity.MAX_RECORD
            for key in targets.assets(tag)}


def _verify_baseline(value, record, assets, work):
    if value["mode"] == "attach":
        baseline = value["baseline"]
        prior = baseline["record"]
        candidate = witness.restore(prior, baseline["digest"], prior["run"], assets, work)
        identity.compare(candidate, record, final_scratch=prior["run"]["repository"])


def _write_record(where, record):
    (where / "record.json").write_bytes(identity.encode(record))
    (where / "run.json").write_bytes(identity.encode(record["run"]))


def collect(value, number, jobs, artifacts, inputs, output):
    run = intent.build_run(value, number)
    filenames = {name(run, target) for target in targets.TARGETS}
    need(inputs.is_dir() and not inputs.is_symlink() and {p.name for p in inputs.iterdir()} == filenames
         and not os.path.lexists(output), "unexpected collected directory")
    identity._fields(jobs, targets.TARGETS, "native jobs")
    identity._fields(artifacts, filenames, "native artifact set")
    rows, evidence, ids = [], {}, set()
    with tempfile.TemporaryDirectory(dir=output.parent) as temp:
        workspace = Path(temp)
        result = workspace / "verified"
        result.mkdir(mode=0o700)
        assets = result / "assets"
        assets.mkdir()
        for target in targets.TARGETS:
            artifact = name(run, target)
            expected = artifacts[artifact]
            identity._fields(expected, ("id","size","sha256"), "observed artifact")
            identity._number(expected["id"], "artifact ID")
            identity._number(expected["size"], "artifact size", LIMIT)
            identity._number(jobs[target], "job ID")
            file = inputs / artifact
            need(archives.size(file) == expected["size"] and archives.digest(file) == expected["sha256"]
                 and expected["id"] not in ids, "wrong or repeated artifact")
            ids.add(expected["id"])
            private = workspace / target
            private.mkdir()
            asset = targets.asset(run["tag"], target)
            sizes = {key + ".json":identity.MAX_RECORD for key in identity.CHECKS}
            sizes.update({n:proofs.MAX_JSON for n in proofs.filenames(target)})
            _read(file, private, sizes | {asset:archives.MAX_COMPRESSED, "receipt.json":identity.MAX_RECORD})
            row = identity.decode(identity._read(private / "receipt.json"))
            identity._receipt(row, run, False)
            need(row["job_id"] == jobs[target] and row["target"] == target, "wrong native job or target")
            proofs.bound(private,row)
            import retained
            retained.verify(value, row, private, private / asset, workspace)
            rows.append(row)
            evidence[target] = {key:identity._read(private / (key+".json")) for key in identity.CHECKS}
            (private / asset).rename(assets / asset)
        record = identity.collect_verified(run, rows, evidence)
        (assets / "SHA256SUMS").write_bytes(identity.sums(record))
        identity.verify_bundle(record, assets, workspace)
        _verify_baseline(value, record, assets, workspace)
        _write_record(result, record)
        result.rename(output)
    return record


def bundle_file(destination, folder, record):
    identity._validate_record(record)
    need(destination.name == name(record["run"], "bundle"), "unexpected bundle filename")
    files = {f.name:f for f in (folder / "assets").iterdir()}
    need(files.keys() == targets.assets(record["run"]["tag"]) and
         identity._read(folder / "record.json") == identity.encode(record), "changed bundle set or manifest")
    _write(destination, files | {"record.json":folder / "record.json"})


def restore(archive, output, digest, run):
    """No command, import or extraction instruction comes from the asset."""
    identity.validate_run(run)
    need(not os.path.lexists(output), "expected absent retention path")
    with tempfile.TemporaryDirectory(dir=output.parent) as temp:
        workspace = Path(temp)
        result = workspace / "verified"
        result.mkdir(mode=0o700)
        assets = result / "assets"
        assets.mkdir()
        _read(archive, assets, _members(run["tag"]) | {"record.json":identity.MAX_RECORD})
        raw = identity._read(assets / "record.json")
        (assets / "record.json").unlink()
        record = identity.read_record(raw, digest, run)
        identity.verify_bundle(record, assets, workspace)
        _write_record(result, record)
        result.rename(output)
    return record
