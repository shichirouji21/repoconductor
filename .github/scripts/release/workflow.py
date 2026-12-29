"""Release workflow control plane. Privileged jobs treat bundle files solely as data."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import archives
import dispatch
import identity
import intent
import release_control
import review
import targets
import transfers
import witness
from gmp import need

MODES = {
    "gate": dispatch.MODES, "draft": ("attach",), "attach": ("attach",),
    "build": ("report", "candidate", "attach"), "export": ("candidate", "attach"),
    "collect": ("candidate", "attach"), "public": ("public",),
}
PROFILE = {"gate": "gate", "draft":"draft", "collect":"collect", "attach":"attach",
           **{key:"build" for key in targets.TARGETS}, **{"public-"+key:"public" for key in targets.TARGETS}}


def permitted(step, mode):
    need(step in MODES and mode in MODES[step], "step forbidden in this release mode")


def expected_jobs(mode):
    permitted("gate", mode)
    return {key:"success" if mode in MODES[step] else "skipped" for key, step in PROFILE.items()}


def outputs(path, values):
    entries = []
    for key, value in values.items():
        need(re.fullmatch(r"[a-z][a-z0-9_]*", key) and re.fullmatch(r"[A-Za-z0-9_,./-]{1,256}", str(value)),
             "invalid job output")
        entries.append(f"{key}={value}\n")
    with path.open("a", encoding="ascii") as file:
        file.writelines(entries)


def _expected(value, *, historical=False):
    return release_control.Review(value["repository"], value["repository_id"], value["owner_id"],
                                  value["default_branch"], value["baseline"]["record"]["run"]["tooling"]
                                  if historical else value["tooling"], value["tag"], value["tag_object"],
                                  value["source"])


def _tag(value, token):
    client = release_control._Client(value["repository"], token, [])
    if value["tag_object"]:
        need(release_control.resolve_tag(value["repository"], value["tag"], token=token) == _expected(value),
             "annotated tag, source or default drift")
    else:
        suffix = "/git/matching-refs/tags/" + value["tag"]
        with client.request("tag absence", release_control.API, client.base + suffix) as response:
            need(response.status == 200 and release_control._remote_json(response) == [],
                 "missing absence proof or conflicting tag")


def authenticate(step, env, webhook, token):
    value = intent.event(env, webhook)
    permitted(step, value["mode"])
    expected = intent.expectation(value)
    current = dispatch.run(value["repository"], expected, int(env["GITHUB_RUN_ID"]), token=token)
    need(current["status"] == "in_progress" and current["conclusion"] is None, "inactive dispatch")
    _tag(value, token)
    return value


def draft(value, token):
    permitted("draft", value["mode"])
    state = release_control.draft_state(_expected(value), token=token)
    need(state["release_id"] == value["release_id"], "wrong empty draft ID")
    identity._hex(state["fingerprint"])
    return state["fingerprint"]


def producers(jobs):
    result = {}
    for key, target in targets.TARGETS.items():
        row = jobs.get(key)
        need(type(row) is dict and target.runner in row.get("labels", ()), "wrong native runner label")
        identity._number(row.get("id"), "job ID")
        successful_step(row, "Export verified native bytes")
        result[key] = row["id"]
    need(len(set(result.values())) == 3, "repeated native producer")
    return result


def successful_step(job, label):
    steps = [s for s in job.get("steps", []) if s["name"] == label]
    need(len(steps) == 1 and steps[0]["status"] == "completed" and steps[0]["conclusion"] == "success",
         "missing successful job step " + label)


def _jobs(value, run_id, required, token):
    return dispatch.jobs(value["repository"], intent.expectation(value), run_id, required,
                         token=token, in_flight=True)


def _artifacts(value, run_id, outputs_by_name, token):
    found = dispatch.artifacts(value["repository"], intent.expectation(value), run_id,
                               dict.fromkeys(outputs_by_name), token=token, in_flight=True)
    transfers.match(outputs_by_name, found)
    return found


def _observations(value, run_id, mapping, token, *, combined):
    run = intent.build_run(value, run_id)
    required = {key:"success" for key in targets.TARGETS}
    required["gate"] = "success"
    required["draft"] = "success" if value["mode"] == "attach" else "skipped"
    if combined:
        required["collect"] = "success"
    jobs = _jobs(value, run_id, required, token)
    ids = producers(jobs)
    if combined:
        successful_step(jobs["collect"], "Export checked bundle")
    keys = list(targets.TARGETS) + (["bundle"] if combined else [])
    identity._fields(mapping, keys, "upstream job evidence")
    by_name = {transfers.name(run, k):mapping[k] for k in keys}
    return ids, _artifacts(value, run_id, by_name, token)


def attach(value, run_id, token, archive, workspace, record_digest, fingerprint):
    permitted("attach", value["mode"])
    run = intent.build_run(value, run_id)
    output = workspace / "verified"
    record = transfers.restore(archive, output, record_digest, run)
    transfers._verify_baseline(value, record, output / "assets", workspace)
    need(draft(value, token) == fingerprint, "draft changed after discovery")
    journal = workspace / "attachment.json"
    try:
        return release_control.attach(_expected(value), record, output / "assets", journal,
                                      token=token, fingerprint=fingerprint)
    finally:
        if journal.is_file():
            # Only reviewed identities and state, never a service response,
            # signed URL or credential. Preserve the final observed intent.
            print("attachment-journal " + identity.encode(release_control._read(journal)).decode().rstrip(),
                  flush=True)


def _observe(value, current, token):
    number, mode = current["run_id"], value["mode"]
    expected = intent.expectation(value)
    required = expected_jobs(mode)
    jobs = dispatch.jobs(value["repository"], expected, number, required, token=token)
    artifacts = {}
    if mode in ("attach", "candidate"):
        producers(jobs)
        successful_step(jobs["collect"], "Export checked bundle")
        run = intent.build_run(value, number)
        names = {transfers.name(run, k) for k in (*targets.TARGETS, "bundle")}
        client = release_control._Client(value["repository"], token, [])
        for row in dispatch._pages(client, expected, f"/actions/runs/{number}/artifacts", "artifacts"):
            name = row.get("name")
            need(name in names and name not in artifacts, "unexpected artifact in final run")
            artifacts[name] = dispatch._artifact(row, expected, number)
        need(artifacts.keys() == names, "missing final artifacts")
    elif mode == "report":
        for key in targets.TARGETS:
            successful_step(jobs[key], "Build and verify in private")
            skipped = [step["conclusion"] for step in jobs[key].get("steps", [])
                       if step["name"] == "Export verified native bytes"]
            need(skipped == ["skipped"], "report made an unapproved transfer")
    else:
        for key in targets.TARGETS:
            successful_step(jobs["public-" + key], "Verify public installations")
    dispatch.artifacts(value["repository"], expected, number, artifacts, token=token)
    return {"run":current, "jobs":jobs, "artifacts":artifacts}


def _local(args, value, token):
    repository, journal = value["repository"], args.journal
    if args.action == "attachment-state":
        run = value["mode"]
        permitted("attach", run)
        content = identity._read(args.record)
        number = identity.decode(content)["run"]["run_id"]
        record = identity.read_record(content, args.record_digest, intent.build_run(value, number))
        return release_control.reconcile(_expected(value), record, journal, token=token)
    operation = (repository, intent.payload(value), intent.expectation(value), journal)
    if args.action == "dispatch":
        _tag(value, token)
        return dispatch.dispatch(*operation, token=token)
    current = dispatch.reconcile(*operation, token=token)
    if args.action == "reconcile":
        return current
    report = _observe(value, current, token)
    if args.action == "observe":
        return report
    return retain(args,value,report)


def _native_inputs(run, report):
    need(report["run"]["attempt"]==1 and report["run"]["status"]=="completed"
         and report["run"]["conclusion"]=="success" and report["run"]["run_id"]==run["run_id"],
         "no completed successful attempt")
    expected = {transfers.name(run,k) for k in (*targets.TARGETS, "bundle")}
    pins = report["artifacts"]
    identity._fields(pins,expected,"original artifact set")
    need(len({p["id"] for p in pins.values()})==4, "duplicate retained artifact")
    return {transfers.name(run,k):pins[transfers.name(run,k)] for k in targets.TARGETS}


def _copy_verified(src, dest, pin):
    need(src.resolve(strict=True)==src and archives.size(src)==pin["size"]
         and archives.digest(src)==pin["sha256"], "missing or altered job transport")
    with src.open("rb") as source, dest.open("xb") as out:
        shutil.copyfileobj(source,out,1<<20)
    need(archives.size(dest)==pin["size"] and archives.digest(dest)==pin["sha256"],
         "transport changed during retention")


def _retention_index(folder):
    expected={"assets","native","record.json","run.json","intent.json","bundle.zip","observation.json"}
    need({p.name for p in folder.iterdir()} - {"retention.json"} == expected,
         "unexpected retained file set")
    data = {}
    for key in sorted(expected):
        path=folder/key
        if key in ("native","assets"):
            need(path.resolve(strict=True)==path and path.is_dir(), "unexpected retention path")
            for file in sorted(path.iterdir()):
                data[key+"/"+file.name]=dict(size=archives.size(file),sha256=archives.digest(file))
        else:
            data[key]=dict(size=archives.size(path),sha256=archives.digest(path))
    return dict(schema=1, files=data)


def retain(args,value,report):
    run=intent.build_run(value,report["run"]["run_id"])
    need(args.folder.is_absolute() and not os.path.lexists(args.folder),"retention collision")
    _only_private(args.folder.parent)
    for target in targets.TARGETS:
        review.check(value,target)
    jobs=producers(report["jobs"])
    originals=_native_inputs(run,report)
    _received(args.native,originals)
    pin=report["artifacts"][transfers.name(run,"bundle")]
    need(str(pin["id"])==args.bundle_id and pin["sha256"]==args.bundle_digest,
         "wrong collected artifact or ID")
    with tempfile.TemporaryDirectory(dir=args.folder.parent) as temp:
        private=Path(temp)
        bundled=private/"bundle.zip"
        _copy_verified(args.bundle,bundled,pin)
        folder=private/"retained"
        record=transfers.restore(bundled,folder,args.record_digest,run)
        bundled.rename(folder/"bundle.zip")
        native=folder/"native"
        native.mkdir(mode=0o700)
        for key,expected in originals.items():
            _copy_verified(args.native/key,native/key,expected)
        checked=transfers.collect(value,run["run_id"],jobs,originals,native,private/"recheck")
        need(identity.encode(checked)==identity.encode(record), "original transports disagree with bundle")
        (folder/"observation.json").write_bytes(identity.encode(report))
        (folder/"intent.json").write_bytes(identity.encode(value))
        index=_retention_index(folder)
        (folder/"retention.json").write_bytes(identity.encode(index))
        folder.rename(args.folder)
    return dict(retention=intent.digest(index),record=args.record_digest,bundle=args.bundle_digest,
                bundle_id=args.bundle_id,run=report["run"],sums=record["sums"])


def offline(folder, trusted):
    """Use only the retained inputs and these exact separately reviewed tools."""
    _only_private(folder)
    identity._hex(trusted)
    raw=identity._read(folder/"retention.json")
    need(hashlib.sha256(raw).hexdigest()==trusted and raw==identity.encode(_retention_index(folder)),
         "untrusted or altered retained evidence")
    value=intent.validate(identity.decode(identity._read(folder/"intent.json")))
    for target in targets.TARGETS:
        review.check(value,target)
    report=identity.decode(identity._read(folder/"observation.json"))
    run=intent.build_run(value,report["run"]["run_id"])
    need(identity.encode(run)==identity._read(folder/"run.json"),"retained run drift")
    original=_native_inputs(run,report)
    job_ids=producers(report["jobs"])
    archive=folder/"bundle.zip"
    pin=report["artifacts"][transfers.name(run,"bundle")]
    need(archives.digest(archive)==pin["sha256"] and archives.size(archive)==pin["size"],
         "unbound collection transport")
    raw=identity._read(folder/"record.json")
    digest=hashlib.sha256(raw).hexdigest()
    record=identity.read_record(raw,digest,run)
    with tempfile.TemporaryDirectory(dir=folder.parent) as tmp:
        private=Path(tmp)
        identity.verify_bundle(record,folder/"assets",private)
        bundle=transfers.restore(archive,private/"bundle",digest,run)
        checked=transfers.collect(value,run["run_id"],job_ids,original,folder/"native",private/"recheck")
        need(identity.encode(bundle)==raw==identity.encode(checked), "retained original data disagree")
    return dict(retention=trusted,record=digest,run=run,sums=record["sums"])


def _public(value, target, private):
    """No workflow credential, compilation, uploads or release writes."""
    import public_install
    baseline = value["baseline"]
    envelope = baseline["record"]
    folder = private / "assets"
    observed = release_control.public(_expected(value, historical=True), envelope, folder,
                                      require_latest=not value["deferred"])
    full = witness.restore(envelope, baseline["digest"], envelope["run"], folder, private)
    need(observed["release_id"] == value["release_id"], "wrong published release")
    work = private / "install"
    work.mkdir(mode=0o700)
    client = private / "mise"
    public_install.download(client, target)
    try:
        log = public_install.verify(folder, full, target, work, client, value["repository"],
                                    observed["published_at"], allow_override=value["override"])
    except public_install.InstallError as failure:
        print("installation-failure", identity.encode(failure.report).decode().strip())
        raise
    print("public-check", identity.encode(dict(observed=observed, installation=log)).decode().strip())
    need(log["execution_complete"] or log["status"] == "superseded" and value["deferred"],
         "public installation execution is pending")


def _need_evidence(value, number, upstream, token, *, combined):
    mapping = {}
    for key in (*targets.TARGETS, *(("bundle",) if combined else ())):
        job = "collect" if key == "bundle" else key.replace("-", "_")
        result = upstream[job]
        need(result["result"] == "success", "failed upstream job")
        fields = result["outputs"]
        mapping[key] = {"id":fields["artifact"], "sha256":fields["digest"]}
        need(fields["digest"] == fields["local_digest"], "upload digest differs from approved bytes")
    return _observations(value, number, mapping, token, combined=combined)


def _clean_command(script, *args):
    with tempfile.TemporaryDirectory() as root:
        command = ["/bin/bash", HERE.parent / script, *args]
        proc = subprocess.run(command, env=dict(HOME=root,TMPDIR=root,PATH="/usr/bin:/bin",
                              PYTHON=str(Path(sys.executable).resolve()), LC_ALL="C", PYTHONDONTWRITEBYTECODE="1"),
                              capture_output=True, stdin=subprocess.DEVNULL, timeout=300)
    need(proc.returncode == 0, f"failed {script}")
    return proc.stdout


def _gate(value):
    for target in targets.TARGETS:
        review.check(value, target)
    for name in ("package-release-asset.sh", "verify-release-asset.sh", "release-version.sh",
                 "check-release-inputs.sh", "collect-release-assets.sh",
                 "release-control.sh", "verify-published-release.sh"):
        need((HERE.parent / name).is_file() and not (HERE.parent / name).is_symlink(),
             f"missing release adapter {name}")
    need(_clean_command("release-version.sh", HERE.parents[2]) == b"2.0.0\n", "wrong tooling version")
    _clean_command("check-release-inputs.sh", HERE.parents[2], "repoconductor")
    return dict(mode=value["mode"], source=value["source"], tag=value["tag"], approved=intent.digest(value))


def _received(directory, expected):
    need(directory.is_dir() and not directory.is_symlink() and
         {p.name for p in directory.iterdir()} == set(expected), "wrong downloaded artifact set")
    for filename, pin in expected.items():
        path = directory / filename
        need(archives.size(path) == pin["size"] and archives.digest(path) == pin["sha256"],
             "artifact bytes disagree with the actual run")


def _only_private(parent):
    need(parent.resolve(strict=True) == parent and parent.is_dir() and parent.stat().st_uid == os.getuid()
         and stat.S_IMODE(parent.stat().st_mode) == 0o700, "private directory required")


def _role(step, target):
    return {"build":target, "public":"public_" + target.replace("-","_")}.get(step,step).replace("-","_")


def _event():
    file = Path(os.environ["GITHUB_EVENT_PATH"])
    need(file.is_file() and not file.is_symlink() and file.stat().st_size <= 2 << 20, "invalid event file")
    return json.loads(file.read_bytes(), object_pairs_hook=identity._object, parse_constant=identity._reject_float)


def job(step, arguments):
    env = os.environ
    target = env.get("RC_TARGET", "")
    need(env.get("GITHUB_JOB") == _role(step, target), "wrong job role")
    review.hosted(env, target if step in ("build","public") else "linux-x64")
    token = env.pop("RC_WORKFLOW_TOKEN", None)
    value = authenticate(step, env, _event(), token)
    number = int(env["GITHUB_RUN_ID"])
    upstream = json.loads(env.get("RC_NEEDS", "{}"), object_pairs_hook=identity._object)
    need(value["tooling"] == env["GITHUB_SHA"] and Path.cwd().resolve() == HERE.parents[2],
         "reviewed tooling must be the current checkout")
    review.checkout(HERE.parents[2], value["tooling"])
    if step != "gate":
        need(upstream["gate"]["result"] == "success" and
             upstream["gate"]["outputs"]["approved"] == intent.digest(value), "missing preflight approval")
    output = Path(env["GITHUB_OUTPUT"])
    scratch = Path(env["RUNNER_TEMP"]).resolve()
    need(scratch.is_dir() and scratch.stat().st_uid == os.getuid(), "wrong runner scratch")
    if step == "gate":
        outputs(output, _gate(value))
        return
    if step == "draft":
        need(arguments == ["draft", value["repository"], value["tag"], value["source"]],
             "wrong draft adapter inputs")
        outputs(output, dict(fingerprint=draft(value,token),release_id=value["release_id"]))
        return
    if step in ("build","public"):
        targets.check_host(target)
        review.check(value,target)
        label = target if step == "build" else "public-" + target
        jobs = _jobs(value,number,{"gate":"success",label:"in_progress"},token)
        need(targets.TARGETS[target].runner in jobs[label].get("labels",[]), "unapproved runner")
        if step == "public":
            need(arguments == [value["repository"], value["tag"], value["source"],
                               value["baseline"]["digest"], targets.TARGETS[target].system,
                               targets.TARGETS[target].machine, "repoconductor", "repoconductor"],
                 "wrong public adapter inputs")
            with tempfile.TemporaryDirectory(dir=scratch) as root:
                _public(value,target,Path(root))
            return
        need(not arguments, "unexpected build arguments")
        import native_job
        native_output = scratch / "verified-output"
        native_output.mkdir(mode=0o700)
        source = HERE.parents[2].parent / "product"
        summary = native_job.execute(value,number,target,jobs[target]["id"],source,native_output)
        print("native-result", identity.encode(summary).decode().strip())
        if value["mode"] != "report":
            outputs(output,dict(local_digest=summary["transfer"]["sha256"]))
        return
    incoming = scratch / "incoming"
    run = intent.build_run(value, number)
    ids, artifacts = _need_evidence(value, number, upstream, token, combined=step == "attach")
    with tempfile.TemporaryDirectory(dir=scratch) as root:
        private = Path(root)
        _only_private(private)
        if step == "collect":
            export = scratch / "verified-output"
            need(arguments == [str(incoming),str(export),value["tag"],"repoconductor",
                               value["source"],value["tooling"],"repoconductor"], "wrong collection inputs")
            _received(incoming,artifacts)
            assembled = private / "collected"
            record = transfers.collect(value, number, ids, artifacts, incoming, assembled)
            export.mkdir(mode=0o700)
            destination = export / transfers.name(run, "bundle")
            transfers.bundle_file(destination, assembled, record)
            transfers.restore(destination, private / "roundtrip", intent.digest(record), run)
            outputs(output, dict(record=intent.digest(record),local_digest=archives.digest(destination)))
            print("retained-record",intent.digest(record),"bundle",archives.digest(destination),
                  "run", number, "attempt",1)
        elif step == "attach":
            need(upstream["draft"]["result"] == "success", "no trusted draft result")
            first = upstream["draft"]["outputs"]
            need(first["release_id"] == str(value["release_id"]) and
                 arguments == ["attach",value["repository"],value["tag"],value["source"],
                               first["release_id"],str(incoming)], "wrong attachment inputs")
            filename = transfers.name(run,"bundle")
            _received(incoming, {filename:artifacts[filename]})
            proof = upstream["collect"]["outputs"]["record"]
            # Bind the job identities again before entering the write path.
            record = transfers.restore(incoming / filename, private / "readback", proof, run)
            need(all(ids[r["target"]] == r["job_id"] for r in record["receipts"]), "changed producer")
            result = attach(value,number,token,incoming / filename,private,proof,first["fingerprint"])
            print("attachment-result",identity.encode(result).decode().strip())
        else:
            raise ValueError("unapproved workflow step")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="action",required=True)
    for name in ("dispatch","reconcile","observe","retain","attachment-state"):
        command = commands.add_parser(name)
        command.add_argument("intent",type=Path)
        command.add_argument("digest")
        command.add_argument("journal",type=Path)
        if name == "retain":
            command.add_argument("folder", type=Path)
            command.add_argument("native", type=Path)
            command.add_argument("bundle", type=Path)
            command.add_argument("bundle_id")
            command.add_argument("bundle_digest")
            command.add_argument("record_digest")
        if name == "attachment-state":
            command.add_argument("record",type=Path)
            command.add_argument("record_digest")
    replay = commands.add_parser("offline")
    replay.add_argument("folder",type=Path)
    replay.add_argument("digest")
    commands.add_parser("job").add_argument("arguments", nargs="+")
    args = parser.parse_args()
    if args.action == "offline":
        sys.stdout.buffer.write(identity.encode(offline(args.folder,args.digest)))
        return
    if args.action == "job":
        job(args.arguments[0],args.arguments[1:])
        return
    value = intent.parse(identity._read(args.intent),args.digest)
    _only_private(args.journal.parent)
    if args.action == "dispatch":
        review.checkout(HERE.parents[2], value["tooling"])
        for target in targets.TARGETS:
            review.check(value,target)
    token = sys.stdin.buffer.readline(8194).decode("ascii").rstrip("\r\n")
    need(token and not sys.stdin.buffer.read(1), "expected a single authorization line")
    sys.stdout.buffer.write(identity.encode(_local(args,value,token)))


if __name__ == "__main__":
    try:
        main()
    except Exception as error:
        # Remote and native diagnostics can include private paths. Do not
        # print an exception containing request context in public job logs.
        sys.exit("release operation stopped (" + type(error).__name__ + ")")
