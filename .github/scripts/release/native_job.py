"""One private native job with separate construction, inspection and export steps."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import time

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import archives
import build_history
import identity
import intent
import job_owner
import package
import review
import retained
import evidence
import sources
import targets
import transfers
from gmp import need


def checked_json(path):
    need(archives.size(path) <= 256 << 20, "oversize evidence")
    raw = path.read_bytes()
    item = json.loads(raw, object_pairs_hook=identity._object, parse_constant=identity._reject_float)
    need(type(item) is dict and item and identity.encode(item) == raw, "invalid native evidence")
    return item


def report(root, target, run, job):
    """Measure completed postconditions. A stage's exit status alone is insufficient."""
    work = root / "verification"
    packed = checked_json(root / "packed.json")
    origin = checked_json(root / "origin.json")
    deps = checked_json(root / "loader.json")
    obligations = checked_json(root / "obligations.json")
    native = checked_json(root / "runtime-link.json")
    app = checked_json(root / "application-link.json")
    cases = checked_json(work / "negative.json")
    exercise = checked_json(work / "runtime.json")
    curl = checked_json(work / "curl.json")
    substituted = checked_json(work / "replacement.json")
    need(set(substituted["hits"]) == {"normal", "changed", "relinked"} and
         substituted["hits"]["normal"] == 0 and min(substituted["hits"]["changed"],
         substituted["hits"]["relinked"], substituted["contrast"]["calls"]) > 0
         and set(substituted["contrast"]["failures"]) == {"missing", "no-symbols"},
         "incomplete replacement evidence")
    need(curl["rejected_ca_settings"] == 2 and exercise["entry_points"] == 2
         and exercise["file_fetch"] and exercise["file_push_readback"] and exercise["manual_journal"]
         and exercise["runtime_refusals"] >= 8 and exercise["local_hook_diagnostic"],
         "incomplete installed behavior")
    need({"false exclusion", "joint missing explicit credit", "right version, wrong program",
          "wrong CPU", "changed source", "missing relink implementation"} <= cases.keys(),
         "missing negative evidence")
    need(origin["target"] == target == deps["target"] == native["target"], "wrong target evidence")
    need(all(packed["files"][name]["sha256"] == item["sha256"] for name,item in deps["objects"].items()),
         "installed binaries disagree")
    need(app["graph"]["packaged"] == packed["files"]["bin/repoconductor"]["sha256"],
         "wrong packaged dashboard proof")
    need(all(packed["files"]["licenses/"+name]["sha256"] == digest
             for name,digest in obligations["materials"].items()), "changed notice after inspection")
    archive = work / targets.asset(origin["tag"], target)
    need(archives.digest(archive) == packed["sha256"] and archives.size(archive) == packed["size"],
         "changed archive before export")
    primary = retained.collect(root,target,run,job,packed)
    counts = dict(build=len(packed["files"]), linkage=len(deps["objects"]), runtime=len(exercise),
                  provenance=len(obligations["materials"]), negative=len(cases), replacement=len(evidence.CASES))
    return {key:dict(count=count, evidence=primary[key]) for key,count in counts.items()}


def build_root(target):
    return evidence.root_path(target)


def _paths(source, directory, system, cpu, tag, cli):
    target = targets.native(system, cpu)
    targets.check_host(target)
    root = build_root(target)
    need(cli == "repoconductor" and tag == "v2.0.0" and source.resolve(strict=True) == source
         and directory.resolve() == directory and directory.is_relative_to(root),
         "wrong release adapter inputs")
    need(root.resolve(strict=True) == root and root.stat().st_uid == os.getuid()
         and stat.S_IMODE(root.stat().st_mode) == 0o700, "expected private build workspace")
    return root, target


def adapter(step, source, directory, system, cpu, tag, cli):
    root, target = _paths(source, directory, system, cpu, tag, cli)
    argv = _invocation(step, root, target, tag, directory)
    lease = job_owner.Lease(root, step, argv)
    owner = job_owner.Owner(root, lease.claim["scope"], lease.deadline, lease)
    owner.require(())
    origin = checked_json(root / "origin.json")
    need(origin["tag"] == tag and origin["target"] == target and source == root / "source",
         "mixed package inputs")
    epoch = origin["snapshot"]["epoch"]
    for name, digest in origin["snapshot"]["files"].items():
        need(archives.digest(source / name) == digest, "source snapshot changed")
    if step == "package":
        need(directory == root / "stage" and not directory.exists(), "wrong package stage")
        owner.check()
        package.construct(root, target, tag, epoch)
    else:
        need(step == "verify" and directory == root / "verification/user's 50% relocated tree",
             "wrong extracted archive")
        packed = checked_json(root / "packed.json")
        need(archives.inventory(directory) == packed["files"], "wrong installation")
        history = root / "verification/history"
        history.mkdir(mode=0o700)
        with build_history.stage(history, "inspect"):
            expected = package.inspect(root, directory, target, tag, epoch)
        owner.check()
        package.exercise(root, directory, target, tag, expected, owner)
    owner.require(("substitute", "relink") if step == "verify" else ())
    lease.complete()


def _version(source, tag):
    command = [sys.executable, "-IB", str(HERE.parents[2] / "ci/check_version.py"), tag, "--source", source]
    result = subprocess.run(command, capture_output=True, stdin=subprocess.DEVNULL, check=True, timeout=30)
    need(result.stdout == ("repoconductor " + targets.version(tag) + "\n").encode() and not result.stderr,
         "unexpected version output")


def _invocation(step, root, target, tag, destination):
    spec = targets.TARGETS[target]
    helper = HERE.parent / (step + "-release-asset.sh")
    return ["/bin/bash", helper, root / "source", destination, spec.system, spec.machine, tag, "repoconductor"]


def private_run(step, root, target, tag, destination, logs, owner):
    args = _invocation(step, root, target, tag, destination)
    env = dict(PATH="/usr/bin:/bin:/usr/sbin:/sbin", PYTHON=str(Path(sys.executable).resolve()),
               HOME=str(logs), TMPDIR=str(logs), GIT_CONFIG_GLOBAL="/dev/null", GIT_CONFIG_NOSYSTEM="1",
               GIT_ALLOW_PROTOCOL="file", GIT_TERMINAL_PROMPT="0", PYTHONDONTWRITEBYTECODE="1",
               LC_ALL="en_US.UTF-8" if target=="macos-arm64" else "C.UTF-8")
    owner.run(step, args, root, logs / (step + ".log"), env)


def _category(exc):
    known = ("CalledProcessError","TimeoutExpired","ValueError","RuntimeError","OSError",
             "FileNotFoundError","PermissionError","KeyboardInterrupt","SystemArchiveError","ProbeError",
             "AssertionError","TypeError","KeyError","UnicodeDecodeError")
    return exc if exc in known else "other"


def diagnostics(root,target,phase,error):
    """Emit bounded observations only. Never copy a failed child transcript."""
    need(target in targets.TARGETS and phase in ("acquire","package","extract","verify","seal"),
         "unknown failure phase")
    result = dict(target=target,phase=phase,failure=_category(type(error).__name__),stages=[])
    if isinstance(error,subprocess.CalledProcessError):
        result["exit"]=error.returncode
    for name in build_history.expected(target):
        folder = root/"build-history" if name in build_history.BUILD else root/"verification/history"
        if not (folder / (name+".json")).is_file():
            continue
        try:
            item = build_history.read(folder,name)
            clean = {k:item[k] for k in ("start_ns","end_ns","size")}
            for value in clean.values():
                need(type(value) is int and 0 <= value < 2**63,"invalid stage number")
            identity._hex(item["log"])
            code = item["exit"]
            need(type(code) is int or code is None,"invalid exit")
            result["stages"].append(dict(clean,stage=name,exit=code,log=item["log"],
                timeout=item["timeout"] is True, failure=_category(item["failure"]) if item["failure"] else None))
        except (OSError,ValueError,TypeError,KeyError):
            result["incomplete"] = True
    for name in ("package","verify"):
        log = root / "logs" / (name+".log")
        if log.is_file() and not log.is_symlink():
            result[name+"_log"] = archives.digest(log)
            # Identify the last reviewed check that rejected this stage.
            with log.open("rb") as stream:
                stream.seek(max(0,archives.size(log)-32768))
                frames=re.findall(rb'/([a-z_]+\.py)", line (\d{1,6}), in [A-Za-z_]+',stream.read())
                if frames:
                    result[name+"_sites"] = [[key.decode(),int(line)] for key,line in frames[-8:]
                                             if (HERE / key.decode()).is_file()]
    system = root / "system-archive.json"
    if system.is_file():
        result["system_archive"] = archives.digest(system)
    return result


def _safe_summary(root,run,job,row):
    """No copies of scripts, symbols, arbitrary paths or literal labels in reports."""
    target = row["target"]
    loader = checked_json(root/"loader.json")
    names = set(identity.BINARIES) | set(identity.SCRIPTS)
    if target=="macos-arm64":
        names.add("lib/libgmp.10.dylib")
    else:
        import linux_loader
        names.update({"lib/"+lib for lib in linux_loader.PRIVATE} | {linux_loader.SPAKE})
    images = {name:row["files"][name]["sha256"] for name in sorted(names)}
    for digest in images.values():
        identity._hex(digest)
    version = loader["minos" if target=="macos-arm64" else "glibc"]
    need(re.fullmatch(r"[0-9]+\.[0-9]+(?:\.[0-9]+)?",version),"invalid ABI observation")
    return dict(mode=run["mode"], target=target, job=job, run=run["run_id"], attempt=1, source=run["source"],
                tooling=run["tooling"], intent=run["intent"], inputs=run["inputs"], checks=row["checks"],
                archive=row["sha256"], inventory=intent.digest(row["files"]), programs=images,
                minimum=version, native_inputs={name:k["sha256"] for name,k in sources.lock(target).items()},
                stage_logs={name:build_history.read(root/"build-history" if name in build_history.BUILD
                                else root/"verification/history",name)["log"]
                            for name in build_history.expected(target)})


def execute(value, number, target, job, source, output):
    targets.check_host(target)
    review.check(value, target)
    run = intent.build_run(value, number)
    snap = review.checkout(source, run["source"], tree=run["tree"])
    _version(source, run["tag"])
    root = build_root(target)
    need(not os.path.lexists(root) and output.is_dir() and not any(output.iterdir()), "build path occupied")
    root.mkdir(mode=0o700)
    directory = root.stat()

    def owned():
        now = root.lstat()
        need(root.resolve(strict=True) == root and stat.S_IMODE(now.st_mode) == 0o700
             and directory.st_uid == os.getuid() == now.st_uid and
             (now.st_dev, now.st_ino) == (directory.st_dev, directory.st_ino), "wrong build owner")

    phase = "acquire"
    owners = {}
    deadline = time.monotonic() + job_owner.LIMIT

    def settled():
        owned()
        for action, owner in owners.items():
            owner.require((action,))

    def invoke(destination):
        settled()
        need(phase not in owners, "repeated native action")
        owner = job_owner.Owner(root, intent.digest(dict(run=run,job=job,target=target,phase=phase)), deadline)
        owners[phase] = owner
        private_run(phase, root, target, run["tag"], destination, logs, owner)
        settled()

    try:
        owned()
        package.prepare(source, root, snap, target, run["tag"])
        logs = root / "logs"
        logs.mkdir(mode=0o700)
        phase = "package"
        invoke(root / "stage")
        phase = "extract"
        tree = package.unpack(root, target, run["tag"])
        package._save(root / "verification","scope.json",dict(run=run,job=job,target=target,
                      asset=archives.digest(root / "verification" / targets.asset(run["tag"],target))))
        phase = "verify"
        invoke(tree)
        phase = "seal"
        need(review.checkout(source, run["source"], tree=run["tree"]) == snap, "source checkout changed")
        packed = checked_json(root / "packed.json")
        results = report(root, target, run, job)
        archive = root / "verification" / targets.asset(run["tag"], target)
        audit = root / "summary"
        audit.mkdir()
        row = transfers.receipt(run, target, job, packed["files"], archive, results, audit)
        del results
        retained.verify(value, row, audit, archive, root / "verification",
                        checked_tree=tree, pristine=root / "pristine")
        report_only = value["mode"] == "report"
        summary = _safe_summary(root, run, job, row)
        settled()
        need(owners.keys() == {"package", "verify"}, "missing adapter completion")
        owners["verify"].idle()
        if not report_only:
            path = output / transfers.name(run, target)
            review.export(value, target, row["checks"],
                          lambda: transfers.native_file(path, audit, archive.parent, row))
            summary["transfer"] = {"size":archives.size(path), "sha256":archives.digest(path)}
        else:
            need(not any(output.iterdir()), "forbidden report transfer")
    except BaseException as error:
        # A failed private job is never a license to delete a potentially
        # active tree. Even the diagnostic reader needs a settled owner.
        try:
            settled()
            report_failure = diagnostics(root,target,phase,error)
        except BaseException:
            report_failure = dict(target=target,phase=phase,failure=_category(type(error).__name__),
                                  incomplete=True, reconciliation_required=True)
        print("native-failure",identity.encode(report_failure).decode().strip(),flush=True)
        raise
    settled()
    owners["verify"].idle()
    shutil.rmtree(root)
    need(not os.path.lexists(root), "private build not removed")
    return summary


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("step", choices=("package","verify"))
    parser.add_argument("source",type=Path)
    parser.add_argument("directory",type=Path)
    for name in ("system","cpu","tag","cli"):
        parser.add_argument(name)
    args = parser.parse_args()
    adapter(**vars(args))


if __name__ == "__main__":
    main()
