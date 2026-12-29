"""Public identities reviewed outside the producing build. No approvals are created here."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import stat
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import archives
import identity
import intent
import sources
import targets
from gmp import need


HOSTED_PYTHON = "3.13.17"


def python_identity(executable):
    """Run only the interpreter which is already executing the reviewed code."""
    actual = Path(sys.executable).resolve(strict=True)
    need(executable.is_absolute() and executable.is_file() and actual.samefile(executable),
         "different release interpreter")
    command = """import json,platform,struct,sys,sysconfig
from pathlib import Path
print(json.dumps(dict(implementation=sys.implementation.name, version=platform.python_version(),
    machine=platform.machine(), system=platform.system(), bits=8*struct.calcsize("P"),
    isolated=sys.flags.isolated, gil_disabled=bool(sysconfig.get_config_var("Py_GIL_DISABLED")),
    executable=str(Path(sys.executable).resolve(strict=True)))))"""
    result = subprocess.run([actual, "-IBS", "-c", command], check=True, capture_output=True,
                            timeout=10, stdin=subprocess.DEVNULL)
    info = json.loads(result.stdout)
    need(not result.stderr and Path(info["executable"]).samefile(actual)
         and info["version"] == ".".join(map(str, sys.version_info[:3])), "wrong child interpreter")
    with actual.open("rb") as file:
        info["sha256"] = hashlib.file_digest(file, "sha256").hexdigest()
    return info


def runtime(info, env, target):
    spec = targets.TARGETS[target]
    need(info["implementation"] == "cpython" and not info["gil_disabled"]
         and info["version"] == HOSTED_PYTHON == env.get("RC_PYTHON_VERSION")
         and info["isolated"] == 1 and info["bits"] == 64
         and (info["system"],info["machine"]) == (spec.system,spec.machine)
         and env.get("RUNNER_OS") == ("macOS" if spec.system == "Darwin" else "Linux")
         and env.get("RUNNER_ARCH") == ("X64" if spec.machine == "x86_64" else "ARM64"),
         "unreviewed workflow Python or runner")


def hosted(env, target):
    import shutil
    selected = Path(env["RC_PYTHON"])
    requested = Path(shutil.which("python3.13") or ".")
    need(selected.is_absolute() and selected == Path(env["pythonLocation"]) / "bin/python"
         and selected.is_file() and requested.is_file() and selected.samefile(requested)
         and sys.flags.isolated and sys.flags.dont_write_bytecode, "wrong setup-python selection")
    info = python_identity(selected)
    runtime(info,env,target)
    print("verified Python",info["version"],info["system"],info["machine"],info["sha256"])
    return info


def tool_files():
    files = sorted(p for p in HERE.iterdir() if p.suffix in (".py", ".json", ".sh", ".md", ".c"))
    base = HERE.parents[2]
    files += sorted((base / ".github/scripts").glob("*.sh"))
    files.extend([base / ".github/workflows/release-binaries.yml", base / "ci/check_version.py", base / "ci/test_release.py"])
    return {p.relative_to(base).as_posix(): archives.digest(p) for p in files}


def inputs(context, target):
    for key in intent.SHA_FIELDS:
        identity._hex(context[key], 40)
    return intent.digest(dict(schema=1, target=target, lock=sources.lock(target),
                              project={k:context[k] for k in intent.SHA_FIELDS},
                              reviewed=tool_files()))


def check(value, target):
    intent.validate(value)
    need(inputs(value, target) == value["reviews"][target], "release input review mismatch")


def export(value, target, checks, operation):
    """The operation materializes the only directory eligible for artifact upload."""
    need(value["mode"] in ("attach", "candidate"), "report or public mode has no bundle export")
    identity._hex(value["clearance"][target])
    identity._fields(checks, identity.CHECKS, "export verification")
    for item in checks.values():
        identity._fields(item, ("count", "sha256"), "export check")
        identity._number(item["count"], "verified count")
        identity._hex(item["sha256"])
    need(len({c["sha256"] for c in checks.values()}) == len(checks), "repeated check evidence")
    check(value, target)
    return operation()


def checkout(path, commit, *, tree=None):
    """Verify a clean, independent checkout down to file bytes and executable bits."""
    identity._hex(commit, 40)
    need(path.resolve(strict=True) == path and (path / ".git").is_dir()
         and not (path / ".git").is_symlink(), "expected independent clean checkout")
    with tempfile.TemporaryDirectory() as home:
        env = dict(PATH="/usr/bin:/bin", HOME=home, TMPDIR=home, LC_ALL="C", GIT_CONFIG_NOSYSTEM="1",
                   GIT_CONFIG_GLOBAL="/dev/null", GIT_ALLOW_PROTOCOL="file", GIT_NO_LAZY_FETCH="1",
                   GIT_OPTIONAL_LOCKS="0", GIT_TERMINAL_PROMPT="0")

        def git(*args):
            return subprocess.run(["git", "-c", "core.fsmonitor=false", *args], env=env, cwd=path,
                                  stdin=subprocess.DEVNULL, capture_output=True, check=True, timeout=60).stdout

        need(git("rev-parse", "HEAD") == (commit+"\n").encode(), "checkout head changed")
        observed = git("rev-parse", "HEAD^{tree}").strip().decode()
        identity._hex(observed, 40)
        need(tree is None or tree == observed, "source tree changed")
        need(not git("status", "--porcelain", "--ignored", "--untracked-files=all"), "dirty checkout")
        expected = {}
        for row in git("ls-tree", "-r", "-z", commit).split(b"\0")[:-1]:
            header, raw = row.split(b"\t", 1)
            mode, kind, oid = header.split()
            name = raw.decode()
            file = path / name
            need(file.resolve(strict=True) == file and file.is_relative_to(path) and kind == b"blob"
                 and mode in (b"100644", b"100755") and stat.S_ISREG(file.lstat().st_mode) and not file.lstat().st_mode & 0o7022
                 and bool(file.stat().st_mode & 0o111) == (mode == b"100755")
                 and file.lstat().st_nlink == 1, "unsupported checkout entry")
            data = file.read_bytes()
            # Verify Git's object identifier in addition to the independent release digest.
            need(hashlib.sha1(b"blob %d\0" % len(data) + data).hexdigest().encode() == oid,
                 "working tree bytes differ from Git object")
            expected[name] = hashlib.sha256(data).hexdigest()
        need(expected, "empty checkout")
        return {"source": commit, "tree": observed, "files": expected,
                "epoch": int(git("show", "-s", "--format=%ct", commit).strip())}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source")
    parser.add_argument("tree")
    parser.add_argument("tooling")
    args = parser.parse_args()
    context = vars(args)
    sys.stdout.buffer.write(identity.encode({target:inputs(context, target) for target in targets.TARGETS}))


if __name__ == "__main__":
    main()
