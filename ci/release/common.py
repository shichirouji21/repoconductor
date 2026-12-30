"""What the release steps share: the three targets, the reviewed components and how a program is run."""

import hashlib
import json
import pathlib
import platform
import subprocess
import sys

sys.dont_write_bytecode = True
HERE = pathlib.Path(__file__).resolve().parent
ROOT = HERE.parent.parent
sys.path.insert(0, str(ROOT / "ci"))
import check_version  # noqa: E402

# The name in the archive's file name, by what Python says about the machine.
TARGETS = {("Darwin", "arm64"): "macos-arm64", ("Linux", "aarch64"): "linux-arm64", ("Linux", "x86_64"): "linux-x64"}
LIBRARY = {"macos-arm64": "libgmp.10.dylib", "linux-arm64": "libgmp.so.10", "linux-x64": "libgmp.so.10"}
# The lowest macOS that the program and its library declare. GHC's own objects declare the same.
MACOS = "11.0"
# The beginning of each CREDITS.txt in the archive.
CREDITS = """Statements in the source files of {name} {version} that its licence file does not repeat. Some are about code for
other systems. The terms are in the licence file beside this one unless a statement says otherwise.
"""


class Refused(Exception):
    """A release step found something other than what it requires."""


def need(condition, problem):
    if not condition:
        raise Refused(problem)


def native():
    target = TARGETS.get((platform.system(), platform.machine()))
    need(target, f"no release target is {platform.system()} {platform.machine()}")
    return target


def version():
    return check_version.check(ROOT)


def asset(target):
    return f"repoconductor-v{version()}-{target}.tar.gz"


def components():
    return json.loads((HERE / "components.json").read_text())


def sha256(path):
    digest = hashlib.sha256()
    with open(path, "rb") as stream:
        for block in iter(lambda: stream.read(1 << 20), b""):
            digest.update(block)
    return digest.hexdigest()


def run(*command, cwd, env=None, log=None, limit=3600):
    """Runs a program to its end and returns its output. With a log, the output goes there. Its failure is ours."""
    words = [str(word) for word in command]
    with open(log or "/dev/null", "ab") as out:
        done = subprocess.run(words, cwd=cwd, env=env, stdin=subprocess.DEVNULL, timeout=limit,
                              stdout=out if log else subprocess.PIPE, stderr=subprocess.STDOUT if log else subprocess.PIPE)
    if done.returncode:
        said = pathlib.Path(log).read_bytes() if log else done.stdout + done.stderr
        raise Refused(f"{' '.join(words)[:300]} ended with status {done.returncode}: {said.decode(errors='replace')[-3000:]}")
    return None if log else done.stdout.decode()


def pinned(sources, name, reviewed=None):
    """A source archive whose bytes are the reviewed ones."""
    path = pathlib.Path(sources) / name
    need(path.is_file() and sha256(path) == (reviewed or components())["sources"][name]["sha256"], f"{name} is missing or not the reviewed file")
    return path
