"""What the release steps share: the three targets, the reviewed components and how a program is run."""

import hashlib
import json
import pathlib
import platform
import re
import subprocess
import sys
import time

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


class Passing(Refused):
    """A problem that can pass by itself: a busy server, a broken connection, or GitHub showing a change a moment late."""


def need(condition, problem, passing=False):
    if not condition:
        raise (Passing if passing else Refused)(problem)


def patient(attempt, pauses, sleep=time.sleep):
    """Tries again after each pause as long as the problem can pass, and shows every repeat. The last try decides."""
    for pause in pauses:
        try:
            return attempt()
        except Passing as problem:
            print(f"{problem}\nAgain in {pause} s.", file=sys.stderr, flush=True)
            sleep(pause)
    return attempt()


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


def download(url, path, until, protocol="=https", sleep=time.sleep):
    """Fetches a file, with all its repeats before the moment until, which may be that of many files together. The caller
    checks the digest; a file with a wrong one is never fetched again."""
    def attempt():
        left = int(until - time.monotonic() + 0.99)
        need(left > 0, f"no time left for {url}")
        done = subprocess.run(["curl", "-q", "--fail", "--silent", "--show-error", "--location", "--proto", protocol, "--proto-redir", protocol,
                               "--connect-timeout", "30", "--speed-limit", "1000", "--speed-time", "60", "--max-time", str(left), "--output", str(path), url],
                              stdin=subprocess.DEVNULL, capture_output=True, text=True, errors="replace", timeout=left + 30)
        lasting = done.returncode == 22 and not re.search(r"error: (408|429|5\d\d)\b", done.stderr)
        need(done.returncode == 0, f"cannot download {url}: status {done.returncode}, {done.stderr[-500:].strip()}", passing=not lasting)
    patient(attempt, (5, 20, 60), sleep)


def pinned(sources, name, reviewed=None):
    """A source archive whose bytes are the reviewed ones."""
    path = pathlib.Path(sources) / name
    need(path.is_file() and sha256(path) == (reviewed or components())["sources"][name]["sha256"], f"{name} is missing or not the reviewed file")
    return path
