#!/usr/bin/env python3
"""Builds the program and its test suite from this checkout, runs all of the suite against that build and says what
was tested.

The same command runs in every CI job and on a developer's machine: python3 ci/verify.py
It needs GHC, Cabal, Git and a UTF-8 locale. docs/development.md explains the output.

Nothing here retries, and nothing that is missing counts as passed: a build without its compiler messages, a test
that is listed and has no result, a result nobody listed, or a program that changed during the tests is a failure.
"""

import argparse
import ast
import collections
import hashlib
import json
import os
import pathlib
import platform
import pty
import re
import resource
import shutil
import signal
import stat
import subprocess
import sys
import tempfile
import termios
import time

ROOT = pathlib.Path(__file__).resolve().parent.parent

# An ordinary invocation must not leave a local import cache in a clean checkout.
sys.dont_write_bytecode = True
sys.path.insert(0, str(ROOT / "ci"))
import check_version  # noqa: E402

# The groups of the suite and the least number of cases in each. Raise a number when cases are added; lowering one
# means that coverage was given up. Two cases are about a question that the program asks the terminal on Linux only.
LEAST_CASES = {"unit": 127, "Git on PATH": 2, "dashboard decisions": 29, "status": 43, "sandbox": 235, "capture": 44,
               "terminal": 465 if sys.platform.startswith("linux") else 463}

# Run timing-sensitive cases again, along with two cases that failed once
# for an unknown reason (the merge and the push to two addresses).
AGAIN = [
    ("terminal", "the executable under test"),
    ("terminal", "driver"),
    ("terminal", "discovery"),
    ("terminal", "startup exclusions"),
    ("terminal", "navigation"),
    ("terminal", "Manual Journal"),
    ("terminal", "scoped dispatch"),
    ("terminal", "scoped Git"),
    ("terminal", "scoped operands"),
    ("sandbox", "scoped tags"),
    ("sandbox", "tag storage", "settings separation"),
    ("terminal", "first menu"),
    ("unit", "Git admission"),
    ("sandbox", "local Git overlaps"),
    ("sandbox", "local Git evidence"),
    ("capture", "a failed exit waits for the writer it left behind"),
    ("capture", "a failed exit with a writer that stays is not settled, and the writer is left alone"),
    ("capture", "cancelled at any moment, a launch leaves nobody behind"),
    ("capture", "the group of an ended child is listed by state, whatever its members are called"),
    ("terminal", "Git jobs"),
    ("terminal", "selected Git owner"),
    ("terminal", "Git credentials"),
    ("terminal", "submodule transports"),
    ("terminal", "parallel Git actions"),
    ("terminal", "publication jobs"),
    ("terminal", "publication transport", "a multi-digit warning fits above a wrapped menu and retains the hidden target"),
    ("terminal", "Git interruption"),
    ("terminal", "tag editors"),
    ("terminal", "tag dashboard"),
    ("sandbox", "tag processes"),
    ("terminal", "fresh key"),
    ("terminal", "reader for Linux"),
    ("terminal", "publication question"),
    ("terminal", "h5-type-ahead"),
    ("terminal", "truthful status", "frames", "while it works, a row shows the job beside the last reading, and early keys do nothing"),
    ("terminal", "run", "RepoConductor is killed while a hook holds a commit with untracked files"),
    ("terminal", "run", "Ctrl-C while a hook holds a commit with untracked files"),
    ("terminal", "publication transport",
     "Ctrl-C during an incomplete add feed leaves the prefix staged and stops publication"),
    ("sandbox", "unfinished operations are refused before and after the conflicts are resolved", "files", "merge"),
    ("sandbox", "the push moves one branch to one commit",
     "of two addresses the second rejects: not completed, although Git's local view is in sync"),
    ("capture",),
]

# The most files that the suite and what it starts may have open. A child that is to inherit nothing closes every number
# below this limit, one by one, and the suite stands still meanwhile: with a limit of a million, as some systems have
# it, for a tenth of a second each time. The files that the caller had open are closed before the limit is lowered, so
# none of them can hide above it. Only the soft limit changes, only for the suite, and a lower one stays.
OPEN_FILES = 1024
# Every start asks, sets if needed and asks again. If one of that fails or says something else than expected, the command
# is not started; a comparison that fails counts neither as more nor as less.
BOUNDED = ["/bin/sh", "-c", f'''before=$(ulimit -Sn) || exit 125
case $before in
    unlimited) wanted={OPEN_FILES} ;;
    '' | *[!0-9]*) exit 125 ;;
    *) if [ "$before" -gt {OPEN_FILES} ]; then wanted={OPEN_FILES}
       elif [ "$before" -le {OPEN_FILES} ]; then wanted=$before
       else exit 125; fi ;;
esac
[ "$before" = "$wanted" ] || ulimit -Sn "$wanted" || exit 125
now=$(ulimit -Sn) && [ "$now" = "$wanted" ] || exit 125
exec "$0" "$@"''']

# How long the processes that a run of the suite leaves may take to end by themselves, in seconds.
PATIENCE = 180

# Each entry point must be compiled in this build, even when there are no warnings.
ENTRY_POINTS = {"executable 'repoconductor'": "app/Main.hs", "test suite 'suite'": "test/Suite.hs"}
KNOWN_WARNINGS = collections.Counter()

OPTIONS_SHOWN = ["--path", "--no-recurse", "--jobs", "--no-startup-refresh", "--debug", "--version", "--help"]
TOOLS = ["cat", "chmod", "dd", "dirname", "head", "ln", "mkdir", "mv", "printf", "rm", "sh", "sleep", "stty", "touch", "tr"]


# ---------------------------------------------------------------------------------------------------------------------
# Judgements about text and bytes

def diagnostics(log):
    """The messages of the compilers in a build log, each with the component that was being built, and the other lines
    that call themselves a warning, such as the linker's. Track which components GHC compiled from their own sources."""
    found, others, compiled = [], [], set()
    component = "no component"
    lines = log.splitlines()
    for number, line in enumerate(lines):
        building = re.match(r"Building (executable '[^']+'|test suite '[^']+'|library.*?) for ", line)
        if building:
            component = building[1]
            continue
        main = re.match(r"\[ *[1-9]\d* of [1-9]\d*\] Compiling Main +\( *(\S+), +.+\.o[, )]", line)
        if main and main[1] == ENTRY_POINTS.get(component):
            compiled.add(component)
        place = re.match(r"(?P<file>\S[^:]*|<[^>]*>)(?::\d+)*(?::\(\d+,\d+\)-\(\d+,\d+\)|-\d+)?: "
                         r"(?P<kind>warning|error)\b:?(?P<rest>.*)", line)
        if not place or not re.search(r"\.(hs|hsc|c|h)$|^<", place["file"]):
            if re.search(r"\bwarning\b", line, re.IGNORECASE):
                others.append(line)
            continue
        block = [line]
        for following in lines[number + 1:]:
            if not following.strip() or not following[0].isspace() and not re.match(r"\d* *\|", following):
                break
            block.append(following)
        text = "\n".join(block)
        code = re.search(r"\[(GHC-\d+)\]", place["rest"])
        name = re.search(r"In the use of [‘`]([^’']+)[’']", text)
        source = re.search(r"^ *\d+ \| (\S+)", text, re.MULTILINE)
        found.append({"component": component, "file": place["file"], "code": code[1] if code else "no code",
                      "about": name[1] if name else "", "within": source[1] if source else "", "text": text})
    return found, others, compiled


def judge_diagnostics(found, compiled):
    seen = collections.Counter((d["component"], d["file"], d["code"], d["about"], d["within"]) for d in found)
    problems = [f"new compiler message ({count}x): {' '.join(filter(None, key))}"
                for key, count in sorted((seen - KNOWN_WARNINGS).items())]
    problems += [f"known compiler message is missing: {' '.join(key)}. Either the code was changed and the message "
                 "is to be removed from KNOWN_WARNINGS, or the build did not show its messages"
                 for key in sorted(KNOWN_WARNINGS - seen)]
    problems += [f"no fresh compilation of {path} for {component}"
                 for component, path in ENTRY_POINTS.items() if component not in compiled]
    return problems


def group_of(name):
    return next((group for group in LEAST_CASES if name.startswith(f"repoconductor.{group}.")), "unknown group")


def judge_inventory(names):
    counts = collections.Counter(map(group_of, names))
    problems = [f"only {counts[group]} of at least {least} cases in the group {group!r}"
                for group, least in LEAST_CASES.items() if counts[group] < least]
    problems += [f"listed {count} times: {name!r}" for name, count in collections.Counter(names).items() if count > 1]
    problems += [f"in no known group: {name!r}" for name in names if group_of(name) == "unknown group"]
    return problems


def results(output):
    """The outcome of each case in the report of the suite, in order, as (full name, outcome), and the last line's
    (passed, failed, total). Below a result, deeper lines are its message and say nothing about other cases."""
    outcomes, path, total, message = [], [], None, None
    for line in output.splitlines():
        depth = (len(line) - len(line.lstrip(" "))) // 2
        if not line.strip() or message is not None and depth > message:
            continue
        message = None
        end = re.fullmatch(r"All (\d+) tests passed \([\d.]+s\)", line)
        failed = re.fullmatch(r"(\d+) out of (\d+) tests failed \([\d.]+s\)", line)
        if end or failed:
            total = (int(end[1]), 0, int(end[1])) if end else (int(failed[2]) - int(failed[1]), int(failed[1]), int(failed[2]))
            continue
        case = re.fullmatch(r" *(.*): +([A-Z]+)(?: \([\d.]+s\))?", line)
        if case:
            outcomes.append((".".join(path[:depth] + [case[1]]), case[2]))
            message = depth
        else:
            path[depth:] = [line.strip(" ")]
    return outcomes, total


def judge_results(expected, status, output):
    """Everything that keeps a run from being a complete success of exactly the expected cases."""
    outcomes, total = results(output)
    names = [name for name, _ in outcomes]
    ended = "did not end in time" if status is None else f"ended with status {status}"
    problems = [] if status == 0 else [f"the suite {ended}"]
    problems += [f"{outcome}: {name!r}" for name, outcome in outcomes if outcome != "OK"]
    missing = list((collections.Counter(expected) - collections.Counter(names)).elements())
    problems += [f"no result: {name!r}" for name in missing[:20]]
    if len(missing) > 20:
        problems.append(f"no result: {len(missing) - 20} more")
    problems += [f"a result that was not expected: {name!r}" for name in (collections.Counter(names) - collections.Counter(expected))]
    passed = sum(outcome == "OK" for _, outcome in outcomes)
    if not expected:
        problems.append("no case was expected")
    if total != (len(expected), 0, len(expected)) and status == 0:
        problems.append(f"the suite's own total does not say that {len(expected)} passed: {total}")
    return {"expected": len(expected), "passed": passed, "failed": len(outcomes) - passed, "without result": len(missing),
            "last result": names[-1] if names else None}, problems


def chosen(names):
    """The cases that run again, by their names, and the parts of the choice that name no case."""
    cases, empty = [], []
    for part in AGAIN:
        full = ".".join(("repoconductor",) + part)
        matching = [name for name in names if name == full or name.startswith(full + ".")]
        cases += matching
        if not matching:
            empty.append(f"nothing to run again under {full!r}")
    return [name for name in names if name in set(cases)], empty


def pattern():
    """The same choice in the language of the suite's own option."""
    def quoted(text):
        return '"' + text.replace("\\", "\\\\").replace('"', '\\"') + '"'
    return " || ".join("(" + " && ".join(f"${field} == {quoted(text)}" for field, text in enumerate(part, 2)) + ")"
                       for part in AGAIN)


def parents(commit):
    """The parents of a commit, in order, from the header of the object. A shallow checkout has it complete, although Git
    itself then shows no parents. What follows the first empty line is the message and can say anything."""
    header = commit.partition("\n\n")[0]
    return re.findall(r"^parent ([0-9a-f]+)$", header, re.MULTILINE)


def binary_target(head):
    """The system and processor a program file is for."""
    if head[:4] == b"\x7fELF" and head[4:6] == b"\x02\x01":
        return "linux-" + {62: "x86_64", 183: "aarch64"}.get(int.from_bytes(head[18:20], "little"), "unknown")
    if head[:4] == b"\xcf\xfa\xed\xfe":
        return "darwin-" + {0x01000007: "x86_64", 0x0100000C: "aarch64"}.get(int.from_bytes(head[4:8], "little"), "unknown")
    return "unknown"


def compiler_target(triple):
    """The same for a compiler's target, such as aarch64-apple-darwin."""
    processor, _, rest = triple.partition("-")
    return ("darwin-" if "darwin" in rest else "linux-" if "linux" in rest else "unknown-") + processor


def digests(path):
    data = path.read_bytes()
    return {"sha256": hashlib.sha256(data).hexdigest(), "size": len(data),
            "git blob": hashlib.sha1(b"blob %d\0" % len(data) + data).hexdigest(), "target": binary_target(data[:20])}


def judge_identity(output, program, blob, version):
    """The suite's own statement about the program its terminal cases drive."""
    lines = [line.strip() for line in output.splitlines()]
    wanted = [str(program), f"{version}, content {blob}"]
    if any(lines[i:i + 2] == wanted for i in range(len(lines))):
        return []
    return [f"the suite does not say that it drove {program} with content {blob}"]


def printable(text):
    """Text for a log: what could act on a terminal is spelled out."""
    return "".join(c if c.isprintable() else f"\\x{ord(c):02x}" for c in text)


# ---------------------------------------------------------------------------------------------------------------------
# Processes

class Unusable(Exception):
    """The verification cannot go on."""


told_to_stop = []


def note_stop(number, _frame):
    told_to_stop.append(signal.Signals(number).name)


def take_signals():
    """From now on being told to stop is only noted, and whoever waits for a child looks at the note. A handler that
    raised could do so between the moment a child is waited for and the moment that is written down. Programs that are
    started get the default back, also if this one was started with interrupts ignored; the suite tests interrupts. An
    ended child stays until it is waited for, also if this one was started with that switched off."""
    signal.signal(signal.SIGINT, note_stop)
    signal.signal(signal.SIGTERM, note_stop)
    signal.signal(signal.SIGCHLD, signal.SIG_DFL)


def start(command, cwd, env=None, out=subprocess.DEVNULL, err=subprocess.DEVNULL):
    """Starts a child in a session of its own. Every process is started here, and none without the above."""
    if told_to_stop:
        raise Unusable(f"told to stop by {told_to_stop[0]}")
    if signal.getsignal(signal.SIGINT) != note_stop or signal.getsignal(signal.SIGTERM) != note_stop \
            or signal.getsignal(signal.SIGCHLD) != signal.SIG_DFL:
        raise Unusable("the signals that could take a child from under its owner are not taken care of")
    return subprocess.Popen([str(part) for part in command], cwd=cwd, env=env, stdin=subprocess.DEVNULL, stdout=out,
                            stderr=err, start_new_session=True)


def end(child):
    """Ends a child and what is left of its session's group. Every signal is sent here. It is sent right after the
    system has answered that the child has not been waited for: only then is the number surely the child's, and that of
    its group. An answer that was lost before does not matter, because a child that is gone has none to give."""
    if child.poll() is None:
        try:
            os.killpg(child.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError):
            pass  # the child has just ended and is all that is left of the group
    waiting = time.monotonic() + 30
    while child.poll() is None:
        if time.monotonic() > waiting:
            raise Unusable(f"the child {child.args[0]} does not end")
        time.sleep(0.02)


def finish(child, limit):
    """The exit status of a child, or None if it had to be ended at its time limit."""
    until = time.monotonic() + limit
    try:
        while child.poll() is None:
            if told_to_stop:
                raise Unusable(f"told to stop by {told_to_stop[0]}")
            if time.monotonic() > until:
                return None
            time.sleep(0.02)
        return child.returncode
    finally:
        end(child)


def working_below(place):
    """The processes of this user that are listed with a working directory inside the given one, removed or not."""
    prefix = str(place) + "/"
    found = set()
    if sys.platform == "linux":
        for entry in pathlib.Path("/proc").iterdir():
            if entry.name.isdigit():
                try:
                    if (os.readlink(entry / "cwd") + "/").startswith(prefix):
                        found.add(int(entry.name))
                except OSError:
                    pass  # it has ended, or it is another user's
    else:
        with tempfile.TemporaryFile() as listing, tempfile.TemporaryFile() as said:  # names others, too, and is not kept
            status = finish(start(["/usr/sbin/lsof", "-a", "-d", "cwd", "-u", os.getuid(), "-Fpn"], "/", None, listing, said), 60)
            if status != 0 or said.tell():
                raise Unusable(f"cannot tell whether processes are left: lsof ended with status {status}")
            listing.seek(0)
            pid = None
            for line in listing.read().decode(errors="replace").splitlines():
                if line[:1] == "p":
                    pid = int(line[1:])
                elif line[:1] == "n" and (line[1:] + "/").startswith(prefix):
                    found.add(pid)
    return found


def still_seen(place):
    """The processes that are listed as working inside a directory of ours. This is for looking only. Such a number is
    not our child's and can be anybody's a moment later, so nothing is ever signalled by it. It is a limited look, too:
    a process that went to work elsewhere is not listed. That a child of our own is, which is known to be there, shows
    that the list is one, not that it is complete."""
    known = start(["sleep", "60"], cwd=place)
    try:
        seen = working_below(place)
    finally:
        end(known)
    if known.pid not in seen:
        raise Unusable("cannot tell whether processes are left: the list does not show one that is there")
    return seen - {known.pid, os.getpid()}


def settle(place, patience):
    """Waits for the processes inside a directory to end by themselves, and returns those that are still seen. Every
    fixture of the suite ends by its own limit, within about a minute and a half; a program on a terminal ends when the
    suite's side of the terminal is gone. So this needs no signal."""
    until = time.monotonic() + patience
    while True:
        try:
            seen = still_seen(place)
            if not seen or time.monotonic() > until:
                return seen
        except Unusable:  # look again, unless there is no time for it
            if told_to_stop or time.monotonic() > until:
                raise
        time.sleep(0.5)


def shown_limit(pair):
    return " of ".join("unlimited" if number == resource.RLIM_INFINITY else str(number) for number in pair)


def observed_limits(root=pathlib.Path("/")):
    """What Linux says at this moment about the number of processes and threads that this job may have. Only an
    observation: it does not show that there was room at another time, nor why a thread could not be started."""
    def read(path):
        try:
            return (root / path).read_text().strip()
        except (OSError, UnicodeDecodeError) as problem:
            return f"not readable ({type(problem).__name__})"
    try:
        processes = shown_limit(resource.getrlimit(resource.RLIMIT_NPROC))
    except (AttributeError, OSError, ValueError) as problem:
        processes = f"not available ({type(problem).__name__})"
    # With version 2 of control groups there is one line, 0::/PATH. This looks at the job's own group and at no other.
    own = re.search(r"^0::/(.*)$", read("proc/self/cgroup"), re.MULTILINE)
    group = f"sys/fs/cgroup/{own[1]}" if own and ".." not in own[1].split("/") else None
    return {"processes of the user": processes, "threads of the system": read("proc/sys/kernel/threads-max"),
            **{f"{name} of the control group": read(f"{group}/{name}") if group else "no group found" for name in ("pids.max", "pids.current")}}


def examine_terminal():
    """Opens a pseudo-terminal and asks both ends for their settings while both are open. On Linux the other end of a
    closed master answers with EIO."""
    master, slave = pty.openpty()
    try:
        try:
            for end in (master, slave):
                termios.tcgetattr(end)
        finally:
            os.close(slave)
    finally:
        os.close(master)


def remove(place):
    """Removes a directory of ours. A test that was ended can leave one inside that not even its owner may enter; only
    such a one gets another mode."""
    for parent, names, _ in os.walk(place):  # a directory is entered after its mode was looked at here
        for name in names:
            path = os.path.join(parent, name)
            mode = os.lstat(path).st_mode
            if stat.S_ISDIR(mode) and mode & 0o700 != 0o700:
                os.chmod(path, stat.S_IMODE(mode) | 0o700)
    shutil.rmtree(place)


# ---------------------------------------------------------------------------------------------------------------------
# The steps

class Verification:
    def __init__(self, options):
        self.options = options
        git = shutil.which("git")
        if not git:
            raise Unusable("there is no git on PATH")
        self.git = pathlib.Path(git).resolve()
        self.place = pathlib.Path(tempfile.mkdtemp(prefix="rc-verify-")).resolve()
        for name in ("home", "tmp", "bin", "logs", "work"):
            (self.place / name).mkdir()
        self.logs = self.place / "logs"
        self.record = {"outcome": "not finished", "problems": []}
        self.problems = self.record["problems"]
        self.unsettled = False
        self.ending = time.monotonic() + options.total_limit
        self.locale = "en_US.UTF-8" if sys.platform == "darwin" else "C.UTF-8"
        (self.place / "bin" / "git").symlink_to(self.git)
        # Nothing of the caller's environment reaches the suite, its programs or the program under test.
        home = self.place / "home"
        self.clean = {
            "HOME": str(home), "TMPDIR": str(self.place / "tmp"), "TERM": "dumb", "LC_ALL": self.locale,
            "XDG_CONFIG_HOME": str(home / ".config"), "XDG_CACHE_HOME": str(home / ".cache"),
            "XDG_DATA_HOME": str(home / ".local/share"), "XDG_STATE_HOME": str(home / ".local/state"),
            "PATH": f"{self.place / 'bin'}:/usr/bin:/bin:/usr/sbin:/sbin",
            "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": "/dev/null", "GIT_ALLOW_PROTOCOL": "file",
            "GIT_TERMINAL_PROMPT": "0"}
        # The build needs the caller's compiler and package store, but nothing that would change what is built.
        unwanted = re.compile(r"GHCRTS|GHC_ENVIRONMENT|GHC_PACKAGE_PATH|CABAL_BUILDDIR|TASTY_.*|REPOCONDUCTOR_.*|GIT_.*"
                              r"|LC_.*|LANGUAGE|.*(TOKEN|SECRET|PASSWORD|CREDENTIAL).*")
        self.building = {name: value for name, value in os.environ.items() if not unwanted.fullmatch(name)}
        self.building.update(LC_ALL=self.locale, TERM="dumb")

    def failed(self, *problems):
        """Notes problems and says them at once, so that nothing that goes wrong later can hide them."""
        for problem in problems:
            self.problems.append(problem)
            print(f"PROBLEM: {printable(problem)[:2000]}", flush=True)

    def run(self, command, log, limit, cwd=None, env=None, messages=None):
        """The exit status of a command, or None at its time limit. Its output goes to the file log, its messages to a
        file of their own or in their order between the output."""
        limit = min(limit, self.ending - time.monotonic())
        if limit <= 0:
            raise Unusable(f"the time limit of {self.options.total_limit} seconds for the build and the tests is reached")
        with open(self.logs / log, "wb") as out, open(self.logs / messages if messages else os.devnull, "wb") as err:
            return finish(start(command, cwd or self.place / "work", env or self.clean, out,
                                err if messages else subprocess.STDOUT), limit)

    def answer(self, *command, env=None, cwd=None):
        """The status, output and messages of a short command."""
        return self.run(command, "answer", 120, cwd, env, "answer.err"), self.read("answer"), self.read("answer.err")

    def ask(self, *command, env=None, cwd=None):
        """The output of a short command, which has to succeed."""
        status, out, err = self.answer(*command, env=env, cwd=cwd)
        if status != 0:
            raise Unusable(f"{' '.join(map(str, command))} ended with status {status}: {(out + err)[-2000:]}")
        return out.strip()

    def show(self, title, text, limit=400000):
        """Text of a log, with a mark before each line, so that none of it is taken for a command to the CI runner."""
        print(f"::group::{title}" if os.environ.get("GITHUB_ACTIONS") else f"--- {title}")
        if len(text) > limit:
            text = text[:limit // 2] + f"\n[{len(text) - limit} characters left out]\n" + text[-limit // 2:]
        for line in text.splitlines():
            print("|", printable(line))
        print("::endgroup::" if os.environ.get("GITHUB_ACTIONS") else "---", flush=True)

    def read(self, name):
        return (self.logs / name).read_bytes().decode(errors="replace")

    def source(self):
        """Which revision this is. A CI job names the one it was started for."""
        def git(*arguments):
            return self.ask("git", "--no-optional-locks", "--no-replace-objects", "-c", "core.fsmonitor=false", "-C", ROOT, *arguments)
        commit = git("rev-parse", "--verify", "HEAD^{commit}")
        source = {"commit": commit, "clean": not git("status", "--porcelain", "--untracked-files=all", "--ignored")}
        event, expected, head = os.environ.get("GITHUB_EVENT_NAME"), self.options.commit, self.options.pull_request_head
        if expected:
            if commit != expected or not source["clean"]:
                raise Unusable(f"the checkout is not a clean {expected}: {source}")
            source.update(event=event, ref=os.environ.get("GITHUB_REF"))
        if head or (event or "").startswith("pull_request"):
            # What is tested for a pull request is the merge that GitHub made: of the base, first, and the head.
            merged = parents(git("cat-file", "commit", commit))
            source.update({"pull request head": head, "merge of": merged})
            if not head or len(merged) != 2 or merged[1] != head:
                raise Unusable(f"the tested commit is not the merge of the base and the pull request's head: {source}")
        return source

    def surroundings(self):
        """The machine and the tools. Everything that is missing is reported together."""
        system = {"platform": f"{platform.system().lower()}-{ {'arm64': 'aarch64'}.get(platform.machine(), platform.machine()) }",
                  "kernel": f"{platform.system()} {platform.release()}", "python": platform.python_version(),
                  "git": f"{self.ask('git', '--version')} at {self.git}", "locale": self.locale}
        for name in ("ImageOS", "ImageVersion", "RUNNER_OS", "RUNNER_ARCH"):
            if name in os.environ:
                system[name] = os.environ[name]
        if sys.platform == "darwin":
            system["macOS"] = platform.mac_ver()[0]
        # What a command behind the wrapper finds in force there, asked from the system and not from a shell.
        own = resource.getrlimit(resource.RLIMIT_NOFILE)
        status, there, said = self.answer(*BOUNDED, sys.executable, "-I", "-B", "-c",
                                          "import resource; print(*resource.getrlimit(resource.RLIMIT_NOFILE))")
        numbers = re.fullmatch(r"(-?\d+) (-?\d+)\n", there) if status == 0 else None
        bounded = tuple(map(int, numbers.groups())) if numbers else None
        system["open files"] = {"inherited": shown_limit(own), "for the suite": shown_limit(bounded) if bounded else f"not known, status {status}"}
        if sys.platform.startswith("linux"):
            system["observed limits"] = observed_limits()
        self.record["machine"] = system
        missing = []
        expected = (OPEN_FILES if own[0] == resource.RLIM_INFINITY else min(own[0], OPEN_FILES), own[1])
        if bounded != expected:
            missing.append(f"a limit of {shown_limit(expected)} open files for the suite (status {status}, {there.strip() or said.strip()!r})")
        if self.options.platform and system["platform"] != self.options.platform:
            missing.append(f"this is {system['platform']} and not {self.options.platform}")
        if sys.platform == "darwin" and self.answer("/usr/sbin/sysctl", "-n", "sysctl.proc_translated")[1].strip() == "1":
            missing.append("this process is translated and not native")
        # The suite reads its own names in one locale and starts the program in another.
        for name in sorted({self.locale, "en_US.UTF-8"}):
            if self.answer("locale", "charmap", env={**self.clean, "LC_ALL": name}) != (0, "UTF-8\n", ""):
                missing.append(f"the locale {name}")
        missing += [f"the command {tool}" for tool in TOOLS if not shutil.which(tool, path=self.clean["PATH"])]
        try:
            examine_terminal()
        except (OSError, termios.error) as problem:
            missing.append(f"pseudo-terminals ({problem})")
        # Some cases need a repository with reftable references, cloned and converted.
        try:
            for command in (["init", "-q", "--template=", "one"],
                            ["clone", "-q", "--template=", "--ref-format=reftable", "one", "two"],
                            ["-C", "one", "refs", "migrate", "--ref-format=reftable"]):
                self.ask("git", *command)
        except Unusable as problem:
            missing.append(f"Git with reftable references ({problem})")
        if missing:
            raise Unusable("missing here: " + "; ".join(missing))

    def cabal(self, *arguments, builddir):
        # Also fail via the compiler's exit status if a diagnostic goes missing. Use the same options for list-bin
        # so that it describes the build just made. Leave the separate dependency build alone.
        strict = ["--ghc-options=-Werror -optc-Werror"] if builddir == "build" else []
        return ["cabal", *arguments, f"--builddir={self.place / builddir}", "--enable-tests", *self.options.cabal_option,
                *strict, "exe:repoconductor", "test:suite"]

    def step(self, title, command, log, limit, messages=None, cwd=None, env=None):
        """Runs a long command with its time limit and reports how long it took."""
        left = max(0, self.ending - time.monotonic())
        print(f"{title} (at most {min(limit, left) / 60:.0f} minutes) ...", flush=True)
        start = time.monotonic()
        status = self.run(command, log, limit, cwd, env, messages)
        ended = "did not end in time and was ended" if status is None else f"ended with status {status}"
        print(f"  {ended} after {time.monotonic() - start:.0f} s", flush=True)
        return status

    def build(self):
        # The packages from elsewhere first and in another directory. After that nothing is fetched any more, and all
        # messages in the log of the build are about this project.
        for title, log, limit, command in (
                ("Fetching and building the dependencies", "dependencies", self.options.dependencies_limit,
                 self.cabal("build", "--only-dependencies", "-j2", builddir="dependencies")),
                ("Building the program and its suite", "build", self.options.build_limit,
                 self.cabal("build", "--offline", "-j1", builddir="build"))):
            # GHC writes its messages between the lines that say which component is being built.
            status = self.step(title, command, log, limit, cwd=ROOT, env=self.building)
            text = self.read(log)
            self.show(f"{title}: log", text)
            if log == "build":
                found, others, compiled = diagnostics(text)
                self.failed(*judge_diagnostics(found, compiled))
                self.record["compiler messages"] = {"in the project": len(found), "known": sum(KNOWN_WARNINGS.values()),
                                                    "compiled": sorted(compiled), "from other tools, not judged": others}
            if status != 0:
                raise Unusable(f"{log}: cabal {'did not end in time' if status is None else f'ended with status {status}'}")
        plan = json.loads((self.place / "build/cache/plan.json").read_text())
        packages = [unit for unit in plan["install-plan"] if unit["pkg-name"] != "repoconductor"]
        unsigned = [unit["pkg-name"] for unit in packages if unit.get("pkg-src", {}).get("type") == "repo-tar"
                    and unit["pkg-src"]["repo"]["type"] != "secure-repo"]
        if unsigned:
            self.failed(f"packages from a source without signatures: {unsigned}")
        compiler = next((option[len(prefix):] for option in self.options.cabal_option for prefix in ("--with-compiler=",)
                         if option.startswith(prefix)), "ghc")
        # A Haskell list of pairs of strings, which reads the same in Python.
        information = dict(ast.literal_eval(self.ask(compiler, "--info", env=self.building)))
        tools = {"ghc": self.ask(compiler, "--numeric-version", env=self.building), "target": information["Target platform"],
                 "cabal": plan["cabal-version"],
                 "packages": {unit["pkg-name"]: unit["pkg-version"] for unit in sorted(packages, key=lambda unit: unit["pkg-name"])}}
        self.record["toolchain"] = tools
        for name in ("ghc", "cabal"):
            expected = getattr(self.options, name)
            if expected and tools[name] != expected:
                raise Unusable(f"{name} is {tools[name]} and not {expected}")
        if plan["compiler-id"] != f"ghc-{tools['ghc']}":
            raise Unusable(f"the build used {plan['compiler-id']} and not ghc-{tools['ghc']}")
        paths = []
        for target in ("exe:repoconductor", "test:suite"):
            command = [part for part in self.cabal("list-bin", "--offline", builddir="build")
                       if part not in ("exe:repoconductor", "test:suite")] + [target]
            path = pathlib.Path(self.ask(*command, env=self.building, cwd=ROOT))
            if not path.is_file() or not os.access(path, os.X_OK) or self.place / "build" not in path.resolve().parents:
                raise Unusable(f"{target} is no program of this build: {path}")
            paths.append(path)
        targets = {self.record["machine"]["platform"], compiler_target(tools["target"]), *(digests(path)["target"] for path in paths)}
        if len(targets) != 1:
            raise Unusable(f"machine, compiler and programs are not for the same platform: {sorted(targets)}")
        return paths

    def program_itself(self, program, declared):
        """The build record of the program and its answers on the command line."""
        version = f"repoconductor {declared}"
        self.record["program"] = {"version": version, "path": str(program), **digests(program)}
        if self.answer(program, "--version") != (0, version + "\n", ""):
            self.failed(f"--version must print exactly {version!r} and a newline, with no errors")
        shown = self.ask(program, "--help")
        self.failed(*(f"--help does not show {option}" for option in OPTIONS_SHOWN if option not in shown))
        status, out, err = self.answer(program, "--no-such-option")
        if status != 1 or "Invalid option `--no-such-option'" not in err or out:
            self.failed(f"an unknown option is not refused: {status} {out!r} {err!r}")
        return version

    def suite(self, title, log, suite, program, version, selection, expected, limit):
        """One run of the suite against the program, compared with the cases that were expected."""
        # The suite leaves its sandboxes and shared tools to this private directory; close() says when that goes.
        environment = {**self.clean, "REPOCONDUCTOR_EXE": str(program), "REPOCONDUCTOR_SUITE_KEEP": "1"}
        status = self.step(title, [*BOUNDED, suite, "--num-threads", self.options.threads, "--timeout", "240s", *selection],
                           log, limit, messages=log + ".err", env=environment)
        output = self.read(log)
        self.show(f"{title}: report", output)
        if self.read(log + ".err"):
            self.show(f"{title}: messages", self.read(log + ".err"))
        # What is left of a run that used up the time gets a minute, so that there is time for the report.
        settled = self.settled(min(PATIENCE, max(60, self.ending - time.monotonic())))
        counts, problems = judge_results(expected, status, output)
        problems += judge_identity(output, program, self.record["program"]["git blob"], version)
        self.record[log] = counts
        print(f"  {log}: {counts['passed']} of {counts['expected']} passed", flush=True)
        self.failed(*(f"{log}: {problem}" for problem in problems))
        return status is not None and settled

    def settled(self, patience):
        """Whether no process is listed any more in the private directory. If one is, the directory stays."""
        try:
            seen = settle(self.place, patience)
            problem = f"{len(seen)} processes are still listed in {self.place} and were not signalled: {sorted(seen)}" if seen else None
        except (Unusable, OSError) as unknown:
            problem = str(unknown)
        self.unsettled = problem is not None
        if problem and problem not in self.problems:
            self.failed(problem)
        return not self.unsettled

    def verify(self):
        self.record["source"] = self.source()
        try:
            declared = check_version.check(ROOT)
        except (OSError, ValueError) as problem:
            raise Unusable(f"version check failed: {problem}") from problem
        self.surroundings()
        program, suite = self.build()
        version = self.program_itself(program, declared)
        names = self.ask(*BOUNDED, suite, "--list-tests").splitlines()
        self.show("The cases of the suite", "\n".join(names))
        self.record["cases"] = dict(collections.Counter(map(group_of, names)))
        self.failed(*judge_inventory(names))
        safe = self.suite("Running the whole suite", "whole suite", suite, program, version, [], names, self.options.suite_limit)
        if safe:
            # Also after an ordinary failure: both results are wanted, and neither makes up for the other.
            again, empty = chosen(names)
            selection = ["--pattern", pattern()]
            listed = self.ask(*BOUNDED, suite, "--list-tests", *selection).splitlines()
            self.failed(*empty)
            if listed != again:
                self.failed(f"the suite would run other cases again than those chosen: {sorted(set(listed) ^ set(again))}")
            self.suite("Running the timing-sensitive cases again", "second run", suite, program, version, selection, again,
                       self.options.again_limit)
        else:
            self.failed("second run: not started, because the first one was ended or left processes")
        built = self.record["program"]
        if digests(program) != {key: built[key] for key in ("sha256", "size", "git blob", "target")}:
            self.failed("the program changed during the tests")
        if self.options.commit and self.source() != self.record["source"]:
            self.failed("the checkout changed during the verification")

    def stopped(self):
        """Notes that this was told to stop. That is never a success, whatever had been verified by then."""
        if told_to_stop:
            self.failed(f"told to stop by {told_to_stop[0]}")
            told_to_stop.clear()  # so that the last steps are taken; being told once more ends those, too

    def close(self):
        """Takes a last look, prints the record and says whether everything was verified. The private directory goes only
        after a run without a single problem. After any other, something that was started may still use a file in it
        that no look shows, and a later look that is clear does not change that. A directory that cannot be removed is a
        failure like any other."""
        try:
            hurry = self.unsettled or told_to_stop  # who tells this to stop does not wait long
            self.stopped()
            self.settled(0 if hurry else 5)
            self.stopped()  # also if that came during the last look
            if self.options.keep or self.problems:
                print("Kept:", self.place)
            else:
                remove(self.place)
        except Exception as problem:  # whatever it is, the record comes
            self.failed(f"cannot clean up {self.place}: {type(problem).__name__}: {problem}")
        self.stopped()
        self.record["outcome"] = "failed" if self.problems else "verified"
        print(f"Verification record\n{json.dumps(self.record, indent=2, ensure_ascii=True)}")
        for problem in self.problems:
            print(f"FAILED: {printable(problem)[:2000]}")
        print("Outcome:", self.record["outcome"], flush=True)
        if told_to_stop:
            print(f"FAILED: told to stop by {told_to_stop[0]} after the record", flush=True)
        return not self.problems and not told_to_stop


def arguments(given=None):
    parser = argparse.ArgumentParser(description="Builds RepoConductor and runs all of its tests against that build.")
    parser.add_argument("--cabal-option", action="append", default=[], metavar="OPTION",
                        help="passed to every call of cabal, as --cabal-option=--index-state=...")
    parser.add_argument("--threads", type=int, default=2, help="tests that run at the same time (default: 2)")
    parser.add_argument("--keep", action="store_true", help="keep the build and the logs, and print where they are")
    expected = parser.add_argument_group("what a CI job expects; anything else is a failure")
    expected.add_argument("--commit", metavar="SHA", help="the checked-out commit, without any change")
    expected.add_argument("--pull-request-head", metavar="SHA", help="a parent of the checked-out merge")
    expected.add_argument("--platform", help="for example linux-x86_64 or darwin-aarch64")
    expected.add_argument("--ghc", metavar="VERSION")
    expected.add_argument("--cabal", metavar="VERSION")
    limits = parser.add_argument_group("time limits in seconds")
    limits.add_argument("--total-limit", type=int, default=1980, help="for the build and the tests together; cleanup and the report come after it")
    limits.add_argument("--dependencies-limit", type=int, default=540)
    limits.add_argument("--build-limit", type=int, default=420)
    limits.add_argument("--suite-limit", type=int, default=1080)
    limits.add_argument("--again-limit", type=int, default=360)
    return parser.parse_args(given)


def main():
    take_signals()
    if sys.stdout is None:  # where Python may not look at its output, print does nothing and says nothing
        sys.exit("FAILED: there is nowhere to write the report")
    try:
        verification = Verification(arguments())
    except Unusable as problem:
        sys.exit(f"FAILED: {problem}")
    try:
        verification.verify()
    except Unusable as problem:
        verification.failed(str(problem))
    except BaseException as problem:
        verification.failed(f"stopped by {type(problem).__name__}: {problem}")
        raise
    finally:
        verified = verification.close()
    sys.exit(0 if verified else 1)


if __name__ == "__main__":
    main()
