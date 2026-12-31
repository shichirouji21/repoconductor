#!/usr/bin/env python3
"""Shows that verify.py refuses what it is there to refuse, and why. No compiler is needed: python3 ci/test_verify.py"""

import collections
import contextlib
import io
import json
import os
import pathlib
import re
import resource
import shutil
import signal
import subprocess
import sys
import tempfile
import textwrap
import time
import unittest
from unittest import mock

sys.dont_write_bytecode = True  # a CI job checks that its checkout stays as it was
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
import verify  # noqa: E402

VERSION = "2.0.0"
PROGRAM = f"repoconductor {VERSION}"

caller = mock.patch.dict(os.environ)  # keeps the caller's environment and brings it back
private = None
handlers = {}


def setUpModule():
    """Nothing in here sees the caller's environment: no personal Git configuration, hooks, templates or credentials, and
    no variable that points Git at another repository. Everything is written below one new directory."""
    global private
    git = pathlib.Path(shutil.which("git")).resolve()
    private = pathlib.Path(tempfile.mkdtemp(prefix="rc-verifier-tests-")).resolve()
    for name in ("home", "tmp", "bin"):
        (private / name).mkdir()
    (private / "bin" / "git").symlink_to(git)
    caller.start()
    os.environ.clear()
    os.environ.update(HOME=str(private / "home"), TMPDIR=str(private / "tmp"), XDG_CONFIG_HOME=str(private / "home/.config"),
                      PATH=f"{private / 'bin'}:/usr/bin:/bin:/usr/sbin:/sbin", LC_ALL="en_US.UTF-8" if sys.platform == "darwin" else "C.UTF-8",
                      GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL="/dev/null", GIT_ALLOW_PROTOCOL="file", GIT_TERMINAL_PROMPT="0")
    tempfile.tempdir = None  # TMPDIR is read again
    for number in (signal.SIGINT, signal.SIGTERM, signal.SIGCHLD):
        handlers[number] = signal.getsignal(number)
    verify.take_signals()


def tearDownModule():
    for number, handler in handlers.items():
        signal.signal(number, handler)
    caller.stop()
    tempfile.tempdir = None
    shutil.rmtree(private)


BUILD = """\
Building executable 'repoconductor' for repoconductor-{version}...
[19 of 21] Compiling Taggy            ( app/Taggy.hs, build/Taggy.o )
{exe}
[21 of 21] Compiling Main             ( app/Main.hs, build/Main.o )
Building test suite 'suite' for repoconductor-{version}...
{suite}
[30 of 30] Compiling Main             ( test/Suite.hs, build/Main.o )
""".replace("{version}", VERSION)


def partial(name, line=114, within="splitOn delimiter = foldr"):
    return (f"app/Taggy.hs:{line}:80: warning: [GHC-63394] [-Wx-partial]\n    In the use of ‘{name}’\n"
            f"    (imported from Prelude, but defined in GHC.Internal.List):\n    |\n{line} | {within} (c : {name} acc)\n"
            f"    |                ^^^^\n")


KNOWN = partial("head") + "\n" + partial("tail")


def build_problems(log):
    found, _, compiled = verify.diagnostics(log)
    return verify.judge_diagnostics(found, compiled)


class CompilerMessages(unittest.TestCase):
    def problems(self, exe=KNOWN, suite=KNOWN):
        # Exercise the historical allowance independently of the current, clean build.
        baseline = collections.Counter({
            (component, "app/Taggy.hs", "GHC-63394", name, "splitOn"): 1
            for component in ("executable 'repoconductor'", "test suite 'suite'") for name in ("head", "tail")})
        with mock.patch.object(verify, "KNOWN_WARNINGS", baseline):
            return build_problems(BUILD.format(exe=exe, suite=suite))

    def test_the_known_ones_pass_wherever_the_line_is(self):
        self.assertEqual(self.problems(), [])
        self.assertEqual(self.problems(exe=partial("head", 7) + "\n" + partial("tail", 7)), [])

    def test_one_more_use_in_the_same_function_is_new(self):
        self.assertEqual(self.problems(exe=KNOWN + "\n" + partial("head")),
                         ["new compiler message (1x): executable 'repoconductor' app/Taggy.hs GHC-63394 head splitOn"])

    def test_the_same_use_elsewhere_is_new(self):
        self.assertIn("new compiler message (1x): test suite 'suite' app/Taggy.hs GHC-63394 head joinTags",
                      self.problems(suite=KNOWN + "\n" + partial("head", within="joinTags = ")))

    def test_every_other_kind_is_new(self):
        for message in ("app/Core.hs:3:1: warning: [GHC-66111] [-Wunused-imports]\n    The import is redundant",
                        "app/Core.hs:(3,1)-(4,9): warning: [GHC-62161] [-Wincomplete-patterns]",
                        "app/Core.hs:3:1-9: warning: something without a code",
                        "app/terminal-size.c:5:3: warning: unused variable 'x' [-Wunused-variable]",
                        "<no location info>: warning: [GHC-42258] [-Wunused-packages]"):
            with self.subTest(message):
                problems = self.problems(exe=KNOWN + "\n" + message)
                self.assertEqual(len(problems), 1)
                self.assertTrue(problems[0].startswith("new compiler message (1x): executable"), problems)

    def test_a_build_without_its_messages_is_not_clean(self):
        self.assertEqual(len(self.problems(exe="", suite="")), 4)
        self.assertEqual(len(self.problems(suite="")), 2)

    def test_other_tools_are_shown_and_not_judged(self):
        lines = ["ld: warning: ignoring duplicate libraries: '-lm'", "/usr/bin/ld: warning: x.o: missing section",
                 "Warning: The package list is old"]
        found, others, _ = verify.diagnostics(BUILD.format(exe=KNOWN + "\n" + "\n".join(lines), suite=KNOWN))
        self.assertEqual((len(found), others), (4, lines))

    def test_both_entry_points_must_be_compiled_by_their_own_component(self):
        complete = BUILD.format(exe="", suite="")
        exe, start, suite = complete.partition("Building test suite")
        missing_exe = "no fresh compilation of app/Main.hs for executable 'repoconductor'"
        missing_suite = "no fresh compilation of test/Suite.hs for test suite 'suite'"
        self.assertEqual(build_problems(complete), [])
        self.assertEqual(build_problems(""), [missing_exe, missing_suite])
        self.assertEqual(build_problems(exe), [missing_suite])
        self.assertEqual(build_problems(start + suite), [missing_exe])
        self.assertEqual(build_problems(exe * 2), [missing_suite])
        self.assertEqual(build_problems(complete.replace("test/Suite.hs", "app/Main.hs")), [missing_suite])
        self.assertEqual(build_problems(complete.replace("Compiling Main", "Skipping Main")), [missing_exe, missing_suite])

    def test_a_warning_in_either_component_fails_the_clean_build(self):
        for field, component in (("exe", "executable 'repoconductor'"), ("suite", "test suite 'suite'")):
            for kind in ("warning", "error"):
                with self.subTest(field=field, kind=kind):
                    output = {"exe": "", "suite": ""}
                    output[field] = partial("head").replace("warning:", kind + ":")
                    self.assertEqual(build_problems(BUILD.format(**output)),
                                     [f"new compiler message (1x): {component} app/Taggy.hs GHC-63394 head splitOn"])


REPORT = """\
repoconductor
  unit
    decision
      a change: with a colon:         OK
  terminal
    the executable under test:        OK (0.73s)
      /build/repoconductor
      {program}, content {blob}
    Manual shell collisions
      "git switch topic":             OK (2.28s)
        unit: OK
      "git switch topic ":            {last} (2.29s)

{end}
""".replace("{program}", PROGRAM).replace("{blob}", "0" * 40)
CASES = ["repoconductor.unit.decision.a change: with a colon", "repoconductor.terminal.the executable under test",
         'repoconductor.terminal.Manual shell collisions."git switch topic"',
         'repoconductor.terminal.Manual shell collisions."git switch topic "']


def report(last="OK", end="All 4 tests passed (5.01s)"):
    return REPORT.format(last=last, end=end)


class Results(unittest.TestCase):
    def problems(self, output, status=0, expected=None):
        return verify.judge_results(CASES if expected is None else expected, status, output)[1]

    def test_a_complete_success_passes(self):
        counts, problems = verify.judge_results(CASES, 0, report())
        self.assertEqual((problems, counts["passed"], counts["expected"]), ([], 4, 4))

    def test_a_failure_status_counts_whatever_was_printed(self):
        self.assertEqual(self.problems(report(), status=3), ["the suite ended with status 3"])
        self.assertEqual(self.problems(report(), status=-9), ["the suite ended with status -9"])

    def test_a_failed_case_is_named_even_if_the_status_is_lost(self):
        problems = self.problems(report("FAIL", "1 out of 4 tests failed (5.01s)"))
        self.assertIn(f"FAIL: {CASES[3]!r}", problems)

    def test_no_result_is_no_success(self):
        self.assertIn("no result: 'repoconductor.unit.decision.a change: with a colon'", self.problems(""))
        self.assertIn("no case was expected", self.problems("", expected=[]))
        self.assertIn(f"no result: {CASES[3]!r}", self.problems(report().replace('"git switch topic ":', '"git switch topic":')))

    def test_a_result_that_nobody_listed_is_a_problem(self):
        self.assertEqual(self.problems(report(), expected=CASES[:3])[0], f"a result that was not expected: {CASES[3]!r}")

    def test_the_last_line_has_to_agree(self):
        for end in ("", "All 3 tests passed (5.01s)", "1 out of 4 tests failed (5.01s)"):
            self.assertEqual(len(self.problems(report(end=end))), 1, end)

    def test_an_interrupted_run_says_how_far_it_came(self):
        counts, problems = verify.judge_results(CASES, None, report().split('      "git switch topic ')[0])
        self.assertEqual((counts["last result"], counts["without result"]), (CASES[2], 1))
        self.assertEqual(problems, ["the suite did not end in time", f"no result: {CASES[3]!r}"])


class Inventory(unittest.TestCase):
    names = [f"repoconductor.{group}.case {n}" for group, least in verify.LEAST_CASES.items() for n in range(least)]

    def test_complete(self):
        self.assertEqual(verify.judge_inventory(self.names), [])
        self.assertEqual(verify.judge_inventory(self.names + ["repoconductor.unit.one more"]), [])

    def test_a_missing_case_and_an_empty_list(self):
        self.assertEqual(len(verify.judge_inventory(self.names[1:])), 1)
        self.assertEqual(len(verify.judge_inventory([])), len(verify.LEAST_CASES))

    def test_a_duplicate_does_not_stand_in_for_another_case(self):
        self.assertEqual(verify.judge_inventory(self.names[1:] + [self.names[1]]), [f"listed 2 times: {self.names[1]!r}"])

    def test_an_unknown_group(self):
        self.assertEqual(verify.judge_inventory(self.names + ["repoconductor.new.case"]),
                         ["in no known group: 'repoconductor.new.case'"])

    def test_the_second_run_needs_every_part_of_its_choice(self):
        full = [".".join(("repoconductor",) + part) + ("" if len(part) > 2 or "executable" in part[-1] else ".x") for part in verify.AGAIN]
        self.assertEqual(verify.chosen(["repoconductor.unit.x"] + full), (full, []))
        self.assertEqual(len(verify.chosen(full[1:])[1]), 1)


class ReleaseVersion(unittest.TestCase):
    """Run the prebuild check in a fresh process against a disposable input tree."""

    def setUp(self):
        tree = tempfile.TemporaryDirectory()
        self.addCleanup(tree.cleanup)
        self.root = pathlib.Path(tree.name)
        for name in ("repoconductor.cabal", "CHANGELOG.md", "LICENSE", "README.md", "docs/installation.md",
                     "docs/development.md", "app/Main.hs", "app/Static.hs", "ci/test_verify.py", "test/ConfigTests.hs"):
            target = self.root / name
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(verify.ROOT / name, target)

    def invoke(self, *tags):
        return subprocess.run([sys.executable, "-IB", verify.ROOT / "ci/check_version.py", "--source", self.root, *tags],
                              stdin=subprocess.DEVNULL, capture_output=True, timeout=10)

    def test_exact_release_input(self):
        tag = "v" + VERSION
        good = self.invoke(tag)
        self.assertEqual((good.returncode, good.stdout, good.stderr), (0, (PROGRAM + "\n").encode(), b""))
        for tags in [(), (tag, tag), ("",), (VERSION,), ("v1.0.0",), (tag + "\n",), (tag + "-rc1",),
                     ("v" + "9" * 10000,), (b"\xff",)]:
            answer = self.invoke(*tags)
            self.assertNotEqual(answer.returncode, 0)
            self.assertFalse(answer.stdout)
        for tag in [None, 0, True, -1, 10**200, [], {}, float("inf"), -float("inf"), float("nan")]:
            with self.assertRaises(ValueError):
                verify.check_version.check(self.root, tag)

    def test_drift_at_each_active_declaration(self):
        for name, marker in [
            ("repoconductor.cabal", "version: "), ("repoconductor.cabal", "license: "),
            ("README.md", "![Version "), ("README.md", "/badge/version-"),
            ("README.md", "/badge/license-"), ("README.md", "CHANGELOG.md#"),
            ("README.md", "[RepoConductor] (v"), ("README.md", "v" + VERSION + " release"),
            ("docs/installation.md", PROGRAM), ("docs/installation.md", "[RepoConductor " + VERSION),
            ("docs/installation.md", "v" + VERSION + " release"),
            ("docs/development.md", "ci/check_version.py v"), ("CHANGELOG.md", "## " + VERSION),
            ("CHANGELOG.md", "## Unreleased"), ("ci/test_verify.py", 'VERSION = "' + VERSION),
            ("test/ConfigTests.hs", PROGRAM), ("test/ConfigTests.hs", "[RepoConductor] (v"),
            ("app/Main.hs", "showVersion version"), ("app/Static.hs", "showVersion version"),
        ]:
            path = self.root / name
            original = path.read_text()
            line = next(s for s in original.splitlines(keepends=True) if marker in s and not s.startswith("cabal-version:"))
            for problem, replacement in [("changed", line.replace(marker, marker + "9", 1)),
                                         ("missing", ""), ("duplicate", line + line)]:
                with self.subTest(path=name, marker=marker, problem=problem):
                    path.write_text(original.replace(line, replacement, 1))
                    try:
                        result = self.invoke("v" + VERSION)
                        self.assertEqual(result.returncode, 1, result)
                        self.assertIn(name.encode(), result.stderr)
                        self.assertFalse(result.stdout)
                    finally:
                        path.write_text(original)

    def test_unavailable_evidence_stops_verify_before_build(self):
        file = self.root / "README.md"
        for data in (b"", b"\xff", None):
            if data is None:
                file.unlink()
            else:
                file.write_bytes(data)
            with verification("cat report\n") as (subject, _, _log), mock.patch.object(verify, "ROOT", self.root), \
                    mock.patch.object(subject, "source", return_value={}), mock.patch.object(subject, "surroundings") as inspect, \
                    mock.patch.object(subject, "build") as build:
                with self.assertRaisesRegex(verify.Unusable, "version check failed"):
                    subject.verify()
                inspect.assert_not_called()
                build.assert_not_called()


class Programs(unittest.TestCase):
    def test_version_requires_a_single_line_and_silent_success(self):
        line = PROGRAM + "\n"
        for out, err in [(line, ""), (line.rstrip(), ""), (line + "\n", ""), (" " + line, ""), (line, "warning\n")]:
            with self.subTest(out=out, err=err), verification("cat report\n") as (subject, _, _log):
                program = subject.place / "work" / "program"
                program.write_text("#!/bin/sh\ncase $1 in\n"
                                   f"--version) printf '%s' '{out}'; printf '%s' '{err}' >&2;;\n"
                                   f"--help) echo '{' '.join(verify.OPTIONS_SHOWN)}';;\n"
                                   "*) echo \"Invalid option \\`--no-such-option'\" >&2; exit 1;;\nesac\n")
                program.chmod(0o755)
                subject.program_itself(program, VERSION)
                self.assertEqual(bool(subject.problems), (out, err) != (line, ""))

    def test_targets(self):
        elf, macho = b"\x7fELF\x02\x01" + bytes(12), b"\xcf\xfa\xed\xfe"
        self.assertEqual([verify.binary_target(elf + b"\x3e\0"), verify.binary_target(elf + b"\xb7\0"),
                          verify.binary_target(macho + b"\x0c\0\0\x01"), verify.binary_target(macho + b"\x07\0\0\x01"),
                          verify.binary_target(b"#!/bin/sh\n"), verify.binary_target(b"")],
                         ["linux-x86_64", "linux-aarch64", "darwin-aarch64", "darwin-x86_64", "unknown", "unknown"])
        self.assertEqual([verify.compiler_target(name) for name in ("aarch64-apple-darwin", "x86_64-unknown-linux", "x86_64-unknown-freebsd")],
                         ["darwin-aarch64", "linux-x86_64", "unknown-x86_64"])

    def test_the_program_that_was_driven(self):
        self.assertEqual(verify.judge_identity(report(), "/build/repoconductor", "0" * 40, PROGRAM), [])
        for path, blob in (("/usr/bin/repoconductor", "0" * 40), ("/build/repoconductor", "1" * 40)):
            self.assertEqual(len(verify.judge_identity(report(), path, blob, PROGRAM)), 1)


class Signals:
    """Takes the place of os.kill and os.killpg. It writes down who would get a signal and sends none, or, if asked to,
    one to a child of this process that has not been waited for at this very moment, and to nobody else."""

    def __init__(self, instead=None, forward=False):
        self.children, self.asked, self.strange, self.instead, self.forward = {}, [], [], instead, forward

    def __enter__(self):
        real, begin = os.killpg, subprocess.Popen.__init__

        def started(child, *arguments, **options):
            begin(child, *arguments, **options)
            self.children[child.pid] = child

        def signalled(pid, number):
            self.asked.append(pid)
            if pid not in self.children or self.children[pid].poll() is not None:
                self.strange.append(pid)
            elif self.instead:
                self.instead(pid)
            elif self.forward:
                real(pid, number)
        self.patches = [mock.patch.object(subprocess.Popen, "__init__", started), mock.patch.object(os, "kill", signalled),
                        mock.patch.object(os, "killpg", signalled)]
        for patch in self.patches:
            patch.start()
        return self

    def __exit__(self, *_):
        for patch in self.patches:
            patch.stop()


class Ownership(unittest.TestCase):
    """No signal is sent in here. Where a child has to end early, it does so by itself, because a file appears."""

    def setUp(self):
        self.addCleanup(verify.told_to_stop.clear)
        self.addCleanup(verify.take_signals)
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.enough = pathlib.Path(directory.name) / "enough"
        self.waiting = ["/bin/sh", "-c", 'n=0; while [ ! -e "$0" ] && [ $n -lt 500 ]; do n=$((n+1)); sleep 0.02; done; exit 5', self.enough]

    def told(self, number=signal.SIGTERM):
        signal.getsignal(number)(number, None)  # what Python does when the signal has arrived

    def reaped(self, then):
        """Calls something right after the system has given up a child's number and before Popen has written that down."""
        record = subprocess.Popen._handle_exitstatus

        def between(child, *status):
            self.assertRaises(ChildProcessError, os.waitpid, child.pid, os.WNOHANG)
            self.assertIsNone(child.returncode)
            then()
            record(child, *status)
        return mock.patch.object(subprocess.Popen, "_handle_exitstatus", between)

    def test_an_exception_between_the_wait_and_its_record(self):
        def interrupt():
            raise SystemExit("in between")
        with Signals() as signals, self.reaped(interrupt):
            child = verify.start(["true"], "/")
            self.assertRaisesRegex(SystemExit, "in between", verify.finish, child, 10)
        self.assertEqual((signals.asked, child.returncode), ([], 0))

    def test_being_told_to_stop_between_the_wait_and_its_record(self):
        for number in (signal.SIGTERM, signal.SIGINT):
            with self.subTest(number), Signals() as signals, self.reaped(lambda: self.told(number)):
                self.assertEqual(verify.finish(verify.start(["sh", "-c", "exit 5"], "/"), 10), 5)
                self.assertRaisesRegex(verify.Unusable, number.name, verify.start, ["true"], "/")
                self.assertEqual((signals.asked, len(signals.children)), ([], 1))
            verify.told_to_stop.clear()

    def test_being_told_to_stop_before_the_start(self):
        with Signals() as signals:
            self.told()
            self.assertRaisesRegex(verify.Unusable, "told to stop by SIGTERM", verify.start, ["true"], "/")
        self.assertEqual((signals.asked, signals.children), ([], {}))

    def test_being_told_to_stop_during_the_start_and_the_run(self):
        for moment in ("start", "run"):
            with self.subTest(moment), Signals(instead=lambda _: self.enough.touch()) as signals:
                if moment == "start":
                    with mock.patch.object(subprocess.Popen, "_execute_child", autospec=True, side_effect=self.during(subprocess.Popen._execute_child)):
                        child = verify.start(self.waiting, "/")
                    self.assertRaisesRegex(verify.Unusable, "told to stop", verify.finish, child, 10)
                else:
                    child = verify.start(self.waiting, "/")
                    self.assertEqual(os.waitpid(child.pid, os.WNOHANG), (0, 0))
                    with mock.patch.object(verify.time, "sleep", side_effect=self.during(time.sleep)):
                        self.assertRaisesRegex(verify.Unusable, "told to stop", verify.finish, child, 10)
                self.assertEqual((signals.asked, signals.strange, child.returncode), ([child.pid], [], 5))
            verify.told_to_stop.clear()
            self.enough.unlink()

    def during(self, action):
        def both(*arguments, **options):
            answer = action(*arguments, **options)
            self.told()
            return answer
        return both

    def test_a_time_limit_and_being_told_to_stop_while_the_child_is_ended(self):
        def instead(_):
            self.told()
            self.enough.touch()
        for reaction in (lambda _: self.enough.touch(), instead):
            with Signals(instead=reaction) as signals:
                child = verify.start(self.waiting, "/")
                self.assertEqual(os.waitpid(child.pid, os.WNOHANG), (0, 0))  # it is there, and ours to wait for
                self.assertIsNone(verify.finish(child, 0.1))
                self.assertEqual((signals.asked, signals.strange, child.returncode), ([child.pid], [], 5))
            self.enough.unlink()

    def test_a_child_that_has_ended_gets_no_signal(self):
        with Signals() as signals:
            reader, writer = os.pipe()
            child = verify.start(["true"], "/", out=writer)
            os.close(writer)
            self.assertEqual(os.read(reader, 1), b"")  # it has closed its output: ended, or about to
            os.close(reader)
            self.assertEqual(verify.finish(child, 10), 0)
            verify.end(child)
            self.assertRaises(FileNotFoundError, verify.start, ["/there/is/none"], "/")
        self.assertEqual(signals.asked, [])

    def test_nothing_starts_if_a_child_could_be_taken_away(self):
        for number, handler in ((signal.SIGCHLD, signal.SIG_IGN), (signal.SIGINT, signal.default_int_handler), (signal.SIGTERM, signal.SIG_DFL)):
            with self.subTest(number), Signals() as signals:
                signal.signal(number, handler)
                self.assertRaisesRegex(verify.Unusable, "not taken care of", verify.start, ["true"], "/")
                self.assertEqual(signals.children, {})
                verify.take_signals()
                self.assertEqual(verify.finish(verify.start(["sh", "-c", "exit 5"], "/"), 10), 5)


@contextlib.contextmanager
def verification(suite):
    """A verification that is about to run a stand-in for the suite. The stand-in's report is the file report."""
    with contextlib.redirect_stdout(io.StringIO()) as said:
        subject = verify.Verification(verify.arguments(["--threads", "1"]))
        program = subject.place / "work" / "program"
        program.write_text(f"#!/bin/sh\necho {PROGRAM}\n")
        script = subject.place / "work" / "suite"
        script.write_text("#!/bin/sh\n" + suite)
        script.chmod(0o755)
        subject.record["program"] = verify.digests(program)
        (subject.place / "work" / "report").write_text(
            report().replace("/build/repoconductor", str(program)).replace("0" * 40, subject.record["program"]["git blob"]))

        def go(limit=30):
            safe = subject.suite("Stand-in", "stand-in", script, program, PROGRAM, [], CASES, limit)
            return safe, [problem.replace("stand-in: ", "", 1) for problem in subject.problems]
        try:
            yield subject, go, said
        finally:
            if subject.place.exists():
                subject.close()
            if subject.place.exists():  # kept, because of what the case made it believe
                shutil.rmtree(subject.place)


class Runs(unittest.TestCase):
    def test_success(self):
        with verification("cat report\n") as (_, go, _said):
            self.assertEqual(go(), (True, []))

    def test_plausible_output_with_a_failure_status(self):
        with verification("cat report; exit 3\n") as (_, go, _said):
            self.assertEqual(go(), (True, ["the suite ended with status 3"]))

    def test_another_program_than_the_one_that_was_built(self):
        with verification("sed s/content/other/ report\n") as (_, go, _said):
            self.assertEqual(len(go()[1]), 1)

    def test_the_environment_is_not_the_callers(self):
        os.environ.update(TASTY_PATTERN="nothing", GHCRTS="-N1", SOME_TOKEN="hidden", REPOCONDUCTOR_EXE="/usr/bin/true")
        try:
            with verification("env > environment; cat report\n") as (subject, go, _said):
                self.assertEqual(go(), (True, []))
                seen = dict(line.split("=", 1) for line in (subject.place / "work/environment").read_text().splitlines())
                self.assertEqual(set(seen) - set(subject.clean) - {"PWD", "SHLVL", "_", "OLDPWD", "__CF_USER_TEXT_ENCODING"},
                                 {"REPOCONDUCTOR_EXE", "REPOCONDUCTOR_SUITE_KEEP"})
                self.assertEqual(seen["REPOCONDUCTOR_EXE"], str(subject.place / "work/program"))
                self.assertFalse({"TASTY_PATTERN", "GHCRTS", "SOME_TOKEN", "REPOCONDUCTOR_EXE"} & set(subject.building))
        finally:
            for name in ("TASTY_PATTERN", "GHCRTS", "SOME_TOKEN", "REPOCONDUCTOR_EXE"):
                del os.environ[name]

    # A process with a session of its own whose parent has ended: no signal to the suite's group reaches it. It ends by
    # its own limit and then writes that down, which it could not if it had been killed.
    nested = (f"{sys.executable} -c 'import os,time; os.fork() and os._exit(0); os.setsid(); open(\"started\",\"w\").close();"
              " time.sleep(%d); open(\"ended\",\"w\").close()'\nwhile [ ! -e started ]; do sleep 0.05; done\n")

    def test_a_time_limit_ends_the_suite_and_waits_for_a_nested_session(self):
        with verification(self.nested % 6 + "head -5 report; echo $$ > pid; exec sleep 60\n") as (subject, go, _said):
            safe, problems = go(limit=3)
            self.assertEqual((safe, problems[0]), (False, "the suite did not end in time"))
            self.assertTrue((subject.place / "work/ended").exists())
            self.assertRaises(ProcessLookupError, os.kill, int((subject.place / "work/pid").read_text()), 0)
            self.assertFalse(subject.unsettled)
        self.assertFalse(subject.place.exists())

    def test_what_is_still_seen_fails_the_run_and_is_left_alone(self):
        with mock.patch.object(verify, "PATIENCE", 0), verification(self.nested % 8 + "cat report\n") as (subject, go, said):
            safe, problems = go()
            self.assertEqual((safe, len(problems)), (False, 1))
            self.assertRegex(problems[0], "^1 processes are still listed in .* and were not signalled: ")
            subject.close()
            self.assertIn(f"Kept: {subject.place}", said.getvalue())
            self.assertFalse((subject.place / "work/ended").exists())
            self.assertEqual(verify.settle(subject.place, 30), set())
            self.assertTrue((subject.place / "work/ended").exists())

    def looked(self, listed):
        """Runs a stand-in while the list of processes is what the given function makes of the real one."""
        real = verify.working_below
        with mock.patch.object(verify, "PATIENCE", 0), mock.patch.object(verify, "working_below", lambda place: listed(real(place))), \
                Signals(forward=True) as signals, verification("cat report\n") as (subject, go, _said):
            safe, problems = go()
            subject.close()
            kept = subject.place.exists()
        self.assertTrue(signals.asked)  # the known child of each look
        return safe, problems, kept, signals.strange

    def test_a_strange_number_in_the_list_is_reported_and_never_signalled(self):
        strange = 4194999  # above every process number of either system
        safe, problems, kept, foreign = self.looked(lambda seen: seen | {strange})
        self.assertEqual((safe, kept, foreign, len(problems)), (False, True, [], 1))
        self.assertIn(f"not signalled: [{strange}]", problems[0])

    def test_a_process_that_ended_after_the_look_is_never_signalled(self):
        ended = verify.start(["true"], "/")
        verify.finish(ended, 10)
        once = [{ended.pid}]
        with mock.patch.object(verify, "settle", lambda place, _: verify.still_seen(place) and verify.still_seen(place)):
            safe, problems, kept, foreign = self.looked(lambda seen: seen | (once.pop() if once else set()))
        self.assertEqual((safe, problems, kept, foreign), (True, [], False, []))

    def test_a_list_whose_producer_failed_is_no_evidence(self):
        if sys.platform != "darwin":
            self.skipTest("the list is read from /proc")
        real = verify.start
        for script in ("printf 'p1\\nn/\\n'; exit 1", "echo 'cannot look' >&2"):
            def instead(command, *arguments):
                return real(["sh", "-c", script] if str(command[0]).endswith("lsof") else command, *arguments)
            with self.subTest(script), mock.patch.object(verify, "start", instead), Signals() as signals:
                self.assertRaisesRegex(verify.Unusable, "lsof ended with status", verify.working_below, private)
                self.assertEqual(signals.asked, [])

    def test_being_told_to_stop_is_no_success_at_any_moment_of_the_end(self):
        def told(*_):
            verify.note_stop(signal.SIGTERM, None)
        for moment in ("before", "look", "record", "removal"):
            with self.subTest(moment), contextlib.redirect_stdout(io.StringIO()) as said, Signals(forward=True) as signals:
                subject = verify.Verification(verify.arguments([]))
                real = {"look": verify.working_below, "record": verify.json.dumps, "removal": verify.remove}
                where = {"look": (verify, "working_below"), "record": (verify.json, "dumps"), "removal": (verify, "remove")}
                if moment == "before":
                    told()
                    verified = subject.close()
                else:
                    with mock.patch.object(*where[moment], lambda *given, **named: (told(), real[moment](*given, **named))[1]):
                        verified = subject.close()
                self.assertFalse(verified)
                self.assertIn("FAILED: told to stop by SIGTERM", said.getvalue())
                self.assertEqual(signals.strange, [])
                verify.told_to_stop.clear()
                self.assertEqual(subject.place.exists(), moment in ("before", "look"), moment)  # told before anything was removed
                if subject.place.exists():
                    self.assertIn("Kept:", said.getvalue())
                    shutil.rmtree(subject.place)

    def test_a_list_that_does_not_show_a_known_process_is_no_evidence(self):
        safe, problems, kept, foreign = self.looked(lambda seen: set())
        self.assertEqual((safe, kept, foreign), (False, True, []))
        self.assertEqual(problems, ["cannot tell whether processes are left: the list does not show one that is there"])

    def inside(self, code):
        """The command line of another Python that has this verifier."""
        return [sys.executable, "-B", "-c", f"import sys; sys.path.insert(0, {str(pathlib.Path(verify.__file__).parent)!r}); import verify; sys.argv = ['verify']\n{code}"]

    def test_interrupts_are_not_ignored_in_the_suite(self):
        # As when the verification was started in the background of a shell script.
        inner = self.inside("verify.Verification = lambda *_: sys.exit(100 + verify.finish(verify.start(['sh', '-c', 'kill -INT $$; exit 7'], '/'), 10))\nverify.main()")
        ignoring = "import signal, subprocess, sys; signal.signal(signal.SIGINT, signal.SIG_IGN); sys.exit(subprocess.run(sys.argv[1:]).returncode)"
        self.assertEqual(verify.finish(verify.start([sys.executable, "-c", ignoring, *inner], "/"), 60), 100 - signal.SIGINT)

    def test_being_told_to_stop_ends_the_suite_and_leaves_a_record(self):
        code = ("class StandIn(verify.Verification):\n"
                "    def verify(self):\n"
                "        self.run(['sh', '-c', 'echo $$ > started; exec sleep 60'], 'suite', 60)\n"
                "verify.Verification = StandIn\nverify.main()")
        with tempfile.TemporaryDirectory() as directory, open(pathlib.Path(directory, "said"), "w+") as said:
            child = verify.start(self.inside(code), "/", {**os.environ, "TMPDIR": directory}, said, subprocess.STDOUT)
            try:
                until = time.monotonic() + 30
                while not list(pathlib.Path(directory).glob("rc-verify-*/work/started")) and time.monotonic() < until:
                    time.sleep(0.02)
                self.assertIsNone(child.poll())
                os.kill(child.pid, signal.SIGTERM)  # right after the answer that it is there
                self.assertEqual(verify.finish(child, 60), 1)
            finally:
                verify.end(child)
            said.seek(0)
            text = said.read()
            self.assertRegex(text, r"FAILED: told to stop by SIGTERM\n(.*\n)*Outcome: failed\n$")
            kept, = pathlib.Path(directory).resolve().glob("rc-verify-*")
            self.assertIn(f"Kept: {kept}\n", text)

    def test_a_log_cannot_give_commands_to_the_runner(self):
        with verification("cat report; printf '::error::x\\n\\033[2J' >&2\n") as (_, go, said):
            go()
            self.assertIn("\n| ::error::x\n| \\x1b[2J\n", said.getvalue())
            self.assertNotIn("\n::error", said.getvalue())

    def test_the_place_is_removed_even_if_a_directory_was_closed(self):
        with verification("mkdir -p closed/inner && : > closed/inner/file && chmod 0 closed/inner closed; cat report\n") as (subject, go, _said):
            self.assertEqual(go(), (True, []))
            with mock.patch.object(os, "chmod", side_effect=os.chmod) as changed:
                self.assertTrue(subject.close())
            self.assertEqual([pathlib.Path(call.args[0]).name for call in changed.call_args_list], ["closed", "inner"])
        self.assertFalse(subject.place.exists())

    def test_what_cannot_be_removed_is_a_failure_and_hides_nothing(self):
        for fault in (PermissionError("controlled"), RuntimeError("controlled")):
            with self.subTest(fault), verification("cat report\n") as (subject, go, said):
                self.assertEqual(go(), (True, []))
                with mock.patch.object(shutil, "rmtree", side_effect=fault):
                    self.assertFalse(subject.close())
                self.assertRegex(said.getvalue(), r"\"outcome\": \"failed\"(.*\n)*FAILED: cannot clean up .*: controlled\nOutcome: failed\n$")
        with verification("sed 's/content/other/' report\n") as (subject, go, said):  # after a failure nothing is removed
            go()
            self.assertIn("PROBLEM: stand-in: the suite does not say that it drove", said.getvalue())
            with mock.patch.object(shutil, "rmtree") as removal:
                self.assertFalse(subject.close())
            removal.assert_not_called()
            self.assertRegex(said.getvalue(), r"\"outcome\": \"failed\"(.*\n)*FAILED: stand-in: (.*\n)*Outcome: failed\n$")
        with contextlib.redirect_stdout(io.StringIO()):
            subject = verify.Verification(verify.arguments([]))
            with mock.patch.object(shutil, "rmtree", side_effect=PermissionError("controlled")):
                self.assertFalse(subject.close())  # nothing else was wrong
            self.assertTrue(subject.place.exists())
            shutil.rmtree(subject.place)

    def test_after_any_problem_the_place_stays_whatever_a_later_look_shows(self):
        # A child that works in the place, one that works elsewhere with a file of the place open, and none at all.
        elsewhere = f"""{sys.executable} -c 'import os,sys,time; held = open("report"); os.fork() and os._exit(0); os.setsid(); os.chdir("/")
time.sleep(3)
held.seek(0); os.write(os.open(sys.argv[1], os.O_CREAT | os.O_WRONLY), held.read().encode())' "$PWD/used"\n"""
        for name, script, seen in (("inside", self.nested % 4, True), ("elsewhere", elsewhere, False), ("none", "", False)):
            with self.subTest(name), mock.patch.object(verify, "PATIENCE", 0), verification(script + "cat report; exit 3\n") as (subject, go, said):
                safe, problems = go()
                self.assertEqual((safe, any("still listed" in problem for problem in problems)), (not seen, seen))
                self.assertFalse(subject.close())
                self.assertEqual(verify.settle(subject.place, 30), set())
                self.assertFalse(subject.close())  # clear by now, and no reason to remove anything
                self.assertEqual(said.getvalue().count(f"Kept: {subject.place}\n"), 2)
                if name == "elsewhere":  # it still found its file
                    until = time.monotonic() + 30
                    while not (subject.place / "work/used").exists() and time.monotonic() < until:
                        time.sleep(0.05)
                    self.assertIn("All 4 tests passed", (subject.place / "work/used").read_text())

    def test_an_unclear_look_is_not_made_good_by_a_clear_one(self):
        real, answers = verify.working_below, [verify.Unusable("cannot look")]

        def once(place):
            if answers:
                raise answers.pop()
            return real(place)
        with mock.patch.object(verify, "PATIENCE", 0), mock.patch.object(verify, "working_below", once), verification("cat report\n") as (subject, go, said):
            self.assertEqual(go(), (False, ["cannot look"]))
            self.assertFalse(subject.close())
            self.assertFalse(subject.unsettled)  # the last look was clear
            self.assertIn(f"Kept: {subject.place}\n", said.getvalue())
            self.assertTrue(subject.place.exists())

    def test_keeping_the_place_on_request_is_no_failure(self):
        with contextlib.redirect_stdout(io.StringIO()) as said:
            subject = verify.Verification(verify.arguments(["--keep"]))
            self.assertTrue(subject.close())
        self.assertIn(f"Kept: {subject.place}\n", said.getvalue())
        shutil.rmtree(subject.place)

    def whole(self, first, total=1980):
        """The whole verification after the build, with a stand-in that writes down how it was called."""
        script = """echo "$*" >> calls
case "$*" in *--list-tests*) cat names; exit 0;; esac
""" + first + "cat report\n"
        with verification(script) as (subject, _, said):
            work = subject.place / "work"
            (work / "names").write_text("".join(name + "\n" for name in CASES))
            with mock.patch.multiple(subject, source=lambda: {}, surroundings=lambda: None, build=lambda: (work / "program", work / "suite"),
                                     program_itself=lambda _, declared: PROGRAM), \
                    mock.patch.multiple(verify, judge_inventory=lambda _: [], chosen=lambda names: (names, []), PATIENCE=0):
                subject.options.suite_limit = 3 if total == 1980 else 1000
                subject.ending = time.monotonic() + total
                with contextlib.suppress(verify.Unusable):
                    subject.verify()
            calls = (work / "calls").read_text().splitlines()
            return ["list" if "--list-tests" in call else "run" for call in calls], subject.problems, verify.settle(subject.place, 30)

    def test_nothing_of_the_suite_starts_after_an_unresolved_first_run(self):
        self.assertEqual(self.whole(""), (["list", "run", "list", "run"], [], set()))
        calls, problems, _ = self.whole("(sleep 6) & ")
        self.assertEqual(calls, ["list", "run"])
        self.assertRegex(problems[0], "still listed")
        self.assertEqual(problems[1:], ["second run: not started, because the first one was ended or left processes"])
        calls, problems, _ = self.whole("exec sleep 30\n")
        self.assertEqual((calls, problems[0]), (["list", "run"], "whole suite: the suite did not end in time"))

    def test_the_limit_for_all_steps_ends_the_suite_and_starts_nothing_more(self):
        began = time.monotonic()
        calls, problems, _ = self.whole("head -5 report; exec sleep 60\n", total=3)
        self.assertLess(time.monotonic() - began, 20)
        self.assertEqual((calls, problems[0]), (["list", "run"], "whole suite: the suite did not end in time"))
        self.assertIn("second run: not started, because the first one was ended or left processes", problems)
        with verification("") as (subject, _, said):
            subject.ending = time.monotonic() - 1
            self.assertRaisesRegex(verify.Unusable, "the time limit of 1980 seconds for the build and the tests is reached", subject.ask, "true")
            subject.failed("found before")
            self.assertFalse(subject.close())  # the report does not depend on time that is left
            self.assertRegex(said.getvalue(), r"Verification record\n(.*\n)*FAILED: found before\nOutcome: failed\n$")

    def test_both_runs_are_kept_after_an_ordinary_failure(self):
        calls, problems, _ = self.whole("cat report; exit 4\n")
        self.assertEqual((calls, problems), (["list", "run", "list", "run"], ["whole suite: the suite ended with status 4", "second run: the suite ended with status 4"]))


class Steps(unittest.TestCase):
    def test_messages_stay_with_the_component_they_are_about(self):
        with verification("") as (subject, _, _said):
            build = "\n".join(f"echo \"Building {name} for x\"; echo 'app/{file}.hs:1:1: warning: x' >&2; "
                              f"echo '[ 2 of 2] Compiling Main ( {main}, build/Main.o )'"
                              for name, file, main in (("executable 'repoconductor'", "One", "app/Main.hs"),
                                                       ("test suite 'suite'", "Two", "test/Suite.hs")))
            self.assertEqual(subject.step("Stand-in", ["/bin/sh", "-c", build], "build", 10), 0)
            found, _, compiled = verify.diagnostics(subject.read("build"))
            self.assertEqual([(d["component"], d["file"]) for d in found],
                             [("executable 'repoconductor'", "app/One.hs"), ("test suite 'suite'", "app/Two.hs")])
            self.assertEqual(verify.judge_diagnostics(found, compiled), [
                "new compiler message (1x): executable 'repoconductor' app/One.hs no code",
                "new compiler message (1x): test suite 'suite' app/Two.hs no code"])

    def test_warnings_fail_the_project_build_even_if_the_message_is_lost(self):
        with verification("") as (subject, _, _said):
            def stand_in(title, command, log, limit, **kwargs):
                flags = "--ghc-options=-Werror -optc-Werror"
                if log == "dependencies":
                    self.assertNotIn(flags, command)
                    (subject.logs / log).write_text("")
                    return 0
                self.assertIn(flags, command)
                (subject.logs / log).write_text(BUILD.format(exe="", suite=""))
                return 1
            with mock.patch.object(subject, "step", stand_in):
                self.assertRaisesRegex(verify.Unusable, "build: cabal ended with status 1", subject.build)
            self.assertEqual(subject.record["compiler messages"]["compiled"],
                             ["executable 'repoconductor'", "test suite 'suite'"])

    def test_no_place_for_the_report_is_a_failure(self):
        script = "import sys; sys.path.insert(0, %r); import verify; sys.stdout = None; verify.main()" % str(pathlib.Path(verify.__file__).parent)
        with verification("") as (subject, _, _said):
            self.assertEqual(subject.answer(sys.executable, "-B", "-c", script, env=dict(os.environ)),
                             (1, "", "FAILED: there is nowhere to write the report\n"))


# After a commit or a merge Git starts its maintenance in the background, and returns while that still has a lock.
IDENTITY = ("-c", "user.name=x", "-c", "user.email=x@example.invalid")
QUIET = (*IDENTITY, "-c", "maintenance.auto=false")


def commit(git, message, options=QUIET):
    git(*options, "commit", "-q", "--allow-empty", "-m", message)


class Distribution(unittest.TestCase):
    """Fast source checks on each native runner. Evaluating and building the flake still need Nix."""
    flake = (verify.ROOT / "flake.nix").read_text()

    def test_explicit_systems_match_the_native_jobs(self):
        declared = re.search(r"\bsystems\s*=\s*\[([^\]]*)\]\s*;", self.flake)
        self.assertIsNotNone(declared, "expected the supported systems in flake.nix")
        systems = ["aarch64-darwin", "aarch64-linux", "x86_64-linux"]
        self.assertCountEqual(re.findall(r'"([^"]+)"', declared[1]), systems)
        jobs = re.findall(r"^ *- platform: (\S+)$", Workflow.text, re.MULTILINE)
        self.assertCountEqual(jobs, ["-".join(reversed(system.split("-"))) for system in systems])
        self.assertRegex(self.flake, r"\beachSystemMap\s+systems\b")
        for family in ("packages", "apps", "devShells"):
            self.assertIn(f'{family} = outputsFor "{family}";', self.flake)
        self.assertIn("lib.overlayCheck = import ./ci/overlay.nix", self.flake)
        overlay_check = (verify.ROOT / "ci" / "overlay.nix").read_text()
        self.assertNotIn("getFlake", overlay_check)
        # Forcing final to decide the keys can recurse when nixpkgs ties
        # the overlay into its own package set. ci/overlay.nix checks real imports.
        self.assertRegex(self.flake, r"\boverlays\.default\s*=\s*final:\s*prev:\s*"
                                     r"if\s+builtins\.elem\s+prev\.stdenv\.hostPlatform\.system\s+systems\s+then\s*\{\s*"
                                     r"repoconductor\s*=\s*\(mkPackages\s+final\)\.repoconductor\s*;\s*\}\s*else\s*\{\s*\}")

    def test_every_program_is_built_with_our_own_digits(self):
        """The linker takes the library's functions without a word if ours are missing, and they write the same."""
        text = (verify.ROOT / "repoconductor.cabal").read_text()
        parts = dict(re.findall(r"^((?:common|library|executable|test-suite|benchmark)\b.*?) *\n((?:[ \t].*\n|\n|--.*\n)*)", text, re.M))
        self.assertIn("app/digits.c", re.search(r"^ +c-sources:(.*)", parts["common dashboard"], re.M)[1].split())
        programs = [name for name in parts if not name.startswith("common")]
        self.assertEqual(programs, ["executable repoconductor", "test-suite suite"])
        for name in programs:
            self.assertIn("dashboard", re.search(r"^ +import:(.*)", parts[name], re.M)[1].replace(",", " ").split(), name)

    def test_no_completion_scripts_or_installation(self):
        self.assertFalse((verify.ROOT / "completions").exists())
        self.assertNotRegex(self.flake, r"(?i)completion|site-functions")
        self.assertIn("dontCheck repoconductorRaw", self.flake)
        self.assertIn("packageSet.repoconductorRaw", self.flake)


class Workflow(unittest.TestCase):
    """Runs the steps of the workflow as they are written there, in the shell that a runner uses for them. The programs
    they call are stand-ins: PATH leads to nothing else."""
    text = (pathlib.Path(__file__).resolve().parent.parent / ".github/workflows/verify.yml").read_text()

    def step(self, name):
        part = self.text.split(f"- name: {name}\n")[1].split("\n      - name: ")[0]
        return part, textwrap.dedent(part.partition("run: |\n")[2].partition("\n\n")[0]) + "\n"

    def start(self, place, script, programs, **environment):
        for name, body in programs.items():
            (place / name).write_text("#!/bin/sh\n" + body)
            (place / name).chmod(0o755)
        (place / "step.sh").write_text(script)
        with open(place / "said", "wb") as said:  # the child has it open for itself
            return verify.start(["/bin/bash", "--noprofile", "--norc", "-eo", "pipefail", place / "step.sh"], place,
                                {"PATH": str(place), "AT": str(place), **environment}, said, subprocess.STDOUT)

    def test_what_the_linux_image_lacks_is_there_afterwards_or_the_step_fails(self):
        update, install, language = "apt-get update", "apt-get install --yes --no-install-recommends libgmp-dev", "locale-gen en_US.UTF-8"
        script = self.step("Add what the image may lack")[1]
        self.assertEqual(script.count("sudo "), 3)
        programs = {
            "dpkg-query": """[ "$*" = '--show --showformat=${db:Status-Status} libgmp-dev' ] || exit 9; [ -e "$AT/library" ] || exit 1; /bin/cat "$AT/library"
if [ -e "$AT/library-fails" ]; then exit 7; fi\n""",
            "locale": '[ "$LC_ALL $*" = "en_US.UTF-8 charmap" ] || exit 9; if [ -e "$AT/language" ]; then echo UTF-8; else echo ANSI_X3.4-1968; echo no >&2; fi; if [ -e "$AT/language-fails" ]; then exit 7; fi\n',
            "sudo": """echo "$*" >> "$AT/calls"
case "$*" in "$FAILS"*) exit 42;; esac
case "$*" in "$WITHOUT_EFFECT"*) exit 0;; esac
case "$*" in "apt-get install "*) printf installed > "$AT/library";; "locale-gen "*) : > "$AT/language";; esac
"""}
        nothing = "nothing"
        # The files library and language are what the machine has. With library-fails or language-fails the program that
        # is asked about it prints the right answer and fails.
        for name, there, fails, without, status, calls in (
                ("all there", ("installed", True), nothing, nothing, 0, []),
                ("all missing", (None, False), nothing, nothing, 0, [update, install, language]),
                ("known to dpkg and not installed", ("config-files", True), nothing, nothing, 0, [update, install]),
                ("only the locale missing", ("installed", False), nothing, nothing, 0, [language]),
                ("the update fails", (None, True), "apt-get update", nothing, 42, [update]),
                ("the installation fails", (None, True), "apt-get install", nothing, 42, [update, install]),
                ("the installation does nothing", (None, True), nothing, "apt-get install", 1, [update, install]),
                ("the locale fails", ("installed", False), "locale-gen", nothing, 42, [language]),
                ("the locale does nothing", ("installed", False), nothing, "locale-gen", 1, [language]),
                ("dpkg-query says installed and fails", ("installed", True, "library-fails"), nothing, nothing, 7, [update, install]),
                ("locale says UTF-8 and fails", ("installed", True, "language-fails"), nothing, nothing, 7, [language])):
            with self.subTest(name), tempfile.TemporaryDirectory() as directory:
                place = pathlib.Path(directory)
                if there[0]:
                    (place / "library").write_text(there[0])
                for present in (("language",) if there[1] else ()) + there[2:]:
                    (place / present).touch()
                child = self.start(place, script, programs, FAILS=fails, WITHOUT_EFFECT=without)
                self.assertEqual(verify.finish(child, 20), status, (place / "said").read_text())
                made = (place / "calls").read_text().splitlines() if (place / "calls").exists() else []
                self.assertEqual(made, calls)

    def test_the_script_is_the_process_that_the_runner_tells_to_stop(self):
        code = f"""import sys
sys.path.insert(0, {str(pathlib.Path(verify.__file__).parent)!r})
import verify
class StandIn(verify.Verification):
    def verify(self):
        self.record["options"] = [self.options.commit, self.options.pull_request_head, self.options.platform, self.options.ghc, self.options.cabal_option]
        self.run(["/bin/sh", "-c", 'echo $$ > "$0"; exec sleep 60', {{place!r}} + "/started"], "suite", 60)
verify.Verification = StandIn
verify.main()"""
        script = self.step("Build and test")[1]
        for number in (signal.SIGINT, signal.SIGTERM):
            with self.subTest(number), tempfile.TemporaryDirectory() as directory:
                place = pathlib.Path(directory).resolve()
                (place / "tmp").mkdir()
                (place / "inner.py").write_text(code.replace("{place!r}", repr(str(place))))
                python = f"""[ "$1 $2" = "-B ci/verify.py" ] || exit 9; shift 2; echo $$ > "$AT/python"
PATH={os.environ['PATH']}; export PATH; exec {sys.executable} -B "$AT/inner.py" "$@"\n"""
                child = self.start(place, script, {"python3": python}, HOME=str(place), TMPDIR=str(place / "tmp"), GITHUB_SHA="a" * 40, PULL_REQUEST_HEAD="b" * 40,
                                   PLATFORM="linux-x86_64", GHC_VERSION="9.10.3", CABAL_VERSION="3.18.1.0", INDEX_STATE="2026-12-20T00:00:00Z")
                try:
                    until = time.monotonic() + 30
                    while not (place / "started").exists() and child.poll() is None and time.monotonic() < until:
                        time.sleep(0.02)
                    self.assertIsNone(child.poll(), (place / "said").read_text())
                    self.assertEqual((place / "python").read_text().strip(), str(child.pid))
                    asked = time.monotonic()
                    os.kill(child.pid, number)  # right after the answer that it is there
                    self.assertEqual(verify.finish(child, 30), 1)
                    self.assertLess(time.monotonic() - asked, 5)  # a runner waits 7.5 seconds after the first signal
                finally:
                    verify.end(child)
                said = (place / "said").read_text()
                self.assertRegex(said, rf"FAILED: told to stop by {number.name}\n(.*\n)*Outcome: failed\n$")
                options, _ = json.JSONDecoder().raw_decode(said.split('"options": ', 1)[1])
                self.assertEqual(options, [
                    "a" * 40, "b" * 40, "linux-x86_64", "9.10.3",
                    ["--index-state=2026-12-20T00:00:00Z", *(f"--constraint=any.{pin}" for pin in (
                        "ansi-terminal==1.1.5", "ansi-terminal-types==1.1.3", "async==2.2.6", "colour==2.3.6", "hashable==1.5.1.0",
                        "optparse-applicative==0.18.1.0", "prettyprinter==1.7.1", "prettyprinter-ansi-terminal==1.1.3",
                        "toml-parser==2.0.2.0", "transformers-compat==0.7.2", "unordered-containers==0.2.20.1", "alex==3.5.4.2",
                        "happy==2.1.7", "happy-lib==2.1.7", "tasty==1.5.3", "tasty-hunit==0.10.2"))]])
                kept, = (place / "tmp").iterdir()
                self.assertIn(f"Kept: {kept}\n", said)

    def test_the_limits_leave_time_for_the_report(self):
        job = int(re.search(r"^    timeout-minutes: (\d+)$", self.text, re.MULTILINE)[1])
        steps = [int(minutes) for minutes in re.findall(r"^        timeout-minutes: (\d+)$", self.text, re.MULTILINE)]
        self.assertEqual(len(steps), self.text.count("\n      - name: "))  # each step has one
        self.assertLess(sum(steps), job)
        self.assertLessEqual(job, 60)
        main = int(re.search(r"timeout-minutes: (\d+)", self.step("Build and test")[0])[1])
        self.assertNotIn("-limit", self.step("Build and test")[1])
        self.assertGreaterEqual(main * 60 - verify.arguments([]).total_limit, 240)


class OpenFiles(unittest.TestCase):
    """Each case is a Python of its own, because it changes its limit."""
    code = """
import os, resource, sys
soft, high = int(sys.argv[1]), int(sys.argv[2])
hard = resource.getrlimit(resource.RLIMIT_NOFILE)[1]
resource.setrlimit(resource.RLIMIT_NOFILE, (soft, hard))
import verify
verify.take_signals()
if high:
    os.dup2(1, high, inheritable=True)
look = ["sh", "-c", 'echo "$(ulimit -Sn) $(ulimit -Hn)"; if [ -e /dev/fd/$0 ]; then echo open; else echo closed; fi', high or 999]
import subprocess, tempfile
def said(command, **options):
    with tempfile.TemporaryFile() as out:
        if options: child = subprocess.Popen([str(part) for part in command], stdout=out, **options); child.wait()
        else: assert verify.finish(verify.start(command, "/", None, out), 20) == 0
        out.seek(0)
        return out.read().decode().split()
print(said(look, close_fds=False)[2], *said([*verify.BOUNDED, *look]), resource.getrlimit(resource.RLIMIT_NOFILE) == (soft, hard), said(look)[0])
"""

    def seen(self, soft, high=0):
        with verification("") as (subject, _, _said):
            path = str(pathlib.Path(verify.__file__).parent)
            return subject.ask(sys.executable, "-B", "-c", f"import sys; sys.path.insert(0, {path!r})\n{self.code}", soft, high,
                               env=dict(os.environ)).split()

    def test_the_limit_is_lowered_for_the_suite_only_and_never_raised(self):
        for inherited, bounded in ((4096, "1024"), (1025, "1024"), (1024, "1024"), (256, "256")):
            with self.subTest(inherited):
                _, soft, hard, _, unchanged, others = self.seen(inherited)
                self.assertEqual((soft, unchanged, others), (bounded, "True", str(inherited)))
                self.assertGreater(float("inf") if hard == "unlimited" else int(hard), 1024)

    def test_a_file_of_the_caller_above_the_limit_is_closed_and_not_hidden(self):
        plain, soft, _, bounded, _, _ = self.seen(4096, 2000)
        self.assertEqual((plain, soft, bounded), ("open", "1024", "closed"))

    def test_nothing_starts_unless_the_limit_is_known_to_be_in_force(self):
        # A function takes the place of the shell's own command: with one argument it is asked, with two it sets.
        real = 'command ulimit "$@"'
        faults = {
            "the question fails": "[ $# = 2 ] && " + real,
            "it fails after a plausible number": f"if [ $# = 2 ]; then {real}; else echo 512; return 1; fi",
            "it says nothing": f"if [ $# = 2 ]; then {real}; fi",
            "it says something else": f"if [ $# = 2 ]; then {real}; else echo of; fi",
            "it says a number that no shell can compare": f"if [ $# = 2 ]; then {real}; else echo 99999999999999999999999; fi",
            "setting fails": f"[ $# = 1 ] && {real}",
            "setting does nothing": f"if [ $# = 1 ]; then {real}; fi",
            # Each question runs in a shell of its own, so only setting is remembered.
            "the second question fails": f"if [ $# = 2 ]; then set=yes; else [ -z \"$set\" ] || return 1; fi; {real}"}
        look = "import resource; print(resource.getrlimit(resource.RLIMIT_NOFILE)[0])"
        hard = resource.getrlimit(resource.RLIMIT_NOFILE)[1]
        for shell in filter(os.path.exists, ("/bin/sh", "/bin/dash")):  # Ubuntu's sh is dash
            def started(before, soft):
                answer = subprocess.run([shell, "-c", before + verify.BOUNDED[2], sys.executable, "-I", "-B", "-c", look],
                                        preexec_fn=lambda: resource.setrlimit(resource.RLIMIT_NOFILE, (soft, hard)), capture_output=True, text=True)
                return answer.returncode, answer.stdout
            for soft, expected in ((4096, 1024), (1025, 1024), (1024, 1024), (256, 256)):
                with self.subTest(shell=shell, inherited=soft):
                    self.assertEqual(started("", soft), (0, f"{expected}\n"))
                    self.assertEqual(started(f"ulimit() {{ {real}; }}\n", soft), (0, f"{expected}\n"))  # the function alone changes nothing
            for name, body in faults.items():
                with self.subTest(name, shell=shell):
                    self.assertEqual(started(f"set=; ulimit() {{ {body}; }}\n", 4096), (125, ""))

    def test_a_wrapper_that_does_not_do_it_is_refused(self):
        for name, script in {"another limit": 'ulimit -Sn 100; exec "$0" "$@"', "no start": "exit 125", "no numbers": "echo of"}.items():
            with self.subTest(name), verification("") as (subject, _, _said), mock.patch.object(verify, "BOUNDED", ["/bin/sh", "-c", script]):
                with self.assertRaises(verify.Unusable) as refused:
                    subject.surroundings()
                self.assertIn("open files for the suite", str(refused.exception))
        with verification("") as (subject, _, _said):
            with mock.patch.object(verify, "examine_terminal", side_effect=OSError("stop here")), self.assertRaises(verify.Unusable) as refused:
                subject.surroundings()
            self.assertNotIn("open files", str(refused.exception))
            own = resource.getrlimit(resource.RLIMIT_NOFILE)
            self.assertEqual(subject.record["machine"]["open files"]["inherited"], verify.shown_limit(own))


class Checkouts(unittest.TestCase):
    def test_the_expected_commit_without_changes(self):
        with verification("") as (subject, _, _said):
            directory = subject.place / "checkout"

            def git(*arguments):
                return subject.ask("git", *arguments, cwd=directory)
            directory.mkdir()
            git("init", "-q", "--template=", "-b", "main")
            commit(git, "base")
            git("checkout", "-q", "-b", "topic")
            commit(git, "head")
            head = git("rev-parse", "HEAD")
            git("checkout", "-q", "main")
            git(*QUIET, "merge", "-q", "--no-ff", "-m", "merge", "topic")
            merge = git("rev-parse", "HEAD")
            git("checkout", "-q", "topic")
            commit(git, f"ordinary\n\nparent {head}\nparent {merge}")  # its header has one parent, its message two more
            ordinary, first = git("rev-parse", "HEAD"), git("rev-parse", "main~1")

            def judged(checkout, *options):
                git("checkout", "-q", "--detach", checkout)
                subject.options = verify.arguments(options)
                return subject.source()
            with mock.patch.object(verify, "ROOT", directory):
                source = judged(merge, "--commit", merge, "--pull-request-head", head)
                self.assertEqual((source["commit"], source["pull request head"], source["merge of"], source["clean"]), (merge, head, [first, head], True))
                for name, options in {"another commit": (merge, "--commit", head), "no merge": (ordinary, "--commit", ordinary, "--pull-request-head", head),
                                      "only in the message": (ordinary, "--commit", ordinary, "--pull-request-head", merge),
                                      "the base for the head": (merge, "--commit", merge, "--pull-request-head", first),
                                      "the merge for the head": (merge, "--commit", merge, "--pull-request-head", merge),
                                      "no parent": (merge, "--commit", merge, "--pull-request-head", "0" * 40)}.items():
                    with self.subTest(name):
                        self.assertRaises(verify.Unusable, judged, *options)
                with mock.patch.dict(os.environ, GITHUB_EVENT_NAME="pull_request"):
                    self.assertRaises(verify.Unusable, judged, merge, "--commit", merge)  # the head is not named
                    judged(merge, "--commit", merge, "--pull-request-head", head)
                with mock.patch.dict(os.environ, GITHUB_EVENT_NAME="push"):
                    self.assertEqual(judged(ordinary, "--commit", ordinary)["event"], "push")
            # As a CI job checks it out: one commit deep, where Git itself names no parents.
            shallow = subject.place / "shallow"
            subject.ask("git", "clone", "-q", "--template=", "--depth=1", "--branch=main", directory.as_uri(), shallow)
            self.assertEqual(subject.ask("git", "-C", shallow, "rev-list", "--parents", "HEAD"), merge)
            with mock.patch.object(verify, "ROOT", shallow):
                subject.options = verify.arguments(["--commit", merge, "--pull-request-head", head])
                self.assertEqual(subject.source()["merge of"], [first, head])
                (shallow / "new").write_text("x")
                self.assertRaises(verify.Unusable, subject.source)


class Limits(unittest.TestCase):
    def test_what_is_there_is_named_and_what_is_not_is_no_failure(self):
        with tempfile.TemporaryDirectory() as name:
            root = pathlib.Path(name)

            def write(path, text):
                (root / path).parent.mkdir(parents=True, exist_ok=True)
                (root / path).write_text(text)

            def seen():
                with mock.patch.object(verify.resource, "getrlimit", return_value=(7, 9)):
                    return list(verify.observed_limits(root).values())
            missing = "not readable (FileNotFoundError)"
            self.assertEqual(seen(), ["7 of 9", missing, "no group found", "no group found"])
            write("proc/sys/kernel/threads-max", "127000\n")
            write("proc/self/cgroup", "0::/a/job\n")
            write("sys/fs/cgroup/a/job/pids.max", "max\n")
            write("sys/fs/cgroup/pids.current", "another group\n")
            self.assertEqual(seen(), ["7 of 9", "127000", "max", missing])
            write("sys/fs/cgroup/a/job/pids.current", "12\n")
            self.assertEqual(seen(), ["7 of 9", "127000", "max", "12"])
            for own in ("0::/../elsewhere\n", "5:pids:/old\n", ""):
                write("proc/self/cgroup", own)
                self.assertEqual(seen()[2:], ["no group found", "no group found"])
            unlimited = verify.resource.RLIM_INFINITY
            for answer, expected in (((5, unlimited), "5 of unlimited"), ((unlimited, unlimited), "unlimited of unlimited"),
                                     (OSError("no"), "not available (OSError)"), (ValueError("no"), "not available (ValueError)")):
                with mock.patch.object(verify.resource, "getrlimit", side_effect=[answer]):
                    self.assertEqual(verify.observed_limits(root)["processes of the user"], expected)


class Terminals(unittest.TestCase):
    def test_this_machine_has_one(self):
        verify.examine_terminal()

    def test_both_ends_are_open_while_they_are_asked_and_closed_afterwards(self):
        # The other end of a closed master answers as it does on Linux, here on every system.
        opening, closing, asking = verify.pty.openpty, verify.os.close, verify.termios.tcgetattr

        def examined(silent=None):
            pair, closed = [], []

            def opened():
                pair.extend(opening())
                return tuple(pair)

            def close(end):
                closed.append(end)
                closing(end)

            def asked(end):
                if pair[0] in closed or silent is not None and end == pair[silent]:
                    raise verify.termios.error(5, "Input/output error")
                return asking(end)
            with mock.patch.object(verify.pty, "openpty", opened), mock.patch.object(verify.os, "close", close), \
                    mock.patch.object(verify.termios, "tcgetattr", asked):
                try:
                    said = verify.examine_terminal()
                except verify.termios.error as problem:
                    said = str(problem)
            return said, sorted(closed) == sorted(pair)
        self.assertEqual(examined(), (None, True))
        for silent in (0, 1):
            self.assertEqual(examined(silent), ("(5, 'Input/output error')", True))

    def test_the_verifier_refuses_a_machine_without_one(self):
        for problem in (OSError("out of pty devices"), verify.termios.error(5, "Input/output error")):
            with verification("") as (subject, _, _said), mock.patch.object(verify, "examine_terminal", side_effect=problem):
                with self.assertRaises(verify.Unusable) as refused:
                    subject.surroundings()
            self.assertIn(f"pseudo-terminals ({problem})", str(refused.exception))


class Surroundings(unittest.TestCase):
    def test_a_commit_made_here_leaves_no_work_of_git_behind(self):
        with tempfile.TemporaryDirectory() as name:
            trace = pathlib.Path(name) / "trace"

            def git(*arguments):
                subprocess.run(["git", "-C", name, *arguments], env={**os.environ, "GIT_TRACE2_EVENT": str(trace)}, check=True, capture_output=True)
            git("init", "-q", "--template=")
            commit(git, "one")
            self.assertNotIn('"maintenance"', trace.read_text())
            # Otherwise Git does start some. In the foreground, so that this leaves nothing behind either.
            commit(git, "two", (*IDENTITY, "-c", "maintenance.autoDetach=false", "-c", "gc.autoDetach=false"))
            self.assertIn('"maintenance"', trace.read_text())

    def test_the_callers_git_settings_reach_neither_these_tests_nor_the_verifier(self):
        with tempfile.TemporaryDirectory() as name:
            place = pathlib.Path(name).resolve()
            decoy, home, mark = place / "decoy", place / "home", place / "mark"
            hooks = home / "hooks"
            hooks.mkdir(parents=True)
            for hook in ("pre-commit", "post-checkout", "reference-transaction", "post-merge", "fsmonitor"):
                (hooks / hook).write_text(f"#!/bin/sh\necho {hook} >> '{mark}'\n")
                (hooks / hook).chmod(0o755)
            (home / ".gitconfig").write_text(f"[core]\n\thooksPath = {hooks}\n\tfsmonitor = {hooks}/fsmonitor\n[init]\n\ttemplateDir = {home}\n")

            def state():
                return {str(path): path.read_bytes() for path in sorted(decoy.rglob("*")) if path.is_file()}

            def plain(environment, *arguments):
                return subprocess.run(["git", "-C", str(decoy), *arguments], env=environment, check=True, capture_output=True)
            decoy.mkdir()
            plain(os.environ, "init", "-q", "--template=")
            commit(lambda *arguments: plain(os.environ, *arguments), "decoy")
            settings = {name: value for name, value in os.environ.items() if not name.startswith("GIT_")}
            settings.update(HOME=str(home), GIT_DIR=str(decoy / ".git"), GIT_WORK_TREE=str(decoy), GIT_INDEX_FILE=str(decoy / ".git/index"),
                            GIT_SSH_COMMAND=f"touch {mark}", GIT_EDITOR=f"touch {mark}", GIT_CONFIG_COUNT="1",
                            GIT_CONFIG_KEY_0="core.hooksPath", GIT_CONFIG_VALUE_0=str(hooks), SOME_TOKEN="synthetic")
            tip = plain(os.environ, "rev-parse", "HEAD").stdout
            before = state()
            answer = subprocess.run([sys.executable, "-B", __file__, "Checkouts", "Runs.test_success"], env=settings, cwd=place,
                                    stdin=subprocess.DEVNULL, capture_output=True, text=True, timeout=120)
            self.assertEqual((answer.returncode, answer.stderr.splitlines()[-1]), (0, "OK"), answer.stderr)
            self.assertIn("Ran 2 tests", answer.stderr)
            self.assertFalse(mark.exists())
            self.assertEqual(state(), before)
            self.assertEqual([path.name for path in (private / "tmp").iterdir()], [place.name])  # it left nothing behind
            # The settings do have an effect on a Git that sees them.
            commit(lambda *arguments: plain(settings, *arguments), "through the settings")
            self.assertIn("pre-commit", mark.read_text())
            self.assertNotEqual(plain(os.environ, "rev-parse", "HEAD").stdout, tip)
            self.assertNotEqual(state(), before)


if __name__ == "__main__":
    unittest.main()
