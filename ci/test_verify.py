#!/usr/bin/env python3
"""Shows that verify.py refuses what it is there to refuse, and why. No compiler is needed: python3 ci/test_verify.py"""

import contextlib
import io
import os
import pathlib
import shutil
import signal
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

sys.dont_write_bytecode = True  # a CI job checks that its checkout stays as it was
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
import verify  # noqa: E402

caller = mock.patch.dict(os.environ)  # keeps the caller's environment and brings it back
private = None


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


def tearDownModule():
    caller.stop()
    tempfile.tempdir = None
    shutil.rmtree(private)


BUILD = """\
Building executable 'repoconductor' for repoconductor-1.4.0...
[19 of 21] Compiling Taggy            ( app/Taggy.hs, build/Taggy.o )
{exe}
Building test suite 'suite' for repoconductor-1.4.0...
{suite}
"""


def partial(name, line=114, within="splitOn delimiter = foldr"):
    return (f"app/Taggy.hs:{line}:80: warning: [GHC-63394] [-Wx-partial]\n    In the use of ‘{name}’\n"
            f"    (imported from Prelude, but defined in GHC.Internal.List):\n    |\n{line} | {within} (c : {name} acc)\n"
            f"    |                ^^^^\n")


KNOWN = partial("head") + "\n" + partial("tail")


class CompilerMessages(unittest.TestCase):
    def problems(self, exe=KNOWN, suite=KNOWN):
        return verify.judge_diagnostics(verify.diagnostics(BUILD.format(exe=exe, suite=suite))[0])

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
        found, others = verify.diagnostics(BUILD.format(exe=KNOWN + "\n" + "\n".join(lines), suite=KNOWN))
        self.assertEqual((len(found), others), (4, lines))


REPORT = """\
repoconductor
  unit
    decision
      a change: with a colon:         OK
  terminal
    the executable under test:        OK (0.73s)
      /build/repoconductor
      repoconductor 1.4.0, content {blob}
    Manual shell collisions
      "git switch topic":             OK (2.28s)
        unit: OK
      "git switch topic ":            {last} (2.29s)

{end}
""".replace("{blob}", "0" * 40)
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


class Programs(unittest.TestCase):
    def test_targets(self):
        elf, macho = b"\x7fELF\x02\x01" + bytes(12), b"\xcf\xfa\xed\xfe"
        self.assertEqual([verify.binary_target(elf + b"\x3e\0"), verify.binary_target(elf + b"\xb7\0"),
                          verify.binary_target(macho + b"\x0c\0\0\x01"), verify.binary_target(macho + b"\x07\0\0\x01"),
                          verify.binary_target(b"#!/bin/sh\n"), verify.binary_target(b"")],
                         ["linux-x86_64", "linux-aarch64", "darwin-aarch64", "darwin-x86_64", "unknown", "unknown"])
        self.assertEqual([verify.compiler_target(name) for name in ("aarch64-apple-darwin", "x86_64-unknown-linux", "x86_64-w64-mingw32")],
                         ["darwin-aarch64", "linux-x86_64", "unknown-x86_64"])

    def test_the_program_that_was_driven(self):
        self.assertEqual(verify.judge_identity(report(), "/build/repoconductor", "0" * 40, "repoconductor 1.4.0"), [])
        for path, blob in (("/usr/bin/repoconductor", "0" * 40), ("/build/repoconductor", "1" * 40)):
            self.assertEqual(len(verify.judge_identity(report(), path, blob, "repoconductor 1.4.0")), 1)


@contextlib.contextmanager
def verification(suite):
    """A verification that is about to run a stand-in for the suite. The stand-in's report is the file report."""
    with contextlib.redirect_stdout(io.StringIO()) as said:
        subject = verify.Verification(verify.arguments(["--threads", "1"]))
        program = subject.place / "work" / "program"
        program.write_text("#!/bin/sh\necho repoconductor 1.4.0\n")
        script = subject.place / "work" / "suite"
        script.write_text("#!/bin/sh\n" + suite)
        script.chmod(0o755)
        subject.record["program"] = verify.digests(program)
        (subject.place / "work" / "report").write_text(
            report().replace("/build/repoconductor", str(program)).replace("0" * 40, subject.record["program"]["git blob"]))

        def go(limit=30):
            safe = subject.suite("Stand-in", "stand-in", script, program, "repoconductor 1.4.0", [], CASES, limit)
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
                self.assertEqual(set(seen) - set(subject.clean) - {"PWD", "SHLVL", "_", "OLDPWD", "__CF_USER_TEXT_ENCODING"}, {"REPOCONDUCTOR_EXE"})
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
            self.assertRegex(problems[0], "^1 processes are still seen in .* and were not signalled: ")
            subject.close()
            self.assertIn(f"Kept: {subject.place}", said.getvalue())
            self.assertFalse((subject.place / "work/ended").exists())
            self.assertEqual(verify.settle(subject.place, 30), set())
            self.assertTrue((subject.place / "work/ended").exists())

    def signals(self, listed):
        """Runs a stand-in while the list of processes is what the given function makes of the real one. Returns the
        result, what was signalled and what of it was no child of this process."""
        children, sent, real, start = set(), [], verify.working_below, subprocess.Popen.__init__

        def started(child, *arguments, **options):
            start(child, *arguments, **options)
            children.add(child.pid)
        with mock.patch.object(verify, "PATIENCE", 0), mock.patch.object(subprocess.Popen, "__init__", started), \
                mock.patch.object(verify, "working_below", lambda place: listed(real(place))), \
                mock.patch.object(os, "kill", lambda pid, sign, kill=os.kill: (sent.append(pid), kill(pid, sign))), \
                mock.patch.object(os, "killpg", lambda pid, sign: sent.append(pid)), verification("cat report\n") as (subject, go, _said):
            safe, problems = go()
            subject.close()
            kept = subject.place.exists()
        self.assertTrue(sent)  # the known child of each look
        return safe, problems, kept, [pid for pid in sent if pid not in children]

    def test_a_strange_number_in_the_list_is_reported_and_never_signalled(self):
        strange = 4194999  # above every process number of either system
        safe, problems, kept, foreign = self.signals(lambda seen: seen | {strange})
        self.assertEqual((safe, kept, foreign, len(problems)), (False, True, [], 1))
        self.assertIn(f"not signalled: [{strange}]", problems[0])

    def test_a_process_that_ended_after_the_look_is_never_signalled(self):
        ended = subprocess.Popen(["true"])
        ended.wait()
        once = [{ended.pid}]
        with mock.patch.object(verify, "settle", lambda place, _: verify.still_seen(place) and verify.still_seen(place)):
            safe, problems, kept, foreign = self.signals(lambda seen: seen | (once.pop() if once else set()))
        self.assertEqual((safe, problems, kept, foreign), (True, [], False, []))

    def test_a_list_that_does_not_show_a_known_process_is_no_evidence(self):
        safe, problems, kept, foreign = self.signals(lambda seen: set())
        self.assertEqual((safe, kept, foreign), (False, True, []))
        self.assertEqual(problems, ["cannot tell whether processes are left: the list does not show one that is there"])

    def test_interrupts_are_not_ignored_in_the_suite(self):
        # As when the verification was started in the background of a shell script.
        code = ("import signal,subprocess,sys; signal.signal(signal.SIGINT, signal.SIG_IGN);"
                "sys.exit(subprocess.run([sys.executable, '-B', '-c', sys.argv[1]]).returncode)")
        inner = ("import sys; sys.path.insert(0, %r); import signal, verify;"
                 "verify.Verification = lambda *_: sys.exit(verify.subprocess.run(['/bin/sh', '-c', 'kill -INT $$; exit 7']).returncode + 100);"
                 "sys.argv = ['verify']; verify.main()") % str(pathlib.Path(verify.__file__).parent)
        self.assertEqual(subprocess.run([sys.executable, "-c", code, inner]).returncode, 100 - signal.SIGINT)

    def test_a_log_cannot_give_commands_to_the_runner(self):
        with verification("cat report; printf '::error::x\\n\\033[2J' >&2\n") as (_, go, said):
            go()
            self.assertIn("\n| ::error::x\n| \\x1b[2J\n", said.getvalue())
            self.assertNotIn("\n::error", said.getvalue())

    def test_the_place_is_removed_even_if_a_directory_was_closed(self):
        with verification("mkdir closed && chmod 0 closed; cat report\n") as (subject, go, _said):
            go()
        self.assertFalse(subject.place.exists())


class Steps(unittest.TestCase):
    def test_messages_stay_with_the_component_they_are_about(self):
        with verification("") as (subject, _, _said):
            build = "\n".join(f"echo \"Building {name} for x\"; echo 'app/{file}.hs:1:1: warning: x' >&2"
                              for name, file in (("executable 'repoconductor'", "One"), ("test suite 'suite'", "Two")))
            self.assertEqual(subject.step("Stand-in", ["/bin/sh", "-c", build], "build", 10), 0)
            found, _ = verify.diagnostics(subject.read("build"))
            self.assertEqual([(d["component"], d["file"]) for d in found],
                             [("executable 'repoconductor'", "app/One.hs"), ("test suite 'suite'", "app/Two.hs")])

    def test_no_place_for_the_report_is_a_failure(self):
        script = "import sys; sys.path.insert(0, %r); import verify; sys.stdout = None; verify.main()" % str(pathlib.Path(verify.__file__).parent)
        answer = subprocess.run([sys.executable, "-B", "-c", script], capture_output=True, text=True)
        self.assertEqual((answer.returncode, answer.stderr), (1, "FAILED: there is nowhere to write the report\n"))


def commit(git, message):
    git("-c", "user.name=x", "-c", "user.email=x@example.invalid", "commit", "-q", "--allow-empty", "-m", message)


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
            git("-c", "user.name=x", "-c", "user.email=x@example.invalid", "merge", "-q", "--no-ff", "-m", "merge", "topic")
            merge = git("rev-parse", "HEAD")
            with mock.patch.object(verify, "ROOT", directory):
                subject.options = verify.arguments(["--commit", merge, "--pull-request-head", head])
                source = subject.source()
                self.assertEqual((source["commit"], source["pull request head"], source["clean"]), (merge, head, True))
                self.assertIn(head, source["merge of"])
                for options in (["--commit", head], ["--commit", merge, "--pull-request-head", "0" * 40]):
                    subject.options = verify.arguments(options)
                    self.assertRaises(verify.Unusable, subject.source)
                subject.options = verify.arguments(["--commit", merge])
                (directory / "new").write_text("x")
                self.assertRaises(verify.Unusable, subject.source)


class Surroundings(unittest.TestCase):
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
            self.assertNotEqual(state(), before)


if __name__ == "__main__":
    unittest.main()
