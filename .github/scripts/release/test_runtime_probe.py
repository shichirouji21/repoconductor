"""Use only synthetic programs. The native archive runs separately."""

import json
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import Mock, patch

import runtime_probe as probe


class RuntimeTests(unittest.TestCase):
    def setUp(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        self.root = Path(private.name).resolve()
        self.env = {"HOME": str(self.root), "PATH": str(self.root)}

    def terminal(self, code):
        return probe.terminal(self.root, self.env, sys.executable, "-IBS", "-c", code)

    def test_capture_survives_failure_and_reports_final_wait(self):
        record = probe.SessionRecord()
        with self.assertRaisesRegex(ValueError, "synthetic disagreement"):
            with probe.session(self.root, self.env, sys.executable, "-IBS", "-c",
                               "print('retained'); raise SystemExit(73)", record=record) as term:
                term.drain()
                self.assertEqual(term.child.returncode, 73)
                raise ValueError("synthetic disagreement")
        self.assertIn(b"retained", record.output)
        self.assertEqual([x["event"] for x in record.events], ["spawned", "drained", "waited"])
        self.assertEqual(record.events[-1]["exit"], 73)
        record.read(b"x" * 100000)
        self.assertEqual(len(record.output), 65536)
        self.assertGreater(record.size, len(record.output))

    def test_capture_records_an_interrupted_child(self):
        record = probe.SessionRecord()
        with self.assertRaisesRegex(ValueError, "incomplete"):
            with probe.session(self.root, self.env, sys.executable, "-IBS", "-c",
                               "import time; print('started', flush=True); time.sleep(20)", record=record) as term:
                self.assertIn(b"started", term.read(2))
                self.assertIsNone(term.child.returncode)
                raise ValueError("incomplete")
        self.assertIn("interrupt", [item["event"] for item in record.events])
        self.assertEqual(record.events[-1]["event"], "waited")
        self.assertIsNotNone(record.events[-1]["exit"])

    def test_terminal_prompts_and_linux_cursor_answer(self):
        program = r'''
import os, termios, time
assert os.getpid() == os.getsid(0) == os.tcgetpgrp(0)
assert all(os.isatty(fd) for fd in (0, 1, 2))
assert termios.tcgetwinsize(0) == (70, 240)
normal = termios.tcgetattr(0)
key = normal.copy()
key[3] &= ~(termios.ECHO | termios.ICANON)
print("old\x1b[2J\x1b[H\x1b[32mready\x1b[0m (Q)uit")
time.sleep(.03)
termios.tcsetattr(0, termios.TCSAFLUSH, key)
assert os.read(0, 1) == b"a"
print("Selected: 1 of 1 repositories. (M)anual")
assert os.read(0, 1) == b"m"
print("Command:")
time.sleep(.03)
termios.tcsetattr(0, termios.TCSAFLUSH, normal)
assert os.read(0, 100) == b"line\n"
termios.tcsetattr(0, termios.TCSAFLUSH, key)
print("confirm\x1b7\x1b[12;34H\x1b[6n", end="", flush=True)
time.sleep(.03)
print("\x1b[5;6H\x1b[6n\x1b8")
for byte in b"\x1b[12;34R\x1b[5;6Rn":
    assert os.read(0, 1) == bytes([byte])
print("(Q)uit")
assert os.read(0, 1) == b"q"
termios.tcsetattr(0, termios.TCSANOW, normal)
print("Thank you for using RepoConductor.")
print("x" * 100000)
'''
        with self.terminal(program) as term:
            self.assertFalse(os.get_blocking(term.master))
            self.assertEqual(term.step(), b"ready (Q)uit\n")
            term.action(b"m", b"Command:")
            with patch.object(sys, "platform", "linux"):
                term.step(b"line\r", b"confirm", question=True)
            term.step(b"n")
        self.assertEqual(term.child.returncode, 0)
        with self.assertRaises(ValueError):
            probe.cursor_reply(b"\x1b7\x1b[1;9H\x1b[0n\x1b8")

    def test_timeout_and_early_exit_close_both_ends_and_reap(self):
        for program in ("import time; time.sleep(10)", "raise SystemExit(4)"):
            pair = os.openpty()
            with patch.object(os, "openpty", return_value=pair), self.assertRaises(ValueError):
                with self.terminal(program) as term:
                    term.step(timeout=0.1)
            self.assertIsNotNone(term.child.returncode)
            for fd in pair:
                with self.assertRaises(OSError):
                    os.fstat(fd)

    def test_environment_and_fixed_upload_only(self):
        with patch.dict(os.environ, {"GIT_EXEC_PATH": "foreign", "GIT_SSH": "foreign",
                                     "GIT_CONFIG_GLOBAL": "foreign", "DYLD_LIBRARY_PATH": "foreign"}):
            f = probe.Fixture(self.root / "box", self.root / "user's 75% 雪 installation")
        self.assertFalse({"GIT_EXEC_PATH", "GIT_SSH", "GIT_CONFIG_GLOBAL", "DYLD_LIBRARY_PATH"} & f.env.keys())
        self.assertEqual(f.env["GIT_ALLOW_PROTOCOL"], "file")
        self.assertEqual(f.env["HOME"], str(f.home))
        with self.assertRaises(ValueError):
            probe.run(f.box, f.env, "git", "status")
        with self.assertRaisesRegex(ValueError, "host program"):
            f.check_host()
        ssh, git = self.root / "ssh", f.core / "git"
        probe.recorder(ssh, "custom")
        probe.script(git, 'printf "%s\\n" "$@"')
        env = f.env | dict(PRIVATE_GIT=str(git), GIT_EXEC_PATH=str(f.core), SSH_ASKPASS_REQUIRE="never",
                           PATH=f"{f.core}:{f.tools}")
        for folder, options in (("parent", ["-oBatchMode=yes"]), ("library", [])):
            path = env["PATH"] if options else f'{f.core}:{env["PATH"]}'
            out, errors = probe.run(f.box, env | {"PATH": path}, ssh, *options, "-o", "SendEnv=GIT_PROTOCOL",
                                    "fixture.invalid", f"git-upload-pack '/{folder}'")
            self.assertEqual(out, f"upload-pack\n{f.box / folder}\n".encode())
            self.assertEqual(errors, b"")
        for extra, path in (({}, "outside"), ({"SSH_ASKPASS_REQUIRE": "force"}, "parent"),
                            ({"GIT_SSH": ""}, "parent"),
                            ({"GIT_EXEC_PATH": str(f.tools)}, "parent"), ({"PATH": str(f.tools)}, "parent"),
                            ({"PATH": f"{f.core}:{self.root}:{f.tools}"}, "library")):
            with self.assertRaises(ValueError):
                probe.run(f.box, env | extra, ssh, "fixture.invalid", f"git-upload-pack '/{path}'")

    def test_preview_must_still_point_to_the_fixture_before_answering(self):
        f = probe.Fixture(self.root / "box", self.root / "prefix")
        repo = f.home / "repo"
        repo.mkdir()
        (repo / "tracked").write_bytes(b"modified")
        (repo / "untracked").write_bytes(b"private")
        f.git = Mock(return_value=b"other")
        term = Mock()
        term.step.return_value = (b"modified      tracked\n1 untracked file, not included\n"
                                  b"Publish 1 repository, tracked files only?")
        with self.assertRaisesRegex(ValueError, "push destination"):
            probe.publication(f, term, repo, f.box / "origin.git")
        f.git.assert_called_with(repo, "remote", "get-url", "--push", "--all", "origin")
        term.step.assert_called_once_with(b"probe\r", b"any other key = cancel", question=True)

    def test_diagnostic_alone_does_not_prove_refusal(self):
        f = probe.Fixture(self.root / "box", self.root / "prefix")
        probe.script(f.app, "exit 1")
        probe.script(f.core / "git", "exit 1")
        app = Mock()

        def display(key=None):
            if not key:
                # Even a correct diagnostic must fail if Git ran first.
                (f.box / "inventory").write_bytes(b"rev-parse --local-env-vars\n")
                return b""
            return b"Status | err\ninventory-witness\nunset GIT_EXEC_PATH"

        app.step.side_effect = display
        with patch.object(f, "dashboard") as dashboard:
            dashboard.return_value.__enter__.return_value = app
            with self.assertRaisesRegex(ValueError, "Git started despite runtime refusal"):
                probe.inventory_controls(f)
            self.assertEqual(dashboard.call_count, 4)

    def test_copy_isolation_and_version_only_substitution(self):
        prefix, work = self.root / "source", self.root / "workspace"
        app, ssh = prefix / "bin/repoconductor", prefix / "libexec/ssh/ssh"
        probe.script(prefix / "libexec/git-core/git", 'test "$1" = --exec-path\necho "${0%/*}"')
        probe.script(ssh, "exit 1")
        original = ssh.read_bytes()
        work.mkdir()
        probe.script(app, "echo repoconductor 8.7.6")
        with self.assertRaisesRegex(ValueError, "help output"):
            probe.exercise(prefix, work, "8.7.6")
        self.assertEqual(list(work.iterdir()), [])
        app.unlink()
        probe.script(app, '''case "$1" in
    --help) echo "RepoConductor 8.7.6 - multi-repo dashboard --no-recurse";;
    --version) echo "repoconductor 8.7.6";;
esac''')
        (prefix / "licenses").mkdir()
        copies = []

        def intact(f, version):
            self.assertEqual((f.prefix / "libexec/ssh/ssh").read_bytes(), original)
            self.assertTrue((f.prefix / "licenses").is_dir())
            self.assertTrue((f.tools / "repoconductor").samefile(f.app))
            copies.append(f.prefix)

        def recorded(f, mixed):
            self.assertNotEqual(copies[0], f.prefix)
            self.assertIn(b"upload-pack", (f.prefix / "libexec/ssh/ssh").read_bytes())
            self.assertEqual(ssh.read_bytes(), original)
            return 2 if mixed else 1

        with patch.object(probe, "local", intact), patch.object(probe, "pull", recorded), \
                patch.object(probe, "inventory_controls", return_value={"runtime_refusals": 8}) as controls:
            report = probe.exercise(prefix, work, "8.7.6")
            controls.assert_called_once()
        self.assertEqual(report["mixed_ssh_recordings"], 2)
        self.assertNotIn(str(work), json.dumps(report))
        self.assertEqual(list(work.iterdir()), [])
        self.assertEqual(ssh.read_bytes(), original)

    def test_reject_unsafe_workspace(self):
        tree, work = self.root / "tree", self.root / "work"
        work.mkdir()
        (tree / "child").mkdir(parents=True)
        (work / "keep").touch()
        for invalid in (work, tree / "child"):
            with self.assertRaises(ValueError):
                probe.exercise(tree, invalid, "8.7.6")
        self.assertTrue((work / "keep").exists())


if __name__ == "__main__":
    unittest.main()
