"""Private source edits, build wiring and role separation without a compiler."""

import hashlib
import os
import shlex
from unittest.mock import patch
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

import native
import targets


def digest(data):
    return hashlib.sha256(data).hexdigest()


class BuildTests(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name).resolve()

    def test_change_needs_original_bytes_context_and_result(self):
        old = b"one\ntwo\nthree\nfour\n"
        new = b"one\n2\nextra\nthree\n4\n"
        spec = dict(before=digest(old), after=digest(new),
                    hunks=[[1, "two\n", "2\nextra\n"], [3, "four\n", "4\n"]])
        self.assertEqual(native.adjust(old, spec), new)
        for damaged in (old + b"\n", b"", b"\xff", new):
            with self.assertRaisesRegex(ValueError, "original"):
                native.adjust(damaged, spec)
        for change in ({"after": digest(old)}, {"hunks": [[1, "one\n", "1\n"]]},
                       {"hunks": [[-1, "four\n", "4\n"]]}, {"hunks": spec["hunks"] * 2}):
            with self.assertRaises(ValueError):
                native.adjust(old, spec | change)

    def test_only_approved_edits(self):
        edits = native.changes()
        self.assertEqual(set(edits), {"git-2.56.1/" + f for f in (
            "connect.c", "exec-cmd.c", "git-merge-one-file.sh", "git-merge-octopus.sh",
            "git-merge-resolve.sh", "git-sh-setup.sh", "git-sh-i18n.sh", "git-submodule.sh")}
            | {"openssh-10.6p2/ssh.c", "openssh-10.6p2/ssh-sk-client.c"})
        for spec in edits.values():
            self.assertTrue(any("RepoConductor" in after and "2026-12-29" in after
                                for i, before, after in spec["hunks"]))
        copy = self.root / "other.json"
        copy.write_bytes(native.EDITS.read_bytes().replace(b"toybox", b"host"))
        with self.assertRaisesRegex(ValueError, "change set"):
            native.changes(copy)

    def test_ssh_defines_match_autoconf_spelling(self):
        actual = ["#define ENABLE_PKCS11 /**/", "#define ENABLE_SK /**/",
                  "#define ENABLE_SK_INTERNAL /**/", "#define GSSAPI 1"]
        native.ssh_features(actual)
        for i in range(len(actual)):
            for change in ("", " 0", " #undef"):
                bad = actual.copy()
                bad[i] = actual[i].rsplit(" ", 1)[0] + change
                with self.assertRaisesRegex(ValueError, "missing OpenSSH"):
                    native.ssh_features(bad)

    def test_linux_build_programs_keep_the_release_interpreter(self):
        env = dict(HOME=str(self.root), TMPDIR=str(self.root), SOURCE_DATE_EPOCH="1798564997")
        with patch.dict(os.environ,env,clear=True),patch.object(targets,"check_host"):
            build=native.Build(self.root,"linux-x64")
        pkg=build.build / "pkgconf-pkgconf-2.5.1/libpkgconf"
        pkg.mkdir(parents=True)
        for key in ["buffer"] + [str(i) for i in range(14)]:
            (pkg / (key+".c")).touch()
        def run(*args, **kwargs):
            return {"pkg-config":b"2.5.1", "meson":b"1.12.1"}.get(args[0], b"")
        with patch.object(build,"run",run),patch.object(build,"cmake",return_value="cmake"), \
                patch.object(native,"install"):
            build.tools()
        for name in ("meson","record-cc"):
            command = shlex.split((build.bin/name).read_text().splitlines()[-1])
            self.assertEqual(command[1],str(Path(sys.executable).resolve()))
        self.assertTrue((build.bin / "python3").samefile(sys.executable))

    def test_git_is_separate_from_private_openssl(self):
        for target in targets.TARGETS:
            config = native.git_options(target, self.root)
            self.assertIn("NO_OPENSSL=1", config)
            self.assertIn("RUNTIME_PREFIX=1", config)
            self.assertIn("sysconfdir=/etc", config)
            self.assertFalse(any("crypto" in value for value in config))
            command = "/usr/bin/curl-config" if target == "macos-arm64" else str(self.root / "prefix/bin/curl-config")
            self.assertIn("CURL_CONFIG=" + command, config)

    def test_no_build_outside_root(self):
        for path in (self.root / "missing", Path("relative"), self.root / "link"):
            if path.name == "link":
                path.symlink_to(self.root)
            command = [sys.executable, "-IBS", native.__file__, "git", targets.native(
                targets.platform.system(), targets.platform.machine()), path]
            result = subprocess.run(command, cwd=self.root, capture_output=True, timeout=5)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn(b"private absolute root", result.stderr)
            self.assertFalse(result.stdout)

    def test_origin_records_and_no_reuse(self):
        root = self.root
        origin = root / "input"
        origin.write_bytes(b"fresh")
        dest = root / "nested/tree"
        native.install(origin, dest, 0o755)
        self.assertEqual(dest.read_bytes(), origin.read_bytes())
        self.assertEqual(dest.stat().st_mode & 0o777, 0o755)
        self.assertNotEqual(dest.stat().st_ino, origin.stat().st_ino)
        with self.assertRaises(FileExistsError):
            native.install(origin, dest, 0o755)
        link = root / "link"
        link.symlink_to(origin)
        with self.assertRaises(ValueError):
            native.install(link, root / "bad", 0o644)
        self.assertFalse((root / "bad").exists())


if __name__ == "__main__":
    unittest.main()
