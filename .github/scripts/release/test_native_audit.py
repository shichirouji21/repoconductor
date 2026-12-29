"""Synthetic native evidence. No compiler, linker or payload is started."""

from collections import defaultdict
import os
from pathlib import Path
import struct
import tempfile
import unittest
from unittest.mock import patch

import native_audit as audit
import record_cc


def member(name, data):
    return (f"{name:<16}{0:<12}{0:<6}{0:<6}{644:<8}{len(data):<10}`\n".encode()
            + data + b"\n" * (len(data) % 2))


def apple_map(path="git"):
    return (f"# Path: {path}\n# Arch: arm64\n# Object files:\n".encode() + b"""[  0] linker synthesized
[  1] libgit.a(fsck.o)
[  2] libgit.a(fsck.o)
[  3] discarded.o
# Sections:
# Symbols:
0x100000004  0x00000010  [  1] _list_config_fsck_msg_ids
0x100000014  0x00000214  [  2] _reftable_fsck_check
# Dead Stripped Symbols:
0x100000044  0x00000010  [  3] _removed
""")


class NativeTests(unittest.TestCase):
    def setUp(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        self.root = Path(private.name).resolve()
        self.work = self.root / "native" / audit.GIT
        self.work.mkdir(parents=True)

    def test_driver_options(self):
        for owner, commands in record_cc.PROGRAMS.items():
            for name in commands:
                args = ["-o", name, "main.o"]
                plan = record_cc.classify(args, owner, True)
                flags, _, path = record_cc.flags(args, plan, self.work, self.root, True)
                self.assertEqual(flags, ["-Wl,-map," + str(self.root / (Path(name).name + ".map"))])
                self.assertEqual(path.parent, self.root)
        for command in (["-o", "conftest.o", "-c", "conftest.c"], ["-o", "other", "x.o"],
                        ["-E", "ssh.c"], ["-c", "-o", "test.s", "test.c"]):
            self.assertIsNone(record_cc.classify(command, audit.GIT, True))
        existing = ["-o", "libidn2.so.0.4.0", "unit.o", "-shared", "-Wl,-soname,libidn2.so.0,-Map=link.map"]
        plan = record_cc.classify(existing, "rc-idn", False)
        self.assertEqual(record_cc.flags(existing, plan, self.work, self.root, False), ([], None, Path("link.map")))
        compile_args = ["-c", "git.c", "-o", "git.o", "-MF", ".depend/git.o.d", "-MMD", "-MP"]
        plan = record_cc.classify(compile_args, audit.GIT, False)
        self.assertEqual(record_cc.flags(compile_args, plan, self.work, self.root, False),
                         ([], Path(".depend/git.o.d"), None))

    def test_driver_status_and_postconditions(self):
        env = dict(RC_NATIVE=str(self.work.parent), RC_MAPS=str(self.root), RC_TARGET=audit.MAC)
        (self.work / "git.c").write_bytes(b"fixture")
        for status in (0, 5):
            def compiler(argv):
                self.assertEqual(argv[0], "cc")
                self.assertEqual(argv[-3:-1], ["-MMD", "-MF"])
                if not status:
                    Path(argv[-1]).write_bytes(b"git.o: git.c\n")
                    (self.work / "git.o").write_bytes(b"object")
                return type("Exit", (), {"returncode": status})
            with patch.dict(os.environ, env, clear=True), patch.object(record_cc.Path, "cwd", return_value=self.work), \
                    patch.object(record_cc.subprocess, "run", compiler):
                self.assertEqual(record_cc.main(["-c", "git.c", "-o", str(self.work / "git.o")]), status)
        results = {r["status"]: r for p in (self.root / "cc").glob("*/command.json") for r in [audit._json(p)]}
        self.assertEqual(results[0]["inputs.d"], audit._sha(b"git.o: git.c\n"))
        self.assertEqual(results[0]["inputs"], {"native/" + audit.GIT + "/git.c": audit._sha(b"fixture")})
        self.assertNotIn("sha256", results[5])

    def test_driver_preserves_both_program_and_private_maps(self):
        maps = self.root / "maps"
        maps.mkdir()
        env = dict(RC_NATIVE=str(self.work.parent), RC_MAPS=str(maps), RC_TARGET=audit.MAC)
        def compiler(argv):
            self.assertEqual(argv[:-1], ["cc", "-o", "git", "git.o"])
            self.assertEqual(argv[-1], "-Wl,-map," + str(maps / "git.map"))
            (maps / "git.map").write_bytes(apple_map())
            (self.work / "git").write_bytes(b"synthetic")
            return type("Exit", (), {"returncode": 0})

        before = Path.cwd()
        try:
            os.chdir(self.work)
            with patch.dict(os.environ, env, clear=True), patch.object(record_cc.subprocess, "run", compiler):
                record_cc.main(["-o", "git", "git.o"])
                item, = (maps / "cc").iterdir()
                self.assertEqual((item / "link.map").read_bytes(), apple_map())
                self.assertEqual(audit._json(item / "command.json")["sha256"], audit._sha(b"synthetic"))
                with self.assertRaisesRegex(ValueError, "overwrite"):
                    record_cc.main(["-o", "git", "git.o"])
        finally:
            os.chdir(before)

    def test_gnu_and_bsd_names(self):
        name = b"very-long-statically-linked.o"
        data = (b"!<arch>\n" + member("/", b"index") + member("//", name + b"/\n")
                + member("/0", b"first") + member("#1/32", name.ljust(32, b"\0") + b"second"))
        self.assertEqual(list(audit._members(data)), [(1, name.decode(), audit._sha(b"first")),
                                                      (2, name.decode(), audit._sha(b"second"))])
        for bad in (b"!<thin>\n", data[:-3], data.replace(b"/0   ", b"/9   "),
                    b"!<arch>\n" + member("../escape.o", b"bad")):
            with self.assertRaises(ValueError):
                list(audit._members(bad))

    def test_duplicate_static_members(self):
        e = audit.Evidence.__new__(audit.Evidence)
        e.root, e.build, e.mac = self.root, self.work.parent, True
        e.archives, e.archive_index = {}, {}
        e.compiled = defaultdict(lambda: defaultdict(set))
        archive = self.work / "libgit.a"
        names = [self.work / "fsck.o", self.work / "reftable/fsck.o"]
        payload = b"!<arch>\n"
        for obj in names:
            payload += member("fsck.o/", str(obj).encode())
            e.compiled[audit.GIT][obj.name, audit._sha(str(obj).encode())].add(obj)
        archive.write_bytes(payload)
        rows = audit._darwin(apple_map(), "git")
        self.assertFalse(rows[-1][1])
        for i, obj in enumerate(names):
            self.assertEqual(e.members(archive, audit.GIT, obj.name, rows[i][1]), [(obj, i+1)])
        with self.assertRaisesRegex(ValueError, "discriminator"):
            e.members(archive, audit.GIT, "fsck.o", {b"_unrelated"})
        with self.assertRaisesRegex(ValueError, "ambiguous"):
            e.compiled[audit.GIT]["fsck.o", audit._sha(str(obj).encode())].add(self.work / "builtin/fsck.o")
            e.members(archive, audit.GIT, "fsck.o", rows[1][1])
        with self.assertRaisesRegex(ValueError, "ordinal"):
            audit._darwin(apple_map().replace(b"[  3]", b"[  1]"), "git")

    def test_gnu_contribution_and_boundaries(self):
        data = b"""Archive member included to satisfy reference by file (symbol)
lib.a(needed.o)   foo.o
Linker script and memory map
LOAD foo.o
LOAD lib.a
 .text          0x200 0x24 foo.o
 .rodata.long.name
                0x300 0x2 lib.a(needed.o)
"""
        rows = dict(audit._gnu(data))
        self.assertEqual(rows["lib.a(needed.o)"], {b".rodata.long.name"})
        self.assertEqual(rows["foo.o"], {b".text"})
        with self.assertRaisesRegex(ValueError, "unaccounted"):
            audit._gnu(data + b" .text 0x304 0x4 rogue.o\n")
        for name, owner, unexpected in (("git", audit.GIT, audit.SSL), ("ssh", audit.SSH, audit.CBOR),
                                        ("ssh", audit.SSH, audit.FIDO), ("toybox", audit.TOY, audit.GIT)):
            with self.assertRaisesRegex(ValueError, "foreign"):
                audit._allowed(name, owner, unexpected)
        self.assertFalse(audit._system(Path("/opt/custom/libc.so.6")))
        self.assertFalse(audit._sdk("/usr/local/MacOSX.sdk/usr/lib/libcurl.tbd"))

    def test_unreviewed_system_member_preserves_qualified_evidence(self):
        rows = [("/usr/lib/crtbeginS.o", {b".text"}), ("/lib/libc.so.6", set()),
                ("/usr/lib/gcc/libgcc.a", set()), ("private.o", {b".text"})]
        args = (self.root, self.work, "git", "linux-x64", "123")
        self.assertEqual(len(audit._system_inputs(rows, *args)), 3)
        bad = "/usr/lib/gcc/libgcc.a(extra.o)"
        with self.assertRaises(audit.SystemArchiveError) as caught:
            audit._system_inputs([*rows, (bad, {b".text"})], *args)
        report = caught.exception.report
        self.assertEqual(report["system_members"], {bad: [".text"]})
        self.assertIn("/usr/lib/crtbeginS.o", report["system"])
        self.assertEqual(report["link_map"], "123")

    def test_compiler_dependency_and_pristine_bytes(self):
        tree = self.root / "pristine" / audit.GIT
        tree.mkdir(parents=True)
        e = audit.Evidence.__new__(audit.Evidence)
        e.root, e.build, e.pristine, e.mac = self.root, self.work.parent, tree.parent, True
        e.changes, e.sources, e.units, e.snapshots = {}, {}, {}, {}
        for name in ("unit.c", "input.h"):
            for folder in (tree, self.work):
                (folder / name).write_bytes(name.encode())
        obj, dep = self.work / "unit.o", self.work / "unit.d"
        obj.write_bytes(b"linked")
        dep.write_bytes(b"unit.o: unit.c \\\n input.h\ninput.h:\n")
        e.commands = {obj: [(audit._file(obj), self.work, self.work / "unit.c", dep, "command")]}
        key = e.unit(obj, audit.GIT)
        self.assertEqual(e.units[key]["dependencies"], [audit.GIT + "/input.h"])
        e.units.clear()
        e.sources.clear()
        e.input_hashes = {}
        e.snapshots["command"] = {}
        with self.assertRaisesRegex(ValueError, "compiler inputs changed"):
            e.unit(obj, audit.GIT)
        e.snapshots.clear()
        (self.work / "input.h").write_bytes(b"wrong")
        with self.assertRaisesRegex(ValueError, "source change"):
            e.unit(obj, audit.GIT)
        obj.write_bytes(b"swapped")
        with self.assertRaisesRegex(ValueError, "compilation"):
            e.unit(obj, audit.GIT)

    def test_templates_and_transformations(self):
        tree = self.root / "tree"
        pristine = self.root / "pristine" / audit.GIT
        generated = {}
        for folder in (self.work, pristine):
            for name in ("tools/generate-script.sh", "templates/Makefile"):
                (folder / name).parent.mkdir(parents=True, exist_ok=True)
                (folder / name).write_bytes(b"recipe")
        for name in audit.TEMPLATES | audit.SCRIPTS:
            if name in audit.TEMPLATES:
                src = "templates/" + name
                built = self.work / "templates/blt" / name
                installed = tree / "share/git-core/templates" / name
            else:
                src = name + ".sh"
                built = self.work / name
                installed = tree / audit.identity.CORE / name
            for path in (pristine / src, self.work / src, built, installed):
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(b"input")
            if name in audit.GENERATED_GIT:
                built.write_bytes(b"changed")
                installed.write_bytes(b"changed")
                generated[name] = audit._sha(b"changed")
        with patch.object(audit, "GENERATED_GIT", generated):
            self.assertEqual(len(audit._scripts(self.root, tree)), 22)
            for path in ("templates/blt/hooks/pre-rebase.sample", "git-sh-setup", "git-submodule"):
                with self.subTest(path=path):
                    target = self.work / path
                    old = target.read_bytes()
                    target.write_bytes(b"wrong")
                    with self.assertRaisesRegex(ValueError, "transformation"):
                        audit._scripts(self.root, tree)
                    target.write_bytes(old)
            (tree / "share/git-core/templates/info/exclude").unlink()
            with self.assertRaisesRegex(ValueError, "template set"):
                audit._scripts(self.root, tree)

    def test_mach_strip_identity(self):
        data = bytearray(256)
        struct.pack_into("<5I", data, 0, 0xfeedfacf, 0, 0, 0, 1)
        struct.pack_into("<II", data, 32, 0x19, 152)
        struct.pack_into("<I", data, 96, 1)
        struct.pack_into("<16s16sQQI", data, 104, b"__text", b"__TEXT", 0, 4, 192)
        code = audit._code(bytes(data), True)
        data[240] = 8
        self.assertEqual(audit._code(bytes(data), True), code)
        data[192] = 1
        self.assertNotEqual(audit._code(bytes(data), True), code)

    def test_elf_transformation(self):
        data = bytearray(256)
        data[:6] = b"\x7fELF\2\1"
        struct.pack_into("<Q", data, 40, 64)
        struct.pack_into("<3H", data, 58, 64, 2, 1)
        struct.pack_into("<II4Q", data, 64, 1, 1, 6, 0, 232, 4)
        struct.pack_into("<II4Q", data, 128, 0, 3, 0, 0, 192, 7)
        data[192:199] = b"\0.text\0"
        old = audit._code(bytes(data), False)
        data[-1] = 4
        self.assertEqual(audit._code(bytes(data), False), old)
        data[232] = 4
        self.assertNotEqual(audit._code(bytes(data), False), old)


if __name__ == "__main__":
    unittest.main()
