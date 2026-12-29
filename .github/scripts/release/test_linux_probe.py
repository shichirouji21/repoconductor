"""Fixture ELF tables and simulated interpreter output. Never start a loader."""

import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

import identity
import linux_loader as elf
import linux_probe as probe
from test_linux_loader import save, specimen


class ProbeTests(unittest.TestCase):
    def setUp(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        self.root = Path(private.name).resolve()
        self.work = self.root / "work"
        self.work.mkdir(mode=0o700)
        self.records = []
        self.fallback = False
        for stub in (patch.object(probe, "_loader", side_effect=lambda t: Path(elf.INTERP[t])),
                     patch.object(probe, "_alternative", return_value="/system/libz.so.1"),
                     patch.object(probe, "_system_file"),
                     patch.object(probe.targets, "check_host"),
                     patch.object(probe.subprocess, "run", side_effect=self.trace)):
            stub.start()
            self.addCleanup(stub.stop)

    def prepare(self, target):
        self.tree = self.root / target
        self.target = target
        self.edges = {}
        additional = {
            "lib/libkrb5.so.3": ["KRB5_CONFIG", "plugin_base_dir"],
            "lib/libkrb5support.so.0": ["dlopen", "dladdr", "krb5int_open_plugin_dirs"],
            elf.SPAKE: ["clpreauth_spake_initvt"],
            "lib/libgnutls.so.30": ["p11_kit_modules_load"],
            "lib/libp11-kit.so.0": ["p11_kit_modules_load"],
        }
        for name in (*identity.BINARIES, elf.SPAKE, *elf.TEXT, *("lib/" + s for s in elf.PRIVATE)):
            path = self.tree / name
            path.parent.mkdir(parents=True, exist_ok=True)
            if name in elf.TEXT:
                path.write_bytes(b"#!/bin/sh\n")
            else:
                meta = specimen(name, target)
                meta["defaults"].extend(additional.get(name, []))
                meta["search"] = False
                self.edges[name] = list(meta["needed"])
                meta["needed"] = [elf._origin(name, dep) if dep in elf.PRIVATE else dep for dep in self.edges[name]]
                save(path, meta)
            path.chmod(elf.TEXT.get(name, 0o755))
        for folder in self.tree.rglob("*"):
            if folder.is_dir():
                folder.chmod(0o755)

    def trace(self, args, *, cwd, env, stdin, capture_output, timeout):
        self.assertEqual(args[:2], [Path(elf.INTERP[self.target]), "--list"])
        self.assertEqual(len(args), 3)
        self.assertEqual(set(env), {"PATH", "LC_ALL", "HOME", "TMPDIR"})
        self.assertEqual(stdin, subprocess.DEVNULL)
        self.assertTrue(capture_output and 0 < timeout <= 30)
        moved = cwd / "reader's 75% installation"
        name = str(args[2].relative_to(moved))
        self.assertIn(name, probe.ROOTS)
        self.assertEqual(args[2].read_bytes(), (self.tree / name).read_bytes())
        self.records.append(name)
        output = [b"linux-vdso.so.1 (0x1234)", b"libc.so.6 => /system/libc.so.6 (0x3456)"]
        pending, seen = list(self.edges[name]), set()
        while pending:
            dep = pending.pop()
            if dep in seen or dep not in elf.PRIVATE:
                continue
            seen.add(dep)
            path = moved / "lib" / dep
            if path.exists():
                output.append(os.fsencode(path) + b" (0x5678)")
                pending.extend(self.edges["lib/" + dep])
            else:
                self.assertEqual((cwd / dep).read_bytes(), (self.tree / "lib" / dep).read_bytes())
                if self.fallback:
                    output.append(f"{dep} => /system/{dep} (0x1)".encode())
                else:
                    output.append(os.fsencode(path) + b" => not found")
        return subprocess.CompletedProcess(args, 0, b"\n".join(output) + b"\n", b"")

    def test_graph_restore_and_cleanup(self):
        for target in ("linux-arm64", "linux-x64"):
            self.prepare(target)
            self.records.clear()
            report = probe.verify(self.tree, target, self.work)
            self.assertEqual(set(report["roots"]), set(probe.ROOTS))
            self.assertEqual(set(report["controls"]), elf.PRIVATE)
            self.assertEqual(len(self.records), len(probe.ROOTS) + 2 * len(elf.PRIVATE))
            self.assertEqual(report["roots"][elf.SPAKE]["resolved"]["libkrb5.so.3"], probe.KR_LIB)
            self.assertFalse(report["configuration"]["runtime_plugin_discovery_tested"])
            self.assertNotIn(str(self.root), json.dumps(report))
            self.assertFalse(list(self.work.iterdir()))

    def test_host_fallback_blocks_and_releases_only_private_copy(self):
        self.prepare("linux-x64")
        self.fallback = True
        with self.assertRaises(probe.ProbeError) as caught:
            probe.verify(self.tree, self.target, self.work)
        self.assertIn(caught.exception.report["removed"], elf.PRIVATE)
        self.assertFalse(list(self.work.iterdir()))
        self.assertTrue(all((self.tree / "lib" / name).is_file() for name in elf.PRIVATE))

    def test_loader_refusal_is_specific(self):
        base = "libz.so.1"
        path = self.root / "lib" / base
        path.parent.mkdir()
        path.write_bytes(b"z")
        needed = {base: {"$ORIGIN/../lib/libz.so.1"}}
        err = f"example: error while loading shared libraries: {path}: cannot open shared object file: No such file or directory\n"
        self.assertEqual(probe._trace((127, "", err), self.root, "linux-x64", needed, base)["missing"], base)
        for result in ((126, "", err), (127, "", err.replace(base, "libc.so.6")), (127, "", "wrong ABI"),
                       (0, f"{path} (0x123)\n", ""), (0, "/system/libz.so.1 (0xa)\n", "")):
            with self.assertRaises(ValueError):
                probe._trace(result, self.root, "linux-x64", needed, base)
        for trace in ("libz.so.1 => not found", "linux-vdso.so.1 (0x1)", f"{path} (0x1)\n{path} (0x2)",
                      f"{path} (0x1)\n/system/other.so (0x2)", f"other.so => {path} (0x1)"):
            with self.assertRaises(ValueError):
                probe._trace((0, trace, ""), self.root, "linux-x64", needed)

    def test_missing_configuration_stops_before_loader(self):
        self.prepare("linux-arm64")
        for name, key in ((probe.P11, b"P11_MODULE_PATH"), (probe.KR_LIB, b"KRB5_CONFIG"),
                          (elf.SPAKE, b"clpreauth_spake_initvt")):
            path = self.tree / name
            before = path.read_bytes()
            path.write_bytes(before.replace(key, b"x" * len(key)))
            with self.assertRaisesRegex(ValueError, "configuration marker"):
                probe.verify(self.tree, self.target, self.work)
            self.assertFalse(self.records)
            path.write_bytes(before)

    def test_foreign_cpu_and_unqualified_edge_stop_before_loader(self):
        self.prepare("linux-x64")
        for target, reason in (("linux-arm64", "machine"), ("linux-x64", "non-private dependency")):
            meta = specimen(elf.APP, target)
            meta["search"] = False
            save(self.tree / elf.APP, meta)
            with self.assertRaisesRegex(ValueError, reason):
                probe.verify(self.tree, self.target, self.work)
            self.assertFalse(self.records)
            self.assertFalse(list(self.work.iterdir()))


if __name__ == "__main__":
    unittest.main()
