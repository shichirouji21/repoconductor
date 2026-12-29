"""Synthetic link inputs. Never invoke a compiler or linked program here."""

import unittest
from unittest.mock import patch
from collections import Counter

import link_audit as audit


MAC = b"""# Path: /build/app
# Arch: arm64
# Object files:
[  0] linker synthesized
[  1] /build/libHSunix-1.a(Common.o)
[  2] /build/libHSunix-1.a(Common.o)
# Sections:
# Address Size Segment Section
0x1000 0x10 __TEXT __text
# Symbols:
# Address Size File Name
0x1000 0x8 [  1] _first
0x1008 0x8 [  2] _second
# Dead Stripped Symbols:
# Size File Name
<<dead>> 0x8 [  1] _only_dead
"""
NM = (b"0000000000001000 (__TEXT,__text) external _first\n"
      b"0000000000001008 (__TEXT,__text) non-external _second\n")
GNU = b"""Archive member included to satisfy reference by file (symbol)
/build/libHSunix-1.a(Common.o)
                /build/Main.o (first)
Discarded input sections
 .text._only_dead 0x0000 0x8 /build/Dead.o
Memory Configuration
Linker script and memory map
LOAD /build/Main.o
 .text.first
                0x1000 0x8 /build/libHSunix-1.a(Common.o)
 .text.main     0x1008 0x8 /build/Main.o
OUTPUT(/build/app elf64-x86-64)
"""
ELF = b"""Section Headers:
 [ 1] .text PROGBITS 0000000000001000 001000 000010 00 AX 0 0 16
Symbol table '.dynsym' contains 1 entry:
     0: 0000000000000000     0 NOTYPE LOCAL  DEFAULT  UND
Symbol table '.symtab' contains 3 entries:
     0: 0000000000000000     0 NOTYPE LOCAL  DEFAULT  UND
     1: 0000000000001000     8 FUNC   LOCAL  DEFAULT    1 first
     2: 0000000000001008     8 FUNC   GLOBAL DEFAULT    1 main
"""


class Recorder:
    def __init__(self):
        self.objects, self.names, self.regions = [], [], []

    def add(self, path):
        self.objects.append(path)
        return len(self.objects) - 1

    def symbol(self, owner, section, address, name):
        self.names.append((owner, section, address, name))

    def region(self, owner, section, size):
        self.regions.append((owner, section, size))


class LinkTests(unittest.TestCase):
    def test_darwin_occurrences_and_live_matches(self):
        recorder = Recorder()
        audit._darwin(MAC, NM, recorder)
        self.assertEqual(recorder.names, [(1, "__text", 4096, "first"),
                                          (2, "__text", 4104, "second")])
        self.assertEqual(recorder.objects[1], recorder.objects[2])
        for data, symbols in (
                (MAC.replace(b"[  2] _second", b"[  3] _second"), NM),
                (MAC.replace(b"0x1008", b"0x1004"), NM),
                (MAC.replace(b"0x10 __TEXT", b"0x0F __TEXT"), NM),
                (MAC.replace(b"# Dead Stripped", b"# Fake"), NM),
                (MAC, NM.replace(b"1008", b"1108")), (MAC, NM.replace(b"__text", b"__data")),
                (MAC, NM.replace(b"_second", b"_another"))):
            with self.assertRaises(ValueError):
                audit._darwin(data, symbols, Recorder())

    def test_linux_discarded_and_wrapped_lines(self):
        recorder = Recorder()
        audit._linux(GNU, ELF, recorder, "linux-x64")
        self.assertEqual([name for _, _, _, name in recorder.names], ["first", "main"])
        self.assertNotIn("/build/Dead.o", recorder.objects)
        for data, symbols in ((GNU, ELF.replace(b"'.symtab'", b"'.stripped'")),
                              (GNU.replace(b"elf64-x86-64", b"elf64-littleaarch64"), ELF),
                              (GNU.replace(b"0x1008", b"0x1004"), ELF),
                              (GNU, ELF.replace(b"1008", b"1020"))):
            with self.assertRaises(ValueError):
                audit._linux(data, symbols, Recorder(), "linux-x64")

    def test_qualified_archive_ownership(self):
        path = "/build/libHSunix-1.a"
        trace = audit._Trace("macos-arm64", {path: "unix"}, "/build/app-tmp", "/build")
        i = trace.add(path + "(Common.o)")
        trace.symbol(i, "__text", 4, "unixzm1_SystemziPosixziFilesziCommon_f_info")
        with self.assertRaisesRegex(ValueError, "DynamicLinker"):
            trace.symbol(i, "__text", 8, "unixzm1_SystemziPosixziDynamicLinkerziCommon_f_info")
        for value in ("/other/libHSunix-1.a(Common.o)", "/build/libHSunix-2.a(Common.o)",
                      path + "(../extra.o)", "/build/libgmp.a(add.o)"):
            with self.subTest(value=value), self.assertRaises(ValueError):
                trace.add(value)

    def test_interface_boundary(self):
        record = (b"interface Foo 9103\nexports:\n  bar\n"
                  b"import  -/ System.Posix.Files 0123456789abcdef0123456789abcdef\n")
        self.assertIn("System.Posix.Files", audit._imports("Foo", record))
        for bad in (b"", b"\xff", b"interface Other 9103\nexports:\n",
                    record + b"import  -/ System.Posix.DynamicLinker.Prim de\n",
                    record + b"  unfolding: Data.Text.Internal.Validate.Simd.check\n"):
            with self.assertRaises(ValueError):
                audit._imports("Foo", bad)

    def test_importers_and_registered_native_selection(self):
        units = {"unix": {"id": "unix-1", "depends": []}, "text": {"id": "text-1", "depends": []},
                 audit.APP: {"id": "app", "depends": ["unix-1", "text-1"]}}
        registered = {"unix": {"System.Posix.Files", "System.Posix.Error",
                               "System.Posix.DynamicLinker.Prim"},
                      "text": {audit.VALIDATE, audit.VALIDATE + ".Native"}}
        trace = audit._Trace("macos-arm64", {}, "/build/app-tmp", "/build")
        trace.add("/build/app-tmp/Main.o")

        def dump(name, dep):
            return (f"interface {name} 9103\nexports:\n  name\n"
                    f"import  -/ {dep} 0123456789abcdef0123456789abcdef\n").encode()

        interfaces = {
            audit.APP: {"Main": dump("Main", "System.Posix.Files")},
            "unix": {"System.Posix.Files": dump("System.Posix.Files", "System.Posix.Error"),
                     "System.Posix.Error": dump("System.Posix.Error", "GHC.Types")},
            "text": {audit.VALIDATE: dump(audit.VALIDATE, audit.VALIDATE + ".Native"),
                     audit.VALIDATE + ".Native": dump(audit.VALIDATE + ".Native", "GHC.Types")},
        }
        checked = audit._interfaces(units, registered, trace, interfaces)
        self.assertEqual(len(checked["unix"]), 2)
        for pkg, mod, alt in ((audit.APP, "Main", audit.DYNAMIC + ".Module"),
                              ("text", audit.VALIDATE, "GHC.Types"),
                              ("text", audit.VALIDATE, audit.VALIDATE + ".Simd")):
            with self.subTest(dep=alt), patch.dict(interfaces[pkg], {mod: dump(mod, alt)}):
                with self.assertRaises(ValueError):
                    audit._interfaces(units, registered, trace, interfaces)
        del interfaces["unix"]["System.Posix.Error"]
        with self.assertRaisesRegex(ValueError, "missing or extra"):
            audit._interfaces(units, registered, trace, interfaces)

    def test_registration_identity_and_archive_fallback(self):
        units = {p: {"id": p + "-1", "pkg-version": "1", "depends": []} for p in audit.BOOT}
        configs = {p + "-1": (f"name: {p}\nversion: 1\nid: {p}-1\nhs-libraries: HS{p}-1\n").encode()
                   for p in units}
        configs["text-1"] += b"exposed-modules: Data.Text.Internal.Validate\n  Data.Text.Internal.Validate.Native\n"
        configs["unix-1"] += (b"hidden-modules: System.Posix.DynamicLinker.Prim\n"
                              b"  System.Posix.DynamicLinker.Module System.Posix.DynamicLinker.Module.ByteString\n")
        audit._registrations(units, configs)
        for extra in (b"hidden-modules: Data.Text.Internal.Validate.Simd\n", b"id: text-2\n"):
            with patch.dict(configs, {"text-1": configs["text-1"] + extra}), self.assertRaises(ValueError):
                audit._registrations(units, configs)
        indexes = {p: b"Foo.o\n" for p in audit.LIBS}
        indexes["ghc-bignum"] = "\n".join(sorted(audit.gmp.GHC_OBJECTS)).encode()
        indexes["text"] = b"Validate.o\nNative.o\nmeasure_off.o\n"
        audit._indexes(indexes)
        for pkg, extra in (("text", b"simdutf.o"), ("ghc-bignum", b"mul.o")):
            with patch.dict(indexes, {pkg: indexes[pkg] + b"\n" + extra}), self.assertRaises(ValueError):
                audit._indexes(indexes)

    def test_two_xxhash_owners_and_duplicate_members(self):
        libs = {"/hashable.a": "hashable", "/rts.a": "rts"}
        trace = audit._Trace("macos-arm64", libs, "/build/app-tmp", "/build")
        first = trace.add("/hashable.a(FFI.o)")
        second = trace.add("/rts.a(Hash.thr_o)")
        trace.symbol(first, "__text", 4096, "XXH3_example")
        self.assertEqual(trace.found.keys(), {"hashable-xxhash"})
        trace.symbol(second, "__text", 4100, "XXH3_example")
        self.assertEqual(trace.found.keys(), {"hashable-xxhash", "rts-xxhash"})
        trace.add("/hashable.a(FFI.o)")
        with self.assertRaisesRegex(ValueError, "unaccounted"):
            trace.finish({"hashable": Counter({"FFI.o": 1}), "rts": Counter({"Hash.thr_o": 1})})

    def test_missing_proof_cannot_be_a_negative_result(self):
        for bad in (None, {}, [], False, 0, -1, 2**64, float("nan"), float("inf"),
                    float("-inf"), b"", b"\xff"):
            with self.subTest(value=bad), self.assertRaises(ValueError):
                audit.verify("macos-arm64", bad, MAC, NM, {}, {})

    def test_package_source_boundary(self):
        pin = {"kind": "haskell", "sha256": "a" * 64}
        path = "licenses/source/archives/package.tar.gz"
        entry = {"type": "file", "sha256": pin["sha256"]}
        with patch.object(audit.sources, "lock", return_value={"package.tar.gz": pin}):
            audit._materials("macos-arm64", {path: entry})
            for other in ("licenses/source/archives/ghc-9-src.tar.xz", "lib/unix.a",
                          "licenses/extra/simdutf.cpp", "licenses/extra/Prim.hi"):
                with self.assertRaises(ValueError):
                    audit._materials("macos-arm64", {path: entry, other: entry})


if __name__ == "__main__":
    unittest.main()
