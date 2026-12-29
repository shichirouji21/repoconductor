"""Synthetic archive, link map and symbol data. No native program is run."""

from collections import Counter
from copy import deepcopy
import hashlib
import struct
import unittest

import link_audit
import link_owners as owners


UNITS = {"unix": {"id": "unix-2.8.7.0-f012"}, "process": {"id": "process-1.6.26.1-a99d"}}
LIBRARIES = {"/build/libHS" + row["id"] + ".a": pkg for pkg, row in UNITS.items()}
FIRST = "System.Posix.Directory.Common"
SECOND = "System.Posix.User.Common"
MEMBERS = {
    "unix": [("Common.o", FIRST), ("Common.o", SECOND), ("Common.o", "System.Posix.DynamicLinker.Common"),
             ("ByteString.o", "System.Posix.User.ByteString"), ("ByteString.o", "System.Posix.ByteString")],
    "process": [("Process.o", "System.Process")],
}
SELECTED = (("unix", 0), ("unix", 1), ("unix", 3), ("process", 0))


def _symbol(units, package, module):
    uid = units[package]["id"].replace("-", "zm").replace(".", "zi")
    return uid + "_" + module.replace(".", "zi") + "_name"


def fixture_observations(units, archive_hashes, members):
    """Data for compiler integration tests that supply their own boot archives."""
    result = {}
    for package, rows in members.items():
        objects = []
        end = 8
        for i, (filename, module) in enumerate(rows):
            name = _symbol(units, package, module)
            objects.append(dict(ordinal=i, module=module, name=filename, offset=end+60, size=8,
                                sha256=hashlib.sha256(name.encode()).hexdigest(),
                                sections=[[".text." + name, 8]], defined=[[name, 0, 0]], imports=[]))
            end += 68
        result[package] = dict(size=end, sha256=archive_hashes[package], members=objects)
    return result


def _mach(symbol):
    names = b"\0_" + symbol.encode() + b"\0"
    commands = 72+80+24
    header = struct.pack("<8I", 0xfeedfacf, 0x0100000c, 0, 1, 2, commands, 0, 0)
    segment = struct.pack("<II16s4Q4I", 25, 152, b"", 0, 8, 32+commands, 8, 7, 7, 1, 0)
    section = struct.pack("<16s16s2Q8I", b"__text", b"__TEXT", 0, 8, 32+commands, 3, 0, 0, 0, 0, 0, 0)
    symtab = struct.pack("<6I", 2, 24, 40+commands, 1, 56+commands, len(names))
    return header + segment + section + symtab + bytes(8) + struct.pack("<IBBHQ", 1, 15, 1, 0, 0) + names


def _elf(symbol, machine):
    section = b".text." + symbol.encode()
    names = b"\0" + section + b"\0.strtab\0.symtab\0" + symbol.encode() + b"\0"
    pos = 64 + 4*64
    header = struct.pack("<16sHHIQQQIHHHHHH", b"\x7fELF\x02\x01\x01", 1, machine, 1, 0, 0, 64, 0,
                         64, 0, 0, 64, 4, 2)
    symbols = bytes(24) + struct.pack("<IBBHQQ", names.rindex(symbol.encode()), 18, 0, 1, 0, 8)
    rows = bytes(64)
    for name, kind, offset, length, link, width in (
            (section, 1, pos, 8, 0, 0), (b".strtab", 3, pos+8, len(names), 0, 0),
            (b".symtab", 2, pos+8+len(names), len(symbols), 2, 24)):
        rows += struct.pack("<II4QIIQQ", names.index(name), kind, 0, 0, offset, length, link, 0, 1, width)
    return header + rows + bytes(8) + names + symbols


def _ar(name, data, mac):
    tag = "#1/16" if mac else name + "/"
    raw = name.encode().ljust(16, b"\0") + data if mac else data
    header = f"{tag:<16}{0:<12}{0:<6}{0:<6}{'100644':<8}{len(raw):<10}`\n"
    return header.encode() + raw + b"\n" * (len(raw) % 2)


def _archives(target):
    result = {}
    mac = target == owners.MAC
    for pkg, objects in MEMBERS.items():
        raw = b"!<arch>\n"
        for filename, module in objects:
            symbol = _symbol(UNITS, pkg, module)
            data = _mach(symbol) if mac else _elf(symbol, owners.CPUS[target])
            raw += _ar(filename, data, mac)
        result[pkg] = raw
    return result


def _inputs(target):
    observations = owners.archive(target, UNITS, _archives(target))
    indexes = {p: Counter(r["name"] for r in v["members"]) for p, v in observations.items()}
    header = "# Path: app\n# Arch: arm64\n# Object files:\n[  0] linker synthesized\n"
    gnu = "Archive member included to satisfy reference by file (symbol)\n"
    readelf = (" [ 1] .text PROGBITS 0000000000001000 001000 000020 00 AX 0 0 16\n"
               "Symbol table '.symtab' contains 4 entries:\n")
    live = nm = memory = ""
    for i, (pkg, pos) in enumerate(SELECTED):
        member, module = MEMBERS[pkg][pos]
        path = "/build/libHS" + UNITS[pkg]["id"] + ".a(" + member + ")"
        symbol = _symbol(UNITS, pkg, module)
        addr = 4096 + 8*i
        header += f"[ {i+1}] {path}\n"
        live += f"0x{addr:x}\t0x8\t[ {i+1}] _{symbol}\n"
        nm += f"{addr:016x} (__TEXT,__text) external _{symbol}\n"
        gnu += f"{path}\n        /build/Main.o ({symbol})\n"
        memory += f" .text.{symbol}\n        0x{addr:x} 0x8 {path}\n"
        readelf += f"   {i}: {addr:016x} 8 FUNC GLOBAL DEFAULT 1 {symbol}\n"
    trace = link_audit._Trace(target, LIBRARIES, "/build/project", "/build")
    if target == owners.MAC:
        data = (header + "# Sections:\n# Address Size Segment Section\n0x1000 0x20 __TEXT __text\n"
                "# Symbols:\n# Address Size File Name\n" + live +
                "# Dead Stripped Symbols:\n# Size File Name\n").encode()
        symbols = nm.encode()
        link_audit._darwin(data, symbols, trace)
    else:
        fmt = "elf64-x86-64" if target == "linux-x64" else "elf64-littleaarch64"
        data = (gnu + "Discarded input sections\nMemory Configuration\nLinker script and memory map\n" +
                memory + f"OUTPUT(app {fmt})\n").encode()
        symbols = readelf.encode()
        link_audit._linux(data, symbols, trace, target)
    return dict(target=target, units=UNITS, trace=trace, link_map=data, symbols=symbols,
                indexes=indexes, observations=observations)


class LinkOwners(unittest.TestCase):
    def test_selects_two_different_common_objects_by_positive_evidence(self):
        for target in (owners.MAC, "linux-x64", "linux-arm64"):
            with self.subTest(target=target):
                result = owners.verify(**_inputs(target))
                self.assertEqual(result["modules"], {"unix": [FIRST, "System.Posix.User.ByteString", SECOND],
                                                     "process": ["System.Process"]})
                self.assertEqual([x["archive_ordinal"] for x in result["selected"]], [0, 1, 3, 0])
                self.assertEqual([x["witness"]["address"] for x in result["selected"]], [4096, 4104, 4112, 4120])

    def test_bad_archive_and_architecture_never_become_empty_evidence(self):
        inputs = _archives(owners.MAC)
        for value in (None, {}, [], False, 0, -1, 2**64, float("nan"), float("inf"), float("-inf"),
                      b"", b"\xff", inputs["unix"][:-4], inputs["unix"].replace(b"Common.o", b"../bad.o"),
                      inputs["unix"].replace(b"unixzm", b"oopszm")):
            with self.subTest(kind=type(value)), self.assertRaises(ValueError):
                owners.archive(owners.MAC, UNITS, inputs | {"unix": value})
        with self.assertRaisesRegex(ValueError, "ELF object"):
            owners.archive("linux-arm64", UNITS, _archives("linux-x64"))

    def test_replay_rejects_lost_duplicated_or_relabelled_member(self):
        inputs = _inputs(owners.MAC)
        for field, value, reason in (
                ("ordinal", False, "member extent"), ("ordinal", 2, "member extent"),
                ("module", FIRST, "wrong or repeated"), ("imports", ["_SystemziPosixziDynamicLinker_x"], "inactive"),
                ("defined", [["_unixzm99_SystemziPosixziFiles_name", 0, 0]], "unit qualifier")):
            copy = deepcopy(inputs["observations"])
            copy["unix"]["members"][1][field] = value
            with self.subTest(field=field), self.assertRaisesRegex(ValueError, reason):
                owners.verify(**(inputs | {"observations": copy}))
        inputs["indexes"]["unix"]["Common.o"] -= 1
        with self.assertRaisesRegex(ValueError, "listing differs"):
            owners.verify(**inputs)

    def test_unknown_weak_alias_or_dead_row_cannot_hide_behind_good_owner(self):
        args = _inputs(owners.MAC)
        valid = ("_" + _symbol(UNITS, "unix", SECOND)).encode()
        for name, diagnostic in [(valid, "mixed Darwin"), (b"_bad", "mixed Darwin"),
                                 (b"_unixzm99_SystemziPosixziByteString_x", "excluded label"),
                                 (b"_GModule", "excluded label"), (b"_SystemziProcessziCommunicationHandle_",
                                                                   "excluded label")]:
            dead = args["link_map"] + b"<<dead>>\t0x4\t[ 1] " + name + b"\n"
            zero = args["link_map"].replace(b"# Dead", b"0x1018\t0x0\t[ 1] " + name + b"\n# Dead")
            for value in dead, zero:
                with self.subTest(name=name), self.assertRaisesRegex(ValueError, diagnostic):
                    owners.verify(**(args | {"link_map": value}))
        with self.assertRaisesRegex(ValueError, "missing boot definition"):
            owners.verify(**(args | {"symbols": args["symbols"].split(b"\n", 1)[1]}))
        with self.assertRaisesRegex(ValueError, "alias"):
            owners.verify(**(args | {"symbols": args["symbols"] + args["symbols"]}))

    def test_elf_cannot_collapse_repeated_archive_names_or_move_evidence(self):
        args = _inputs("linux-arm64")
        symbol = _symbol(UNITS, "unix", FIRST).encode()
        for data, why in (
                (args["link_map"].replace(symbol, b"bad", 1), "GNU archive selection"),
                (args["link_map"].replace(b"0x1000 0x8", b"0x1000 0x6"), "GNU archive section"),
                (args["link_map"].replace(b" .text." + symbol, b" .text.simdutf"), "excluded label"),
                (args["link_map"].replace(b" .text." + symbol, b" .text." + _symbol(UNITS, "unix", SECOND).encode()),
                 "section owner")):
            with self.subTest(reason=why), self.assertRaisesRegex(ValueError, why):
                owners.verify(**(args | {"link_map": data}))

    def test_c_helpers_must_be_accounted_for_as_discarded(self):
        args = _inputs(owners.MAC)
        row = args["observations"]["unix"]
        start = row["size"] + 60
        entry = "___hsunix_clocks_per_second"
        dead = "___hsunix_rtldNext"
        row["members"].append(dict(name="HsUnix.o", module=None, ordinal=len(row["members"]),
                                   offset=start, size=48, sha256="d"*64, sections=[["__text", 16]],
                                   defined=[[entry, 0, 0], [dead, 0, 8]], imports=[]))
        row["size"] = start + 48
        args["indexes"]["unix"]["HsUnix.o"] = 1
        path = next(p for p, pkg in LIBRARIES.items() if pkg == "unix") + "(HsUnix.o)"
        args["trace"].add(path)
        args["link_map"] = (args["link_map"].replace(b"# Sections:", f"[ 5] {path}\n# Sections:".encode())
                            .replace(b"0x1000 0x20", b"0x1000 0x30")
                            .replace(b"# Dead", f"0x1020 0x8 [ 5] {entry}\n# Dead".encode()))
        args["symbols"] += f"0000000000001020 (__TEXT,__text) external {entry}\n".encode()
        with self.assertRaisesRegex(ValueError, "unaccounted RTLD"):
            owners.verify(**args)
        original = args["link_map"]
        args["link_map"] += f"<<dead>> 0x8 [ 5] {dead}\n".encode()
        last = owners.verify(**args)["selected"][-1]
        self.assertIsNone(last["module"])
        self.assertEqual(last["rtld"], [dead[1:]])
        args["link_map"] = original.replace(b"# Dead", f"0x1028 0x8 [ 5] {dead}\n# Dead".encode())
        with self.assertRaisesRegex(ValueError, "live or misplaced RTLD"):
            owners.verify(**args)


if __name__ == "__main__":
    unittest.main()
