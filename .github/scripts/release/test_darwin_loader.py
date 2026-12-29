"""Synthetic load commands and linker tables. Never load or execute a fixture."""

import json
from pathlib import Path
import struct
import tempfile
import unittest
from unittest.mock import patch

import darwin_loader as loader
import gmp_table


def command(tag, body):
    body += bytes(-len(body) % 8)
    return struct.pack("<II", tag, len(body) + 8) + body


def dylib(name, kind=12):
    version = loader.ABI[name] << 16
    return command(kind, struct.pack("<4I", 24, 2, version, version) + name.encode() + b"\0")


def segment(name, offset, size, prot, section=b""):
    return command(0x19, struct.pack("<16s4Q4I", name, offset, size, offset, size, prot, prot,
                                     bool(section), 0) + section)


def export_trie(names):
    def uleb(k):
        return bytes([(k & 127) | 128]) + uleb(k >> 7) if k >= 128 else bytes([k])

    # One byte per edge handles prefixes such as mul and mul_1.
    nodes = {"": {}}
    for name in names:
        for i, char in enumerate(name):
            nodes[name[:i]][char] = name[:i + 1]
            nodes.setdefault(name[:i + 1], {})
    positions = dict.fromkeys(nodes, 0)
    while True:
        blob, offsets = b"", {}
        for label, edges in nodes.items():
            offsets[label] = len(blob)
            blob += (b"\x03\0\x80\x10" if label in names else b"\0") + bytes([len(edges)])
            for char, child in edges.items():
                blob += char.encode() + b"\0" + uleb(positions[child])
        if offsets == positions:
            return blob
        positions = offsets


def image(name, *, extra=(), weak=False, conflict=None, wrong_dyld=False, deferred=False, flat=False):
    library = name == loader.GMP
    section = struct.pack("<16s16sQQ", b"__text", b"__TEXT", 2048, 1024) + bytes(32)
    blocks = [segment(b"__TEXT", 0, 4096, 5, section), segment(b"__DATA", 4096, 4096, 3),
              command(0x32, struct.pack("<4I", 1, 15 << 16, 16 << 16, 0))]
    if name == loader.APP:
        pointers = struct.pack("<16s16sQQII", b"__rc_gmp", b"__DATA_CONST", 4608, 208, 4608, 3) + bytes(24)
        blocks[1] = segment(b"__DATA_CONST", 4096, 4096, 3, pointers)
    if library:
        blocks.append(dylib(loader.gmp.DARWIN_LINK, 13))
    else:
        blocks += [command(14, struct.pack("<I", 12) + b"/usr/lib/dyld\0"),
                   command(0x80000028, struct.pack("<QQ", 2048, 0))]
    loads = sorted(loader.LOADS[name])
    blocks += [dylib(path) for path in loads]
    blocks += list(extra)
    imported = dict.fromkeys(loader.GMP_OS if library else ["_free"], loader.SYSTEM)
    imported.update(loader.IMPORTS.get(name, {}))
    static = sorted(loader.STATIC.get(name, set())) + ["_unrelated"]
    names = gmp_table.required()
    if name == loader.APP:
        imported.update(dict.fromkeys(names, loader.gmp.DARWIN_LINK))
    if library:
        static.extend(names)
    if conflict:
        static.append(conflict)
    pool, table, bind = b"\0", b"", b"\x71\0"
    for symbol in static:
        table += struct.pack("<IBBHQ", len(pool), 15, 1, 0, 2048)
        pool += symbol.encode() + b"\0"
    for symbol, dep in sorted(imported.items()):
        ordinal = 0 if flat else loads.index(dep) + 1
        desc = ((254 if deferred else ordinal) << 8) | (64 if weak else 0)
        table += struct.pack("<IBBHQ", len(pool), 1, 0, desc, 0)
        pool += symbol.encode() + b"\0"
        op = 0x3e if flat else 0x10 + ordinal
        if wrong_dyld and symbol == "_gss_init_sec_context":
            op = 0x10 + loads.index(loader.SYSTEM) + 1
        bind += bytes([op, 0x40]) + symbol.encode() + b"\0\x51\x90"
    if name == loader.APP:
        bind += b"\x71\x80\x04"
        for symbol in names:
            bind += bytes([17 + loads.index(loader.gmp.DARWIN_LINK), 64]) + symbol.encode() + b"\0\x51\x90"
    bind += b"\0"
    trie = export_trie(names) if library else b"\0\0"
    offset = 8192 + len(table) + len(pool)
    blocks += [
        command(2, struct.pack("<4I", 8192, len(table) // 16, 8192 + len(table), len(pool))),
        command(11, struct.pack("<6I", 0, 0, 0, len(static), len(static), len(imported)) + bytes(48)),
        command(0x80000022, struct.pack("<10I", 0, 0, offset, len(bind), 0, 0, 0, 0, offset + len(bind), len(trie))),
        command(0x1d, struct.pack("<II", offset + len(bind) + len(trie), 4))]
    payload = table + pool + bind + trie + b"\xfa\xde\x0c\xc0"
    blocks.append(segment(b"__LINKEDIT", 8192, len(payload), 1))
    header = struct.pack("<8I", 0xfeedfacf, 0x100000c, 0, 6 if library else 2, len(blocks),
                         sum(map(len, blocks)), 4 if flat else (0x85 if library else 0x200085), 0)
    return (header + b"".join(blocks)).ljust(8192, b"\0") + payload


class DarwinTests(unittest.TestCase):
    def test_graph(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        root = Path(private.name).resolve()
        for name in (*loader.LOADS, *loader.TEXT):
            path = root / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(b"#!/bin/sh\n" if name in loader.TEXT else image(name))
            path.chmod(loader.TEXT.get(name, 0o755))
        for path in root.rglob("*"):
            if path.is_dir():
                path.chmod(0o755)
        with patch.object(loader.targets, "check_host"), patch.object(loader, "_system_imports"), \
                patch.object(loader.platform, "mac_ver", return_value=("15.0", None, None)), \
                patch.object(loader.replacement, "binding", return_value=gmp_table.required()) as check:
            report = loader.verify(root, loader.TARGET)
            self.assertEqual(report["minos"], "15.0.0")
            self.assertEqual(set(report["objects"]), set(loader.LOADS))
            self.assertNotIn(str(root), json.dumps(report))
            check.assert_called_once_with(root, loader.TARGET)
            check.return_value = []
            with self.assertRaisesRegex(ValueError, "independent GMP"):
                loader.verify(root, loader.TARGET)
            (root / "lib/extra.dylib").write_bytes(b"other")
            with self.assertRaisesRegex(ValueError, "unexpected runtime"):
                loader.verify(root, loader.TARGET)

    def test_header_and_load_kinds(self):
        name = loader.SSH
        data = image(name)
        for offset, value in ((4, 7), (8, 2), (12, 6), (24, 0x200005), (24, 0x200185),
                              (data.index(dylib(loader.KERBEROS)), 0x80000018),
                              (data.index(dylib(loader.KERBEROS)) + 20, 1 << 16)):
            with self.subTest(offset=offset, value=value), self.assertRaises(ValueError):
                loader._inspect(data[:offset] + struct.pack("<I", value) + data[offset + 4:], name)
        for block in (command(0x8000001c, b"@executable_path"), dylib(loader.SYSTEM),
                      dylib(loader.CURL), dylib(loader.KERBEROS, 0x8000001f)):
            with self.assertRaises(ValueError):
                loader._inspect(image(name, extra=[block]), name)
        with self.assertRaises(ValueError):
            loader._inspect(data.replace(b"/usr/lib/", b"/opt/lib/"), name)

    def test_symbols_and_actual_imports(self):
        for changes in (dict(weak=True), dict(wrong_dyld=True), dict(deferred=True),
                        dict(conflict="_gss_init_sec_context"), dict(conflict="___gmpn_add")):
            with self.assertRaises(ValueError):
                loader._inspect(image(loader.SSH, **changes), loader.SSH)
        for name, missing in ((loader.SK, b"_fido_init"), (loader.SSH, b"_EVP_PKEY_new"),
                              (loader.REMOTE[0], b"_curl_global_sslset")):
            with self.assertRaises(ValueError):
                loader._inspect(image(name).replace(missing, b"X" * len(missing)), name)
        with self.assertRaisesRegex(ValueError, "competing system"):
            loader._inspect(image(loader.APP, conflict="_malloc"), loader.APP)
        with self.assertRaisesRegex(ValueError, "GMP OS imports"):
            loader._inspect(image(loader.GMP).replace(b"_malloc", b"_unsafe"), loader.GMP)

    def test_linked_table_cannot_be_substituted(self):
        data = image(loader.APP)
        for bad in [data.replace(b"__rc_gmp", b"__unused"),
                    data.replace(b"\x71\x80\x04", b"\x71\x88\x04"),
                    data.replace(b"\x71\x80\x04", b"\x71\0\x51")]:
            with self.assertRaises(ValueError):
                loader._inspect(bad, loader.APP)

    def test_require_two_level_gmp(self):
        for flat in (False, True):
            with self.subTest(flat=flat):
                data = image(loader.GMP, flat=flat)
                if flat:
                    with self.assertRaisesRegex(ValueError, "two-level"):
                        loader._inspect(data, loader.GMP)
                else:
                    self.assertTrue(loader._inspect(data, loader.GMP)[0]["two_level"])
        for wrong in (0x30, 0x3e, 0x3f):
            data = image(loader.GMP).replace(b"\x11\x40_malloc", bytes([wrong, 0x40]) + b"_malloc")
            with self.assertRaises(ValueError):
                loader._inspect(data, loader.GMP)

    def test_classic_backward_addresses_and_bounds(self):
        def uleb(k):
            data = bytearray()
            while k >= 128:
                data.append(128 | (k & 127))
                k >>= 7
            return bytes(data) + bytes([k])

        prefix = b"\x11\x40_example\x00\x51"
        rows = [("_example", 1, 0)]
        for lazy in (True, False):
            def decode(blob):
                return list(loader._classic(blob, lazy, [(0, 100, 5), (100, 528, 3)]))

            start = prefix + b"\x71" + uleb(512) + b"\x90"
            backwards = b"\x80" + uleb((1 << 64) - 24)
            self.assertEqual(decode(start + backwards + b"\x90\x00"), rows * 2)
            self.assertEqual(decode(start + b"\x90\x00"), rows * 2)
            self.assertEqual(decode(prefix + b"\x71\x00\xc0\x03\x08\x00"), rows * 3)
            for bad in [prefix + b"\x70\0\x90\0", prefix + b"\x72\0\x90\0", prefix + b"\x90\0",
                        prefix + b"\x71" + uleb(521) + b"\x90\0",
                        prefix + b"\x71" + uleb(1 << 64) + b"\x90\0",
                        start + b"\x80" + uleb((1 << 64) - 521) + b"\x90\0",
                        start + b"\x80" + uleb(1 << 64) + b"\x90\0",
                        start + b"\x80\x01\x90\0", start + b"\x90", start + b"\x80\x80\0",
                        start + b"\xc0\x02\x01\0", start + b"\xc0\0\0\0",
                        start + b"\xc0" + uleb(1 << 62) + b"\0\0",
                        start + b"\xa0" + uleb((1 << 64) - 8) + b"\0",
                        start + b"\x80" + bytes([0xff]) * 10 + b"\0"]:
                with self.subTest(blob=bad, lazy=lazy), self.assertRaises(ValueError):
                    decode(bad)
        for malformed in (b"", b"\x80", uleb(1 << 64), bytes([0xff]) * 12):
            with self.assertRaises(ValueError):
                loader._uleb(malformed, 0)
        self.assertEqual(loader._uleb(uleb((1 << 64) - 1), 0), ((1 << 64) - 1, 10))

    def test_chained_ordinals(self):
        def table(item):
            return struct.pack("<9I", 0, 28, 32, 36, 1, 1, 0, 0, item) + b"_probe\0"
        self.assertEqual(list(loader._chained(table(2))), [("_probe", 2, 0)])
        with self.assertRaisesRegex(ValueError, "weak"):
            list(loader._chained(table(0x102)))
        with self.assertRaises(ValueError):
            list(loader._chained(table(1 << 20)))

    def test_required_provider_must_have_os_names(self):
        with patch.object(loader.ctypes, "CDLL", return_value=object()) as lookup:
            with self.assertRaisesRegex(ValueError, "missing OS symbol"):
                loader._system_imports(["_malloc"])
            lookup.assert_called_once_with("/usr/lib/libSystem.B.dylib")

    def test_chained_import_must_be_used(self):
        header = struct.pack("<7I", 0, 32, 64, 68, 1, 1, 0)
        table = header + bytes(4) + struct.pack("<II", 1, 8) + struct.pack("<IHHQIHH", 24, 4096, 6, 0, 0, 1, 0)
        for pointer in (0, 1 << 63 | 1, 1 << 63 | 1 << 24, 0xfff << 51):
            with self.assertRaises(ValueError):
                loader._fixups(table, [(0, 8, 3)], struct.pack("<Q", pointer), 1)
        loader._fixups(table, [(0, 8, 3)], struct.pack("<Q", 1 << 63), 1)


if __name__ == "__main__":
    unittest.main()
