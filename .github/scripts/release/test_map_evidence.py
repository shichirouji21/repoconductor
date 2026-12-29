"""Synthetic, non-executable link evidence and disclosure controls."""

import hashlib
from pathlib import Path
import struct
import unittest

import map_evidence as maps

MAC = "macos-arm64"
LINUX = "linux-x64"
ROOT = Path("/private/tmp/repoconductor-build-macos-arm64")
TMP = Path("/tmp/repoconductor-build-linux-x64")
MAP = (
    b"# Path: git\n# Arch: arm64\n# Object files:\n"
    b"[  0] linker synthesized\n[  1] libgit.a(tree.o)\n[  2] libgit.a(tree.o)\n"
    b"# Sections:\n# Address\tSize    \tSegment\tSection\n"
    b"0x1000\t0x00000010\t__TEXT\t__text\n0x1100\t0x00000004\t__TEXT\t__cstring\n"
    b"# Symbols:\n# Address\tSize    \tFile  Name\n"
    b"0x1000\t0x00000008\t[  1] _read_tree_at\n0x1008\t0x00000008\t[  2] _tree_search\n"
    b"0x1100\t0x00000004\t[  2] literal string: a\\n\xff\n\n"
    b"# Dead Stripped Symbols:\n#        \tSize    \tFile  Name\n"
    b"<<dead>>\t0x00000008\t[  1] literal string: private\n"
)
NM = (b"0000000000001000 (__TEXT,__text) external _read_tree_at\n"
      b"0000000000001008 (__TEXT,__text) non-external _tree_search\n"
      b"                 (undefined) external _malloc (from libSystem)\n")
GNU = (b"Archive member included to satisfy reference by file (symbol)\n"
       b"libgit.a(tree.o)              git.o (read_tree_at)\n\n"
       b"Discarded input sections\n\n .text.old 0x0000 0x8 git.o\n"
       b"Memory Configuration\n\nLinker script and memory map\n\n"
       b"LOAD git.o\n.text 0x1000 0x10\n .text.first\n                0x1000 0x8 libgit.a(tree.o)\n"
       b"                0x1000 read_tree_at\n .text.main     0x1008 0x8 git.o\n"
       b"OUTPUT(git elf64-x86-64)\n")
ELF = (b"Section Headers:\n [ 1] .text PROGBITS 0000000000001000 001000 000010 00 AX 0 0 16\n"
       b"Symbol table '.symtab' contains 2 entries:\n"
       b"     0: 0000000000000000     0 NOTYPE LOCAL  DEFAULT  UND\n"
       b"     1: 0000000000001000     8 FUNC   LOCAL  DEFAULT    1 first\n")


def image(body=b"a\n\xff\0"):
    data = bytearray(768 + len(body))
    struct.pack_into("<8I", data, 0, 0xfeedfacf, 0x100000c, 0, 2, 1, 232, 0, 0)
    struct.pack_into("<II16sQQQQIIII", data, 32, 0x19, 232, b"__TEXT", 3584, len(data), 0, len(data), 5, 5, 2, 0)
    struct.pack_into("<16s16sQQI", data, 104, b"__text", b"__TEXT", 4096, 16, 512)
    struct.pack_into("<16s16sQQI", data, 184, b"__cstring", b"__TEXT", 4352, len(body), 768)
    data[768:] = body
    return bytes(data)


def elf():
    data = bytearray(512)
    data[:6] = b"\x7fELF\x02\x01"
    struct.pack_into("<H", data, 18, 62)
    struct.pack_into("<Q", data, 40, 64)
    struct.pack_into("<HHH", data, 58, 64, 3, 2)
    struct.pack_into("<IIQQQQ", data, 128, 1, 1, 6, 4096, 320, 16)
    struct.pack_into("<IIQQQQ", data, 192, 0, 3, 0, 0, 256, 7)
    data[256:263] = b"\0.text\0"
    return bytes(data)


class ProofTests(unittest.TestCase):
    def test_literal_only_projection(self):
        evidence, safe = maps.project(MAP, "map", MAC, ROOT)
        self.assertEqual(evidence["sha256"], hashlib.sha256(MAP).hexdigest())
        self.assertEqual(evidence["replay_sha256"], hashlib.sha256(safe).hexdigest())
        self.assertEqual(evidence["live_literals"], 1)
        self.assertEqual(evidence["dead_literals"], 1)
        self.assertEqual(len(evidence["owners"]), 3)
        self.assertNotEqual(evidence["owners"][1], evidence["owners"][2])
        self.assertNotIn(b"private", safe)
        self.assertNotIn(b"\xff", safe)
        self.assertIn(b"0x1100\t0x00000004\t[  2] literal string: ", safe)
        self.assertIn(b"<<dead>>\t0x00000008\t[  1] literal string: ", safe)
        self.assertIn(hashlib.sha256(b"a\\n\xff").hexdigest().encode(), safe)
        self.assertEqual(len(MAP.split(b"\n")), len(safe.split(b"\n")))
        maps.verify_projection(safe, evidence, "map", MAC, ROOT, original=MAP)
        with self.assertRaises(ValueError):
            maps.verify_projection(safe, evidence, "map", MAC, ROOT, original=MAP.replace(b"private", b"another"))
        with self.assertRaises(ValueError):
            maps.verify_projection(safe.replace(b"_tree_search", b"_fake"), evidence, "map", MAC, ROOT)

    def test_image_readback(self):
        evidence, safe = maps.project(MAP, "map", MAC, ROOT)
        result = maps.verify_loaded(safe, image(), MAC, ROOT, manifest=evidence)
        self.assertEqual(result["checked"], evidence["live_literals"])
        self.assertEqual(result["unrecoverable"], evidence["dead_literals"])
        self.assertIsNone(result["recovered_sha256"])
        for bad in (b"", image()[:-1], image()[:-4]+b"b\n\xff\0", image()[:-1]+b"x"):
            with self.assertRaises(ValueError):
                maps.verify_loaded(safe, bad, MAC, ROOT)

    def test_empty_repeated_literals_and_owners(self):
        prefix, suffix = MAP.split(b"0x1100\t0x00000004\t[  2] literal string: a\\n\xff\n")
        raw = prefix.replace(b"00000004", b"00000003")
        for i, index in enumerate((2, 2, 1)):
            raw += f"0x110{i}\t0x00000001\t[  {index}] literal string: \n".encode()
        raw += suffix.split(b"<<dead>>")[0]
        for index in (1, 2, 1):
            raw += f"<<dead>>\t0x00000001\t[  {index}] literal string: \n".encode()
        proof, replay = maps.project(raw, "map", MAC, ROOT)
        self.assertEqual((proof["empty_dead_literals"], proof["empty_live_literals"]), (3, 3))
        self.assertEqual((proof["repeated_dead_literals"], proof["repeated_live_literals"]), (1, 1))
        self.assertEqual(replay.count(hashlib.sha256(b"").hexdigest().encode() + b" bytes=0"), 6)
        self.assertEqual(proof["owners"][1]["dead"], 2)
        self.assertNotEqual(proof["owners"][1]["ordered_dead"], proof["owners"][2]["ordered_dead"])
        self.assertTrue(maps.verify_projection(replay, proof, "map", MAC, ROOT)["original_verified"])
        loaded = maps.verify_loaded(replay, image(b"\0\0\0"), MAC, ROOT, manifest=proof)
        self.assertEqual(loaded["recovered_sha256"], proof["sha256"])
        self.assertEqual(loaded["owners"], proof["owners"])

    def test_render_from_loaded_bytes_instead_of_decoding_backslashes(self):
        # A newline and a literal backslash-n have the same displayed spelling.
        raw = MAP.replace(b"a\\n\xff", b"\\n\\n").split(b"\n# Dead Stripped")[0]
        proof, replay = maps.project(raw, "map", MAC, ROOT)
        result = maps.verify_loaded(replay, image(b"\n\\n\0"), MAC, ROOT, manifest=proof)
        self.assertEqual(result["recovered_sha256"], proof["sha256"])
        with self.assertRaises(ValueError):
            maps.verify_loaded(replay, image(b"\n\\t\0"), MAC, ROOT)
        proof["owners"][2]["evidence"] = "0"*64
        with self.assertRaises(ValueError):
            maps.verify_loaded(replay, image(b"\n\\n\0"), MAC, ROOT, manifest=proof)

    def test_malformed_and_reclassified_literals(self):
        for replacement in (b"", b"line\nnew", b"a\r\nb", b"a\tb", b"a\0b", b"abcde",
                            b"\n<<dead>>\t0x00000008\t[  2] _other"):
            with self.subTest(replacement=replacement), self.assertRaises(ValueError):
                maps.project(MAP.replace(b"a\\n\xff", replacement), "map", MAC, ROOT)
        for bad in (MAP.replace(b"# Sections:\n", b""), MAP.replace(b"# Symbols:\n", b""),
                    MAP.replace(b"\n# Dead Stripped", b" # Dead Stripped"),
                    MAP.replace(b"<<dead>>", b"0x1110"), MAP.replace(b"__cstring", b"__const"),
                    MAP.replace(b"literal string: a\\n\xff", b"_disguised"),
                    MAP.replace(b"[  2] libgit.a", b"[  1] libgit.a")):
            with self.assertRaises(ValueError):
                maps.project(bad, "map", MAC, ROOT)
        proof, safe = maps.project(MAP, "map", MAC, ROOT)
        for altered in (safe.replace(b"bytes=4", b"bytes=03"), safe.replace(b"[  2] literal", b"[  1] literal"),
                        safe.replace(b"0x1100", b"0x1110"), safe.split(b"<<dead>>")[0]):
            with self.assertRaises(ValueError):
                maps.verify_projection(altered, proof, "map", MAC, ROOT)

    def test_linux_loaded_text_and_relink_root(self):
        proof, replay = maps.project(GNU, "map", LINUX, TMP / "verification/relink")
        result = maps.verify_loaded(replay, elf(), LINUX, TMP / "verification/relink", manifest=proof)
        self.assertEqual(result["text_sha256"], hashlib.sha256(bytes(16)).hexdigest())
        with self.assertRaises(ValueError):
            maps.verify_loaded(replay.replace(b".text 0x1000", b".text 0x1010"), elf(), LINUX, TMP)
        for bad in (GNU.replace(b"Memory Configuration", b""),
                    GNU.replace(b"Linker script and memory map", b""),
                    GNU.replace(b"Discarded input sections", b""),
                    GNU.replace(b".text 0x1000 0x10\n", b""),
                    GNU.replace(b"elf64-x86-64", b"elf64-littleaarch64")):
            with self.assertRaises(ValueError):
                maps.project(bad, "map", LINUX, TMP)

    def test_linux_exact_duplicates_and_masked_discarded_inputs(self):
        extra = b"libgit.a(tree.o)              other.o (tree_search)\n"
        raw = GNU.replace(b"\nDiscarded", extra + b"\nDiscarded")
        proof, replay = maps.project(raw, "map", LINUX, TMP)
        self.assertEqual(raw, replay)
        self.assertEqual(proof["owners"][0]["selections"], 2)
        self.assertEqual(proof["owners"][1]["dead"], 1)
        self.assertEqual(proof["owners"][0]["evidence"],
                         hashlib.sha256(b".text.first\nread_tree_at").hexdigest())
        with self.assertRaises(ValueError):
            maps.verify_projection(GNU, proof, "map", LINUX, TMP)
        for bad in (ELF.replace(b"2 entries", b"1 entry"), ELF.replace(b"Section Headers:", b""),
                    ELF.replace(b".symtab", b".dynsym"), ELF.replace(b" 1 first", b" 2 first")):
            with self.assertRaises(ValueError):
                maps.validate(bad, "symbols", LINUX, TMP)

    def test_generated_path_and_unknown_location(self):
        root = ROOT / "verification/relink"
        good = MAP.replace(b"libgit.a(tree.o)", str(root / "program/tmp/ghc12_1/ghc_3.o").encode())
        self.assertEqual(maps.validate(good, "map", MAC, root)["size"], len(good))
        with self.assertRaises(ValueError):
            maps.validate(good, "map", MAC, ROOT)
        with self.assertRaises(ValueError):
            maps.validate(good.replace(b"ghc12_1", b"unreviewed"), "map", MAC, root)

    def test_exact_or_replay(self):
        for data, kind, target, root in ((NM, "symbols", MAC, ROOT), (GNU, "map", LINUX, TMP),
                                         (ELF, "symbols", LINUX, TMP), (MAP, "map", MAC, ROOT)):
            with self.subTest(kind=kind, target=target):
                digest = hashlib.sha256(data).hexdigest()
                proof, replay = maps.project(data, kind, target, root)
                if data != MAP:
                    self.assertEqual(replay, data)
                self.assertEqual(proof["sha256"], digest)
                self.assertTrue(maps.verify_projection(replay, proof, kind, target, root,
                                                       original=data)["original_verified"])
                for bad in (None, "0"*64, True, digest.upper()):
                    with self.assertRaises(ValueError):
                        maps.verify_projection(replay, dict(proof, sha256=bad), kind, target, root, original=data)

    def test_unapproved_shapes(self):
        for value in (None, "", b"", b"\xff", [], {}, False, -1, 2**64, float("nan"),
                      float("inf"), float("-inf")):
            with self.subTest(value=value), self.assertRaises(ValueError):
                maps.validate(value, "map", MAC, ROOT)
        for new in (b"/Users/person/git.o", b"../git.o", b"../../root/private.a(value.o)",
                    b"/etc/private.o", b"libgit.a(x/../tree.o)", b"api_key=xyz"):
            with self.subTest(new=new), self.assertRaises(ValueError):
                maps.project(MAP.replace(b"libgit.a(tree.o)", new), "map", MAC, ROOT)
        for bad in (MAP.replace(b"[  2] _tree", b"[  8] _tree"),
                    MAP.replace(b"0x1100\t0x00000004\t[", b"0x1300\t0x00000004\t["),
                    MAP.replace(b"# Arch: arm64", b"# Arch: x86_64"),
                    MAP.replace(b"0x1008", b"0x1007"), MAP + b"environment: value\n",
                    MAP.replace(b"_tree_search", b"_tree_search /Users/alice"),
                    MAP.replace(b"_tree_search", b"_ghp_" + b"A"*50)):
            with self.assertRaises(ValueError):
                maps.project(bad, "map", MAC, ROOT)
        for data, kind in ((ELF+b"secret=value\n", "symbols"), (GNU + b"/home/me/a.o\n", "map"),
                           (GNU.replace(b"git.o", b"../git.o"), "map")):
            with self.assertRaises(ValueError):
                maps.project(data, kind, LINUX, TMP)
        with self.assertRaises(ValueError):
            maps.validate(NM + b"arbitrary transcript\n", "symbols", MAC, ROOT)
        with self.assertRaises(ValueError):
            maps.validate(NM, "symbols", MAC, Path("/Users/person/work"))


if __name__ == "__main__":
    unittest.main()
