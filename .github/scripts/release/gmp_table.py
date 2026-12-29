"""Darwin archive link input and its independent verification.

The release GHC uses classic dyld fixups. A lazy call stub alone need not
diagnose an incompatible provider before use. Retain one data pointer for
each actual imported function. No initialization routine or runtime code.
"""

import hashlib
from pathlib import Path
import struct
import subprocess

from gmp import need

# SHA-256 of sorted, newline-terminated Mach-O function names from both
# unaugmented dashboard links. Review that independent evidence on upgrades.
API_SHA256 = "f33a712c2ef00a39cd97c0d8c3ffd322ffd747c98070066cb72fdb76c3ee6d3a"
SEGMENT = b"__DATA_CONST"
SECTION = b"__rc_gmp"
LABEL = "_repoconductor_required_gmp"


def check_api(names):
    need(hashlib.sha256(("\n".join(names) + "\n").encode()).hexdigest() == API_SHA256,
         "unexpected dashboard GMP requirements")


def required():
    names = """
    ___gmpn_add
    ___gmpn_add_1
    ___gmpn_and_n
    ___gmpn_andn_n
    ___gmpn_cmp
    ___gmpn_divrem_1
    ___gmpn_gcd_1
    ___gmpn_ior_n
    ___gmpn_lshift
    ___gmpn_mod_1
    ___gmpn_mul
    ___gmpn_mul_1
    ___gmpn_popcount
    ___gmpn_rshift
    ___gmpn_sub
    ___gmpn_sub_1
    ___gmpn_tdiv_qr
    ___gmpn_xor_n
    ___gmpz_clear
    ___gmpz_gcd
    ___gmpz_gcdext
    ___gmpz_get_d
    ___gmpz_get_d_2exp
    ___gmpz_init
    ___gmpz_invert
    ___gmpz_powm
    """.split()
    check_api(names)
    return names


def assembly():
    return (f".section {SEGMENT.decode()},{SECTION.decode()},regular,no_dead_strip\n"
            f".p2align 3\n.private_extern {LABEL}\n.no_dead_strip {LABEL}\n{LABEL}:\n" +
            "".join(".quad " + symbol + "\n" for symbol in required()))


def build(directory: Path):
    directory.mkdir(mode=0o700)
    source, obj = directory / "required.s", directory / "required.o"
    source.write_text(assembly(), encoding="ascii")
    subprocess.run(["/usr/bin/clang", "-arch", "arm64", "-c", source, "-o", obj],
                   cwd=directory, check=True, stdin=subprocess.DEVNULL)
    verify(obj.read_bytes())
    return obj


def verify(data):
    """Check that the only section contents are zero-initialized relocation slots."""
    names = required()
    length = 8 * len(names)
    magic, cpu, subtype, kind, ncmds, size, _, reserved = struct.unpack_from("<8I", data)
    need((magic, cpu, subtype, kind, reserved) == (0xfeedfacf, 0x100000c, 0, 1, 0)
         and 1 <= ncmds <= 8 and 32 + size < len(data) < 65536, "unexpected GMP table object")
    offset, blocks = 32, {}
    for _ in range(ncmds):
        tag, n = struct.unpack_from("<II", data, offset)
        need(tag in (0x19, 0x32, 2, 0xb) and tag not in blocks and n >= 8 and n % 8 == 0
             and offset + n <= 32 + size, "unexpected GMP object command")
        blocks[tag] = data[offset:offset+n]
        offset += n
    need(offset == 32 + size and {0x19, 2} <= blocks.keys(), "incomplete GMP object")
    segment = blocks[0x19]
    _, _, start, span, _, _, count = struct.unpack_from("<4Q3I", segment, 24)
    need(1 <= count <= 2 and len(segment) == 72 + 80 * count and start >= offset
         and span == length and data[start:start+length] == bytes(length), "non-data GMP object")
    slots = None
    for i in range(count):
        fields = struct.unpack_from("<16s16sQQ8I", segment, 72 + 80 * i)
        name, owner, addr, n, pos, alignment, rel, num, flags = fields[:9]
        key = owner.rstrip(b"\0"), name.rstrip(b"\0")
        if key == (b"__TEXT", b"__text"):
            need(n == num == 0, "executable GMP object content")
        else:
            need(slots is None and key == (SEGMENT, SECTION) and n == length and pos == start
                 and not addr and alignment == 3 and num == len(names) and flags == 0x10000000
                 and start + length <= rel and rel + num * 8 <= len(data), "wrong GMP table section")
            slots = i + 1, rel
    need(slots, "missing GMP table")
    index, rel = slots
    sym, num, chars, n = struct.unpack_from("<4I", blocks[2], 8)
    need(rel + length <= sym and sym + num * 16 <= chars and chars + n <= len(data),
         "invalid GMP object symbol bounds")
    strings = data[chars:chars+n]
    imports, labels = {}, []
    for i in range(num):
        name, kind, section, desc, value = struct.unpack_from("<IBBHQ", data, sym + 16 * i)
        end = strings.find(b"\0", name)
        need(end > name, "missing GMP object name")
        key = strings[name:end].decode("ascii")
        if kind == 1:
            need(section == desc == value == 0, "non-strong GMP table reference")
            imports[i] = key
        elif key == LABEL:
            need(kind == 0x1f and section == index and not value and desc == 0x20,
                 "unretained GMP table label")
            labels.append(key)
        else:
            need(key in ("ltmp0", "ltmp1") and kind == 0xe and section in range(1, count + 1)
                 and not value and not desc, "extra GMP object definition")
    need(labels == [LABEL], "missing GMP table label")
    check_api(sorted(imports.values()))
    actual = {}
    for addr, bits in struct.iter_unpack("<iI", data[rel:rel+length]):
        # ARM64_RELOC_UNSIGNED, external, pointer width, no PC-relative bit.
        ref = bits & 0xffffff
        need(bits >> 24 == 14 and ref in imports and addr not in actual,
             "invalid GMP table relocation")
        actual[addr] = imports[ref]
    need(actual == {8*i: name for i, name in enumerate(names)}, "wrong GMP table references")


def coverage(section, owner, ordinary, lazy):
    """Every load-time table entry must match its expected private ordinal."""
    seg, base, size = section
    names = required()
    need(size == 8 * len(names), "changed GMP table size")
    expected = {(seg, base + i * 8): name for i, name in enumerate(names)}
    seen = set()
    for category, rows in (("ordinary", ordinary), ("lazy", lazy)):
        for segment, offset, symbol, ordinal, addend in rows:
            address = segment, offset
            need(address not in seen, "overlapping dyld imports")
            seen.add(address)
            if symbol.startswith("___gmp"):
                need(symbol in names and ordinal == owner and not addend, "wrong GMP import")
            if segment == seg and offset < base + size and offset + 8 > base:
                need(category == "ordinary" and expected.pop(address, None) == symbol,
                     "wrong GMP table binding")
    need(not expected, "GMP table has an unbound address")
