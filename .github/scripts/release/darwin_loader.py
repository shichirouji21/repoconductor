"""Verify thin Mach-O images and dyld bindings in a stable, verified tree.

The only private dependency is GMP. OS install names terminate the graph at
the system cache boundary. No image from the tree is loaded by this module.
"""

import ctypes
import hashlib
import os
from pathlib import Path
import platform
import stat
import struct

import gmp
import gmp_table
import identity
import replacement
import targets
from gmp import need


TARGET = "macos-arm64"
APP, SSH, SK, TOY = identity.BINARIES[:4]
GMP = "lib/" + gmp.name(TARGET)
CORE = identity.CORE
GIT = tuple(CORE + s for s in ("git", "git-upload-pack", "git-receive-pack", "git-upload-archive"))
REMOTE = tuple(CORE + "git-remote-" + s for s in ("http", "https", "ftp", "ftps"))
HTTP = (*REMOTE, CORE + "git-http-fetch", CORE + "git-http-push")
TEXT = {**dict.fromkeys(identity.SCRIPTS, 0o755), CORE + "git-sh-setup": 0o644, CORE + "git-sh-i18n": 0o644}
DYLD = "/usr/lib/dyld"
MAGIC = {b"\x7fELF"}
for _magic in (0xfeedface, 0xfeedfacf, 0xcafebabe, 0xcafebabf):
    MAGIC.update(_magic.to_bytes(4, order) for order in ("little", "big"))
SYSTEM = "/usr/lib/libSystem.B.dylib"
Z = "/usr/lib/libz.1.dylib"
ICONV = "/usr/lib/libiconv.2.dylib"
CURL = "/usr/lib/libcurl.4.dylib"
EXPAT = "/usr/lib/libexpat.1.dylib"
RESOLV = "/usr/lib/libresolv.9.dylib"
FFI = "/usr/lib/libffi.dylib"
CHARSET = "/usr/lib/libcharset.1.dylib"
UTIL = "/usr/lib/libutil.dylib"
SERVICES, FOUNDATION, KERBEROS, IOKIT = (
    f"/System/Library/Frameworks/{name}.framework/Versions/A/{name}"
    for name in ("CoreServices", "CoreFoundation", "Kerberos", "IOKit"))
ABI = {**dict.fromkeys((SYSTEM, Z, RESOLV, FFI, CHARSET, UTIL, SERVICES, IOKIT), 1),
       ICONV: 7, CURL: 7, EXPAT: 7, FOUNDATION: 150, KERBEROS: 5, gmp.DARWIN_LINK: 16}
BASE = {SERVICES, Z, ICONV, SYSTEM}
LOADS = {
    APP: {SYSTEM, ICONV, FFI, CHARSET, gmp.DARWIN_LINK},
    GMP: {SYSTEM},
    TOY: {SYSTEM, ICONV, RESOLV, UTIL, Z},
    SSH: {SYSTEM, KERBEROS, RESOLV, Z},
    SK: {SYSTEM, IOKIT, FOUNDATION, RESOLV, Z},
    **dict.fromkeys(GIT, BASE | {FOUNDATION}),
    **dict.fromkeys((*REMOTE, CORE + "git-http-push"), BASE | {CURL, EXPAT}),
    CORE + "git-http-fetch": BASE | {CURL},
    CORE + "git-sh-i18n--envsubst": BASE,
}
IMPORTS = {
    APP: {"_iconv": ICONV, "_ffi_call": FFI, "_locale_charset": CHARSET, "___gmpn_mul": gmp.DARWIN_LINK},
    SSH: {"_gss_init_sec_context": KERBEROS, "_gss_release_buffer": KERBEROS, "_inflate": Z},
    SK: {"_IOHIDDeviceOpen": IOKIT, "_IOHIDManagerCreate": IOKIT, "_CFRelease": FOUNDATION},
    **dict.fromkeys(GIT, {"_inflate": Z, "_iconv_open": ICONV}),
}
for helper in HTTP:
    IMPORTS[helper] = dict.fromkeys(("_curl_easy_init", "_curl_easy_setopt", "_curl_global_sslset"), CURL)
IMPORTS[CORE + "git-http-push"]["_XML_ParserCreate"] = EXPAT
CRYPTO = {"_EVP_PKEY_new", "_EVP_DigestInit_ex", "_OPENSSL_init_crypto"}
STATIC = {SSH: CRYPTO | {"_ssh_gssapi_init_ctx", "_pkcs11_init", "_sshsk_sign"},
          SK: CRYPTO | {"_ssh_sk_sign", "_sshsk_sign", "_fido_init", "_fido_dev_open", "_cbor_load"}}

# Require the reviewed system interface in addition to two-level binding.
GMP_OS = set("""
__DefaultRuneLocale ___chkstk_darwin ___maskrune ___memset_chk ___stack_chk_fail ___stack_chk_guard
___stderrp ___stdinp ___stdoutp _abort _bzero _ferror _fgetc _fprintf _fputc _fread _free _fscanf
_fwrite _getc _malloc _memcpy _memset _nl_langinfo _printf _putc _putchar _puts _raise _realloc
_snprintf _sscanf _strchr _strlen _strtol _ungetc _vfprintf _vsnprintf _vsprintf dyld_stub_binder
""".split())


def _string(data, offset):
    end = data.find(b"\0", offset)
    need(end >= offset, "unterminated Mach-O string")
    return data[offset:end]


def _version(number):
    return f"{number >> 16}.{number >> 8 & 255}.{number & 255}"


def _dylib(block):
    start, _, current, compatibility = struct.unpack_from("<4I", block, 8)
    name = _string(block, start).decode("ascii")
    need(start == 24 and not any(block[start + len(name):]), "ambiguous dylib path")
    need(name in ABI and compatibility == ABI[name] << 16 and current >= compatibility,
         "unknown dylib or incompatible version")
    if name == gmp.DARWIN_LINK:
        need(current == compatibility, "wrong private GMP version")
    return name, {"current": _version(current), "compatibility": _version(compatibility)}


def _commands(data, name):
    library = name == GMP
    table = None
    magic, cpu, subtype, kind, count, size, flags, reserved = struct.unpack_from("<8I", data)
    need((magic, cpu, subtype, reserved) == (0xfeedfacf, 0x100000c, 0, 0), "expected thin ARM64 Mach-O")
    need(kind == (6 if library else 2) and flags & 4 and not flags & 0x100, "wrong image kind or forced flat lookup")
    two_level = bool(flags & 0x80)
    need(two_level and flags & 1 and (library or flags & 0x200000),
         "expected two-level image without unresolved imports")
    need(0 < count <= 128 and 32 + size <= len(data), "invalid load command table")
    # Exclude LC_RPATH, weak, upward, re-export, lazy and environment
    # commands by accepting only the native linkers' known command set.
    allowed = {0x19, 2, 0xb, 0xc, 0xd, 0xe, 0x1b, 0x1d, 0x26, 0x29, 0x2a, 0x32,
               0x80000022, 0x80000028, 0x80000033, 0x80000034}
    commands, loads, sections, segments = {}, {}, [], {}
    offset = 32
    for _ in range(count):
        tag, length = struct.unpack_from("<II", data, offset)
        need(tag in allowed and length >= 8 and length % 8 == 0 and offset + length <= 32 + size,
             "unsupported or malformed Mach-O load command")
        block = data[offset:offset + length]
        offset += length
        if tag == 0xc:  # LC_LOAD_DYLIB only
            dep, versions = _dylib(block)
            need(dep not in loads, "duplicate Mach-O dependency")
            loads[dep] = versions
        elif tag == 0x19:  # LC_SEGMENT_64
            segment = block[8:24].rstrip(b"\0")
            vm, span, start, length, _, prot, nsects = struct.unpack_from("<4Q3I", block, 24)
            need(segment not in segments and len(block) == 72 + 80 * nsects and start + length <= len(data)
                 and length <= span and prot & 6 != 6, "invalid Mach-O segment")
            segments[segment] = (start, length, prot)
            for i in range(nsects):
                section, owner, addr, length = struct.unpack_from("<16s16sQQ", block, 72 + 80 * i)
                need(owner.rstrip(b"\0") == segment and vm <= addr <= addr + length <= vm + span,
                     "invalid Mach-O section")
                sections.append((segment, section.rstrip(b"\0"), addr, addr + length))
                if section.rstrip(b"\0") == gmp_table.SECTION:
                    pos, align, _, nreloc, attributes = struct.unpack_from("<5I", block, 72 + 80 * i + 48)
                    need(name == APP and table is None and segment == gmp_table.SEGMENT and
                         align >= 3 and not nreloc and not attributes and pos == start + addr - vm
                         and pos + length <= start + segments[segment][1] and addr % 8 == 0
                         and data[pos:pos + length] == bytes(length), "invalid private GMP pointer table")
                    table = len(segments) - 1, addr - vm, length
        else:
            need(tag not in commands, "duplicate Mach-O command")
            commands[tag] = block
    need(offset == 32 + size and {2, 0xb, 0x1d, 0x32} <= commands.keys()
         and b"__TEXT" in segments and b"__LINKEDIT" in segments, "incomplete Mach-O metadata")
    need(set(loads) == LOADS[name], "wrong required Mach-O dependencies")
    start, length, prot = segments[b"__TEXT"]
    need(start == 0 and prot == 5 and length >= offset, "invalid Mach-O text segment")
    if library:
        need(0xd in commands and 0xe not in commands and 0x80000028 not in commands
             and _dylib(commands[0xd])[0] == gmp.DARWIN_LINK, "wrong private dylib ID")
    else:
        need(0xd not in commands and 0xe in commands and 0x80000028 in commands
             and commands[0xe][8:12] == b"\x0c\0\0\0" and commands[0xe][12:].rstrip(b"\0") == DYLD.encode(),
             "wrong Mach-O loader")
        entry, = struct.unpack_from("<Q", commands[0x80000028], 8)
        need(offset <= entry < length, "invalid entry point")
    system, minimum, sdk, tools = struct.unpack_from("<4I", commands[0x32], 8)
    need(system == 1 and 11 << 16 <= minimum <= sdk and len(commands[0x32]) == 24 + 8 * tools,
         "unexpected macOS platform, deployment target or SDK")
    info = dict(kind="dylib" if library else "executable", minos=_version(minimum), sdk=_version(sdk),
                binding_format="classic" if 0x80000022 in commands else "chained",
                two_level=two_level, needed=list(loads), versions=loads,
                install_name=gmp.DARWIN_LINK if library else None)
    if name == APP:
        need(table is not None and info["binding_format"] == "classic", "missing ordinary GMP references")
        info["table"] = table
    return info, commands, sections, segments


def _uleb(blob, at):
    value = 0
    for shift in range(0, 64, 7):
        need(0 <= at < len(blob), "truncated dyld integer")
        byte = blob[at]
        at += 1
        need(shift < 63 or byte <= 1, "dyld integer overflow")
        value |= (byte & 127) << shift
        if not byte & 128:
            need(not shift or byte, "noncanonical dyld integer")
            return value, at
    raise ValueError("invalid dyld integer")


def _classic(blob, lazy, segments, positions=None):
    """Check each pointer bind in dyld's ordinary and lazy opcode streams."""
    at, ordinal, symbol, addend = 0, None, None, 0
    address, limit = 0, 0
    need(not blob or blob[-1] == 0, "unterminated dyld binding stream")
    while at < len(blob):
        opcode, arg = blob[at] >> 4, blob[at] & 15
        at += 1
        if opcode == 0:
            need(not arg and (lazy or not any(blob[at:])), "bad dyld binding terminator")
            ordinal, symbol, addend = None, None, 0
            address, limit = 0, 0
        elif opcode == 1:
            ordinal = arg
        elif opcode == 2:
            ordinal, at = _uleb(blob, at)
        elif opcode == 3:
            ordinal = arg - 16 if arg else 0
        elif opcode == 4:
            need(arg == 0, "weak dyld binding")
            symbol = _string(blob, at).decode("ascii")
            at += len(symbol) + 1
        elif opcode == 5:
            need(arg == 1, "unexpected dyld bind type")
        elif opcode == 6:
            # SLEB128. Only the canonical zero addend is supported here.
            need(at < len(blob) and blob[at] == 0, "unsupported dyld addend")
            at += 1
        elif opcode == 7:
            need(arg < len(segments), "invalid dyld segment index")
            segment = arg
            _, limit, prot = segments[arg]
            need(prot & 2, "dyld binding to non-data segment")
            address, at = _uleb(blob, at)
            need(address < limit, "dyld address outside segment")
        elif opcode == 8:
            delta, at = _uleb(blob, at)
            # Some classic streams encode a backwards ADD_ADDR movement as
            # the full 64-bit complement. Only this delta can be negative.
            if delta >= 1 << 63:
                delta -= 1 << 64
            address += delta
            need(0 <= address < limit, "dyld advance outside segment")
        elif opcode in (9, 10, 11, 12):
            count, skip = 1, 8 * arg if opcode == 11 else 0
            if opcode == 12:
                count, at = _uleb(blob, at)
            if opcode in (10, 12):
                skip, at = _uleb(blob, at)
            need(symbol and ordinal is not None and 0 < count <= limit // 8 and
                 skip <= limit and address + (count - 1) * (8 + skip) + 8 <= limit,
                 "incomplete or out-of-range dyld binding")
            for _ in range(count):
                if positions is not None:
                    positions.append((segment, address, symbol, ordinal, addend))
                yield symbol, ordinal, addend
                address += 8 + skip
        else:
            raise ValueError("unknown dyld bind operation")


def _chained(blob):
    version, starts, table, strings, count, form, compressed = struct.unpack_from("<7I", blob)
    stride = {1: 4, 2: 8, 3: 16}.get(form)
    need(version == compressed == 0 and stride and 28 <= starts < table
         and table + stride * count <= strings < len(blob), "invalid chained import table")
    for at in range(table, table + count * stride, stride):
        if form == 3:
            bits, addend = struct.unpack_from("<QQ", blob, at)
            ordinal = bits & 0xffff
            ordinal -= 0x10000 if ordinal > 0xfff0 else 0
            need(not bits & 0xffff0000, "weak or reserved chained import")
            offset = bits >> 32
        else:
            bits, = struct.unpack_from("<I", blob, at)
            ordinal = bits & 255
            ordinal -= 256 if ordinal > 240 else 0
            need(not bits & 256, "weak chained import")
            offset = bits >> 9
            addend = struct.unpack_from("<I", blob, at + 4)[0] if form == 2 else 0
        yield _string(blob, strings + offset).decode("ascii"), ordinal, addend


def _fixups(blob, segments, data, count):
    """Follow actual ARM64 userland chains and account for every import."""
    starts, table = struct.unpack_from("<II", blob, 4)
    n, = struct.unpack_from("<I", blob, starts)
    need(n == len(segments) and starts + 4 + 4 * n <= table, "invalid dyld segment count")
    used = set()
    for i, (start, length, prot) in enumerate(segments):
        relative, = struct.unpack_from("<I", blob, starts + 4 + 4 * i)
        if not relative:
            continue
        at = starts + relative
        size, page, fmt, base, maximum, pages = struct.unpack_from("<IHHQIH", blob, at)
        need(prot & 2 and fmt in (2, 6) and page in (4096, 16384) and not maximum and base == start
             and at + 22 + 2 * pages <= at + size <= table, "unexpected dyld fixup layout")
        for index in range(pages):
            offset, = struct.unpack_from("<H", blob, at + 22 + 2 * index)
            if offset == 0xffff:
                continue
            while True:
                pos = page * index + offset
                need(offset + 8 <= page and pos + 8 <= length, "fixup outside its data page")
                pointer, = struct.unpack_from("<Q", data, start + pos)
                if pointer >> 63:
                    need(not (pointer >> 24) & 0x7ffffff, "unexpected chained import addend or flags")
                    used.add(pointer & 0xffffff)
                delta = (pointer >> 51) & 0xfff
                if not delta:
                    break
                offset += 4 * delta
    need(used == set(range(count)), "unbound or invalid chained import")


def _dyld(commands, read, segments, data, dashboard=None):
    classic, chained, exports = 0x80000022, 0x80000034, 0x80000033
    need((commands.keys() & {classic, chained, exports}) in ({classic}, {chained, exports}),
         "missing or ambiguous dyld metadata")
    if classic in commands:
        pairs = list(struct.iter_unpack("<II", commands[classic][8:]))
        need(len(pairs) == 5 and pairs[2] == (0, 0), "unexpected weak binding stream")
        ordinary, lazy = [], []
        records = [*_classic(read(*pairs[1]), False, segments, ordinary),
                   *_classic(read(*pairs[3]), True, segments, lazy)]
        if dashboard is not None:
            owner = dashboard["needed"].index(gmp.DARWIN_LINK) + 1
            gmp_table.coverage(dashboard["table"], owner, ordinary, lazy)
            dashboard["gmp_slots"] = {
                kind: [row for row in rows if row[2].startswith("___gmp")]
                for kind, rows in (("ordinary", ordinary), ("lazy", lazy))
            }
        return records, read(*pairs[4])
    blob = read(*struct.unpack("<II", commands[chained][8:]))
    records = list(_chained(blob))
    _fixups(blob, segments, data, len(records))
    return records, read(*struct.unpack("<II", commands[exports][8:]))


def _export(trie, symbol):
    """Resolve a private export in dyld's trie. No re-export or resolver."""
    remaining = symbol.encode("ascii")
    offset = 0
    while True:
        size, pos = _uleb(trie, offset)
        if not remaining:
            need(size and trie[pos] == 0, "missing or indirect private export")
            address, end = _uleb(trie, pos + 1)
            need(end == pos + size, "unexpected private export")
            return address
        pos += size
        matches = []
        children = trie[pos]
        pos += 1
        for _ in range(children):
            label = _string(trie, pos)
            dest, pos = _uleb(trie, pos + len(label) + 1)
            if label and remaining.startswith(label):
                matches.append((remaining[len(label):], dest))
        need(len(matches) == 1, "missing or ambiguous private export")
        remaining, offset = matches[0]


def _provider(name, info, symbol, ordinal):
    need(1 <= ordinal <= len(info["needed"]), "deferred or invalid two-level provider")
    owner = info["needed"][ordinal - 1]
    need((owner == gmp.DARWIN_LINK) == symbol.startswith("___gmp"), "wrong private GMP ownership")
    for prefix, provider in (("_curl_", CURL), ("_gss_", KERBEROS), ("_IOHID", IOKIT), ("_XML_", EXPAT)):
        if symbol.startswith(prefix):
            need(owner == provider, "wrong Mach-O capability provider")
    return owner


def _symbols(name, info, commands, sections, read, records):
    offset, count, strings, size = struct.unpack("<4I", commands[2][8:])
    table, pool = read(offset, count * 16), read(strings, size)
    first, number = struct.unpack_from("<II", commands[0xb], 24)
    need(first + number == count and number > 0, "invalid undefined symbol range")
    imported, static, exports = {}, set(), {}
    required = IMPORTS.get(name, {})
    internal = STATIC.get(name, set())
    for index, row in enumerate(struct.iter_unpack("<IBBHQ", table)):
        start, kind, section, desc, value = row
        raw = _string(pool, start)
        if index >= first:
            symbol = raw.decode("ascii")
            need(kind == 1 and not section and not value and not desc & 0xc0 and symbol and symbol not in imported,
                 "weak or ambiguous Mach-O import")
            imported[symbol] = _provider(name, info, symbol, desc >> 8)
            continue
        if kind & 0xe0:  # debugging record
            continue
        symbol = raw.decode("utf-8", "surrogateescape")
        need(kind & 0xe != 0, "undeclared Mach-O import")
        if name in (APP, GMP):
            need(symbol not in GMP_OS, "competing system symbol")
        if symbol.startswith("___gmp") or symbol in required:
            need(name == GMP and symbol.startswith("___gmp"), "competing capability definition")
        if symbol.startswith(("_EVP_", "_OPENSSL_", "_SSL_")):
            need(name in STATIC, "unexpected crypto definition")
        if symbol in internal or (name == GMP and symbol.startswith("___gmp") and kind & 1):
            need(kind == 0xf and not desc & 0x80 and 0 < section <= len(sections),
                 "wrong Mach-O definition")
            segment, label, addr, end = sections[section - 1]
            need(addr <= value < end, "symbol outside its section")
            if symbol in internal:
                need((segment, label) == (b"__TEXT", b"__text") and symbol not in static, "bad static function")
                static.add(symbol)
            else:
                need(symbol not in exports, "duplicate GMP definition")
                exports[symbol] = value
    need(required.items() <= imported.items() and internal == static, "missing Mach-O capability symbol")
    if name == GMP:
        expected = GMP_OS if 0x80000022 in commands else GMP_OS - {"dyld_stub_binder"}
        need(imported.keys() == expected, "unreviewed GMP OS imports")
    seen = set()
    for symbol, ordinal, addend in records:
        provider = _provider(name, info, symbol, ordinal)
        need(imported.get(symbol) == provider, "dyld and symbol-table providers disagree")
        if symbol in required or provider == gmp.DARWIN_LINK:
            need(not addend, "offset capability binding")
        seen.add(symbol)
    need(seen == imported.keys(), "missing dyld import")
    info.update(bindings=imported, static=sorted(static))
    return exports


def _inspect(data, name):
    info, commands, sections, segments = _commands(data, name)
    start, length, prot = segments[b"__LINKEDIT"]
    need(prot == 1 and start + length == len(data), "invalid link-edit segment")

    def read(offset, size):
        if not (offset or size):
            return b""
        need(start <= offset <= offset + size <= len(data), "metadata outside link-edit segment")
        return data[offset:offset + size]

    signature = read(*struct.unpack("<II", commands[0x1d][8:]))
    need(signature.startswith(b"\xfa\xde\x0c\xc0"), "missing embedded signature")
    records, trie = _dyld(commands, read, list(segments.values()), data, info if name == APP else None)
    exports = _symbols(name, info, commands, sections, read, records)
    info["sha256"] = hashlib.sha256(data).hexdigest()
    info["metadata_sha256"] = hashlib.sha256(data[start:]).hexdigest()
    return info, exports, trie


def _layout(tree):
    need(isinstance(tree, Path) and tree.is_absolute() and tree.resolve(strict=True) == tree
         and tree.is_dir() and not tree.stat().st_mode & 0o022, "expected private absolute tree")
    files = set(identity.BINARIES) | set(TEXT) | {GMP}
    folders = {str(p) for name in files for p in Path(name).parents if str(p) != "."}
    found = set()

    def fail(error):
        raise error

    for base, directories, entries in os.walk(tree, onerror=fail):
        for item in directories + entries:
            path = Path(base) / item
            rel = str(path.relative_to(tree))
            st = path.lstat()
            inside = Path(rel).parts[0] in ("bin", "libexec", "lib")
            if item in directories:
                need(stat.S_ISDIR(st.st_mode) and (not inside or
                     (rel in folders and stat.S_IMODE(st.st_mode) == 0o755)), "unexpected runtime directory or link")
                continue
            need(stat.S_ISREG(st.st_mode) and st.st_nlink == 1, "unexpected link or special file")
            with path.open("rb") as stream:
                header = stream.read(10)
            if not inside or rel in TEXT:
                need(header[:4] not in MAGIC
                     and not item.endswith((".dylib", ".so", ".bundle")), "unaccounted runtime image")
            if inside:
                need(rel in files and stat.S_IMODE(st.st_mode) == TEXT.get(rel, 0o755)
                     and 0 < st.st_size <= 512 << 20, "unexpected runtime file or mode")
                need(rel not in identity.SCRIPTS or header == b"#!/bin/sh\n", "unexpected script interpreter")
                found.add(rel)
    need(found == files and set(LOADS) == set(identity.BINARIES) | {GMP}, "incomplete Mach-O closure")


def _system_imports(bindings):
    # Only look up names in the already-loaded OS runtime. No call through
    # these pointers. dyld_stub_binder is the linker's assembly entry.
    system = ctypes.CDLL(SYSTEM)
    for symbol in bindings:
        if symbol != "dyld_stub_binder":
            need(symbol in GMP_OS and getattr(system, symbol[1:], None) is not None, "missing OS symbol for GMP")


def verify(tree: Path, target: str) -> dict:
    need(target == TARGET, "expected an Apple Silicon target")
    targets.check_host(target)
    _layout(tree)
    objects, owners = {}, {}
    floor = (0, 0, 0)
    for name in (*identity.BINARIES, GMP):
        path = tree / name
        if name != GMP:
            targets.check_header(path, target)
        try:
            info, definitions, trie = _inspect(path.read_bytes(), name)
            if name == GMP:
                _system_imports(info["bindings"])
                imports = sorted(s for s, owner in objects[APP]["bindings"].items() if owner == gmp.DARWIN_LINK)
                need(all(s in definitions and definitions[s] == _export(trie, s) for s in imports),
                     "missing or conflicting private GMP definition")
                need(imports == replacement.binding(tree, target), "independent GMP symbol check disagrees")
                info["required_exports"] = imports
        except (ValueError, struct.error, IndexError) as error:
            raise ValueError(f"{name}: {error}") from None
        group = GIT[0] if name in GIT else REMOTE[0] if name in REMOTE else name
        need(owners.setdefault(info["sha256"], group) == group, "duplicate Mach-O identity")
        objects[name] = info
        floor = max(floor, tuple(map(int, info["minos"].split("."))))
    for aliases in (GIT, REMOTE):
        need(len({objects[n]["sha256"] for n in aliases}) == 1, "inconsistent Git entry points")
    host = tuple(map(int, platform.mac_ver()[0].split(".")))
    need(host and floor <= host + (0, 0), "minimum OS exceeds this host")
    return dict(target=target, interpreter=DYLD, minos=".".join(map(str, floor)), objects=objects)
