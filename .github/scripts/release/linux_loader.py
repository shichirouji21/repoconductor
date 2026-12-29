"""Private ELF graph for verified Linux builds, without executing payloads.

The caller supplies stable, authenticated trees and tools. Only the named
glibc facilities use the system search path. The symbol-version maximum is
a floor, not a promise of compatibility with any particular distribution.
"""
import hashlib
import os
from pathlib import Path
import posixpath
import re
import shutil
import stat
import struct
import subprocess
import tempfile

import identity
import replacement
import targets

INTERP = {"linux-x64": "/lib64/ld-linux-x86-64.so.2",
          "linux-arm64": "/lib/ld-linux-aarch64.so.1"}
SYSTEM = frozenset("libc.so.6 libm.so.6 libdl.so.2 libpthread.so.0 librt.so.1 "
                   "libresolv.so.2 libutil.so.1".split())
APP = "bin/repoconductor"
SSH = "libexec/ssh/ssh"
SK = "libexec/ssh/ssh-sk-helper"
SPAKE = "lib/krb5/plugins/preauth/spake.so"
CORE = identity.CORE
GIT = tuple(CORE + s for s in ("git", "git-upload-pack", "git-upload-archive", "git-receive-pack"))
REMOTE = tuple(CORE + "git-remote-" + s for s in ("http", "https", "ftp", "ftps"))
HTTP = (*REMOTE, CORE + "git-http-fetch", CORE + "git-http-push")
TEXT = {**dict.fromkeys(identity.SCRIPTS, 0o755), CORE + "git-sh-setup": 0o644,
        CORE + "git-sh-i18n": 0o644}

# ABI names, not package versions. The resolver does not pick "the newest"
# or admit another ABI from the prefix or the build host.
KERBEROS = {"libgssapi_krb5.so.2", "libkrb5.so.3", "libkrb5support.so.0",
            "libk5crypto.so.3", "libcom_err.so.3", "libkeyutils.so.1"}
TLS = {"libgnutls.so.30", "libhogweed.so.6", "libnettle.so.8", "libgmp.so.10",
       "libtasn1.so.6", "libp11-kit.so.0", "libffi.so.8", "libidn2.so.0",
       "libunistring.so.5", "libz.so.1"}
PRIVATE = KERBEROS | TLS | {"libpsl.so.5", "libnghttp2.so.14", "libcurl.so.4",
                            "libexpat.so.1", "libudev.so.1"}
DIRECT = {
    APP: {"libgmp.so.10"},
    SSH: {"libgssapi_krb5.so.2", "libz.so.1"},
    SK: {"libudev.so.1"},
    SPAKE: {"libkrb5.so.3"},
    **dict.fromkeys(GIT, {"libz.so.1"}),
    **dict.fromkeys(HTTP, {"libcurl.so.4"}),
    CORE + "git-http-push": {"libcurl.so.4", "libexpat.so.1"},
    "lib/libcurl.so.4": {"libgnutls.so.30", "libgssapi_krb5.so.2", "libnghttp2.so.14",
                         "libpsl.so.5", "libidn2.so.0", "libz.so.1"},
    "lib/libgnutls.so.30": TLS - {"libgnutls.so.30", "libffi.so.8"},
    "lib/libp11-kit.so.0": {"libffi.so.8"},
    "lib/libhogweed.so.6": {"libnettle.so.8", "libgmp.so.10"},
    "lib/libpsl.so.5": {"libidn2.so.0", "libunistring.so.5"},
    "lib/libidn2.so.0": {"libunistring.so.5"},
    "lib/libgssapi_krb5.so.2": {"libkrb5.so.3"},
    "lib/libkrb5.so.3": {"libk5crypto.so.3", "libcom_err.so.3", "libkrb5support.so.0",
                         "libkeyutils.so.1"},
}
# Require strong imports and corresponding dynamic definitions. The static
# archives in the SSH programs also need surviving code, not just flags.
IMPORTS = {
    SSH: {"gss_init_sec_context": "libgssapi_krb5.so.2"},
    SK: {"udev_enumerate_new": "libudev.so.1", "udev_device_get_devnode": "libudev.so.1"},
    "lib/libcurl.so.4": {"gnutls_init": "libgnutls.so.30", "psl_latest": "libpsl.so.5",
                         "gss_init_sec_context": "libgssapi_krb5.so.2"},
    "lib/libgnutls.so.30": {"p11_kit_modules_load": "libp11-kit.so.0"},
    "lib/libkrb5.so.3": {"keyctl_get_persistent": "libkeyutils.so.1", "add_key": "libkeyutils.so.1"},
}
CRYPTO = {"EVP_PKEY_new", "EVP_DigestInit_ex", "OPENSSL_init_crypto"}
STATIC = {SSH: CRYPTO | {"pkcs11_init", "sshsk_sign"},
          SK: CRYPTO | {"fido_init", "fido_dev_open", "cbor_load", "sshsk_sign"}}
EXPORTS = {SPAKE: {"clpreauth_spake_initvt"}}
for _imports in IMPORTS.values():
    for _symbol, _provider in _imports.items():
        EXPORTS.setdefault("lib/" + _provider, set()).add(_symbol)


def _need(condition, reason):
    if not condition:
        raise ValueError(reason)


def _run(*args):
    result = subprocess.run(args, stdin=subprocess.DEVNULL, capture_output=True,
                            env={"PATH": "/usr/bin:/bin", "LC_ALL": "C"},
                            check=True, timeout=60)
    _need(not result.stderr, f"unexpected diagnostic from {Path(args[0]).name}")
    return result.stdout.decode("utf-8", "strict")


def _header(data, name, target):
    """Read the actual loader view, independently of readelf's section tables."""
    def check(ok, what):
        _need(ok, f"{what}: {name}")

    check(len(data) >= 64 and data[:7] == b"\x7fELF\x02\x01\x01" and data[7] in (0, 3)
          and not any(data[8:16]), "wrong ELF class, byte order or ABI")
    kind, cpu, version, entry, offset, _, flags, size, stride, count = struct.unpack_from(
        "<HHIQQQIHHH", data, 16)
    check(cpu == (62 if target == "linux-x64" else 183), "wrong ELF machine")
    program = name in identity.BINARIES
    check(version == 1 and not flags and size == 64 and stride == 56 and 0 < count <= 256
          and 64 <= offset <= len(data) - count * stride, "invalid ELF program headers")
    check((kind in (2, 3) and entry) if program else (kind == 3 and not entry), "wrong ELF type")
    loads, dynamic, interp, stack = [], [], [], []
    for i in range(count):
        tag, perms, off, addr, _, length, memory, align = struct.unpack_from(
            "<IIQQQQQQ", data, offset + i * stride)
        check(off + length <= len(data), "truncated ELF segment")
        if tag == 1:
            check(length <= memory and perms & 3 != 3 and not (align & (align - 1))
                  and (align < 2 or (off - addr) % align == 0), "invalid load segment")
            loads.append((addr, off, length, perms))
        elif tag == 2:
            dynamic.append((addr, off, length))
        elif tag == 3:
            interp.append(data[off:off + length])
        elif tag == 0x6474e551:
            stack.append(perms)
    check(interp == ([INTERP[target].encode() + b"\0"] if program else []), "wrong ELF interpreter")
    check(len(stack) == 1 and not stack[0] & 1, "missing or executable stack declaration")
    check(not program or any(a <= entry < a + n and p & 1 for a, _, n, p in loads),
          "invalid entry point")

    def mapped(address, length):
        matches = [off + address - a for a, off, n, _ in loads
                   if a <= address and address + length <= a + n]
        check(len(matches) == 1, "ambiguous or unmapped ELF table")
        return matches[0]

    check(len(dynamic) == 1, "missing or repeated dynamic segment")
    addr, start, length = dynamic[0]
    check(0 < length <= 65536 and length % 16 == 0 and mapped(addr, length) == start,
          "invalid dynamic table")
    # Reject filters, auxiliary libraries, audit hooks, text relocations,
    # conditional loads, and unknown loader instructions.
    allowed = (set(range(1, 38)) - {22}) | {
        0x6ffffef5, 0x6ffffff0, 0x6ffffff9, 0x6ffffffa, 0x6ffffffb,
        0x6ffffffc, 0x6ffffffd, 0x6ffffffe, 0x6fffffff,
    }
    if cpu == 183:
        allowed.update((0x70000001, 0x70000003, 0x70000005))
    tags, needed = {}, []
    for pos in range(start, start + length, 16):
        tag, value = struct.unpack_from("<QQ", data, pos)
        if tag == 0:
            break
        check(tag in allowed and tag not in tags, "unknown or repeated dynamic tag")
        if tag == 1:
            needed.append(value)
        else:
            tags[tag] = value
    else:
        raise ValueError(f"unterminated dynamic table: {name}")
    # ORIGIN, BIND_NOW, STATIC_TLS, NODELETE and PIE only.
    check(not tags.get(30, 0) & ~0x19 and
          not tags.get(0x6ffffffb, 0) & ~(0x89 | (0x08000000 if program else 0)),
          "unsupported dynamic flags")
    check({5, 6, 10, 11} <= tags.keys() and tags[11] == 24 and tags[10] > 0,
          "missing dynamic strings or symbols")
    strings = mapped(tags[5], tags[10])

    def string(index):
        end = data.find(b"\0", strings + index, strings + tags[10])
        check(end > strings + index and end - strings - index <= 1024, "invalid dynamic string")
        return data[strings + index:end].decode("ascii")

    names = [string(i) for i in needed]
    soname = string(tags[14]) if 14 in tags else None
    if name == SPAKE:
        check(soname in (None, "spake.so"), "wrong SPAKE identity")
    else:
        check(soname == (None if program else Path(name).name), "wrong SONAME")
    check(len(names) == len(set(names)) and names, "missing or duplicate NEEDED")
    check((0x6ffffffe in tags) == (0x6fffffff in tags), "incomplete version metadata")
    return names, soname, (15 in tags or 29 in tags), tags.get(0x6fffffff, 0)


def _versions(text, count, needed, name):
    """Cross-check GNU version requirements and compute a numeric ABI floor."""
    floor, versions, files, exports = (), {}, {}, set()
    remaining = 0
    for line in text.splitlines():
        provider = re.fullmatch(r"\s*(?:0x)?[0-9a-f]+:\s+Version: 1\s+File: (\S+)\s+Cnt: (\d+)\s*", line)
        requirement = re.fullmatch(
            r"\s*(?:0x)?[0-9a-f]+:\s+Name: (\S+)\s+Flags: (\S+)\s+Version: (\d+)\s*", line)
        definition = re.search(r":\s+Rev: 1\s+Flags: .* Index:\s+\d+\s+Cnt: \d+\s+Name: (\S+)", line)
        if provider:
            owner = provider[1]
            # Retain exact vn_file spellings. Accept only the unique NEEDED
            # string or the independently checked SONAME. In particular,
            # matching a basename of an arbitrary path is insufficient.
            base = posixpath.basename(owner)
            matches = [dep for dep in needed if owner in (dep, posixpath.basename(dep))]
            _need(not remaining and len(matches) == 1 and base not in versions,
                  f"unexpected version provider: {name} {owner}")
            files[base] = owner
            remaining = int(provider[2])
            _need(remaining > 0, "empty version requirement")
            versions[base] = []
        elif requirement:
            symbol = requirement[1]
            _need(remaining and requirement[2] == "none" and symbol not in versions[base],
                  f"weak or ambiguous version requirement: {name}")
            remaining -= 1
            versions[base].append(symbol)
            if base not in PRIVATE:
                if symbol == "GLIBC_ABI_DT_RELR":
                    level = (2, 36)
                else:
                    _need(re.fullmatch(r"GLIBC_2\.\d+(?:\.\d+)?", symbol),
                          f"unsupported glibc ABI: {name}")
                    level = tuple(map(int, symbol[6:].split(".")))
                floor = max(floor, level)
        elif definition:
            exports.add(definition[1])
    _need(not remaining and len(versions) == count, f"incomplete version requirements: {name}")
    return floor, versions, files, exports


def _symbols(text, name):
    required = IMPORTS.get(name, {})
    defined = EXPORTS.get(name, set())
    static = STATIC.get(name, set())
    found, dynamic = {}, False
    for line in text.splitlines():
        if line.startswith("Symbol table "):
            dynamic = line.startswith("Symbol table '.dynsym'")
            continue
        fields = line.split()
        if len(fields) < 8 or not fields[0].endswith(":"):
            continue
        symbol, _, version = fields[7].partition("@")
        if name not in STATIC and (symbol in CRYPTO or symbol.startswith(("SSL_", "OPENSSL_", "EVP_"))):
            raise ValueError(f"unexpected OpenSSL symbol: {name}")
        if symbol in static and fields[6].isdigit() and fields[3] == "FUNC" and fields[4] in ("LOCAL", "GLOBAL"):
            found[symbol] = ""
        if dynamic and (symbol in required or symbol in defined):
            _need(fields[3:6] == ["FUNC", "GLOBAL", "DEFAULT"]
                  and (fields[6] == "UND" and not version.startswith("@") if symbol in required
                       else re.fullmatch("[1-9][0-9]*", fields[6])),
                  f"wrong symbol binding: {name} {symbol}")
            if not version or symbol in required or version.startswith("@"):
                _need(symbol not in found, f"ambiguous symbol: {name} {symbol}")
                found[symbol] = version.lstrip("@")
    _need(set(found) == set(required) | defined | static, f"missing capability symbols: {name}")
    return found


def _inspect(path, name, target, bound):
    _need(0 < path.stat().st_size <= 512 << 20, f"invalid ELF size: {name}")
    data = path.read_bytes()
    needed, soname, search, count = _header(data, name, target)
    _need(not (bound and search), f"unexpected RPATH or RUNPATH: {name}")
    report = _run("/usr/bin/readelf", "-W", "-d", "-V",
                  "--syms", path)
    _need(re.findall(r"\(NEEDED\)[^\n]*?\[([^\]]*)\]", report) == needed and
          re.findall(r"\(SONAME\)[^\n]*?\[([^\]]*)\]", report) == ([] if not soname else [soname]),
          f"readelf disagrees with load segments: {name}")
    floor, versions, version_files, exports = _versions(report, count, needed, name)
    if name in identity.BINARIES:
        _need("libc.so.6" in versions, f"missing glibc ABI requirements: {name}")
    # These are corroborating build markers. Only the native trial can
    # establish actual resolution after relocation, including dlopen.
    multiarch = "/usr/lib/" + targets.TARGETS[target].machine + "-linux-gnu"
    defaults = {
        "lib/libkrb5.so.3": ("$ORIGIN/krb5/plugins", "$ORIGIN/krb5/plugins/libkrb5",
                             "$ORIGIN/krb5/plugins/authdata", "/etc/krb5.conf"),
        "lib/libgssapi_krb5.so.2": ("/etc/gss/mech", "GSS_MECH_CONFIG", multiarch + "/gss/"),
        "lib/libp11-kit.so.0": ("/etc/pkcs11/modules", "/usr/share/p11-kit/modules",
                               "~/.config/pkcs11/modules", "P11_MODULE_PATH", multiarch + "/pkcs11"),
    }.get(name, ())
    _need(all(s.encode() + b"\0" in data for s in defaults), f"missing module defaults: {name}")
    info = dict(sha256=hashlib.sha256(data).hexdigest(), needed=needed, soname=soname,
                glibc=".".join(map(str, floor)), versions=versions, version_files=version_files,
                defaults=list(defaults), symbols=_symbols(report, name))
    return info, exports, search, report


def _root(path):
    _need(isinstance(path, Path) and path.is_absolute() and path.resolve(strict=True) == path
          and path.is_dir() and not path.stat().st_mode & 0o022, "expected private absolute directory")


def _member(path, mode):
    info = path.lstat()
    _need(stat.S_ISREG(info.st_mode) and info.st_nlink == 1 and info.st_size
          and stat.S_IMODE(info.st_mode) == mode, f"invalid file or mode: {path.name}")


def _layout(tree, files):
    # Extra payloads cannot hide outside the runtime directories.
    def failed(error):
        raise error

    for base, directories, entries in os.walk(tree, onerror=failed):
        if Path(base) == tree:
            directories[:] = [d for d in directories if d not in ("bin", "libexec", "lib")]
        for directory in directories:
            _need(not (Path(base) / directory).is_symlink(), "linked payload directory")
        for filename in entries:
            path = Path(base) / filename
            _need(stat.S_ISREG(path.lstat().st_mode) and not re.search(r"\.so(?:\.|$)", filename),
                  "unexpected library or link outside runtime directories")
            with path.open("rb") as stream:
                _need(stream.read(4) != b"\x7fELF", "unaccounted ELF outside runtime directories")
    directories = {str(p) for f in files for p in Path(f).parents if str(p) != "."}
    for directory in sorted(directories):
        path = tree / directory
        _need(path.is_dir() and not path.is_symlink() and stat.S_IMODE(path.lstat().st_mode) == 0o755,
              f"invalid runtime directory: {directory}")
        expected = {p for p in directories | files if str(Path(p).parent) == directory}
        _need({str(p.relative_to(tree)) for p in path.iterdir()} == expected,
              f"missing or extra runtime member: {directory}")
    for name in sorted(files):
        path = tree / name
        _member(path, TEXT.get(name, 0o755))
        if name in TEXT:
            with path.open("rb") as stream:
                start = stream.readline(256)
            _need(not start.startswith(b"\x7fELF") and
                  (name not in identity.SCRIPTS or start == b"#!/bin/sh\n"),
                  f"unexpected script: {name}")


def _source(prefix, name):
    path = prefix / name
    _need(path.parent.resolve(strict=True) == path.parent, f"linked dependency directory: {name}")
    seen = set()
    while path.is_symlink():
        target = os.readlink(path)
        _need(name != SPAKE and re.fullmatch(r"[\w.+-]+", target) and target not in (".", "..")
              and target not in seen and len(seen) < 8, f"escaped or cyclic dependency: {name}")
        seen.add(target)
        path = path.with_name(target)
    _need(path.is_file() and path.stat().st_nlink == 1 and
          stat.S_IMODE(path.stat().st_mode) in (0o600, 0o700, 0o644, 0o755),
          f"missing or unsafe private input: {name}")
    return path


def _origin(name, soname):
    relative = posixpath.relpath("lib/" + soname, posixpath.dirname(name))
    return "$ORIGIN/" + relative


def _graph(tree, target, prefix=None):
    """Traverse only from explicit entry points, including the dlopen root."""
    bound = prefix is None
    system = SYSTEM | {posixpath.basename(INTERP[target])}
    reports = {}
    objects, definitions, files, patch, visiting = {}, {}, {}, {}, set()

    def visit(name):
        _need(name not in visiting, f"dependency cycle: {name}")
        if name in objects:
            return
        visiting.add(name)
        path = tree / name if bound or name in identity.BINARIES else _source(prefix, name)
        files[name] = path
        info, definitions[name], search, reports[name] = _inspect(path, name, target, bound)
        objects[name] = info
        args = ["--remove-rpath"] if search else []
        deps = set()
        for edge in info["needed"]:
            if edge in system:
                continue
            base = posixpath.basename(edge)
            _need(base in PRIVATE and base not in deps, f"unexpected private dependency: {name} {edge}")
            exact = _origin(name, base)
            _need(edge == (exact if bound else base), f"unbound or escaped dependency: {name} {edge}")
            deps.add(base)
            args.extend(["--replace-needed", base, exact])
            visit("lib/" + base)
        _need(DIRECT.get(name, set()) <= deps, f"missing required dependency: {name}")
        if name == APP:
            allowed = {"libgmp.so.10", "libffi.so.8"}
        elif name == SK:
            allowed = KERBEROS | {"libz.so.1", "libudev.so.1"}
        elif name == SSH or name == SPAKE or Path(name).name in KERBEROS:
            allowed = KERBEROS | {"libz.so.1"}
        elif name in HTTP or name == "lib/libcurl.so.4":
            allowed = PRIVATE - {"libudev.so.1"}
        elif Path(name).name in TLS or name == "lib/libpsl.so.5":
            allowed = TLS
        else:
            allowed = {"libz.so.1"}
        _need(deps <= allowed, f"wrong dependency family: {name}")
        patch[name] = args
        visiting.remove(name)

    for name in (*identity.BINARIES, SPAKE):
        visit(name)
    _need(set(objects) == set(identity.BINARIES) | {"lib/" + s for s in PRIVATE} | {SPAKE},
          "incomplete private library closure")
    for group in (GIT, REMOTE):
        _need(len({objects[p]["sha256"] for p in group}) == 1, "inconsistent Git entry points")
    owners = {}
    for name, info in objects.items():
        key = GIT[0] if name in GIT else REMOTE[0] if name in REMOTE else name
        _need(owners.setdefault(info["sha256"], key) == key, f"duplicate ELF identity: {name}")
        for provider, versions in info["versions"].items():
            if provider in PRIVATE:
                _need(set(versions) <= definitions["lib/" + provider], f"unavailable ABI: {provider}")
        for symbol, provider in IMPORTS.get(name, {}).items():
            imported = info["symbols"][symbol]
            _need(not imported or (imported in info["versions"].get(provider, ()) and
                                  objects["lib/" + provider]["symbols"][symbol] == imported),
                  f"mismatched import version: {name} {symbol}")
    checks = replacement.providers(reports, {n: o["needed"] for n, o in objects.items()}, IMPORTS)
    for name in objects:
        objects[name]["bindings"] = checks[name]
        objects[name]["metadata_sha256"] = hashlib.sha256(reports[name].encode()).hexdigest()
    levels = [tuple(map(int, obj["glibc"].split("."))) for obj in objects.values() if obj["glibc"]]
    _need(levels, "no glibc ABI requirements")
    graph = dict(target=target, interpreter=INTERP[target], glibc=".".join(map(str, max(levels))),
                 objects=objects, modules=[SPAKE])
    return graph, files, patch


def _check(tree, target):
    _need(type(target) is str and target in INTERP, "expected a Linux target")
    targets.check_host(target)
    _root(tree)


def verify(tree: Path, target: str) -> dict:
    _check(tree, target)
    _layout(tree, set(identity.BINARIES) | set(TEXT) | {"lib/" + s for s in PRIVATE} | {SPAKE})
    return _graph(tree, target)[0]


def stage(tree: Path, prefix: Path, target: str, patchelf: Path) -> dict:
    """Preflight the full graph and patch only copies. Never modify PREFIX."""
    _check(tree, target)
    _root(prefix)
    _need(not prefix.is_relative_to(tree) and not tree.is_relative_to(prefix), "overlapping runtime roots")
    _need(not os.path.lexists(tree / "lib"), "existing library tree")
    _layout(tree, set(identity.BINARIES) | set(TEXT))
    _need(patchelf.is_absolute() and patchelf.resolve(strict=True) == patchelf
          and not patchelf.is_relative_to(tree), "unbound patchelf")
    _member(patchelf, 0o755)
    before, files, patch = _graph(tree, target, prefix)
    _need(_run(patchelf, "--version") == "patchelf 0.19.3\n", "unexpected patchelf version")
    with tempfile.TemporaryDirectory(dir=tree) as scratch:
        copy = Path(scratch)
        for name, source in {**files, **{s: tree / s for s in TEXT}}.items():
            dest = copy / name
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(source, dest)
            dest.chmod(TEXT.get(name, 0o755))
            if patch.get(name):
                _run(patchelf, *patch[name], dest)
        for directory in copy.rglob("*"):
            if directory.is_dir():
                directory.chmod(0o755)
        after = verify(copy, target)
        for name, old in before["objects"].items():
            new = after["objects"][name]
            _need([posixpath.basename(x) for x in new["needed"]] == old["needed"]
                  and all(new[k] == old[k] for k in ("versions", "glibc", "soname", "symbols", "bindings")),
                  f"unexpected ELF changes: {name}")
        (copy / "lib").rename(tree / "lib")
        for name in identity.BINARIES:
            (copy / name).replace(tree / name)
    return after
