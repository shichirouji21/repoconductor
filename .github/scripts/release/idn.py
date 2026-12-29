"""Linux release builds and evidence for libidn2 and Kerberos.

Use only the caller's freshly verified private source roots. The probe
command is a separate step for the authenticated, relocated Linux tree.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import stat
import subprocess
import sys


# libidn2-2.3.8/lib/Makefile.am:27–45. tr46map_data.c is included by
# tr46map.c. Do not build gl/libgnu.la or the bundled unistring library.
UNITS = "idna lookup decode register bidi version error punycode free data tr46map tables context".split()
OBJECTS = [unit + ".o" for unit in UNITS]
HEADERS = "idn2.h bidi.h context.h data.h idna.h tables.h tr46map.h".split()
COMPILED = [unit + ".c" for unit in UNITS] + HEADERS + ["tr46map_data.c"]
TABLES = {
    "data.c": ["gendata.c", "Idna2008.txt"],
    "tr46map_data.c": ["gentr46map.c", "IdnaMappingTable.txt", "DerivedNormalizationProps.txt"],
}
# The two unistring/c-* sources are provenance comparisons for the gnulib
# routines already copied inside lookup.c. They do not enter the compiler.
INPUTS = [
    "configure.ac", "libidn2.pc.in", "gl/version-etc.h", "unistring/c-ctype.h",
    "unistring/c-strncasecmp.c", "lib/Makefile.am", "lib/idn2.h.in", "lib/idn2.map",
    *("lib/" + name for name in COMPILED),
    *("lib/" + name for group in TABLES.values() for name in group),
]
INPUT_DIGEST = "7f50fcd823c393f5627bf6fa42e5f95cd52ad4e1d95bb91fb16b135b023366b9"
VERSION_BEFORE = "8c9825b529827bb4d3e02318d9041b262aab1cba0dce7d2b5ea6112a81ce37f1"
VERSION_AFTER = "403053bd538314fa84a66dcfcbf763f5c0d8de802433c3b1c26372118eeb10ec"
COPIED = "17e2ab3cfb3652c56dd798cf68eb1041919d5fb6f2e6a96066fa5105a6debba1"
LOCALE_HEADER = "6cd34d2154c86a7b768e23d13994d5a6f940fb30ce3f3561ae55c094b89cb00d"
LIBRARY = "libidn2.so.0.4.0"  # configure.ac LT_CURRENT=4, LT_REVISION=0, LT_AGE=4
CONFIG = b"""/* RepoConductor Linux configuration, 2026-12-29. */
#define _GNU_SOURCE 1
#include <features.h>
#ifndef __GLIBC__
#error "glibc required"
#endif
#define IDN2_BUILDING 1
#define HAVE_VISIBILITY 1
#define HAVE_LIBUNISTRING 1
#define _GL_ATTRIBUTE_CONST G_GNUC_IDN2_ATTRIBUTE_CONST
"""
VERSIONS = {
    "IDN2_0.0.0": """idn2_check_version idn2_free idn2_lookup_u8 idn2_register_u8
        idn2_lookup_ul idn2_register_ul idn2_to_ascii_4i idn2_to_ascii_4z
        idn2_to_ascii_8z idn2_to_ascii_lz idn2_to_unicode_8z4z idn2_to_unicode_4z4z
        idn2_to_unicode_44i idn2_to_unicode_8z8z idn2_to_unicode_8zlz idn2_to_unicode_lzlz
        idn2_strerror idn2_strerror_name _idn2_punycode_encode _idn2_punycode_decode""".split(),
    "IDN2_2.1.0": ["idn2_to_ascii_4i2"],
    "IDN2_2.3.5": ["idn2_punycode_encode", "idn2_punycode_decode"],
}


def need(ok, reason):
    if not ok:
        raise ValueError(reason)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def regular(path):
    info = path.lstat()
    need(stat.S_ISREG(info.st_mode) and info.st_size and path.resolve() == path,
         f"unexpected input {path.name}")
    return path.read_bytes()


def write(path, data):
    with path.open("xb") as stream:
        stream.write(data)


def record(path, data):
    write(path, (json.dumps(data, sort_keys=True, indent=2) + "\n").encode())


def version_change(original):
    need(digest(original) == VERSION_BEFORE, "unexpected version.c")
    old = b"#include <version-etc.h>\t/* version_etc_copyright */"
    new = b"/* Modified for RepoConductor, 2026-12-29. Omit the unused version-etc declaration. */"
    changed = original.replace(old, new)
    need(original.count(old) == 1 and digest(changed) == VERSION_AFTER, "unexpected version.c change")
    return changed


def generated(template, substitutions):
    for field, value in substitutions.items():
        name = f"@{field}@".encode()
        need(template.count(name) == 1, f"unexpected template field {field}")
        template = template.replace(name, value.encode())
    need(not re.search(rb"@[A-Z_a-z]+@", template), "incomplete substitution")
    return template


def prepare(source, work, prefix):
    raw = {name: regular(source / name) for name in INPUTS}
    inputs = {name: digest(data) for name, data in raw.items()}
    need(digest(json.dumps(inputs, sort_keys=True).encode()) == INPUT_DIGEST, "wrong libidn2 inputs")
    copied = b"".join(raw["lib/lookup.c"].splitlines(keepends=True)[44:99])
    need(digest(copied) == COPIED, "unexpected copied routines in lookup.c")
    header = generated(raw["lib/idn2.h.in"], dict(
        VERSION="2.3.8", NUMBER_VERSION="0x02030008", MAJOR_VERSION="2",
        MINOR_VERSION="3", PATCH_VERSION="8"))
    need(header == raw["lib/idn2.h"], "libidn2 header differs from the release")
    pc = generated(raw["libidn2.pc.in"], dict(
        prefix=str(prefix), exec_prefix="${prefix}", includedir="${prefix}/include",
        libdir="${prefix}/lib", PACKAGE_VERSION="2.3.8", LTLIBICONV="", LTLIBUNISTRING="-lunistring"))
    work.mkdir(mode=0o700)
    for name in COMPILED + ["idn2.map"]:
        data = raw["lib/" + name]
        if name == "version.c":
            data = version_change(data)
        write(work / name, header if name == "idn2.h" else data)
    write(work / "config.h", CONFIG)
    write(work / "libidn2.pc", pc)
    record(work / "inputs.json", dict(
        sources=inputs, version_c_after=VERSION_AFTER, config_h=digest(CONFIG), idn2_h=digest(header),
        pkgconfig=digest(pc), unicode="15.1.0", shipped_tables=TABLES,
        copied={"lib/lookup.c:45-99": COPIED, "routines": ["c_tolower", "c_strncasecmp"],
                "comparisons": ["unistring/c-ctype.h", "unistring/c-strncasecmp.c"]}))


def check_headers(work, include):
    """Use compiler -MD records, including headers resolved as system headers."""
    selected = {}
    local = set(COMPILED) | {"config.h"}
    unicode = {"uniconv.h", "unictype.h", "uninorm.h", "unistr.h", "unitypes.h",
               "unistring/localcharset.h"}
    for unit in UNITS:
        deps = regular(work / (unit + ".d")).decode().replace("\\\n", " ").split()
        names = {Path(p).name for p in deps[1:]}
        need(deps[0] == unit + ".o:" and unit + ".c" in names and "config.h" in names,
             "wrong libidn2 dependency record")
        need(("tr46map_data.c" in names) == (unit == "tr46map"), "wrong Unicode table selection")
        for item in deps[1:]:
            path = (work / item).resolve(strict=True)
            if path.parent == work and path.name in local:
                continue
            if path.is_relative_to(include):
                rel = str(path.relative_to(include))
                need(rel in unicode or (rel.startswith("unistring/") and rel.endswith(".h")),
                     "unexpected private header")
                selected[rel] = digest(regular(path))
            else:
                need((path.is_relative_to("/usr/include") or path.is_relative_to("/usr/lib/gcc"))
                     and path.name not in unicode | {"version-etc.h"}
                     and not {"gl", "unistring"}.intersection(path.parts), f"unreviewed header {item}")
    need(unicode <= selected.keys(), "missing private Unicode headers")
    need(selected["unistring/localcharset.h"] == LOCALE_HEADER, "unexpected locale header")
    return selected


def link_map(text, provider):
    """GNU ld map, including the archive-member section before the LOAD list."""
    need("Linker script and memory map" in text, "missing GNU link map")
    need(not re.search(r"libgnu\.(?:a|la)\b|\.a\([^)]*\)|(?:^|/)gl/|(?:^|/)unistring/", text, re.M),
         "unreviewed archive member or convenience code")
    loads = re.findall(r"^LOAD (\S+)[ \t]*$", text, re.M)
    need(len(loads) == len(re.findall(r"^LOAD\b", text, re.M)), "malformed linker LOAD")
    contributors = set(re.findall(r"0x[0-9a-f]+[ \t]+0x[0-9a-f]+[ \t]+(\S+\.o)[ \t]*$", text, re.M))
    need(contributors <= set(loads), "unaccounted object in link map")
    objects = []
    for path in loads:
        if path in OBJECTS:
            objects.append(path)
        elif path == str(provider):
            continue
        else:
            need(os.path.normpath(path).startswith(("/usr/lib/", "/lib/", "/lib64/"))
                 and re.fullmatch(r"(?:crti|crtn|crtbeginS|crtendS)\.o|"
                                  r"(?:libc(?:_nonshared)?|libgcc(?:_s)?|ld-linux-[a-zA-Z0-9_-]+)"
                                  r"\.(?:a|so(?:\.\d+)*)", Path(path).name),
                 f"unexpected link input {path}")
    need(objects == OBJECTS and loads.count(str(provider)) == 1, "incorrect libidn2 object or provider list")
    return loads


def audit_map(text, provider):
    loads = link_map(text, provider)
    # Challenge the actual map in memory. An extracted member can appear in
    # a section contribution even if no LOAD line mentions the member.
    negative = text + "\n .text 0x100 0x20 ../gl/.libs/libgnu.a(version-etc.o)\n"
    try:
        link_map(negative, provider)
    except ValueError as error:
        need(str(error) == "unreviewed archive member or convenience code", "wrong map diagnostic")
    else:
        raise ValueError("unwanted libgnu contribution accepted")
    return loads


def check_abi(text, *, bound=False):
    imports, exports = set(), []
    needed = re.findall(r"\(NEEDED\).*?\[([^]]+)\]", text)
    expected = "$ORIGIN/libunistring.so.5" if bound else "libunistring.so.5"
    need(sorted(needed) == sorted([expected, "libc.so.6"]) and
         re.findall(r"\(SONAME\).*?\[([^]]+)\]", text) == ["libidn2.so.0"] and
         not re.search(r"\((?:RPATH|RUNPATH|AUXILIARY|FILTER|AUDIT|DEPAUDIT)\)", text),
         "unexpected libidn2 loader settings")
    for line in text.splitlines():
        fields = line.split()
        if len(fields) < 8 or not re.fullmatch(r"\d+:", fields[0]):
            continue
        name = fields[7]
        if fields[6] == "UND":
            if fields[3:6] == ["FUNC", "GLOBAL", "DEFAULT"]:
                imports.add(name)
        elif fields[6] == "ABS" and name in VERSIONS:
            continue
        else:
            need(fields[3:6] == ["FUNC", "GLOBAL", "DEFAULT"] and fields[6].isdigit(),
                 "unexpected libidn2 definition")
            exports.append(name)
    need(sorted(exports) == sorted(symbol + "@@" + version for version, symbols in VERSIONS.items()
                                    for symbol in symbols), "libidn2 export or version changed")
    for symbol in ("strverscmp", "strchrnul"):
        need(any(s.startswith(symbol + "@GLIBC_") for s in imports), f"missing glibc {symbol}")
    need({"locale_charset", "u8_to_u32", "u32_normalize"} <= {s.partition("@")[0] for s in imports},
         "missing Unicode imports")
    return sorted(exports)


def native(*args, cwd):
    print("run", *args, flush=True)
    return subprocess.run(args, cwd=cwd, stdin=subprocess.DEVNULL, check=True, stdout=subprocess.PIPE,
                          timeout=90).stdout.decode()


def build(source, prefix):
    work = source.with_name("rc-idn")
    lib = prefix / "lib"
    provider = lib / "libunistring.so.5"
    need(provider.resolve(strict=True).parent == lib, "unbound private libunistring")
    prepare(source, work, prefix)
    compiler = shlex.split(os.environ.get("CC", "cc"))
    flags = shlex.split(os.environ["CPPFLAGS"]) + shlex.split(os.environ["CFLAGS"])
    for unit in UNITS:
        native(*compiler, "-I.", *flags, "-fPIC", "-fvisibility=hidden", "-fno-lto",
               "-Werror=implicit-function-declaration", "-MD", "-MF", unit + ".d",
               "-c", unit + ".c", "-o", unit + ".o", cwd=work)
    headers = check_headers(work, prefix / "include")
    native(*compiler, *shlex.split(os.environ["LDFLAGS"]), "-fuse-ld=bfd", "-shared",
           "-Wl,-z,defs,-soname,libidn2.so.0,--version-script=idn2.map,-Map=link.map",
           "-o", LIBRARY, *OBJECTS, provider, cwd=work)
    loads = audit_map(regular(work / "link.map").decode(), provider)
    abi = native("/usr/bin/readelf", "-W", "-d", "--dyn-syms", LIBRARY, cwd=work)
    write(work / "abi.txt", abi.encode())
    exports = check_abi(abi)
    record(work / "link.json", dict(loads=loads, exports=exports, headers=headers, rejected_libgnu=True,
           objects={name: digest(regular(work / name)) for name in OBJECTS},
           link_map=digest(regular(work / "link.map")), output=digest(regular(work / LIBRARY))))
    for filename, dest in ((LIBRARY, lib), ("idn2.h", prefix / "include"),
                           ("libidn2.pc", lib / "pkgconfig")):
        write(dest / filename, regular(work / filename))
    (lib / LIBRARY).chmod(0o755)
    (lib / "libidn2.so.0").symlink_to(LIBRARY)
    (lib / "libidn2.so").symlink_to("libidn2.so.0")


# Addresses only. This target is linked and inspected, never run or shipped.
KRB_PROBE = b"""#include "k5-platform.h"
#include <time.h>
#define REQUIRE(f) __attribute__((visibility("default"))) __typeof__(&f) rc_##f = &f
REQUIRE(getopt);
REQUIRE(getopt_long);
REQUIRE(mkstemp);
REQUIRE(strptime);
"""


def check_kerberos(config, makefile, support, krb, deps, probe, symbols):
    for key in ("GETOPT", "GETOPT_LONG", "MKSTEMP", "STRPTIME", "UNISTD_H"):
        need(re.findall(r"^#define HAVE_" + key + r"\b(.*)$", config, re.M) == [" 1"],
             f"missing system HAVE_{key}")
    for key in ("GETOPT", "GETOPT_LONG", "MKSTEMP"):
        for suffix in ("_OBJ", "_ST_OBJ"):
            need(re.findall(r"^" + key + suffix + r"[ \t]*=[ \t]*(.*)$", makefile, re.M) == [""],
                 "Kerberos fallback selected in Makefile")
    selected = support.split() + krb.split()
    need("plugins.so" in support.split() and "str_conv.so" in krb.split(), "missing Kerberos object lists")
    need(not any(Path(p).stem in ("getopt", "getopt_long", "mkstemp", "strptime") for p in selected),
         "Kerberos fallback object")
    headers = {Path(p).name for p in deps.split()}
    need({"str_conv.c", "autoconf.h"} <= headers and "strptime.c" not in headers,
         "unexpected strptime compilation")
    need(not re.search(r"\b(?:my_strptime|k5_getopt(?:_long)?|krb5int_mkstemp)\b", symbols + "\n" + probe),
         "Kerberos fallback symbol")
    for function in ("getopt", "getopt_long", "mkstemp(?:64)?", "strptime"):
        pattern = r"\bFUNC\s+GLOBAL\s+DEFAULT\s+UND\s+" + function + r"@GLIBC_2\."
        need(re.search(pattern, probe), f"missing system link for {function}")
        if function == "strptime":
            need(re.search(pattern, symbols), "libkrb5 missed system strptime")


def kerberos(source, prefix):
    support = source / "util/support"
    krb = source / "lib/krb5/krb"
    work = source.parent / "rc-system-functions"
    work.mkdir(mode=0o700)
    write(work / "probe.c", KRB_PROBE)
    native(*shlex.split(os.environ.get("CC", "cc")), "-I" + str(source / "include"),
           "-DSHARED", "-DKRB5_PRIVATE", "-DKRB5_DEPRECATED=1",
           *shlex.split(os.environ["CPPFLAGS"]), *shlex.split(os.environ["CFLAGS"]),
           "-shared", "-fPIC", "-Wl,-z,defs", "probe.c", "-o", "probe.so", cwd=work)
    probe = native("/usr/bin/readelf", "-W", "--dyn-syms", "probe.so", cwd=work)
    write(work / "probe.txt", probe.encode())
    tables = []
    for name in ("libkrb5.so.3", "libkrb5support.so.0"):
        path = (prefix / "lib" / name).resolve(strict=True)
        need(path.parent == prefix / "lib", "unbound private Kerberos library")
        table = native("/usr/bin/readelf", "-W", "--syms", path, cwd=work)
        write(work / (name + ".txt"), table.encode())
        tables.append(table)
    evidence = [source / "include/autoconf.h", support / "Makefile", support / "OBJS.SH",
                krb / "OBJS.SH", krb / "str_conv.so.d"]
    actual = [regular(path) for path in evidence]
    check_kerberos(*(data.decode() for data in actual), probe, "\n".join(tables))
    record(work / "evidence.json", {str(path.relative_to(source)): digest(data)
                                    for path, data in zip(evidence, actual, strict=True)})


def vectors(version, convert):
    """Fixed UTF-8 bytes, independent of Python's built-in IDNA implementation."""
    need(version(None) == version(b"2.3.8") == b"2.3.8" and version(b"2.3.10") is None,
         "libidn2 version comparison")
    label = "bücher.example".encode()
    sharp_s = "faß.example".encode()
    ace = b"xn--bcher-kva.example"
    cases = (
        (label, 0, 0, ace),
        ("bu\u0308cher.example".encode(), 1, 0, ace),
        (ace, 64, 0, ace),  # A-label round trip, including c_strncasecmp
        (sharp_s, 8, 0, b"xn--fa-hia.example"),
        (sharp_s, 4, 0, b"fass.example"),
        (label, 4 | 8, -209, None),
        (b"a" * 64, 0, -206, None),
        (b"\xcc\x80a.example", 0, -303, None),
        (b"bad\xc1\x80.example", 8, -200, None),
    )
    for n, (value, flags, code, output) in enumerate(cases):
        need(convert("idn2_lookup_u8", value, flags) == (code, output),
             f"libidn2 lookup fixture {n}")
    need(convert("idn2_to_unicode_8z8z", ace, 0) == (0, label), "libidn2 decode fixture")
    return len(cases) + 1


def probe(tree):
    """Only for a previously authenticated Linux tree, after loader verification."""
    import ctypes

    lib = tree / "lib"
    expected = {lib / "libidn2.so.0", lib / "libunistring.so.5"}
    for path in expected:
        need(path.resolve(strict=True) == path and path.is_file(), "missing bound IDN library")

    def mapped():
        names = {path.name for path in expected}
        paths = (line.split(None, 5) for line in Path("/proc/self/maps").read_text().splitlines())
        return {Path(row[5]) for row in paths if len(row) == 6 and Path(row[5]).name in names}

    file = lib / "libidn2.so.0"
    abi = native("/usr/bin/readelf", "-W", "-d", "--dyn-syms", file, cwd=lib)
    check_abi(abi, bound=True)
    need(not mapped(), "IDN library already loaded")
    api = ctypes.CDLL(str(file))
    need(mapped() == expected, "non-private IDN resolution")
    api.idn2_check_version.argtypes = [ctypes.c_char_p]
    api.idn2_check_version.restype = ctypes.c_char_p
    api.idn2_free.argtypes = [ctypes.c_void_p]
    api.idn2_free.restype = None

    def convert(name, value, flags):
        operation = getattr(api, name)
        operation.argtypes = [ctypes.c_char_p, ctypes.POINTER(ctypes.c_void_p), ctypes.c_int]
        operation.restype = ctypes.c_int
        result = ctypes.c_void_p()
        status = operation(value, ctypes.byref(result), flags)
        try:
            return status, ctypes.string_at(result) if result.value else None
        finally:
            if result.value:
                api.idn2_free(result)

    print("verified private libidn2 conversions", vectors(api.idn2_check_version, convert))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("step", choices=("build", "kerberos", "probe"))
    parser.add_argument("source", type=Path)
    parser.add_argument("prefix", type=Path, nargs="?")
    args = parser.parse_args()
    need(sys.platform == "linux", "Linux required")
    need((args.step == "probe") == (args.prefix is None), "wrong prefix argument")
    paths = [args.source] if args.prefix is None else [args.source, args.prefix]
    for path in paths:
        need(path.resolve(strict=True) == path and path.is_dir(), "expected absolute private directory")
    if args.step == "probe":
        probe(args.source)
    else:
        (build if args.step == "build" else kerberos)(args.source, args.prefix)


if __name__ == "__main__":
    main()
