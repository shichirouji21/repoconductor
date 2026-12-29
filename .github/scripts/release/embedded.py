"""Reconcile selected embedded works alongside the package-level notices.

Use the authenticated, unmodified inputs. Source presence and Cabal branches
describe possible contributions. Build outputs and actual linked objects need
separate evidence, including for conditional and generated code.
"""

import hashlib
import json
from pathlib import Path
import re
import stat

import sources as upstream
import targets

REGISTRY = Path(__file__).with_suffix(".json")
GHC = "ghc-9.10.3"
ROOTS = {
    **{p: f"{GHC}/libraries/{p}" for p in ("base", "bytestring", "ghc-internal", "ghc-prim",
                                           "template-haskell", "text", "time", "unix")},
    "rts": GHC + "/rts",
    "alex": "alex-3.5.4.2", "happy": "happy-2.1.7", "happy-lib": "happy-lib-2.1.7",
    "toml-parser": "toml-parser-2.0.2.0", "hashable": "hashable-1.5.1.0",
    "async": "async-2.2.6", "ansi-terminal": "ansi-terminal-1.1.5", "colour": "colour-2.3.6",
    "transformers-compat": "transformers-compat-0.7.2",
}
UNICODE = "ghc-internal/src/GHC/Internal/Unicode/"
GENERATOR = "ghc-internal/tools/ucd2haskell/"
TABLES = {
    "DerivedCoreProperties": "DerivedCoreProperties.txt",
    **{"UnicodeData/" + name: "UnicodeData.txt" for name in
       ("GeneralCategory", "SimpleLowerCaseMapping", "SimpleTitleCaseMapping", "SimpleUpperCaseMapping")},
}
XXHASH = "hashable/xxHash-0.8.3/xxhash.h"
ELF = "rts/linker/ELFRelocs/"
FP = "template-haskell/vendored-filepath/System/"
DOCUMENTS = {
    GENERATOR + "LICENSE", "text/simdutf/LICENSE-APACHE", "text/simdutf/LICENSE-MIT",
    ELF + "LICENSE-LLVM.TXT", "happy/LICENSE", "transformers-compat/tests/LICENSE",
}

# Keep original bytes and source locations. Equal text at two paths still
# represents two declarations, including the architecture-specific C files.
RANGES = {
    UNICODE + "Bits.hs": [(5, 14)],
    UNICODE + "Version.hs": [(1, 1), (6, 13), (21, 22)],
    **{UNICODE + "Char/" + name + ".hs": [(1, 2), (7, 14)] for name in TABLES},
    "ghc-internal/src/GHC/Internal/Generics.hs": [(25, 33), (1700, 1700)],
    "ghc-internal/src/GHC/Internal/Data/Functor/Utils.hs": [(98, 100)],
    "base/src/Data/Array/Byte.hs": [(1, 9)],
    "text/src/Data/Text/Internal/Fusion/CaseMapping.hs": [(1, 6)],
    "text/simdutf/simdutf.h": [(628, 671)],
    "text/simdutf/simdutf.cpp": [(5173, 5173)],
    **{"text/cbits/" + p + ".c": [(1, 3)] for p in
       ("is_ascii", "measure_off", "aarch64/measure_off", "reverse", "utils")},
    "bytestring/cbits/fpstring.c": [(1, 30)],
    "bytestring/cbits/is-valid-utf8.c": [(1, 29), (77, 79)],
    "bytestring/cbits/aarch64/is-valid-utf8.c": [(1, 29)],
    **{header: [(1, 34), (4306, 4306), (5003, 5003)] for header in (XXHASH, "rts/xxhash.h")},
    "rts/linker/elf_compat.h": [(1, 9)],
    ELF + "AArch64.def": [(6, 8)],
    "rts/linker/Elf.c": [(627, 629)],
    FP + "FilePath.hs": [(1, 1), (8, 10)],
    FP + "FilePath/Posix.hs": [(1, 1), (9, 12)],
    FP + "FilePath/Windows.hs": [(1, 1), (9, 12)],
    "time/lib/Data/Time/Format/Locale.hs": [(3, 3)],
    "unix/cbits/execvpe.c": [(1, 10), (32, 67)],
    "unix/System/Posix/DynamicLinker/Prim.hsc": [(5, 19)],
    "unix/System/Posix/DynamicLinker/Module.hsc": [(2, 16)],
    "unix/System/Posix/DynamicLinker/Module/ByteString.hsc": [(3, 17)],
    "ansi-terminal/win/c-source/errors.c": [(7, 11)],
    "ansi-terminal/win/include/HsWin32.h": [(7, 11)],
    "ansi-terminal/win/include/errors.h": [(6, 10)],
    "async/Control/Concurrent/Async/Warden.hs": [(1, 7)],
    "async/Control/Concurrent/Stream.hs": [(1, 7)],
    "colour/Data/Colour/Names.hs": [(1, 22), (24, 26)],
    "alex/data/AlexTemplate.hs": [(1, 5)],
    "toml-parser/src/Toml/Syntax/Lexer.x": [(3, 7)],
    "toml-parser/src/Toml/Syntax/Parser.y": [(3, 7)],
}
EXTRA = {
    "ghc-internal": "tools/ucd2haskell/exe/Parser/Text.hs tools/ucd2haskell/exe/UCD2Haskell.hs",
    "ghc-prim": "cbits/ctz.c",
    "text": "scripts/CaseMapping.hs scripts/CaseFolding.hs scripts/SpecialCasing.hs scripts/regenerate.sh "
            "src/Data/Text/Internal/Validate/Native.hs src/Data/Text/Internal/Validate/Simd.hs cbits/validate_utf8.cpp",
    "bytestring": "include/fpstring.h cbits/itoa.c cbits/aligned-static-hs-data.c cbits/shortbytestring.c",
    "hashable": "include/HsHashable.h src/Data/Hashable/XXH3.hs src/Data/Hashable/Class.hs",
    "rts": "linker/ELFRelocs/ARM.def linker/ELFRelocs/i386.def linker/ELFRelocs/x86_64.def",
    "alex": "data/AlexWrappers.hs",
    "happy-lib": "data/GLR_Base.hs data/GLR_Lib.hs data/HappyTemplate.hs",
}
MARKERS = {
    GENERATOR + "unicode_version": [b'VERSION="15.1.0"'],
    GENERATOR + "ucd.sh": [b"VERIFY_CHECKSUM=y", b"sha256sum"],
    GENERATOR + "ucd2haskell.cabal": [b"BSD-3-Clause", b"license-file:        LICENSE"],
    UNICODE + "Version.hs": [b"makeVersion [15, 1, 0]"],
    "ghc-internal/src/GHC/Internal/Unicode.hs": [b"GHC.Internal.Unicode.Char." + p.replace("/", ".").encode()
                                                  for p in TABLES],
    **{UNICODE + "Char/" + name + ".hs": [b"https://www.unicode.org/Public/15.1.0/ucd/" + data.encode(),
                                         b"Composewell Technologies"] for name, data in TABLES.items()},
    "text/src/Data/Text/Internal/Fusion/CaseMapping.hs": [b"CaseFolding-16.0.0.txt", b"SpecialCasing-16.0.0.txt"],
    "text/text.cabal": [b"flag(simdutf)", b"simdutf/simdutf.cpp", b"cbits/aarch64/measure_off.c"],
    "text/src/Data/Text/Internal/Validate.hs": [b"#ifdef SIMDUTF", b"Validate.Native", b"Validate.Simd"],
    "text/simdutf/simdutf.h": [b'#define SIMDUTF_VERSION "5.2.8"', b"pytorch/blob/"],
    "text/simdutf/simdutf.cpp": [b"Google Fuchsia (Apache Licensed)"],
    "bytestring/bytestring.cabal": [b"cbits/aarch64/is-valid-utf8.c", b"cbits/is-valid-utf8.c", b"cbits/fpstring.c"],
    "hashable/hashable.cabal": [b"xxHash-0.8.3/xxhash.h"],
    "hashable/src/Data/Hashable/FFI.hs": [b'HsXXHash.h XXH3_64bits_withSeed'],
    "hashable/include/HsXXHash.h": [b"#define XXH_INLINE_ALL", b'#include "xxhash.h"'],
    **{header: [b"XXH_VERSION_MAJOR    0", b"XXH_VERSION_MINOR    8", b"XXH_VERSION_RELEASE  3"]
       for header in (XXHASH, "rts/xxhash.h")},
    "rts/rts.cabal": [b"Hash.c"],
    "rts/Hash.c": [b"#define XXH_INLINE_ALL", b'#include "xxhash.h"', b"XXH3_64bits_withSeed"],
    "rts/linker/Elf.c": [b"linux_HOST_OS", b'#include "elf_compat.h"'],
    "rts/linker/elf_compat.h": [b"ELFRelocs/LICENSE-LLVM.TXT", b"ELFRelocs/AArch64.def", b"ELFRelocs/x86_64.def"],
    "template-haskell/template-haskell.cabal.in": [b"hs-source-dirs: ./vendored-filepath"],
    **{FP + p: [b"Vendored from filepath v1.4.2.2", b"Neil Mitchell 2005-2014"]
       for p in ("FilePath.hs", "FilePath/Posix.hs", "FilePath/Windows.hs")},
    "alex/src/Main.hs": [b"/AlexTemplate.hs"],
    "alex/data/AlexTemplate.hs": [b"PUBLIC DOMAIN"],
    "happy/app/Main.lhs": [b"non-GLR", b"/HappyTemplate.hs"],
    "toml-parser/toml-parser.cabal": [b"alex:alex", b"happy:happy"],
}


def _check(ok, error):
    if not ok:
        raise ValueError(error)


def _dir(path):
    _check(isinstance(path, Path) and stat.S_ISDIR(path.lstat().st_mode), "invalid embedded input directory")
    return path


def _read(root, name):
    *parents, filename = name.split("/")
    for part in parents:
        root = _dir(root / part)
    path = root / filename
    info = path.lstat()
    _check(stat.S_ISREG(info.st_mode) and info.st_nlink == 1 and 0 < info.st_size <= 8 << 20,
           f"invalid embedded file {name}")
    return path.read_bytes()


def _paths(package):
    cabal = package + (".cabal.in" if package in ("ghc-internal", "base", "template-haskell") else ".cabal")
    paths = {cabal, *EXTRA.get(package, "").split()}
    for key in DOCUMENTS | RANGES.keys() | MARKERS.keys():
        name, path = key.split("/", 1)
        if name == package:
            paths.add(path)
    return sorted(paths)


def _registry(target):
    pins = upstream.lock(target)

    def unique(pairs):
        data = dict(pairs)
        _check(len(data) == len(pairs), "duplicate embedded mapping")
        return data

    rows = json.loads(_read(_dir(REGISTRY.parent), REGISTRY.name).decode(), object_pairs_hook=unique)
    _check(type(rows) is dict and rows.keys() == ROOTS.keys(), "wrong embedded package set")
    for name, root in ROOTS.items():
        archive = GHC + "-src.tar.xz" if root.startswith(GHC + "/") else root + ".tar.gz"
        row = rows[name]
        _check(type(row) is dict and row.keys() == {"root", "archive", "sha256", "role", "files", "notices"}
               and row["archive"] == archive and row["root"] == root
               and archive in pins and row["sha256"] == pins[archive]["sha256"]
               and type(row["role"]) is str and row["role"].strip()
               and type(row["notices"]) is dict
               and type(row["files"]) is dict and row["files"].keys() == set(_paths(name)),
               f"wrong source or mapping for {name}")
    return rows


def _platform(target):
    spec = targets.TARGETS[target]
    cbits = "cbits/" if spec.machine == "x86_64" else "cbits/aarch64/"
    return {"bytestring": cbits + "is-valid-utf8.c", "text": cbits + "measure_off.c",
            "elf": spec.system == "Linux"}


def _unicode(script):
    files = re.findall(r"ucd/([a-zA-Z]+\.txt):([a-f0-9]{64})\b", script.decode())
    _check(re.findall(rb"^VERIFY_CHECKSUM=(.*)$", script, re.M) == [b"y"] and len(files) == 2
           and dict(files).keys() == set(TABLES.values()), "invalid Unicode source declarations")
    return dict(files)


def _source(root, package, path, digest):
    data = _read(root, ROOTS[package] + "/" + path)
    key = package + "/" + path
    _check(all(field in data for field in MARKERS.get(key, ())), f"wrong embedded declaration {key}")
    _check(hashlib.sha256(data).hexdigest() == digest, f"changed embedded source {key}")
    return data


def _derive(sources, target):
    rows = _registry(target)
    _dir(sources)
    notices = {}
    metadata = {"components": rows, "native_candidates": _platform(target),
                "scope": "Native branches assume C support. Confirm selected objects and simdutf "
                         "separately. Alternate branches and tools are included for source attribution."}
    for package in ROOTS:
        passages = []
        for path in _paths(package):
            key = package + "/" + path
            data = _source(sources, package, path, rows[package]["files"][path])
            if key == GENERATOR + "ucd.sh":
                metadata["ucd_15_1_0_declared_sha256"] = _unicode(data)
            if key in DOCUMENTS:
                notices["embedded/" + key] = data
            if key in RANGES:
                lines = data.splitlines(keepends=True)
                for start, end in RANGES[key]:
                    _check(1 <= start <= end <= len(lines), f"missing embedded passage {key}")
                    passages.append(f"{path} lines {start}-{end}\n".encode() + b"".join(lines[start - 1:end]))
        if passages:
            notices[f"embedded/{package}/ATTRIBUTIONS.txt"] = b"\n".join(passages)
        prefix = f"embedded/{package}/"
        produced = {p[len(prefix):]: hashlib.sha256(data).hexdigest()
                    for p, data in notices.items() if p.startswith(prefix)}
        _check(produced == rows[package]["notices"], f"incomplete attribution for {package}")
    notices["embedded/ORIGINS.json"] = (json.dumps(metadata, sort_keys=True, indent=2) + "\n").encode()
    return notices


def collect(sources: Path, target: str) -> dict[str, bytes]:
    return _derive(sources, target)


def verify(sources: Path, target: str, files: Path) -> None:
    """Compare every notice, file name and directory under licenses/embedded."""
    expected = _derive(sources, target)
    _check(any(p.name == "embedded" for p in _dir(files).iterdir()), "missing embedded notices")

    def compare(root, prefix):
        names = {path[len(prefix):].split("/")[0] for path in expected if path.startswith(prefix)}
        _check({p.name for p in _dir(root).iterdir()} == names, f"unexpected embedded notices in {prefix}")
        for name in names:
            key = prefix + name
            if key in expected:
                _check(_read(root, name) == expected[key], f"wrong embedded notice {key}")
            else:
                compare(root / name, key + "/")

    compare(files / "embedded", "embedded/")


def _templates(sources):
    # Keep the generated-code check independent of the notice registry.
    return {
        "Lexer": _source(_dir(sources), "alex", "data/AlexTemplate.hs",
                         "242931ec14577b1849346a839c456a85b906bc58256015655fb19397fd2515af"),
        "Parser": _source(sources, "happy-lib", "data/HappyTemplate.hs",
                          "3beb52f73ebc9fb8259f92d54f24383c0fc007c6cf3453eb81708c98327ac907"),
    }


def check_generated(sources: Path, lexer: Path, parser: Path) -> None:
    """Require one verbatim template per generated module, before linking."""
    templates = _templates(sources)
    for name, path in (("Lexer", lexer), ("Parser", parser)):
        _check(isinstance(path, Path), "invalid generated path")
        data = _read(_dir(path.parent), path.name)
        modules = re.findall(rb"^module[ \t]+([^\s(]+)", data, re.M)
        _check(modules == [b"Toml.Syntax." + name.encode()]
               and all(data.count(template) == int(key == name) for key, template in templates.items()),
               f"wrong generated TOML {name} module or template")
