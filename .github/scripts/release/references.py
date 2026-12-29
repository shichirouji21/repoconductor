"""Verify supplementary attributions and data against upstream source files.

The caller supplies stable authenticated source roots. Only the inputs in
lock() are additional downloads. Comparison records identify inspected source
snapshots, including cases where the actual historical revision is unknown.
"""

import hashlib
import json
from pathlib import Path
import stat

import targets

REGISTRY = Path(__file__).with_suffix(".json")
REGISTRY_SHA256 = "1088ae8de858cb36dc2bcbdc386d12f29248b106a07c3eec5d1a9734b596571b"
GHC = "ghc-9.10.3/libraries/"
SIMD = GHC + "text/simdutf/"
GIT = "git-2.56.1/"
KRB = "krb5-1.22.3/src/lib/krb5/unicode/"
IDNA = ("DerivedNormalizationProps.txt", "Idna2008.txt", "IdnaMappingTable.txt")


def _check(ok, error):
    if not ok:
        raise ValueError(error)


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _directory(path):
    _check(isinstance(path, Path) and stat.S_ISDIR(path.lstat().st_mode),
           "invalid attribution directory")
    return path


def _read(root, name, digest=None):
    *parents, filename = name.split("/")
    for parent in parents:
        root = _directory(root / parent)
    path = root / filename
    info = path.lstat()
    _check(stat.S_ISREG(info.st_mode) and info.st_nlink == 1 and 0 < info.st_size <= 4 << 20,
           f"invalid reference input {name}")
    data = path.read_bytes()
    _check(digest is None or _sha(data) == digest, f"changed reference input {name}")
    return data


def _catalog(target):
    _check(type(target) is str and target in targets.TARGETS, "unsupported reference target")
    raw = _read(_directory(REGISTRY.parent), REGISTRY.name)
    _check(_sha(raw) == REGISTRY_SHA256, "unreviewed reference registry")
    data = json.loads(raw.decode())
    scopes = {"all", targets.TARGETS[target].system.lower()}
    return {section: {name: row for name, row in rows.items() if row["scope"] in scopes}
            for section, rows in data.items()}


def lock(target: str) -> dict:
    """Return filename, HTTPS source, scope and pinned SHA-256 for acquisition."""
    return _catalog(target)["inputs"]


def _inputs(sources, pins):
    directory = _directory(_directory(sources) / "references")
    return {name: _read(directory, name, pin["sha256"]) for name, pin in pins.items()}


def inputs(sources: Path, target: str) -> dict[str, bytes]:
    """Return verified original reference files for a source kit, by basename."""
    return _inputs(sources, lock(target))


def _git_width(ucd, widths):
    # Independently reproduce tools/update-unicode/update_unicode.sh without
    # running the downloaded script or using its floating latest URL.
    zero = set(range(0x1160, 0x1200))
    for line in ucd.splitlines():
        code, _, category, *_ = line.split(b";")
        if category in (b"Me", b"Mn", b"Cf"):
            zero.add(int(code, 16))
    _check(0xAD in zero, "missing soft hyphen category")
    zero.remove(0xAD)

    def intervals(records):
        merged = []
        for start, end in records:
            _check(0 <= start <= end <= 0x10FFFF and (not merged or start > merged[-1][1]),
                   "invalid or overlapping Unicode range")
            if merged and start == merged[-1][1] + 1:
                merged[-1][1] = end
            else:
                merged.append([start, end])
        _check(merged, "missing Unicode intervals")
        return ",\n".join(f"{{ 0x{a:04X}, 0x{b:04X} }}" for a, b in merged)

    wide = []
    for line in widths.splitlines():
        body = line.partition(b"#")[0].strip()
        if body:
            span, category = body.split(b";")
            if category.strip() in (b"F", b"W"):
                points = span.split(b"..")
                _check(len(points) <= 2, "invalid East Asian width range")
                wide.append((int(points[0], 16), int(points[-1], 16)))
    return ("static const struct interval zero_width[] = {\n"
            + intervals((n, n) for n in sorted(zero))
            + "\n};\nstatic const struct interval double_width[] = {\n"
            + intervals(wide) + "\n};\n").encode()


def _prefix(package, original):
    _check(package.endswith(original), "wrong libunistring Unicode data")
    prefix = package[:-len(original)]
    _check(prefix.startswith(b"# UNICODE LICENSE V3\n")
           and all(not line or line.startswith(b"#") for line in prefix.splitlines()),
           "unexpected libunistring Unicode prefix")
    return prefix


def _exclusions(original, package):
    url = b"http://www.unicode.org/unicode/reports/tr15/"
    _check(original.count(url) == 1 and original.replace(url, b"https" + url[4:]) == package,
           "unexpected Kerberos CompositionExclusions change")


def _unicode(source, refs):
    script = source[GHC + "ghc-internal/tools/ucd2haskell/ucd.sh"]
    for name in ("DerivedCoreProperties.txt", "UnicodeData.txt"):
        field = f"ucd/{name}:{_sha(refs['15.1.0-' + name])}".encode()
        _check(script.count(field) == 1, f"wrong GHC Unicode input {name}")
    casing = source[GHC + "text/src/Data/Text/Internal/Fusion/CaseMapping.hs"].splitlines()
    for i, name in enumerate(("CaseFolding.txt", "SpecialCasing.txt")):
        header = refs["16.0.0-" + name].splitlines()[:2]
        _check([b"--" + line[1:] for line in header] == casing[2 + 2 * i:4 + 2 * i],
               f"wrong text Unicode input {name}")
    recipe = source[GIT + "tools/update-unicode/update_unicode.sh"]
    _check(b"cat:Me,Mn,Cf + U+1160..U+11FF - U+00AD" in recipe and b"eaw:F,W" in recipe,
           "unreviewed Git width recipe")
    generated = _git_width(refs["17.0.0-UnicodeData.txt"], refs["17.0.0-EastAsianWidth.txt"])
    _check(generated == source[GIT + "unicode-width.h"], "Git width table differs from Unicode 17.0.0")


def _simdutf(source, refs, comparison):
    apache = refs["simdutf-5.2.8.LICENSE-APACHE"]
    author = b"Copyright 2020 The simdutf authors"
    _check(source[SIMD + "LICENSE-MIT"] == refs["simdutf-5.2.8.LICENSE-MIT"]
           and source[SIMD + "LICENSE-APACHE"] == apache.replace(author + b"\n", author + b" \n"),
           "wrong simdutf notice")
    for ext, path in (("cpp", "src/scalar/utf8.h"), ("h", "include/simdutf/internal/isadetection.h")):
        data = source[SIMD + "simdutf." + ext]
        begin, end = f"/* begin file {path} */\n".encode(), f"/* end file {path} */".encode()
        _check(data.count(begin) == data.count(end) == 1, "ambiguous simdutf input")
        part = data.partition(begin)[2].partition(end)[0]
        if ext == "h":
            # The amalgamated header has already included portability.h.
            point = b"\n\n\n// RISC-V ISA detection utilities"
            part = part.replace(point, b'\n\n#include "simdutf/portability.h"\n\n// RISC-V ISA detection utilities')
            notice = part.partition(b"Highly modified.")[2].partition(b"*/")[0]
            _check(refs["pytorch.LICENSE"].split() == notice.split(), "wrong embedded PyTorch terms")
        _check(_sha(part) == comparison["simdutf-5.2.8/" + path], f"wrong simdutf source {path}")


def _reconcile(source, refs, origins):
    _unicode(source, refs)
    _simdutf(source, refs, origins["simdutf"]["comparison"]["members"])
    for name, row in origins.items():
        members = row.get("comparison", {}).get("members", {})
        for path, digest in members.items():
            if path.endswith(("/LICENSE", "/LICENSE.txt")):
                _check(_sha(refs[path.split("/")[0] + ".LICENSE"]) == digest,
                       f"wrong comparison licence for {name}")
    _check(all(b"Vendored from filepath v1.4.2.2" in source[path]
               for path in origins["filepath"]["sources"]), "unexpected vendored filepath release")
    _check(b"Derived from @primitive@" in source[GHC + "base/src/Data/Array/Byte.hs"]
           and b"Roman Leshchinskiy" in refs["primitive-0.7.4.0.LICENSE"], "missing primitive attribution")
    _check(b"Copied from the singletons package" in source[GHC + "ghc-internal/src/GHC/Internal/Generics.hs"]
           and b"Richard Eisenberg" in refs["singletons-2.4.1.LICENSE"], "missing singletons attribution")
    _check(_sha(source["alex-3.5.4.2/src/Data/Ranged.hs"]) ==
           origins["ranged"]["comparison"]["members"]["Ranged-sets-0.5.0/Data/Ranged.hs"],
           "wrong Data.Ranged entry module")
    xxhash = source["hashable-1.5.1.0/xxHash-0.8.3/xxhash.h"]
    _check(_sha(xxhash) == origins["highwayhash"]["checked"][0]["sha256"]
           and b"highwayhash/hh_vsx.h" in xxhash and b"0aaf66b/highwayhash/hh_avx2.h" in xxhash,
           "wrong xxHash source or credit")
    archive = origins["highwayhash"]["comparison"]["members"]
    headers = []
    for name in ("hh_avx2.h", "hh_vsx-0aaf66b.h"):
        path = "highwayhash-0aaf66b/highwayhash/" + name.replace("-0aaf66b", "")
        _check(_sha(refs[name]) == archive[path], f"wrong HighwayHash header {name}")
        headers.append(b"".join(refs[name].splitlines(keepends=True)[:13]))
    _check(headers[0] == headers[1] and b"Google Inc." in headers[0], "wrong HighwayHash notice")
    kuhn = b"".join(refs["wcwidth.c"].splitlines(keepends=True)[52:60])
    _check(b"Markus Kuhn" in kuhn and b"Permission to use" in kuhn
           and b"www.cl.cam.ac.uk/~mgk25/ucs/" in source[GIT + "utf8.c"], "wrong Git width credit")
    notices = {"HighwayHash.txt": headers[0], "wcwidth.txt": kuhn}
    if "krb5" in origins:
        _check(source[KRB + "UnicodeData.txt"] == refs["3.2.0-UnicodeData.txt"],
               "wrong Kerberos Unicode data")
        _exclusions(refs["3.2.0-CompositionExclusions.txt"], source[KRB + "CompositionExclusions.txt"])
        for name in IDNA:
            _check(source["libidn2-2.3.8/lib/" + name] == refs["15.1.0-" + name],
                   f"wrong IDNA data {name}")
        notices["libunistring-unicode.txt"] = _prefix(
            source["libunistring-1.4.2/tests/uniname/UnicodeData.txt"], refs["17.0.0-UnicodeData.txt"])
        _check(b"musl inet_pton" in source["libpsl-0.23.3/src/psl.c"], "missing musl attribution")
        notices["musl-1.2.6.COPYRIGHT"] = source["musl-1.2.6/COPYRIGHT"]
    return notices


def _derive(sources, target):
    catalog = _catalog(target)
    blobs = _inputs(sources, catalog["inputs"])
    origins = catalog["origins"]
    source = {path: _read(sources, path, digest) for row in origins.values()
              for path, digest in row["sources"].items()}
    notices = _reconcile(source, blobs, origins)
    notices.update({name: data for name, data in blobs.items()
                    if ".LICENSE" in name or name == "unicode-license.txt"})
    notices["ORIGINS.json"] = (json.dumps(catalog, indent=2, ensure_ascii=False, sort_keys=True) + "\n").encode()
    return notices


def collect(sources: Path, target: str) -> dict[str, bytes]:
    """Derive supplementary notices relative to licenses/."""
    return {"references/" + name: data for name, data in _derive(sources, target).items()}


def verify(sources: Path, target: str, files: Path) -> None:
    expected = _derive(sources, target)
    _check(any(p.name == "references" for p in _directory(files).iterdir()), "missing reference notices")
    root = _directory(files / "references")
    _check({p.name for p in root.iterdir()} == expected.keys(), "missing or extra reference notices")
    for name, data in expected.items():
        _check(_read(root, name) == data, f"wrong packaged reference {name}")
