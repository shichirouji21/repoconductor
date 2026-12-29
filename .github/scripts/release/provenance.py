"""Independent checks for the source and notice part of an extracted bundle.

The trust root is the caller's *external* approval for the precise project,
tool files and upstream pins. The selector here reads authenticated archives,
including the original hard-link records, independently of the packaging
tree. Neither packaged metadata nor the collector decides which credits apply.
"""

import hashlib
import json
import os
from pathlib import Path
import posixpath
import re
import stat
import tarfile

import archives
from gmp import need
import identity
import sources
import targets

HERE = Path(__file__).resolve().parent
CREDIT_DIGEST = "1cc9bf7c20cbe5f6cc516d92ac7114bbdb47c48d075da0f8079d3771e2c125e2"
CATALOG = {"haskell": "hs_components.json", "native": "native_components.json",
           "embedded": "embedded.json", "references": "references.json"}
BOOT = "ghc-9.10.3"
GENERATOR = {"alex": "3.5.4.2", "happy": "2.1.7", "happy-lib": "2.1.7"}


def sha(data):
    return hashlib.sha256(data).hexdigest()


def anchors():
    data = (HERE / "credits.json").read_bytes()
    need(sha(data) == CREDIT_DIGEST, "unreviewed declaration and attribution anchors")
    return json.loads(data)


def decisions(rows):
    # The independent anchors are never refreshed by a package build.
    policy = anchors()
    columns = {
        "haskell": ("terms", "version", "declaration", "notice", "actual_member"),
        "native": ("archive", "sha256", "scope", "terms", "source_only"),
        "embedded": ("archive", "root", "role"),
        "references": ("scope", "finding"),
    }
    for key, fields in columns.items():
        group = rows[key]
        if key == "haskell":
            group = group["packages"]
        if key == "references":
            group = group["origins"]
        values = {name: {field: row[field] for field in fields if field in row} for name, row in group.items()}
        need(sha(identity.encode(values)) == policy["decisions"][key],
             f"unreviewed {key} terms or classification")
        need(sha(identity.encode(rows[key])) == policy["inputs"][key], f"unreviewed {key} credit mapping")


def owners(rows):
    for package, field in (("hashable", "xxHash-0.8.3/xxhash.h"), ("rts", "xxhash.h")):
        need(rows["embedded"].get(package, {}).get("files", {}).get(field) ==
             "17973c0dc49d9854ca26caa191f0e12f7a424b68858d9a78de3860d959d85e4b",
             f"missing {package} xxHash origin")


def passage(notice, data, name, limits):
    first, last = limits
    lines = data.splitlines(keepends=True)
    need(1 <= first <= last <= len(lines), "invalid upstream credit bounds")
    text = b"".join(lines[first-1:last]).rstrip(b"\r\n")
    label = f"{name} lines {first}-{last}\n".encode()
    # Some byte-identical notices have several origin lines before the
    # shared block. Require this precise origin and the complete passage.
    need(label in notice and text and text in notice, f"missing credit for {name} lines {first}-{last}")


def inspect_source(path, pin, select):
    """Read tar headers and requested bytes independently of sources.extract."""
    need(archives.digest(path) == pin, "source pin or archive mismatch")
    index, selected, links, legal = {}, {}, {}, {}
    total = 0
    with tarfile.open(path, "r|*") as archive:
        for record in archive:
            name = record.name
            need(name and not name.startswith("/") and ".." not in name.split("/")
                 and posixpath.normpath(name) not in index and not record.sparse, "unsafe source member")
            canonical = posixpath.normpath(name)
            parents = Path(canonical).parents
            need(not any(index.get(str(p)) == "symlink" for p in parents), "source traverses a link")
            if record.isdir():
                kind = "directory"
            elif record.issym() or record.islnk():
                base = posixpath.dirname(name) if record.issym() else ""
                dest = posixpath.normpath(posixpath.join(base, record.linkname))
                need(not dest.startswith(("/", "../")) and dest != "..", "escaping source link")
                kind = "symlink" if record.issym() else "hardlink"
                links[name] = dest
                if record.islnk():
                    need(index.get(dest) in ("file", "hardlink"), "invalid hard-link origin")
                    if name in select:
                        need(dest in selected, "missing source hard-link target")
                        selected[name] = selected[dest]
                else:
                    need(name not in select, "symlink instead of reviewed source file")
            else:
                need(record.isfile() and record.size >= 0, "unsupported source archive member")
                kind = "file"
                total += record.size
                if name in select or re.match(r"^(licen[cs]e|notice|copying|copyright|authors)(?:$|[.-])",
                                               posixpath.basename(name), re.I):
                    need(record.size <= 32 << 20, "oversized upstream evidence")
                    with archive.extractfile(record) as stream:
                        raw = stream.read()
                    need(len(raw) == record.size, "short source evidence")
                    if name in select:
                        selected[name] = raw
                    else:
                        legal[name] = sha(raw)
            index[canonical] = kind
            need(len(index) <= 250000 and total <= 8 << 30, "source inspection budget exceeded")
    need(index and selected.keys() == select, f"missing upstream material in {path.name}")
    return selected, dict(archive=pin, entries=len(index), bytes=total, links=links,
                          additional_source_notices=legal)


def _catalog(target):
    rows = {key: json.loads((HERE / file).read_bytes()) for key, file in CATALOG.items()}
    decisions(rows)
    owners(rows)
    scopes = {"all", targets.TARGETS[target].system.lower()}
    rows["native"] = {key: row for key, row in rows["native"].items() if row["scope"] in scopes}
    rows["references"] = {key: {k: v for k, v in group.items() if v["scope"] in scopes}
                          for key, group in rows["references"].items()}
    return rows


def _root(pin):
    if pin["archive"] == "psl.tar.gz":
        return "list-" + pin["url"].rsplit("/", 1)[-1]
    return pin["archive"].split(".tar.")[0]


def originals(root, target, rows):
    pins = sources.lock(target)
    grouped = {_root(row): row["archive"] for row in rows["native"].values()}
    grouped[BOOT] = BOOT + "-src.tar.xz"
    for name, spec in pins.items():
        if spec["kind"] in ("reference", "haskell"):
            grouped[name.split(".tar.")[0]] = name
    need(set(grouped.values()) == {key for key, row in pins.items() if row["kind"] != "tool"},
         "inventory disagrees with source lock")
    wanted = {}
    for entry in rows["haskell"]["packages"].values():
        wanted[entry["declaration"]] = entry["cabal_sha256"]
        wanted[entry["notice"]] = entry["sha256"]
        if "actual_member" in entry:
            wanted[entry["actual_member"]] = entry["sha256"]
    wanted.update(rows["haskell"]["templates"])
    for row in rows["native"].values():
        need(pins[row["archive"]] == {k: row[k] for k in ("scope", "url", "sha256")} | {"kind":"native"},
             "native component identity changed")
        for path, digest in (row["selected_sources"] | row["documents"]).items():
            wanted[_root(row) + "/" + path] = digest
    for row in rows["embedded"].values():
        for path, digest in row["files"].items():
            wanted[row["root"] + "/" + path] = digest
    for row in rows["references"]["origins"].values():
        wanted.update(row["sources"])
    found, provenance = {}, {}
    for folder, archive in grouped.items():
        pick = {name for name in wanted if name.startswith(folder + "/")}
        data, info = inspect_source(root / "inputs" / archive, pins[archive]["sha256"], pick)
        provenance[archive] = info
        found.update(data)
    need(wanted.keys() == found.keys(), "missing evidence for original work")
    for path, digest in wanted.items():
        need(sha(found[path]) == digest and archives.digest(root / "pristine" / path) == digest,
             f"upstream or extracted source changed: {path}")
    for entry in rows["haskell"]["packages"].values():
        if "actual_member" in entry:
            need(provenance[grouped[BOOT]]["links"].get(entry["notice"]) == entry["actual_member"],
                 "unexpected licence hard-link origin")
    return found, provenance


def _haskell(plan, rows, raw):
    versions = {}
    for unit in plan["install-plan"]:
        name, version = unit["pkg-name"], unit["pkg-version"]
        need(versions.setdefault(name, version) == version, "mixed component versions")
    need(versions.pop("repoconductor") == "2.0.0" and versions.keys() == rows["packages"].keys(),
         "missing or unknown resolved component")
    need(GENERATOR.items() <= versions.items(), "wrong generator version")
    notices, origins = {}, {}
    for name, version in versions.items():
        entry = rows["packages"][name]
        cabal = raw[entry["declaration"]].decode()
        fields = {}
        for match in re.finditer(r"^(name|version|license(?:-files?)?)\s*:[ \t]*([^\r\n]*)", cabal, re.I | re.M):
            key, text = match[1].lower(), match[2].strip()
            need(key not in fields, "ambiguous upstream declaration")
            fields[key] = text
        declared = {"ghc-internal": "@ProjectVersionForLib@.0",
                    "ghc-boot-th": "@ProjectVersionMunged@"}.get(name, version)
        need(fields.get("name") == name and entry["version"] == version
             and fields.get("version") == declared and fields.get("license") == entry["terms"],
             f"wrong component version or declaration: {name}")
        if name == "rts":
            source = BOOT + "/LICENSE"
        elif name == "happy-lib":
            source = "happy-2.1.7/LICENSE"
        else:
            need(fields.get("license-file") in ("LICENSE", "LICENSE.md"), "missing own licence declaration")
            source = posixpath.join(posixpath.dirname(entry["declaration"]), fields["license-file"])
        need(entry["notice"] == source and sha(raw[source]) == entry["sha256"], f"wrong own notice for {name}")
        if name in ("alex", "happy"):
            notices[f"generators/{name}-{version}/LICENSE"] = raw[source]
            continue
        dest = f"haskell/{name}/" + posixpath.basename(source)
        notices[dest] = raw[source]
        origins[dest] = dict(entry)
    lexer = "alex-3.5.4.2/data/AlexTemplate.hs"
    name = "haskell/alex/AlexTemplate.txt"
    notices[name] = b"".join(raw[lexer].splitlines(True)[:5])
    need(b"PUBLIC DOMAIN" in notices[name], "missing Alex public domain statement")
    origins[name] = dict(version=GENERATOR["alex"], terms="public domain", template=lexer,
                         lines=[1, 5], sha256=sha(notices[name]))
    origins["haskell/happy-lib/LICENSE"]["template"] = "happy-lib-2.1.7/data/HappyTemplate.hs"
    return notices, {"templates": rows["templates"], "notices": origins}


def _metadata(directory, name):
    return json.loads((directory / name / "ORIGINS.json").read_bytes(),
                      object_pairs_hook=identity._object, parse_constant=identity._reject_float)


def _tree(files):
    actual = {}
    for path in files.rglob("*"):
        info = path.lstat()
        if stat.S_ISDIR(info.st_mode):
            need(stat.S_IMODE(info.st_mode) == 0o755, "incorrect material directory mode")
        else:
            need(stat.S_ISREG(info.st_mode) and info.st_nlink == 1 and
                 stat.S_IMODE(info.st_mode) == 0o644, "invalid source or attribution mode")
            actual[path.relative_to(files).as_posix()] = archives.digest(path)
    return actual


def _native(rows, raw, files, expected, policy):
    origins = _metadata(files, "native")
    components = {k: row | {"root": _root(row)} for k, row in rows.items()}
    need(origins.get("components") == components, "native source, terms or classification mismatch")
    expected["native/ORIGINS.json"] = sha((json.dumps({
        "components": components, "coverage": "Upstream sources, including tools and variants. "
        "SOURCES.sha256 identifies the inputs inspected for attribution. "
        "File-level terms and exceptions apply. See the release report for actual linkage."
    }, sort_keys=True, indent=2) + "\n").encode())
    for name, row in rows.items():
        dest = f"native/{name}/"
        for path, digest in row["documents"].items():
            need(sha(raw[_root(row) + "/" + path]) == digest, "wrong upstream native document")
            expected[dest + path] = digest
        evidence = (files / dest / "ATTRIBUTIONS.txt").read_bytes()
        for path, spans in policy["passages"]["native"].get(name, {}).items():
            for span in spans:
                passage(evidence, raw[_root(row) + "/" + path], path, span)
        expected[dest + "ATTRIBUTIONS.txt"] = row["attributions_sha256"]
        expected[dest + "SOURCES.sha256"] = row["sources_sha256"]


def _embedded(rows, raw, files, expected, policy, target):
    metadata = _metadata(files, "embedded")
    need(metadata.get("components") == rows, "embedded work or source role changed")
    cbits = "cbits/" if target == "linux-x64" else "cbits/aarch64/"
    need(metadata.get("native_candidates") == {
        "bytestring": cbits + "is-valid-utf8.c", "text": cbits + "measure_off.c", "elf": target != "macos-arm64"
    }, "wrong embedded architecture")
    for package, row in rows.items():
        for path, digest in row["notices"].items():
            name = f"embedded/{package}/{path}"
            expected[name] = digest
            if path != "ATTRIBUTIONS.txt":
                need(digest == sha(raw[row["root"] + "/" + path]), "wrong embedded licence")
    for key, spans in policy["passages"]["embedded"].items():
        package, path = key.split("/", 1)
        notice = (files / "embedded" / package / "ATTRIBUTIONS.txt").read_bytes()
        for span in spans:
            passage(notice, raw[rows[package]["root"] + "/" + path], path, span)
    for path in policy["documents"]:
        need("embedded/" + path in expected, "missing embedded notice decision")
    unicode_files = {
        file: rows["ghc-internal"]["root"] for file in ("UnicodeData.txt", "DerivedCoreProperties.txt")
    }
    script = raw[BOOT + "/libraries/ghc-internal/tools/ucd2haskell/ucd.sh"]
    hashes = {name: re.search(rb"ucd/" + re.escape(name.encode()) + rb":([a-f0-9]{64})", script)[1].decode()
              for name in unicode_files}
    need(metadata.get("ucd_15_1_0_declared_sha256") == hashes and set(metadata) ==
         {"components", "scope", "native_candidates", "ucd_15_1_0_declared_sha256"},
         "wrong generated Unicode origin")
    need(metadata["scope"] == "Native branches assume C support. Confirm selected objects and simdutf "
         "separately. Alternate branches and tools are included for source attribution.", "wrong embedded scope")
    expected["embedded/ORIGINS.json"] = sha((json.dumps(metadata, sort_keys=True, indent=2) + "\n").encode())


def _references(rows, raw, root, expected):
    originals = {}
    for name, row in rows["inputs"].items():
        path = root / "references" / name
        need(archives.digest(path) == row["sha256"], "changed independent reference input")
        originals[name] = path.read_bytes()
        if ".LICENSE" in name or name == "unicode-license.txt":
            expected["references/" + name] = row["sha256"]
    expected["references/HighwayHash.txt"] = sha(b"".join(originals["hh_avx2.h"].splitlines(True)[:13]))
    expected["references/wcwidth.txt"] = sha(b"".join(originals["wcwidth.c"].splitlines(True)[52:60]))
    if "krb5" in rows["origins"]:
        expected["references/musl-1.2.6.COPYRIGHT"] = sha(raw["musl-1.2.6/COPYRIGHT"])
        text = raw["libunistring-1.4.2/tests/uniname/UnicodeData.txt"]
        ucd = originals["17.0.0-UnicodeData.txt"]
        need(text.endswith(ucd), "wrong Unicode source data")
        expected["references/libunistring-unicode.txt"] = sha(text[:-len(ucd)])
    expected["references/ORIGINS.json"] = sha((json.dumps(rows, indent=2, sort_keys=True,
                                                          ensure_ascii=False) + "\n").encode())


def requirements(root, target, tag, epoch, plan, files, rows, raw):
    """Derive exact contents and locations. Use authenticated tooling only."""
    policy = anchors()
    decisions(rows if len(rows["native"]) == 23 else {k: json.loads((HERE / f).read_bytes())
                                                     for k, f in CATALOG.items()})
    origins = _metadata(files, "haskell")
    own, declarations = _haskell(plan, rows["haskell"], raw)
    need(origins == declarations, "wrong Haskell notice, path or declaration")
    expected = {name: sha(data) for name, data in own.items()}
    expected["haskell/ORIGINS.json"] = sha((json.dumps(declarations, indent=2, sort_keys=True) + "\n").encode())
    _native(rows["native"], raw, files, expected, policy)
    _embedded(rows["embedded"], raw, files, expected, policy, target)
    _references(rows["references"], raw, root, expected)
    for name in (*CATALOG.values(), "credits.json", "NOTICE.md", "REBUILD.md"):
        expected[name] = archives.digest(HERE / name)
    expected["RepoConductor.LICENSE"] = archives.digest(root / "source/LICENSE")
    expected["source/build.json"] = sha(identity.encode(dict(target=target, tag=tag, epoch=epoch)))
    for name, pin in sources.lock(target).items():
        if pin["kind"] in ("native", "haskell"):
            expected["source/archives/" + name] = pin["sha256"]
    source = root / "source"
    names = {"repoconductor.cabal", "CHANGELOG.md", "LICENSE"}
    for part in ("app", "test"):
        names.update(str(p.relative_to(source)) for p in (source / part).rglob("*") if not p.is_dir())
    for name in names:
        expected["source/project/" + name] = archives.digest(source / name)
    scripts = ("archives.py changes.json darwin_loader.py dashboard.py gmp.py gmp_table.py "
               "identity.py idn.py linux_libs.sh linux_loader.py native.py rebuild.py record_cc.py "
               "replacement.py runtime_probe.py sources.json sources.py targets.py toolchain.py")
    for name in scripts.split():
        expected["source/scripts/" + name] = archives.digest(HERE / name)
    return expected


def compare(files, expected):
    actual = _tree(files)
    need(expected.keys() == actual.keys(), "missing or extra source, relink or attribution material")
    for name, digest in expected.items():
        need(actual[name] == digest, f"incorrect release material {name}")
    parents = {str(p) for name in expected for p in Path(name).parents if p != Path(".")}
    need({str(p.relative_to(files)) for p in files.rglob("*") if p.is_dir()} == parents,
         "unexpected release material directory")


def verify(root, target, tag, epoch, plan, tree):
    files = tree / "licenses"
    rows = _catalog(target)
    raw, receipt = originals(root, target, rows)
    expected = requirements(root, target, tag, epoch, plan, files, rows, raw)
    compare(files, expected)
    return dict(sources=receipt, materials=expected)
