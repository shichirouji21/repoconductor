"""Reconcile the dashboard's private build, linked sections and delivered files.

Run evidence only in the trusted native builder. It reads the unmodified
upstream roots, private compiler registrations, archive indexes and interface
dumps. The verifier parses retained data and never executes the dashboard.
"""

from bisect import bisect_right
from collections import Counter
import hashlib
import json
import os
from pathlib import Path
import re
import stat
import subprocess

import archives
import embedded
import gmp
import gmp_table
import hs_notices
import interface_routes as routes
import link_owners
import sources
import targets

APP = "repoconductor"
MAC = "macos-arm64"
BOOT = hs_notices.BOOT
LIBS = BOOT | hs_notices.HACKAGE
VALIDATE = "Data.Text.Internal.Validate"
DYNAMIC = "System.Posix.DynamicLinker"
MEMBER = re.compile(r"(.+\.a)\(([A-Za-z0-9._+-]+\.(?:o|thr_o))\)")


def _need(ok, error):
    if not ok:
        raise ValueError(error)


def _bytes(value):
    _need(type(value) is bytes and 0 < len(value) <= 256 << 20, "invalid or absent link evidence")
    return value


def _sha(data):
    return hashlib.sha256(_bytes(data)).hexdigest()


def _layout(target, plan):
    _need(type(target) is str and target in targets.TARGETS, "unsupported link target")
    hs_notices._graph(plan, hs_notices._registry())
    platform = targets.TARGETS[target].host.replace("darwin-", "osx-").split("-")
    _need([plan["os"], plan["arch"]] == platform, "Cabal target mismatch")
    units = {u["pkg-name"]: u for u in plan["install-plan"] if u["pkg-name"] in LIBS | {APP}}
    project = units[APP]
    root = Path(project["pkg-src"]["path"]).parent
    _need(root.is_absolute() and ".." not in root.parts and root != Path("/"), "invalid build root")
    arch = plan["arch"] + "-" + plan["os"]
    compiler = plan["compiler-id"]
    db = root / "ghc/lib" / compiler / "lib"
    dist = root / "dist/build" / arch / compiler
    paths = {}
    for name, row in units.items():
        if name in BOOT:
            paths[name] = db / (arch + "-" + compiler) / row["id"]
        else:
            base = dist / (name + "-" + row["pkg-version"])
            if name == APP:
                base = base / "x" / APP
            _need(str(base) == row.get("dist-dir"), f"unexpected build directory for {name}")
            paths[name] = base / "build"
    paths[APP] = paths[APP] / APP / (APP + "-tmp")
    _need(str(paths[APP].parent / APP) == project.get("bin-file"), "wrong dashboard binary")
    libs = {str(paths[p] / ("libHS" + units[p]["id"] + ("_thr" if p == "rts" else "") + ".a")): p
            for p in LIBS}
    return root, units, db / "package.conf.d", paths, libs


# A section must be owned by the qualified archive and object, with a
# surviving symbol at an independently observed address. Local names repeat.
CHECKS = {
    "terminal": (APP, "app/terminal-size.o", r"^repoconductor_terminal_size$"),
    "files": (APP, "app/tag-files.o", r"^rc_real_path$"),
    "child": (APP, "app/git-child.o", r"^repoconductor_child_exit$"),
    "version": (APP, "Paths_repoconductor.o", r"_Pathszurepoconductor_version"),
    "lexer": ("toml-parser", "Lexer.o", r"_TomlziSyntaxziLexer_"),
    "parser": ("toml-parser", "Parser.o", r"_TomlziSyntaxziParser_"),
    "ffi": ("hashable", "FFI.o", r"DataziHashableziFFI.*(?:XXH3|xxh3)"),
    "hashable-xxhash": ("hashable", "FFI.o", r"^XXH(?:3|_INLINE_XXH3)_"),
    "rts-xxhash": ("rts", "Hash.thr_o", r"^XXH(?:3|_INLINE_XXH3)_"),
    "gmp-wrapper": ("ghc-bignum", "gmp_wrappers.o", r"^integer_gmp_"),
    "execvpe": ("unix", "execvpe.o", r"^__hsunix_execvpe$"),
    "fpstring": ("bytestring", "fpstring.o", r"^fps_"),
    "utf8": ("bytestring", "is-valid-utf8.o", r"^bytestring_is_valid_utf8"),
    "measure": ("text", "measure_off.o", r"^_hs_text_measure_off"),
    "casing": ("text", "CaseMapping.o", r"DataziTextziInternalziFusionziCaseMapping_"),
    "unicode": ("ghc-internal", "Unicode.o", r"GHCziInternalziUnicode_"),
    "generics": ("ghc-internal", "Generics.o", r"GHCziInternalziGenerics_(?:fromSing|sing)_"),
    "vendored-filepath": ("template-haskell", "Posix.o", r"templatezmhaskell_SystemziFilePathziPosix_"),
    "startup": ("rts", "RtsStartup.thr_o", r"^hs_init_ghc$"),
    "required": ("gmp-table", "required.o", r"^repoconductor_required_gmp$"),
}
WITNESSES = {}
for _key, (_package, _member, _pattern) in CHECKS.items():
    WITNESSES.setdefault((_package, _member), []).append((_key, re.compile(_pattern)))


def _sensitive(name):
    _need("DynamicLinker" not in name and "GModule" not in name, "DynamicLinker contribution")
    _validation(name)


def _validation(name):
    _need(not any(s in name.lower() for s in ("simdutf", "validatezisimd", "validate.simd",
                                             "_hs_text_is_valid_utf8")),
          "simdutf contribution")


class _Trace:
    def __init__(self, target, libraries, project, root):
        self.mac = target == MAC
        self.libraries = libraries
        self.project = str(project) + "/"
        self.root = str(root)
        self.objects = []
        self.found = {}
        self.regions = {}
        self.modules = {}

    def add(self, path):
        archive = MEMBER.fullmatch(path)
        if archive and archive[1] in self.libraries:
            package, member = self.libraries[archive[1]], archive[2]
            if package == "ghc-bignum":
                _need(member in gmp.GHC_OBJECTS, "embedded GMP member")
            if package == "unix":
                _need(member not in {"DynamicLinker.o", "Module.o", "Prim.o"}, "DynamicLinker object")
            if package == "text":
                _need(member not in {"Simd.o", "simdutf.o", "validate_utf8.o"}, "simdutf object")
        elif path.startswith(self.project):
            package, member = APP, path[len(self.project):]
            _need(re.fullmatch(r"(?:[A-Za-z]+/)*[\w-]+\.o", member), "wrong project object")
        elif self.mac and path == self.root + "/required-gmp/required.o":
            package, member = "gmp-table", "required.o"
        elif path.startswith(self.root + "/") and re.search(r"/ghc\d+_\d+/ghc_\d+\.o$", path):
            package, member = "compiler", "entry.o"
        elif self.mac:
            _need(path == "linker synthesized" or re.fullmatch(
                  r"/(?:Library/Developer/CommandLineTools|Applications/Xcode[\w.-]*\.app/Contents/Developer"
                  r"/Platforms/MacOSX\.platform/Developer)/SDKs/MacOSX[\d.]*\.sdk/usr/lib/(system/)?[\w.+-]+\.tbd", path)
                  or path.startswith(self.root + "/") and path.endswith("/lib/libgmp.dylib"),
                  "unknown Mach-O link input")
            package, member = "system", Path(path).name
        else:
            _need(re.fullmatch(r"/(?:usr/)?lib[^ ]*/(?:[A-Za-z]*crt[\w.-]*\.o|libgcc(?:_eh)?\.a\([\w.-]+\.o\))",
                               path), "unknown ELF link input")
            package, member = "toolchain", Path(path).name
        index = len(self.objects)
        self.objects.append((package, member))
        return index

    def region(self, owner, section, size):
        self.regions.setdefault(owner, Counter())[section] += size

    def symbol(self, owner, section, address, name):
        _sensitive(name)
        _need(not name.startswith("__gmp"), "local GMP implementation")
        package, member = self.objects[owner]
        if package == "unix":
            match = re.match(r"unix[\w.]*?_(SystemziPosix[\w]*?)_", name)
            if match:
                self.modules.setdefault(owner, set()).add(match[1].replace("zi", "."))
        for key, pattern in WITNESSES.get((package, member), ()):
            if pattern.search(name):
                if key == "required":
                    _need(section == "__rc_gmp", "misplaced GMP table")
                elif key != "version" and section not in ("__text", ".text"):
                    continue
                self.found.setdefault(key, {"object": owner, "address": address, "symbol": name})

    def finish(self, indexes):
        selected = Counter(self.objects)
        for (package, member), count in selected.items():
            if package in LIBS:
                _need(indexes[package][member] >= count, f"unaccounted member {package}/{member}")
        for i, (package, member) in enumerate(self.objects):
            if package == "unix" and member not in ("HsUnix.o", "execvpe.o"):
                modules = self.modules.get(i, set())
                _need(modules and all(m.split(".")[-1] + ".o" == member for m in modules),
                      f"unresolved unix member {member}")
        required = set(CHECKS) if self.mac else {"terminal", "files", "child", "lexer", "parser",
                                                 "gmp-wrapper", "startup"}
        _need(required <= self.found.keys(), f"missing live evidence {sorted(required - self.found.keys())}")
        if self.mac:
            i = self.found["required"]["object"]
            _need(self.regions.get(i, {}).get("__rc_gmp") == len(gmp_table.required()) * 8,
                  "wrong GMP table owner")
        else:
            _need(("rts", "Elf.thr_o") in selected, "missing RTS ELF selection")
        return {"witnesses": self.found, "objects": [
            {"unit": pkg, "member": member, "sections": dict(self.regions.get(i, {})),
             "modules": sorted(self.modules.get(i, ()))}
            for i, (pkg, member) in enumerate(self.objects)],
            "without_named_members": sorted(LIBS - {p for p, _ in selected}),
            "without_named_witness": sorted(set(CHECKS) - self.found.keys())}


def _darwin(data, symbols, trace):
    # Literal strings in a map may contain non-UTF-8 bytes.
    before, rest = _bytes(data).split(b"# Sections:\n")
    sections, rest = rest.split(b"# Symbols:\n")
    live, dead = rest.split(b"# Dead Stripped Symbols:\n")
    header, objects = before.decode().split("# Object files:\n")
    _need(header.endswith("# Arch: arm64\n"), "wrong Darwin link architecture")
    rows = objects.splitlines()
    for index, line in enumerate(rows):
        match = re.fullmatch(r"\[ *(\d+)\] (.+)", line)
        _need(match and int(match[1]) == index, "invalid Darwin object index")
        trace.add(match[2])
    spans = {}
    for line in sections.decode().splitlines()[1:]:
        start, length, segment, section = line.split()
        base = int(start, 16)
        spans[base] = (base + int(length, 16), segment, section)
    starts = sorted(spans)
    names = {}
    for line in _bytes(symbols).split(b"\n"):
        if not line:
            continue
        if line.lstrip().startswith(b"(undefined) "):
            _sensitive(line.decode())
            continue
        match = re.fullmatch(rb"([0-9a-f]{16}) \((\w+),(\w+)\) .+ (\S+)", line)
        _need(match, "invalid nm -m row")
        addr, seg, section, symbol = match.groups()
        if symbol.startswith(b"_"):
            _sensitive(symbol.decode())
            names[int(addr, 16), symbol] = (seg.decode(), section.decode())
    end = 0
    for line in live.split(b"\n")[1:]:
        if not line:
            continue
        match = re.fullmatch(rb"(0x\w+)\s+(0x\w+)\s+\[ *(\d+)\] (.*)", line)
        _need(match, "malformed live Darwin symbol")
        address, size, owner, name = match.groups()
        address, size, owner = int(address, 16), int(size, 16), int(owner)
        _need(owner < len(rows), "unknown Darwin symbol owner")
        table = name == gmp_table.LABEL.encode()
        if not size and not table:
            continue
        pos = bisect_right(starts, address) - 1
        _need(pos >= 0 and address >= end, "overlapping or unallocated Darwin region")
        limit, seg, section = spans[starts[pos]]
        end = address + size
        _need(end <= limit, "Darwin symbol crosses section")
        if table:
            _need(seg == "__DATA_CONST" and address == starts[pos] and
                  limit - address == len(gmp_table.required()) * 8, "wrong required table extent")
        if size:
            trace.region(owner, section, size)
        if name.startswith(b"_") and not rows[owner].endswith((".dylib", ".tbd", "linker synthesized")):
            _need(names.get((address, name)) == (seg, section), "Darwin map and nm disagree")
            trace.symbol(owner, section, address, name[1:].decode())
    for line in dead.split(b"\n")[1:]:
        if line:
            match = re.fullmatch(rb"<<dead>>\s+0x\w+\s+\[ *(\d+)\] .*", line)
            _need(match and int(match[1]) < len(rows), "malformed dead Darwin symbol")


def _linux(data, symbols, trace, target):
    # GNU ld prints long input section names on a separate line. Match
    # allocated input ranges only, never archive inclusion or discarded rows.
    data = _bytes(data).decode()
    prefix, memory = data.split("Linker script and memory map\n")
    fmt = "elf64-x86-64" if target == "linux-x64" else "elf64-littleaarch64"
    _need("Discarded input sections" in prefix and f" {fmt})" in memory, "unexpected GNU link map")
    sections, symtab = _bytes(symbols).decode().split("Symbol table '.symtab' contains ")
    allocated = {}
    for m in re.finditer(r"^ *\[ *(\d+)\]\s+(\S+)\s+\S+\s+(\w+)\s+\w+\s+(\w+)\s+\w+\s+(\S+)",
                         sections, re.M):
        index, name, addr, size, flags = m.groups()
        if "A" in flags:
            base = int(addr, 16)
            allocated[index] = (base, base + int(size, 16), name)
    _need(allocated, "missing allocated ELF sections")
    objects, spans = {}, {}
    for path in re.findall(r"^(/\S+\.a\([^)]+\))", prefix.split("Discarded input sections")[0], re.M):
        if path not in objects:
            objects[path] = trace.add(path)
    for m in re.finditer(r"^ +\.\S+\s+(0x[\da-f]+)\s+(0x[\da-f]+)\s+(/\S+)\s*$", memory, re.M):
        addr, length, path = m.groups()
        start, size = int(addr, 16), int(length, 16)
        if not size or not start or not path.endswith((".o", ")")):
            continue
        if path not in objects:
            objects[path] = trace.add(path)
        for base, limit, section in allocated.values():
            if base <= start < limit and section == ".text":
                _need(start + size <= limit and start not in spans, "invalid ELF input section")
                spans[start] = (start + size, objects[path])
                trace.region(objects[path], section, size)
    starts = sorted(spans)
    _need(starts and all(spans[a][0] <= b for a, b in zip(starts, starts[1:])), "overlapping ELF sections")
    for line in symtab.splitlines()[1:]:
        fields = line.split()
        if len(fields) < 8:
            continue
        _sensitive(fields[7])
        if fields[6] not in allocated:
            continue
        base, limit, section = allocated[fields[6]]
        if section != ".text" or fields[3] not in ("FUNC", "NOTYPE", "IFUNC"):
            continue
        address = int(fields[1], 16)
        pos = bisect_right(starts, address) - 1
        _need(base <= address < limit and pos >= 0 and address < spans[starts[pos]][0],
              "unattributed executable ELF symbol")
        trace.symbol(spans[starts[pos]][1], section, address, fields[7])


def _materials(target, files):
    """Only authenticated, non-boot archives enter the reviewed source kit."""
    prefix = "licenses/source/archives/"
    allowed = {prefix + k: v["sha256"] for k, v in sources.lock(target).items()
               if v["kind"] in ("native", "haskell")}
    actual = {}
    _need(type(files) is dict, "missing package inventory")
    for path, entry in files.items():
        _need(type(path) is str and type(entry) is dict and entry.get("type") in ("file", "dir"),
              "invalid package inventory")
        if entry["type"] == "dir":
            continue
        if path.startswith(prefix):
            actual[path] = entry.get("sha256")
            continue
        _need(not path.lower().endswith((".a", ".o", ".hi", "_hi", ".tar.gz", ".tgz",
                                        ".tar.xz", ".tar.bz2", ".zip", ".tar")),
              "unexpected code archive, object or interface in delivery")
        if path.lower().endswith((".c", ".h", ".hs", ".lhs", ".hsc", ".cpp", ".hpp", ".def")):
            _need((path.startswith("licenses/source/project/") and "DynamicLinker" not in path
                   and "simdutf" not in path.lower()) or
                  path.split("/")[-1] in ("wcwidth.c", "hh_avx2.h", "hh_vsx-0aaf66b.h"),
                  "unexpected source outside project or pinned references")
    _need(actual == allowed, "wrong delivered source archive set or digest")


def _fields(data):
    fields = {}
    key = None
    for line in _bytes(data).decode().splitlines():
        if not line.strip():
            continue
        if line[0].isspace():
            _need(key, "orphan registration continuation")
            fields[key] += " " + line.strip()
        else:
            key, separator, value = line.partition(":")
            _need(separator and key not in fields, "invalid or duplicate registration field")
            fields[key] = value.strip()
    return fields


def _registrations(units, registrations):
    _need(type(registrations) is dict and registrations.keys() == {units[n]["id"] for n in BOOT},
          "missing or extra boot registration")
    registered = {}
    for package in BOOT:
        row = units[package]
        fields = _fields(registrations[row["id"]])
        _need(fields.get("name") == package and fields.get("version") == row["pkg-version"]
              and fields.get("id") == row["id"]
              and "HS" + row["id"] in fields.get("hs-libraries", "").split()
              and sorted(fields.get("depends", "").split()) == sorted(row["depends"]),
              f"wrong registered compiler unit {package}")
        if package in ("unix", "text", "directory", "process"):
            modules = fields.get("exposed-modules", "") + " " + fields.get("hidden-modules", "")
            registered[package] = set(modules.replace(",", " ").split())
    _need({VALIDATE, VALIDATE + ".Native"} <= registered["text"]
          and VALIDATE + ".Simd" not in registered["text"], "unresolved simdutf registration")
    _need({DYNAMIC + "." + name for name in ("Prim", "Module", "Module.ByteString")}
          <= registered["unix"], "unrecognized DynamicLinker module layout")
    return registered


def _imports(module, data):
    # Inspect compiler-recorded import edges *and* the rest of the interface,
    # including unfoldings. A matching file name is not an interface identity.
    text = _bytes(data).decode()
    headers = re.findall(r"^interface[ \t]+(?:[\w.-]+:)?([\w.']+)", text, re.M)
    _need(headers == [module] and "\nexports:" in text and text.endswith("\n"),
          f"invalid interface for {module}")
    _validation(text)
    routes.inspect(module, text)
    imports = set()
    for line in re.findall(r"^import[ \t]+(.+)$", text, re.M):
        names = re.findall(r"(?:^|[: \t])([A-Z][\w']*(?:\.[A-Z][\w']*)*)(?=[ \t]|$)", line)
        _need(len(names) == 1, f"ambiguous interface dependency of {module}")
        imports.add(names[0])
    return imports


def _active_units(units):
    # The plan is checked against the exact release graph first. Traverse all
    # possible unix importers, including intermediate libraries that can inline.
    active = {"unix"}
    while True:
        ids = {units[name]["id"] for name in active}
        found = {name for name, row in units.items() if ids.intersection(row["depends"])}
        if found <= active:
            return active | {"text"}
        active.update(found)


def _interfaces(units, registered, trace, interfaces):
    _need(type(interfaces) is dict and interfaces.keys() == _active_units(units),
          "incomplete interface closure")
    project = {m[:-2].replace("/", ".") for p, m in trace.objects if p == APP and not m.startswith("app/")}
    activated = set()
    for package, dumps in interfaces.items():
        _need(type(dumps) is dict and dumps, "missing compiler evidence")
        if package == "text":
            expected = {VALIDATE, VALIDATE + ".Native"}
        elif package == APP:
            expected = project
        elif package == "optparse-applicative":
            expected = {m for m in dumps if m.startswith("Options.Applicative")}
            _need(len(expected) == 17, "unexpected optparse-applicative module layout")
        else:
            expected = {m for m in registered[package] if not m.startswith(DYNAMIC)}
        _need(dumps.keys() == expected, f"missing or extra interface for {package}")
        for module, data in dumps.items():
            imports = _imports(module, data)
            if module == VALIDATE:
                _need(VALIDATE + ".Native" in imports, "no positive native validation edge")
            if imports & registered["unix"]:
                activated.add(package)
    _need({"unix", APP} <= activated, "no observed unix import boundary")
    for modules in trace.modules.values():
        _need(modules <= interfaces["unix"].keys(), "missing selected unix interface")
    return {p: {m: _sha(d) for m, d in rows.items()} for p, rows in interfaces.items()}


def _indexes(raw):
    _need(type(raw) is dict and raw.keys() == LIBS, "missing or extra archive index")
    indexes = {}
    for package, data in raw.items():
        names = [name for name in _bytes(data).decode().splitlines()
                 if name not in ("__.SYMDEF", "__.SYMDEF SORTED")]
        _need(names and all(re.fullmatch(r"[\w.+-]+\.(?:o|thr_o)", n) for n in names),
              f"unrecognized {package} archive listing")
        indexes[package] = Counter(names)
    _need(indexes["ghc-bignum"] == Counter(gmp.GHC_OBJECTS), "changed GHC integer archive")
    text = set(indexes["text"])
    _need({"Validate.o", "Native.o", "measure_off.o"} <= text
          and not {"Simd.o", "validate_utf8.o", "simdutf.o"} & text, "unexpected text archive")
    return indexes


def _generated(target, generated, units):
    registry = embedded._registry(target)
    for name in ("Lexer", "Parser"):
        package, path = (("alex", "data/AlexTemplate.hs") if name == "Lexer" else
                         ("happy-lib", "data/HappyTemplate.hs"))
        template = generated[path]
        data = _bytes(generated[name + ".hs"])
        _need(_sha(template) == registry[package]["files"][path] and data.count(template) == 1
              and re.findall(rb"^module[ \t]+([^\s(]+)", data, re.M) == [b"Toml.Syntax." + name.encode()],
              "unverified generated TOML " + name)
    paths = _bytes(generated["Paths_repoconductor.hs"]).decode()
    version = units[APP]["pkg-version"].replace(".", ",")
    _need("\nmodule Paths_repoconductor (" in paths and
          re.findall(r"^version = (.*)$", paths, re.M) == [f"Version [{version}] []"],
          "unverified generated Paths module")
    if target == MAC:
        gmp_table.verify(_bytes(generated["required.o"]))
    source = generated["sources"]
    _need(type(source) is dict and source.keys() == set(registry), "incomplete embedded sources")
    for pkg, files in source.items():
        _need(type(files) is dict and files == registry[pkg]["files"], f"changed source evidence for {pkg}")


def selected(target, units, trace, link_map, symbols, indexes, observed, registered, listings, archives):
    """Join original ar order, all boot modules and the actual selected occurrences."""
    result = link_owners.verify(target, units, trace, link_map, symbols, indexes, observed)
    for pkg, modules in result["modules"].items():
        members = observed[pkg]["members"]
        _need(archives[pkg] == observed[pkg]["sha256"], "wrong boot library identity")
        ordered = [name for name in listings[pkg] if name not in ("__.SYMDEF", "__.SYMDEF SORTED")]
        _need(ordered == [row["name"] for row in members], "wrong boot library member order")
        supplied = {row["module"] for row in members if row["module"] is not None}
        _need(supplied == registered[pkg], "boot library and registration disagree")
        _need(not set(modules).intersection(routes.CUT | routes.SENSITIVE), "selected inactive POSIX route")
    return result


def verify(target, plan, link_map_bytes, symbols_bytes, registrations, generated) -> dict:
    """Require independent native evidence. Raise on unresolved selection."""
    root, units, _, paths, libs = _layout(target, plan)
    required = {"Lexer.hs", "Parser.hs", "Paths_repoconductor.hs", "data/AlexTemplate.hs",
                "data/HappyTemplate.hs", "archives", "interfaces", "sources", "files",
                "expected_files", "archive_hashes", "linked", "boot_members"}
    if target == MAC:
        required.add("required.o")
    _need(type(generated) is dict and generated.keys() == required, "missing generated or build evidence")
    _generated(target, generated, units)
    registered = _registrations(units, registrations)
    indexes = _indexes(generated["archives"])
    digests = generated["archive_hashes"]
    _need(type(digests) is dict and digests.keys() == LIBS and all(
        type(h) is str and re.fullmatch("[0-9a-f]{64}", h) for h in digests.values()), "missing archive digests")
    trace = _Trace(target, libs, paths[APP], root)
    if target == MAC:
        _need(_bytes(link_map_bytes).startswith(("# Path: " + units[APP]["bin-file"] + "\n").encode()),
              "wrong dashboard link output")
        _darwin(link_map_bytes, symbols_bytes, trace)
    else:
        _linux(link_map_bytes, symbols_bytes, trace, target)
    report = trace.finish(indexes)
    interfaces = _interfaces(units, registered, trace, generated["interfaces"])
    report["owners"] = selected(target, units, trace, link_map_bytes, symbols_bytes, indexes,
                                generated["boot_members"], registered,
                                {k: raw.decode().splitlines() for k, raw in generated["archives"].items()},
                                digests)
    files = generated["files"]
    _need(files == generated["expected_files"], "package inventory mismatch")
    _materials(target, files)
    binary = files.get("bin/repoconductor")
    linked = generated["linked"]
    _need(type(binary) is dict and type(binary.get("sha256")) is str
          and re.fullmatch("[0-9a-f]{64}", binary["sha256"])
          and type(linked) is str and re.fullmatch("[0-9a-f]{64}", linked)
          and (target != MAC or binary.get("sha256") == linked), "wrong delivered dashboard")
    report.update(target=target, linked=linked, packaged=binary["sha256"], interfaces=interfaces,
                  registrations={k: _sha(v) for k, v in registrations.items()}, archives=digests,
                  archive_indexes={k: _sha(v) for k, v in generated["archives"].items()},
                  inventory=_sha(json.dumps(files, sort_keys=True, separators=(",", ":")).encode()),
                  generated={k: _sha(v) for k, v in generated.items() if type(v) is bytes},
                  link_map=_sha(link_map_bytes), symbols=_sha(symbols_bytes),
                  conditional=embedded._platform(target),
                  exclusions=[DYNAMIC, VALIDATE + ".Simd"],
                  scope="Exclusions cover the audited code and source kit. Missing named member or "
                        "symbol witnesses alone do not rule out inlining or data contributions.")
    return report


def _file(path):
    _need(path.resolve(strict=True) == path and stat.S_ISREG(path.lstat().st_mode),
          "invalid evidence file")
    return path


def _inspect(root, retain, *args):
    result = subprocess.run(args, cwd=root, stdin=subprocess.DEVNULL, capture_output=True,
                            timeout=30,
                            env={"HOME": str(root), "TMPDIR": str(root), "PATH": "/usr/bin:/bin",
                                 "LANG": "C", "LC_ALL": "C", "GHC_ENVIRONMENT": "-"})
    if retain is not None:
        with retain.open("xb") as f:
            f.write(result.stdout)
        if result.stderr:
            with retain.with_suffix(".stderr").open("xb") as f:
                f.write(result.stderr)
    result.check_returncode()
    return _bytes(result.stdout)


def evidence(root, authenticated_sources, target, plan, package, expected_files, *, retain=None):
    """Collect only from a trusted private compiler and independently checked tree.

    The build owner supplies the exact linked binary's nm/readelf output and
    linker map to verify. Linux post-link loader edits are reconciled by the
    native loader check, separately from this unstripped link witness.
    Pass a fresh directory directly under root as retain to preserve raw
    compiler evidence for private diagnosis. It must not be published.
    """
    expected_root, units, db, paths, libs = _layout(target, plan)
    _need(isinstance(root, Path) and root == expected_root == root.resolve(strict=True)
          and root.stat().st_uid == os.getuid() and not root.stat().st_mode & 0o077,
          "expected stable private dashboard build")
    targets.check_host(target)
    if retain is not None:
        _need(isinstance(retain, Path) and retain.parent == root, "invalid diagnostic directory")
        retain.mkdir(mode=0o700)
    actual = archives.inventory(package)
    _need(actual == expected_files, "unexpected package contents")
    _materials(target, actual)
    registrations = {u["id"]: _file(db / (u["id"] + ".conf")).read_bytes()
                     for p, u in units.items() if p in BOOT}
    if retain is not None:
        for uid, data in registrations.items():
            with (retain / (uid + ".conf")).open("xb") as f:
                f.write(data)
    registered = _registrations(units, registrations)
    project = paths[APP].parent
    toml = paths["toml-parser"] / "Toml/Syntax"
    embedded.check_generated(authenticated_sources, toml / "Lexer.hs", toml / "Parser.hs")
    generated = {
        "files": actual, "expected_files": expected_files, "linked": archives.digest(_file(project / APP)),
        "Lexer.hs": _file(toml / "Lexer.hs").read_bytes(),
        "Parser.hs": _file(toml / "Parser.hs").read_bytes(),
        "Paths_repoconductor.hs": _file(project / "autogen/Paths_repoconductor.hs").read_bytes(),
        "archives": {}, "archive_hashes": {}, "sources": {}, "interfaces": {},
    }
    if target == MAC:
        generated["required.o"] = _file(root / "required-gmp/required.o").read_bytes()
    for p, record in embedded._registry(target).items():
        generated["sources"][p] = {}
        for path, digest in record["files"].items():
            data = embedded._source(authenticated_sources, p, path, digest)
            generated["sources"][p][path] = _sha(data)
            if path in ("data/AlexTemplate.hs", "data/HappyTemplate.hs"):
                generated[path] = data
    for path, pkg in libs.items():
        archive = _file(Path(path))
        listing = retain / (pkg + ".members") if retain is not None else None
        generated["archives"][pkg] = _inspect(root, listing, "/usr/bin/ar", "-t", archive)
        generated["archive_hashes"][pkg] = archives.digest(archive)
    generated["boot_members"] = link_owners.archive(target, units, {
        pkg: _file(Path(path)).read_bytes() for path, pkg in libs.items() if pkg in link_owners.PACKAGES})
    ghc = (root / "ghc/bin/ghc").resolve(strict=True)
    _need(ghc.is_relative_to(root / "ghc") and ghc.is_file(), "wrong private GHC")
    for pkg in sorted(_active_units(units)):
        base = paths[pkg]
        modules = {".".join(p.relative_to(base).with_suffix("").parts): p for p in base.rglob("*.hi")}
        if pkg in registered:
            _need(modules.keys() == registered[pkg], f"incomplete {pkg} registration or interfaces")
        inspected = {}
        for module, path in sorted(modules.items()):
            if module.startswith(DYNAMIC) or pkg == "text" and module not in (VALIDATE, VALIDATE + ".Native"):
                continue
            dump = retain / (pkg + "-" + module + ".iface") if retain is not None else None
            inspected[module] = _inspect(root, dump, ghc, "-dppr-cols=100000", "--show-iface", _file(path))
        generated["interfaces"][pkg] = inspected
    return registrations, generated
