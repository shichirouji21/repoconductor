#!/usr/bin/env python3
"""Checks the notices of an extracted archive against the pinned sources, without the packager's code or its lists.

What has to be there comes from the build plan and the linker's record. Each package names its own licence file. A
search through the sources of all of them looks for statements of other holders, licences and origins; each must be in
the archive or in the reviewed list "accounted" of components.json. The search reads every text file of the packages
except the reviewed directories, one line at a time, and knows only the words below. It supports a person's review of
the sources and does not prove that nothing is missing."""

import collections
import json
import posixpath
import re
import tarfile

from common import HERE, LIBRARY, ROOT, components, need, pinned, sha256

GHC = "ghc-9.10.3"
# Versions that GHC's build writes into the descriptions of its own libraries.
OWN_VERSIONS = {"@ProjectVersionMunged@": "9.10.3", "@ProjectVersionForLib@": "9.1003"}
SPDX = {"BSD3": "BSD-3-Clause", "BSD2": "BSD-2-Clause"}

HOLDER = re.compile(r"\bcopyright(ed)?\b|©|\([cC]\) *(\d{4}|The [A-Z]|[A-Z][^()]*\d{4})", re.I)
GRANT = re.compile(r"permission is hereby granted|permission to use|redistribution and use", re.I)
TERMS = re.compile(r"\bpublic domain\b|\blicen[cs]ed (under|\S*code)|\bSPDX-License|\blicen[cs]e\s*:|\b(BSD|MIT|GPL|Apache)[- ]licen[cs]ed", re.I)
ORIGIN = re.compile(r"unicode\.org/Public|\b(automatically |auto-?)generated\b|\b(adapted|derived|copied|taken|borrowed|ported|stolen|ripped|vendored|lifted|translated|modified)\b.{0,60}\b(from|by)\b"
                    r"|\boriginal(ly)? (from|by|written|contributed|author|code|implementation)\b|\bmodified version of\b"
                    r"|\bbased on (the |some )?(code|implementation|source|work)\b|\bcourtesy of\b", re.I)
# What a file says of itself when the licence of its own package is meant.
OWN_TERMS = re.compile(r"licen[cs]e(-files?)?\s*:\s*(BSD-?style\b.*|see (the file )?libraries/\S+|BSD-?[23]?(-clause)?( \(see .*\))?|LICENSE\S*)?", re.I)


def words(text):
    return " " + " ".join(re.findall(r"[^\W_]+", text.lower())) + " "


def line_text(line):
    return re.sub(r"\s+", " ", line.strip(" \t\r\n*#-/|{};%!>\\\"")).strip()


def own(said, licence):
    """Whether a statement names a holder whom the package's own licence file names, whatever the years."""
    holder = re.sub(r" (copyright|copyrighted|c|portions|\d{4})(?= )", "", re.sub(r" (copyright|copyrighted|c|portions|\d{4})(?= )", "", said)).strip()
    return bool(holder) and f" {holder} " in licence


def comment(lines, at):
    """The whole comment around a line, or the whole text where there is no comment."""
    for opening, closing in (("/*", "*/"), ("{-", "-}")):
        first = next((i for i in range(at, -1, -1) if opening in lines[i]), None)
        last = next((i for i in range(at, len(lines)) if closing in lines[i]), None)
        if first is not None and last is not None and not any(closing in line for line in lines[first:at]):
            return lines[first:last + 1]
    leader = re.match(r"\s*(--|//|#|dnl\b)", lines[at])
    if not leader:
        return lines
    first = last = at
    while first and lines[first - 1].strip().startswith(leader[1]):
        first -= 1
    while last + 1 < len(lines) and lines[last + 1].strip().startswith(leader[1]):
        last += 1
    return lines[first:last + 1]


def statements(text):
    """What a source file says about holders, terms and origins, as (kind, line number, text)."""
    lines, joined = text.splitlines(), 0
    for at, line in enumerate(lines):
        said = line_text(line)
        if at < joined:
            continue
        if GRANT.search(said):
            yield "grant", at + 1, "\n".join(comment(lines, at))
        elif HOLDER.search(said) or TERMS.search(said):
            if OWN_TERMS.fullmatch(said):
                continue
            joined = at + 1
            while said.endswith((",", " and", "included in", "in the", "liable for", "the following")) and joined < len(lines) and not re.match(r"licen[cs]e\b", line_text(lines[joined]) or "licence", re.I):
                said += " " + line_text(lines[joined])
                joined += 1
            yield "holder", at + 1, said
        elif ORIGIN.search(said):
            yield "origin", at + 1, said


def files_of(archive):
    """The files of a source archive by name; a link counts as the file it names. Of GHC only what can reach a program."""
    files, links = {}, []
    with tarfile.open(archive) as tar:
        for member in tar:
            if not member.name.startswith(GHC) or re.match(rf"{GHC}/(LICENSE$|rts/|libraries/|libffi-tarballs/)", member.name):
                if member.isfile():
                    files[member.name] = tar.extractfile(member).read()
                elif member.issym() or member.islnk():
                    links.append((member.name, member.linkname if member.islnk() else
                                  posixpath.normpath(posixpath.join(posixpath.dirname(member.name), member.linkname))))
    files.update({name: files[target] for name, target in links if target in files})
    return files


def closure(plan):
    """The library units of the program and the units of the programs that generated a part of them."""
    units = {unit["id"]: unit for unit in plan["install-plan"]}
    program, = (unit for unit in units.values() if unit.get("component-name") == "exe:repoconductor")
    libraries, waiting = {}, list(program["depends"])
    while waiting:
        unit = units[waiting.pop()]
        if unit["id"] not in libraries:
            libraries[unit["id"]] = unit
            waiting += unit["depends"]
    tools = {tool for unit in libraries.values() for tool in unit.get("exe-depends", ())}
    return libraries, {name: units[name] for name in tools | set(program.get("exe-depends", ()))}


def linked(record, target):
    """The files that the linker read, as (library or empty, object)."""
    if target == "macos-arm64":
        part = record.split("# Object files:\n")[1].split("# Sections:\n")[0]
        names = [line.split("] ", 1)[1] for line in part.splitlines() if "] " in line]
    else:
        names = [line[5:] for line in record.splitlines() if line.startswith("LOAD ")]
        names += re.findall(r"^(/\S+\.a\(\S+\))$", record, re.M)
    need(len(names) > 30, "the linker's record lists no inputs")
    return [re.fullmatch(r"(?:(.*\.a)(?:\[\d+\])?\((.*)\)|(.*))", name).groups(default="") for name in names]


class Notices:
    def __init__(self, tree, sources, plan, record, target, reviewed=None, read=None):
        self.place, self.sources, self.target = tree / "licenses", sources, target
        self.reviewed = reviewed or components()
        self.problems, self.expected, self.rows, self.said = [], {}, set(), []
        self.read = {} if read is None else read  # the sources and what they say, for more than one check in a row
        self.actual = {str(path.relative_to(self.place)): path.read_bytes() for path in self.place.rglob("*") if path.is_file()}
        libraries, tools = closure(plan)
        inputs = linked(record, target)
        self.objects = [" ".join(parts) for parts in inputs]
        self.libraries(libraries, inputs)
        found = {unit["pkg-name"]: self.package(unit) for unit in libraries.values()}
        for unit in tools.values():
            self.package(unit)
        self.search(found)
        self.others()
        self.compare()
        self.said.insert(0, f"{len(found)} libraries, {len(tools)} generators, {len(inputs)} linker inputs, {len(self.actual)} files")

    def source(self, name):
        path = pinned(self.sources, name, self.reviewed)
        if name not in self.read:
            self.read[name] = files_of(path)
        return self.read[name]

    def libraries(self, units, inputs):
        """Every static library that the linker read belongs to a unit of the plan or is a reviewed one."""
        known = {f"libHS{name}{'_thr' if name.startswith('rts-') else ''}.a" for name in units}
        reviewed = self.reviewed["static libraries"].get(self.target, {})
        for name in sorted({path.rpartition("/")[2] for path, _, _ in inputs if path} |
                           {path.rpartition("/")[2] for _, _, path in inputs if path.endswith(".a")}):
            self.said.append(f"static library {name}")
            if name not in known and name not in reviewed:
                self.problems.append(f"static library without an owner: {name}")

    def package(self, unit):
        """A package's files, and what its own description says about its version and its licence file."""
        name, version = unit["pkg-name"], unit["pkg-version"]
        if unit["type"] == "pre-existing":
            files = self.source(GHC + "-src.tar.xz")
        else:
            archive = f"{name}-{version}.tar.gz"
            files = self.source(archive)
            if unit["pkg-src-sha256"] != sha256(self.sources / archive):
                self.problems.append(f"{name}: the build used another source than {archive}")
        described = [path for path in files if re.fullmatch(rf"({GHC}/(libraries/)?(NAME/){{1,2}}|NAME-[\d.]+/)NAME\.cabal(\.in)?".replace("NAME", re.escape(name)), path)]
        need(len(described) == 1, f"{name}: described in {described}")
        text = files[described[0]].decode()
        root = described[0].rpartition("/")[0] + "/"
        field = {key: (re.findall(rf"^{key}[ \t]*:[ \t]*(\S+)", text, re.I | re.M) or [None])[0] for key in ("version", "license", "license-files?")}
        stated = field["version"]
        for munged, meaning in OWN_VERSIONS.items():
            stated = stated.replace(munged, meaning)
        if stated != version:
            self.problems.append(f"{name}: the source is version {stated} and the build used {version}")
        # The runtime system has no licence file of its own; GHC's covers it.
        notice = root + field["license-files?"] if field["license-files?"] else f"{GHC}/LICENSE" if name == "rts" else None
        need(notice in files, f"{name}: no licence file {notice}")
        home = f"packages/{name}-{version}/"
        self.expected[home + notice.rpartition("/")[2]] = files[notice]
        self.rows.add((name, version, SPDX.get(field["license"], field["license"])))
        return home, words(files[notice].decode()), {path[len(root):]: data for path, data in files.items() if path.startswith(root) and path != notice}

    def search(self, packages):
        """Compares every statement in the packages' sources with the archive and the reviewed list, and back."""
        accounted = self.reviewed["accounted"]
        unused = {rule[0] for rule in accounted["passed over"]}
        unused |= {(name, text) for part in ("prose", "origins") for name, texts in accounted[part].items() for text in texts}
        counts = collections.Counter()
        for name, (home, licence, files) in sorted(packages.items()):
            shipped = {path: words(data.decode()) for path, data in self.actual.items() if path.startswith(home)}
            everything, credits = licence + "".join(shipped.values()), self.actual.get(home + "CREDITS.txt", b"").decode()
            seen = set()
            for path, data in sorted(files.items()):
                rule = next((rule for rule in accounted["passed over"] if re.search(rule[0], f"{name}/{path}")), None)
                if rule:
                    unused.discard(rule[0])
                    counts["passed over"] += 1
                    if len(rule) > 2:
                        self.absent(rule[2], f"{name}/{path}")
                    continue
                if b"\0" in data[:8192]:
                    self.problems.append(f"{name}: cannot read {path}")
                    continue
                counts["searched"] += 1
                if home + path in self.actual:
                    self.expected[home + path] = data
                key = ("statements", name, path)
                if key not in self.read:
                    self.read[key] = list(statements(data.decode(errors="replace")))
                for kind, line, said in self.read[key]:
                    counts[kind] += 1
                    seen.add(words(said))
                    reviewed = accounted["origins"].get(name, {}).get(said)
                    prose = said in accounted["prose"].get(name, ())
                    if reviewed or prose:
                        unused.discard((name, said))
                    if reviewed and "need" in reviewed and reviewed["need"] not in self.actual:
                        self.problems.append(f"{name}: {path}:{line} says {said!r}, and {reviewed['need']} is missing")
                    if reviewed and "unlinked" in reviewed:
                        self.absent(reviewed["unlinked"], f"{name}/{path}")
                    inside = words(said).strip() in everything
                    if kind == "origin" and not (reviewed or prose or inside):
                        self.problems.append(f"{name}: unreviewed origin in {path}:{line}: {said!r}")
                    if kind != "origin" and not (inside or prose or own(words(said), licence)):
                        self.problems.append(f"{name}: the archive lacks a statement of {path}:{line}: {said.splitlines()[0]!r}")
            # Nothing in the credits is invented: each line is a statement above or part of a passage from the file it names.
            head, *passages = re.split(r"^From (\S+):\n\n", credits, flags=re.M)
            for line in head.splitlines()[2:]:
                if line and words(line) not in seen:
                    self.problems.append(f"{name}: a credit that the source does not have: {line!r}")
            for path, passage in zip(passages[::2], passages[1::2]):
                if passage.strip().encode() not in files.get(path, b""):
                    self.problems.append(f"{name}: a passage that {path} does not have")
            if credits:
                self.expected[home + "CREDITS.txt"] = credits.encode()
        self.problems += [f"the reviewed list accounts for something that is not there: {item}" for item in sorted(map(str, unused))]
        self.said.append("search: " + ", ".join(f"{count} {name}" for name, count in sorted(counts.items())))

    def absent(self, name, place):
        if any(name.lower() in item.lower() for item in self.objects):
            self.problems.append(f"{place} was passed over, but {name} is linked")

    def others(self):
        """The project's own licence, the terms of credited origins, and GMP with its source."""
        self.expected["repoconductor/LICENSE"] = (ROOT / "LICENSE").read_bytes()
        self.rows.add(("RepoConductor", "", "BSD-2-Clause"))
        for name, entry in self.reviewed["origins"].items():
            path = f"origins/{name}{'-' + entry['version'] if entry['version'] else ''}/{entry['file']}"
            data = pinned(self.sources, entry["source"], self.reviewed).read_bytes() if "notice" not in entry else self.source(entry["source"])[entry["notice"]]
            self.expected[path] = data
            self.rows.add((name, entry["version"], entry["licence"]))
        gmp = self.source("gmp-6.3.0.tar.xz")
        for name in ("COPYING.LESSERv3", "COPYINGv3"):
            self.expected[f"gmp-6.3.0/{name}"] = gmp[f"gmp-6.3.0/{name}"]
        self.expected["gmp-6.3.0/gmp-6.3.0.tar.xz"] = pinned(self.sources, "gmp-6.3.0.tar.xz", self.reviewed).read_bytes()
        self.expected["gmp-6.3.0/build-gmp.sh"] = (HERE / "build-gmp.sh").read_bytes()
        self.rows.add(("GMP", "6.3.0", "LGPL-3.0-or-later"))
        readme = self.actual.get("README.md", b"").decode()
        self.expected["README.md"] = readme.encode()
        rows = [tuple(cell.strip() for cell in line.strip("|").split("|")) for line in readme.splitlines() if line.startswith("| ")][2:]
        if collections.Counter(row[:3] for row in rows) != collections.Counter(self.rows):
            self.problems.append(f"README.md lists other components: {sorted({row[:3] for row in rows} ^ self.rows)}")
        self.problems += [f"README.md names a text that is missing: {row[3]}" for row in rows if row[3] not in self.actual]
        for phrase in (f"lib/{LIBRARY[self.target]}", "GNU Lesser General Public License, version 3", "reverse engineer"):
            if phrase not in readme:
                self.problems.append(f"README.md does not say {phrase!r}")

    def compare(self):
        for name in sorted(self.expected.keys() | self.actual.keys()):
            if name not in self.actual:
                self.problems.append(f"missing: licenses/{name}")
            elif name not in self.expected:
                self.problems.append(f"no source accounts for licenses/{name}")
            elif self.expected[name] != self.actual[name]:
                self.problems.append(f"licenses/{name} differs from its source")
            else:
                self.said.append(f"same licenses/{name}")


def check(tree, sources, record, target, reviewed=None, read=None):
    """The observations, one line each. Refuses with every problem that was found."""
    plan = json.loads((record / "plan.json").read_text())
    found = Notices(tree, sources, plan, (record / "link.map").read_text(errors="replace"), target, reviewed, read)
    need(not found.problems, "notices:\n  " + "\n  ".join(found.problems))
    return found.said
