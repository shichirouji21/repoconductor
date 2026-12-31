#!/usr/bin/env python3
"""Checks the notices of an extracted archive against the pinned sources, without the packager's code or its lists.

What has to be there comes from the build plan and the linker's record. Each package names its own licence file. A
search through the sources of all of them looks for statements of other holders, licences and origins; each must be in
the archive or in the reviewed list "accounted" of components.json. The search reads every text file of the packages
except the reviewed directories and knows only the words below. It supports a person's review of the sources and does not
prove that nothing is missing. Code or data taken over without a word about it stays unseen: a person who read the sources
found the entries under "found by reading", and the check only holds them in place.

What no check can say for itself is the word of that review: why a directory is passed over, why a statement is prose or
needs no text, which text answers a named origin, and the name of that text's licence. A credit that the review explains
still has to be in the archive."""

import collections
import io
import json
import posixpath
import re
import tarfile

from common import CREDITS, HERE, LIBRARY, ROOT, components, need, pinned, sha256

GHC = "ghc-9.10.3"
# Packages without a licence file of their own, and the one that covers them: GHC's for its runtime system, and for the
# library of Happy that of Happy, the same project.
COVERED = {"rts": (f"{GHC}-src.tar.xz", f"{GHC}/LICENSE"), "happy-lib": ("happy-2.1.7.tar.gz", "happy-2.1.7/LICENSE")}
# Versions that GHC's build writes into the descriptions of its own libraries.
OWN_VERSIONS = {"@ProjectVersionMunged@": "9.10.3", "@ProjectVersionForLib@": "9.1003"}
SPDX = {"BSD3": "BSD-3-Clause", "BSD2": "BSD-2-Clause"}

HOLDER = re.compile(r"\bcopyright(ed)?\b|©|\([cC]\) *(\d{4}|(?-i:[A-Z][a-z.']))|\ball rights reserved\b", re.I)
GRANT = re.compile(r"permission is hereby granted|permission to use|redistribution and use", re.I)
TERMS = re.compile(r"\bpublic domain\b|\blicen[cs]ed (under|\S*code)|\bSPDX-License|\blicen[cs]e\s*:|\b(BSD|MIT|GPL|Apache)[- ]licen[cs]ed", re.I)
ORIGIN = re.compile(r"unicode\.org/Public|\b(automatically |auto-?)generated\b|\b(re)?port(ed)? (of|from)\b|\binspired by\b|\(stolen\)|\bverbatim\b"
                    r"|\b(adapted|derived|copied|taken|borrowed|ported|stolen|stole|ripped|vendored|lifted|translated|modified|pinched|cribbed)\b.{0,60}\b(from|by)\b"
                    r"|\b(copy|adaptation|translation|transcription|modification) of (the |a )?(?-i:[A-Z])"
                    r"|\boriginal(ly)? (from|by|written|contributed|author|code|implementation)\b|\bmodified version of\b"
                    r"|\bbased (up)?on (the |some |a )?([\w@'`.-]+ ){0,2}(code|implementation|source|work|version|library|package|module)\b|\bcourtesy of\b"
                    r"|\b(implementation|version|code|algorithm|function|routine)s? (is |was |are |were )?(due to|by|from) (?-i:[A-Z])|\b(contributed|written) by\b"
                    r"|\bwritten based on\b|\bbased on defs\b|\b(steal|borrow|mimick?s?|cribbed)\b.{0,60}\b(from|technique|approach)\b|\bcredit(s|ed)? to\b"
                    r"|\b(suggested|implemented|proposed|posted) by (?-i:[A-Z][a-z]+ [A-Z])|\brewritten by\b", re.I)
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
    """The first and the last line of the comment around a line, or of the whole text where there is no comment."""
    for opening, closing in (("/*", "*/"), ("{-", "-}")):
        first = next((i for i in range(at, -1, -1) if opening in lines[i]), None)
        last = next((i for i in range(at, len(lines)) if closing in lines[i]), None)
        if first is not None and last is not None and not any(closing in line for line in lines[first:at]):
            return first, last
    leader = re.match(r"\s*(--|//|#|dnl\b)", lines[at])
    if not leader:
        return 0, len(lines) - 1
    first = last = at
    while first and lines[first - 1].strip().startswith(leader[1]):
        first -= 1
    while last + 1 < len(lines) and lines[last + 1].strip().startswith(leader[1]):
        last += 1
    return first, last


def continues(first, said, line):
    """Whether a line goes on with the holders that began in the first one: the list is not over, or the line stands under
    the text of a field and starts no other one."""
    text = line_text(line)
    if not text or re.match(r"[\w-]+\s*:(\s|$)", text) or HOLDER.search(text):
        return False
    field = re.match(r"\W*copyright\s*:\s*", first, re.I)
    return said.endswith((",", " and")) or bool(field) and len(line) - len(line.lstrip(" \t*-/;,")) >= field.end()


def sentence(lines, at):
    """The text from a line to the end of its sentence, but no more than three lines and nothing after the comment."""
    said, leader = line_text(lines[at]), re.match(r"\s*(--|//|#)?", lines[at])[1]
    for before, line in zip(lines[at:at + 2], lines[at + 1:at + 3]):
        if said.endswith(".") or not line_text(line) or re.search(r"\*/|-\}", before) or leader and not line.strip().startswith(leader):
            break
        said += " " + line_text(line)
    return said


def statements(text):
    """What a source file says about holders, terms and origins, as (kind, line number, text)."""
    lines, passed = text.splitlines(), 0
    grants = {}
    for at, line in enumerate(lines):
        if GRANT.search(line) and not any(first <= at <= last for first, last in grants):
            first, last = comment(lines, at)
            grants[first, last] = at
            yield "grant", at + 1, "\n".join(lines[first:last + 1])
    for at, line in enumerate(lines):
        said = line_text(line)
        if at < passed or any(first <= at <= last for first, last in grants) or OWN_TERMS.fullmatch(said):
            continue  # a part of the statement before, of a grant that counts as a whole, or no statement
        if HOLDER.search(said):
            passed = at + 1
            while passed < len(lines) and continues(line, said, lines[passed]):
                said += " " + line_text(lines[passed])
                passed += 1
            yield "holder", at + 1, said
        elif TERMS.search(said):
            yield "holder", at + 1, said if re.match(r"[\w-]+\s*:", said) else sentence(lines, at)
        elif ORIGIN.search(said):
            yield "origin", at + 1, sentence(lines, at)


def files_of(archive):
    """The files of a source archive by name; a link counts as the file it names. Of GHC only what can reach a program: utils/fs
    where GHC's configure puts it for the runtime system, and beside it genapply, which writes a part of that system."""
    files, links = {}, []
    with tarfile.open(fileobj=io.BytesIO(archive)) if isinstance(archive, bytes) else tarfile.open(archive) as tar:
        for member in tar:
            if not member.name.startswith(GHC) or re.match(rf"{GHC}/(LICENSE$|rts/|libraries/|libffi-tarballs/|utils/fs/fs\.|utils/genapply/Main\.hs$)", member.name):
                if member.isfile():
                    files[re.sub(f"^{GHC}/utils/(fs/)?", f"{GHC}/rts/", member.name)] = tar.extractfile(member).read()
                elif member.issym() or member.islnk():
                    links.append((member.name, member.linkname if member.islnk() else
                                  posixpath.normpath(posixpath.join(posixpath.dirname(member.name), member.linkname))))
    files.update({name: files[target] for name, target in links if target in files})
    return files


def closure(plan):
    """The library units of the program, and the packages of the programs that generated a part of them."""
    units = {unit["id"]: unit for unit in plan["install-plan"]}

    def reach(waiting):
        found = {}
        while waiting:
            unit = units[waiting.pop()]
            if unit["id"] not in found:
                found[unit["id"]] = unit
                waiting += unit["depends"]
        return found
    program, = (unit for unit in units.values() if unit.get("component-name") == "exe:repoconductor")
    libraries = reach(list(program["depends"]))
    tools = {tool for unit in [program, *libraries.values()] for tool in unit.get("exe-depends", ())}
    made = {unit["pkg-name"]: unit for unit in reach(list(tools)).values() if unit["type"] != "pre-existing"}
    return libraries, {name: unit for name, unit in made.items() if name not in {known["pkg-name"] for known in libraries.values()}}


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


def archive(unit):
    """The file with a unit's objects."""
    return f"libHS{unit}{'_thr' if unit.startswith('rts-') else ''}.a"


def owners(units, inputs, packages, reviewed):
    """Everything that the linker took into the program has an owner: this build, a unit of Cabal's plan, or a reviewed
    work that Cabal does not see. Returns the names of the last, with what was found and what is wrong."""
    known = {archive(name) for name in units}
    used, said, problems = set(), [], []
    for item, path in sorted({(f"{(library or alone).rpartition('/')[2]}{f'({member})' if member else ''}", library or alone) for library, member, alone in inputs}):
        name = path.rpartition("/")[2]
        if name in known:
            said += [f"static library {name}"] if item == name or f"static library {name}" not in said else []
        elif name.startswith("libgmp.") and not re.search(r"/linked/libgmp\.(so|dylib)$", path):
            problems.append(f"the linker read another GMP than the pinned one: {path}")
        # The program's own objects, and shared libraries, which the check of the binaries lists.
        elif not re.search(r"/repoconductor-tmp/.+\.o$|/ghc\d+_\d+/ghc_\d+\.o$|\.(so(\.[\d.]+)?|tbd|dylib)$|^linker (synthesized|stubs)$", path):
            who = next((who for who, entry in reviewed.items() if any(re.fullmatch(rule, item) for rule in entry["objects"])), None)
            package, version = packages.get(path, ("", ""))
            said.append(f"{who}: {item} {package} {version}".rstrip())
            if not who:
                problems.append(f"nobody reviewed {item}, which the linker read")
                continue
            used.add(who)
            wanted = reviewed[who].get("version")
            if wanted and version.rpartition(":")[2].partition("-")[0] != wanted:
                problems.append(f"{item} is from {package or 'an unknown package'} {version} and the review is about {who} {wanted}")
    return used, said, problems


class Notices:
    def __init__(self, tree, sources, plan, record, target, reviewed=None, read=None, packages=None):
        self.place, self.sources, self.target = tree / "licenses", sources, target
        self.reviewed = reviewed or components()
        self.problems, self.expected, self.rows, self.said = [], {}, {}, []
        self.read = {} if read is None else read  # the sources and what they say, for more than one check in a row
        self.actual = {str(path.relative_to(self.place)): path.read_bytes() for path in self.place.rglob("*") if path.is_file()}
        libraries, tools = closure(plan)
        inputs = linked(record, target)
        self.objects = [" ".join(parts) for parts in inputs]
        self.beside, said, problems = owners(libraries, inputs, packages or {}, self.reviewed["runtime"])
        self.said += said
        self.problems += problems
        # The objects of each library that the linker took.
        self.members = {name: {member for library, member, _ in inputs if member and library.endswith("/" + file)}
                        for name, file in [("libffi", "libCffi.a"), *((unit["pkg-name"], archive(name)) for name, unit in libraries.items())]}
        self.used = collections.defaultdict(set)  # the terms of an origin, and the packages that need them
        found = {unit["pkg-name"]: self.package(unit, "a library of the program") for unit in libraries.values()}
        found.update({name: self.package(unit, "generated a part of the TOML reader") for name, unit in tools.items()})
        found.update({name: self.nested(name) for name in self.beside if "file" not in self.reviewed["runtime"][name]})
        self.search(found)
        self.others()
        self.compare()
        self.said.insert(0, f"{len(libraries)} libraries, {len(tools)} packages of generators, {len(inputs)} linker inputs, {len(self.actual)} files")

    def source(self, name):
        path = pinned(self.sources, name, self.reviewed)
        if name not in self.read:
            self.read[name] = files_of(path)
        return self.read[name]

    def nested(self, name):
        """A library whose source archive lies inside GHC's. It has no description for Cabal; the file's name has the version."""
        ghc = self.source(GHC + "-src.tar.xz")
        (path, version), = [(path, match[1]) for path in ghc for match in [re.fullmatch(rf"{GHC}/{name}-tarballs/{name}-([\d.]+)\.tar\.gz", path)] if match]
        if path not in self.read:
            self.read[path] = files_of(ghc[path])
        root, home = f"{name}-{version}/", f"packages/{name}-{version}/"
        text = self.expected[home + "LICENSE"] = self.read[path][root + "LICENSE"]
        licence = "MIT" if "permission is hereby granted free of charge" in words(text.decode()) else "unknown"
        self.rows[name] = (name, version, licence, home + "LICENSE", "a library of the program")
        return home, words(text.decode()), {item[len(root):]: data for item, data in self.read[path].items() if item.startswith(root) and item != root + "LICENSE"}

    def package(self, unit, role):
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
        need(field["license-files?"] or name in COVERED, f"{name}: names no licence file")
        archive, notice = (None, root + field["license-files?"]) if field["license-files?"] else COVERED[name]
        text = (self.source(archive) if archive else files).get(notice)
        need(text, f"{name}: no licence file {notice}")
        home = f"packages/{name}-{version}/"
        place = home + notice.rpartition("/")[2]
        self.expected[place] = text
        self.rows[name] = (name, version, SPDX.get(field["license"], field["license"]), place, role)
        return home, words(text.decode()), {path[len(root):]: data for path, data in files.items() if path.startswith(root) and path != notice}

    def search(self, packages):
        """Compares every statement in the packages' sources with the archive and the reviewed list, and back."""
        accounted = self.reviewed["accounted"]
        # Of the works that only another platform's program contains, nothing can be found here.
        elsewhere = {name for name, entry in self.reviewed["packages"].items() if self.target not in entry.get("targets", [self.target])}
        unused = {rule[0] for rule in accounted["passed over"] if not any(rule[0].startswith(f"^{name}/") for name in elsewhere)}
        unused |= {(name, text) for part in ("prose", "origins") for name, texts in accounted[part].items() if name not in elsewhere for text in texts}
        counts = collections.Counter()
        for entry in accounted["found by reading"]:
            name, path, at = entry["package"], entry["path"], entry["line"]
            lines = packages[name][2].get(path, b"").decode(errors="replace").splitlines()
            if lines[at - 1:at] != [entry["says"]]:
                self.problems.append(f"{name}: {path}:{at} no longer says {entry['says']!r}")
            for wanted in entry["need"]:
                self.used[wanted].add(name)
                if wanted not in self.actual:
                    self.problems.append(f"{name}: {path}:{at} needs {wanted}, which is missing")
        for name, (home, licence, files) in sorted(packages.items()):
            shipped = {path: words(data.decode()) for path, data in self.actual.items() if path.startswith(home)}
            everything, credits = licence + "".join(shipped.values()), self.actual.get(home + "CREDITS.txt", b"").decode()
            seen, stems = set(), set()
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
                if re.search(r"\.(c|cmm|S|s|hs|hsc|x|y)$", path):  # what a compiler or generator takes, so no header
                    stems |= {posixpath.basename(path).partition(".")[0], *(made for made, source, _ in accounted["generated"] if source == f"{name}/{path}")}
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
                    for wanted in (reviewed or {}).get("need", ()):
                        self.used[wanted].add(name)
                        if wanted not in self.actual:
                            self.problems.append(f"{name}: {path}:{line} says {said!r}, and {wanted} is missing")
                    if reviewed and "unlinked" in reviewed:
                        self.absent(reviewed["unlinked"], f"{name}/{path}")
                    inside = words(said).strip() in everything
                    if kind == "origin" and not (reviewed or prose):
                        self.problems.append(f"{name}: unreviewed origin in {path}:{line}: {said!r}")
                    if reviewed and not inside:
                        self.problems.append(f"{name}: the archive lacks the credit of {path}:{line}: {said!r}")
                    if kind != "origin" and not (inside or prose or own(words(said), licence)):
                        self.problems.append(f"{name}: the archive lacks a statement of {path}:{line}: {said.splitlines()[0]!r}")
            self.problems += [f"{name}: {member} is linked, and no source file of that name was searched"
                              for member in sorted(self.members.get(name, ())) if member.partition(".")[0] not in stems]
            # Nothing in the credits is invented: each line is a statement above or part of a passage from the file it names.
            head = CREDITS.format(name=name, version=home[len(f"packages/{name}-"):-1])
            if credits and not credits.startswith(head):
                self.problems.append(f"{name}: CREDITS.txt begins with another text")
            lines, *passages = re.split(r"^From (\S+):\n\n", credits[len(head):], flags=re.M)
            for line in lines.splitlines():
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
        rows = [("RepoConductor", "", "BSD-2-Clause", "repoconductor/LICENSE", "the program"), *(self.rows[name] for name in sorted(self.rows))]
        for name, entry in sorted(self.reviewed["origins"].items()):
            path = f"origins/{name}{'-' + entry['version'] if entry['version'] else ''}/{entry['file']}"
            data = pinned(self.sources, entry["source"], self.reviewed).read_bytes() if "notice" not in entry else self.source(entry["source"])[entry["notice"]]
            self.expected[path] = data
            rows.append((name, entry["version"], entry["licence"], path, f"credited in {', '.join(sorted(self.used[path]))}"))
        gmp = self.source("gmp-6.3.0.tar.xz")
        for name in ("COPYING.LESSERv3", "COPYINGv3"):
            self.expected[f"gmp-6.3.0/{name}"] = gmp[f"gmp-6.3.0/{name}"]
        self.expected["gmp-6.3.0/gmp-6.3.0.tar.xz"] = pinned(self.sources, "gmp-6.3.0.tar.xz", self.reviewed).read_bytes()
        self.expected["gmp-6.3.0/build-gmp.sh"] = (HERE / "build-gmp.sh").read_bytes()
        rows.append(("GMP", "6.3.0", "LGPL-3.0-or-later", "gmp-6.3.0/COPYING.LESSERv3", f"lib/{LIBRARY[self.target]}"))
        note = ""
        for name, entry in sorted((name, self.reviewed["runtime"][name]) for name in self.beside if "file" in self.reviewed["runtime"][name]):
            path = f"runtime/{name}-{entry['version']}/{entry['file']}"
            self.expected[path] = pinned(self.sources, entry["source"], self.reviewed).read_bytes()
            rows.append((entry["name"], entry["version"], entry["licence"], path, "added by the C compiler"))
            note = self.reviewed["runtime note"] + "\n\n"
        unsettled = [f"- {name}: {said}\n" for name, texts in sorted(self.reviewed["accounted"]["origins"].items())
                     for said, entry in texts.items() if entry.get("open")]
        table = ["| " + " | ".join(row) + " |\n" for row in rows]
        self.expected["README.md"] = (HERE / "NOTICE.md").read_text().replace("LIBRARY", LIBRARY[self.target]) \
            .replace("RUNTIME\n", note).replace("OPEN\n", "".join(unsettled)).replace("TABLE\n", "".join(table)).encode()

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
    packages = {path: (package, version) for path, package, version in map(str.split, (record / "runtime.txt").read_text().splitlines())}
    found = Notices(tree, sources, plan, (record / "link.map").read_text(errors="replace"), target, reviewed, read, packages)
    need(not found.problems, "notices:\n  " + "\n  ".join(found.problems))
    return found.said
