"""Private, replayable compiler observations for link_audit.

Inputs come from the trusted native job. The original interface binaries,
full --show-iface dumps and registrations stay there. This view preserves
typed observations and raw identities. Its digest must be independently
bound by the caller before offline use. It never grants transfer authority.
"""
from collections import defaultdict
import hashlib
import json
from pathlib import Path
import re
import struct

import embedded
import gmp_table
import hs_notices
import identity
import interface_routes as routes
import link_audit as audit
import sources


MODULE = r"[A-Z][A-Za-z0-9_']*(?:\.[A-Z][A-Za-z0-9_']*)*"
UNIT = r"[a-z][A-Za-z0-9_.-]*"
QUALIFIED = rf"(?:({UNIT}):)?({MODULE})"
IMPORT = re.compile(rf"import[ \t]+(?:((?:[-+!~./#\[\]]+|safe|unsafe|qualified|boot|[a-z]{{1,2}})"
                    rf"(?:[ \t]+(?:[-+!~./#\[\]]+|safe|unsafe|qualified|boot))*)[ \t]+)?"
                    rf"{QUALIFIED}(?:[ \t]+([a-f0-9]{{32}}))?[ \t]*")
SENSITIVE = ("DynamicLinker", "GModule", "simdutf", "validatezisimd", "validate.simd", "_hs_text_is_valid_utf8")
PRIVATE = re.compile(r"(?i)(?:/Users/|/home/|/root/|/var/folders/|github_pat_|gh[pousr]_[a-z0-9]{16}"
                     r"|AKIA[A-Z0-9]{16}|-----BEGIN |(?:token|secret|password|credential|api_key)=|Bearer )")
METADATA = set("""name version package-name lib-name id key component-id unit-id abi visibility
    exposed hidden trusted indefinite instantiated-with exposed-modules hidden-modules depends
    abi-depends import-dirs library-dirs library-dirs-static dynamic-library-dirs data-dir hs-libraries
    extra-libraries extra-libraries-static extra-ghci-libraries include-dirs includes cc-options
    cxx-options ld-options framework-dirs frameworks""".split())
OMIT = set("""license copyright maintainer author stability homepage package-url bug-reports synopsis
    description category haddock-interfaces haddock-html""".split())
TEMPLATES = {"Lexer.hs": ("alex", "data/AlexTemplate.hs"), "Parser.hs": ("happy-lib", "data/HappyTemplate.hs")}
PATHS = "Paths_repoconductor.hs"
GENERATED_MARKERS = (*SENSITIVE, "System.Posix", "SystemziPosix", routes.COMM, "SystemziProcessziCommunicationHandle")


def _need(ok, message):
    if not ok:
        raise ValueError(message)


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _same(actual, expected, message):
    _need(identity.encode(actual) == identity.encode(expected), message)


def _record(raw):
    return dict(sha256=_sha(raw), size=len(raw))


def _check_record(row, *fields):
    identity._fields(row, ("sha256", "size", *fields), "primary evidence")
    identity._hex(row["sha256"])
    identity._number(row["size"], "input size", 256 << 20)


def _plan(target, plan):
    root, _, _, _, libs = audit._layout(target, plan)
    expected_root = Path("/private/tmp" if target == audit.MAC else "/tmp") / ("repoconductor-build-" + target)
    _need(root == expected_root, "unknown compiler build root")
    pins = sources.lock(target)
    declarations = hs_notices._registry()["packages"]
    compiler, = [name for name, spec in pins.items() if name.startswith("ghc-") and spec["kind"] == "tool"]
    records = {}
    for unit in plan["install-plan"]:
        name = unit["pkg-name"]
        archive = ("ghc-9.10.3-src.tar.xz" if name in audit.BOOT else None if name == audit.APP
                   else f"{name}-{unit['pkg-version']}.tar.gz")
        metadata = declarations.get(name)
        records[unit["id"]] = dict(package=name, version=unit["pkg-version"], type=unit["type"],
                                   revision=unit.get("pkg-revision"), component=unit.get("component-name"),
                                   flags=unit.get("flags"), depends=unit["depends"],
                                   exe_depends=unit.get("exe-depends", []),
                                   declaration=metadata["declaration"] if metadata else "repoconductor.cabal",
                                   cabal_sha256=metadata["cabal_sha256"] if metadata else None,
                                   archive=archive, archive_sha256=pins[archive]["sha256"] if archive else None)
    return dict(compiler=plan["compiler-id"], abi=plan["compiler-abi"], distribution=compiler,
                distribution_sha256=pins[compiler]["sha256"], units=records,
                archives={pkg: str(Path(path).relative_to(root)) for path, pkg in libs.items()})


def _registration(data):
    parsed = audit._fields(data)
    _need(parsed.keys() <= METADATA | OMIT, "unknown registration field")
    return dict(**_record(data), fields={k: v for k, v in parsed.items() if k in METADATA},
                omitted={k: _record(v.encode()) for k, v in parsed.items() if k in OMIT})


def _modules(fields):
    result = {}
    for key in ("exposed-modules", "hidden-modules"):
        words = fields.get(key, "").replace(",", " ").split()
        i = 0
        while i < len(words):
            name = words[i]
            _need(re.fullmatch(MODULE, name) and name not in result, "invalid registered module")
            result[name] = None
            i += 1
            if i < len(words) and words[i] == "from":
                _need(i + 1 < len(words) and key == "exposed-modules" and
                      re.fullmatch(UNIT + ":" + MODULE, words[i + 1]), "invalid re-export")
                result[name] = words[i + 1].split(":")
                i += 2
    return result


def _directory(root, uid, key, path):
    # The official Darwin RTS registration names the CLT SDK directly.
    sdk = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/"
    sdk_dirs = {"include-dirs": "include/ffi", "library-dirs": "lib",
                "library-dirs-static": "lib", "dynamic-library-dirs": "lib"}
    rts = (root.name == "repoconductor-build-macos-arm64" and
           uid == "rts-1.0.2" and key in sdk_dirs and path == sdk + sdk_dirs[key])
    _need(".." not in Path(path).parts and (rts or path.startswith(
          (str(root) + "/", "/usr/lib/", "/usr/include/", "/lib/", "/System/Library/"))
          or path in ("/usr/lib", "/usr/include", "/lib")),
          "unexpected registration path")


def _registrations(rows, plan_units, root):
    """Match both package databases to the graph, including private Happy sublibraries."""
    required = {uid for uid, u in plan_units.items()
                if u["type"] == "pre-existing" or u["component"].startswith("lib")}
    identity._fields(rows, required, "compiler registrations")
    modules, boot = {}, {}
    for uid, row in rows.items():
        _check_record(row, "fields", "omitted")
        fields, omitted = row["fields"], row["omitted"]
        _need(type(fields) is dict and fields.keys() <= METADATA and
              type(omitted) is dict and omitted.keys() <= OMIT, "unknown registration data")
        for item in omitted.values():
            identity._fields(item, ("size", "sha256"), "omitted field")
            identity._hex(item["sha256"])
            _need(type(item["size"]) is int and 0 <= item["size"] <= row["size"], "wrong omitted size")
        for key, value in fields.items():
            if uid == "rts-1.0.2" and key == "ld-options":
                # GHC quotes each force-link argument. Keep the actual list in the evidence.
                darwin = root.name == "repoconductor-build-macos-arm64"
                if darwin:
                    _need(type(value) is str and _sha(value.encode()) ==
                          "6f44203062febb0bba9b5d0fc923febeee87d8623e03c369c4c412d4a12a76a8",
                          "unreviewed Darwin RTS link options")
                else:
                    _need(type(value) is str and value.split() and
                          all(re.fullmatch(r'"-Wl,-u,(?:ghczm(?:internal|prim)_|hs_)[a-zA-Z0-9_]+"', word)
                              for word in value.split()), "unreviewed RTS link options")
                continue
            _need(type(value) is str and re.fullmatch(r"[a-zA-Z0-9_.'+$/{}:,= ()\[\]-]*", value)
                  and not PRIVATE.search(value), "unsafe registration metadata")
            if key in ("exposed", "hidden", "trusted", "indefinite"):
                _need(value in ("True", "False"), "invalid registration flag")
            elif key == "visibility":
                _need(value in ("public", "private"), "invalid package visibility")
            elif key.endswith("libraries") or key in ("extra-libraries-static", "includes", "frameworks"):
                _need(all(re.fullmatch(r"[A-Za-z0-9_.+-]+", item) for item in value.split()),
                      "invalid registration linkage")
            if key.endswith("-dirs") or key in ("library-dirs-static", "data-dir"):
                _need(all(p.startswith(("/", "${pkgroot}", "$topdir", "${topdir}"))
                          for p in value.split()), "unreviewed registration directory")
            for path in re.findall(r"(?:^|[ =,]|-[ILF])(/[^ ,]*)", value):
                _directory(root, uid, key, path)
        unit = plan_units[uid]
        pkg = unit["package"]
        sub = (unit["component"] or "").partition(":")[2]
        name = f"z-{pkg}-z-{sub}" if sub else pkg
        _need(fields["name"] == name and fields["version"] == unit["version"] and
              fields["id"] == uid and fields.get("key", uid) == fields.get("unit-id", uid) == uid
              and fields.get("package-name", pkg) == pkg and fields.get("lib-name", "") == sub,
              "wrong registration identity")
        _need(sorted(fields.get("depends", "").split()) == sorted(unit["depends"]),
              "wrong registration dependencies")
        expected = [] if pkg == "happy-lib" and not sub else ["HS" + uid]
        _need(fields.get("hs-libraries", "").split() == expected, "wrong registered Haskell library")
        modules[uid] = _modules(fields)
        if pkg in audit.BOOT:
            # The RTS need not have Haskell interface material.
            _need((pkg == "rts" and not fields.get("abi")) or
                  re.fullmatch("[0-9a-f]{32}", fields.get("abi", "")), "invalid compiler ABI")
            boot[uid] = "".join(f"{k}: {v}\n" for k, v in fields.items()).encode()
        else:
            _need(fields.get("abi") == "inplace", "unexpected local library ABI")
    for uid, row in rows.items():
        seen = set()
        for pair in row["fields"].get("abi-depends", "").split():
            dep, separator, abi = pair.partition("=")
            _need(dep in plan_units[uid]["depends"] and dep not in seen and separator and
                  abi and abi == rows[dep]["fields"].get("abi"), "wrong ABI dependency")
            seen.add(dep)
    _aliases(modules, plan_units)
    return boot, modules


def _aliases(modules, units):
    """GHC records the defining unit even for a re-export through a direct dependency."""
    for uid, table in modules.items():
        for alias, origin in table.items():
            if not origin:
                continue
            owner, name = origin
            _need(owner in modules and name in modules[owner] and modules[owner][name] is None,
                  "unknown or circular re-export owner")
            direct = units[uid]["depends"]
            if uid == owner:
                _need(units[uid]["package"] == "happy-lib" and units[uid]["component"] == "lib:tabular"
                      and (alias, name) == ("Happy.Paths", "Paths_happy_lib"), "unknown local module alias")
            elif owner not in direct:
                via = [dep for dep in direct if modules[dep].get(alias) == origin]
                _need(len(via) == 1 and owner in units[via[0]]["depends"], "wrong re-export owner")


def _metadata(line, continuation=False):
    """Recognize only module-level declarations. Never retain definitions or unfoldings."""
    if re.match(r"^interface[ \t]", line):
        _need(re.fullmatch(rf"interface[ \t]+{QUALIFIED}(?:[ \t]+\[[A-Za-z ]+\])*"
                           r"[ \t]+9103(?:[ \t]+where)?[ \t]*", line), "unrecognized interface header")
        return "header"
    if line == "exports:":
        return "exports"
    if re.fullmatch(r"trusted: (?:safe|safe-inferred|trustworthy|unsafe|none)|"
                    r"require own pkg trusted: (?:True|False)", line):
        return "trust"
    if re.match(r"^import[ \t]", line):
        _need(IMPORT.fullmatch(line), "unrecognized interface import")
        return "import"
    if re.match(r"^ +(?:interface hash|ABI hash|export-list hash|orphan hash|flag hash|flag_hash|opt_hash|"
                r"hpc_hash|plugin_hash|src_hash|source hash):", line):
        _need(re.fullmatch(r" +[A-Za-z_-]+(?: hash)?:[ \t]+[a-f0-9]{32}", line),
              "unexpected interface hash")
        return "hash"
    if re.match(r"^(?:(?:direct |transitive |trusted |boot |plugin )?(?:module|package) dependencies|orphans|family instance modules):",
                line) or (continuation and line.startswith((" ", "\t")) and line.strip()):
        _need(re.fullmatch(r"[a-zA-Z0-9_.'+:{}, ()*\[\]\t-]+", line), "unreviewed interface dependencies")
        return "dependencies"
    return None


def _interface(data, module, uid, hi):
    # _imports scans the entire original including the unexported parts.
    expected = audit._imports(module, data)
    identity._hex(hi)
    text = data.decode()
    lines = text.split("\n")[:-1]
    lower = text.lower()
    signals = {name: (text if name in ("DynamicLinker", "GModule") else lower).count(name)
               for name in SENSITIVE}
    sites = routes.inspect(module, text)
    metadata, omitted = [], []
    start, continuation = 0, False
    for i, line in enumerate(lines):
        kind = _metadata(line, continuation)
        if i in sites:
            _need(kind in (None, sites[i]), "wrong interface declaration class")
            kind = sites[i]
        continuation = kind == "dependencies"
        if not kind:
            continue
        if start != i:
            omitted.append(_gap(lines, start, i))
        metadata.append(dict(line=i + 1, kind=kind, value=line))
        start = i + 1
    if start < len(lines):
        omitted.append(_gap(lines, start, len(lines)))
    row = dict(**_record(data), hi_sha256=hi, unit=uid, lines=len(lines),
               metadata=metadata, omitted=omitted, exclusions=signals)
    replay, imports = _interface_rows(row, module, uid)
    _need(expected == audit._imports(module, replay) == {m for _, m in imports},
          "lost interface dependency")
    return row


def _gap(lines, start, end):
    return dict(**_record(("\n".join(lines[start:end]) + "\n").encode()), line=start + 1, count=end - start)


def _interface_rows(row, module, uid):
    _need(re.fullmatch(MODULE, module), "invalid interface module")
    _check_record(row, "hi_sha256", "unit", "lines", "metadata", "omitted", "exclusions")
    identity._hex(row["hi_sha256"])
    identity._number(row["lines"], "interface line count", row["size"])
    _need(row["unit"] == uid, "wrong interface source unit")

    _need(type(row["metadata"]) is list and type(row["omitted"]) is list, "invalid interface projection")
    for parts in (row["metadata"], row["omitted"]):
        _need(all(a["line"] < b["line"] for a, b in zip(parts, parts[1:])), "unordered interface rows")
    extent, size = 1, 0
    lines, imports, hashes = [], [], set()
    continuation = False
    for item in sorted(row["metadata"] + row["omitted"], key=lambda r: r["line"]):
        _need(type(item["line"]) is int and item["line"] == extent, "non-contiguous interface evidence")
        if "count" in item:
            _check_record(item, "line", "count")
            identity._number(item["count"], "omitted line count", item["size"])
            extent += item["count"]
            size += item["size"]
            continuation = False
            continue
        identity._fields(item, ("line", "value", "kind"), "interface metadata")
        line = item["value"]
        kind = _metadata(line, continuation)
        if kind is None and module in routes.CUT and item["kind"] in ("export", "reexport", "usage", "hsc"):
            kind = item["kind"]
        _need(kind and item["kind"] == kind and not PRIVATE.search(line), "unsafe compiler evidence")
        continuation = kind == "dependencies"
        extent += 1
        size += len(line.encode()) + 1
        lines.append(line)
        if kind == "hash":
            key = line.strip().partition(":")[0].replace("flag_hash", "flag hash")
            _need(key not in hashes, "duplicated interface hash")
            hashes.add(key)
        elif kind == "header":
            qualifier, name = re.match(rf"interface\s+{QUALIFIED}", line).groups()
            package = re.split(r"-[0-9]", uid, maxsplit=1)[0]
            versioned = re.sub(r"-(?:[0-9a-f]{4}|inplace.*)$", "", uid)
            _need(name == module and (not qualifier or qualifier in (uid, package, versioned)
                  or qualifier == "main" and package == audit.APP), "wrong interface owner")
        elif kind == "import":
            _, qualifier, name, _ = IMPORT.fullmatch(line).groups()
            imports.append((qualifier, name))
    _need(extent == row["lines"] + 1 and size == row["size"] and
          {"interface hash", "ABI hash", "flag hash"} <= hashes, "missing interface metadata")
    _need(lines.count("exports:") == 1, "wrong interface export header")
    replay = ("\n".join(lines) + "\n").encode()
    audit._imports(module, replay)
    # Every dynamic-linker occurrence survives in a typed metadata line.
    sites = routes.inspect(module, replay.decode())
    for i, item in enumerate(row["metadata"]):
        if i in sites or item["kind"] in ("export", "reexport", "usage", "hsc"):
            _need(sites.get(i) == item["kind"], "wrong DynamicLinker evidence class")
    counts = dict.fromkeys(SENSITIVE, 0)
    counts["DynamicLinker"] = replay.count(b"DynamicLinker")
    _same(row["exclusions"], counts, "interface exclusion signal")
    return replay, imports


def _interfaces(rows, units, registered, plan_units):
    """Keep the original qualifiers. For omitted qualifiers expose all possible owners."""
    identity._fields(rows, audit._active_units(units), "interface owners")
    owners = defaultdict(set)
    for uid, names in registered.items():
        for module in names:
            owners[module].add(uid)
    app = units[audit.APP]["id"]
    for module in rows[audit.APP]:
        owners[module].add(app)
    prefixes = set(plan_units) | {"main"}
    for spec in plan_units.values():
        prefixes.update((spec["package"], spec["package"] + "-" + spec["version"]))
    replay, edges, dependencies = {}, {}, {}
    for package, table in rows.items():
        uid = units[package]["id"]
        _need(type(table) is dict and table, "missing interface table")
        closure, pending = {uid}, [uid]
        while pending:
            for dep in plan_units[pending.pop()]["depends"]:
                if dep not in closure:
                    closure.add(dep)
                    pending.append(dep)
        if package == "optparse-applicative":
            _need(table.keys() == registered[uid].keys(), "missing registered optparse interfaces")
        replay[package], edges[package], dependencies[package] = {}, {}, {}

        def candidates_for(dep, qualifier, *, metadata=False):
            candidates = owners[dep] & closure
            if qualifier:
                candidates = {owner for owner in candidates
                              if qualifier in (owner, plan_units[owner]["package"],
                                               plan_units[owner]["package"] + "-" + plan_units[owner]["version"])
                              or owner == app and qualifier == "main"}
            _need(candidates, "unreviewed dependency metadata" if metadata else "unresolved interface import owner")
            return dict(module=dep, qualifier=qualifier, candidates=sorted(candidates))

        for module, row in table.items():
            text, imports = _interface_rows(row, module, uid)
            facts = dependencies[package][module] = []
            for item in row["metadata"]:
                if item["kind"] != "dependencies":
                    continue
                line = item["value"]
                data = line if line[0].isspace() else line.partition(":")[2]
                for dep in data.replace(",", " ").split():
                    token = dep.rstrip("*").removesuffix("[boot]")
                    if token in prefixes or dep in ("[boot]", "[sig]"):
                        continue
                    match = re.fullmatch(QUALIFIED, token)
                    _need(match and match[2] in owners and (not match[1] or match[1] in prefixes),
                          "unreviewed dependency metadata")
                    facts.append(candidates_for(match[2], match[1], metadata=True))
            replay[package][module] = text
            edges[package][module] = [candidates_for(dep, qualifier) for qualifier, dep in imports]
    graph = routes.close(registered, units, rows, edges, dependencies)
    return replay, edges, dict(dependencies=dependencies, **graph)


def _archive(data):
    members = data.decode("ascii").split("\n")
    newline = members[-1] == ""
    if newline:
        members.pop()
    return dict(**_record(data), newline=newline, members=members)


def _indexes(rows):
    identity._fields(rows, audit.LIBS, "archive member indexes")
    inputs = {}
    for pkg, row in rows.items():
        _check_record(row, "members", "newline")
        names = row["members"]
        _need(type(names) is list and type(row["newline"]) is bool and
              all(n in ("__.SYMDEF", "__.SYMDEF SORTED") or
                  (re.fullmatch(r"[A-Za-z0-9_.+-]+\.(?:o|thr_o)", n) and not PRIVATE.search(n))
                  for n in names), "unsafe archive index")
        raw = ("\n".join(names) + ("\n" if row["newline"] else "")).encode()
        _need(_sha(raw) == row["sha256"] and len(raw) == row["size"], "changed archive member order")
        inputs[pkg] = raw
    return audit._indexes(inputs)


def _gmp_table(data):
    # The integer witness contains only relocation slots. Keep every
    # address and symbol index used to prove ownership, without object code.
    gmp_table.verify(data)
    commands = struct.unpack_from("<I", data, 16)[0]
    offset = 32
    for _ in range(commands):
        kind, size = struct.unpack_from("<II", data, offset)
        if kind == 0x19:
            count = struct.unpack_from("<I", data, offset + 64)[0]
            for i in range(count):
                pos = offset + 72 + 80 * i
                if data[pos:pos + 16].rstrip(b"\0") == gmp_table.SECTION:
                    relocations, number = struct.unpack_from("<II", data, pos + 56)
        if kind == 2:
            table, _, strings = struct.unpack_from("<III", data, offset + 8)
        offset += size
    rows = []
    for i in range(number):
        address, bits = struct.unpack_from("<II", data, relocations + 8*i)
        index = bits & 0xffffff
        pos = strings + struct.unpack_from("<I", data, table + 16*index)[0]
        rows.append(dict(address=address, tag=bits >> 24, index=index,
                         symbol=data[pos:data.index(b"\0", pos)].decode("ascii")))
    return rows


def _generated(generated):
    result = {k: _record(data) for k, data in generated.items() if type(data) is bytes}
    # alex can depend on unix without being linked. Its emitted source,
    # including the copied template, must be checked in its own right.
    for path in (*TEMPLATES, PATHS):
        body = generated[path].lower()
        counts = {name: body.count(name.lower().encode()) for name in GENERATED_MARKERS}
        _need(not any(counts.values()), "unresolved generated source route")
        result[path]["exclusions"] = counts
    for path, (_, template) in TEMPLATES.items():
        data = generated[path]
        for _, name in TEMPLATES.values():
            _need(data.count(generated[name]) == int(name == template), "unexpected generated template")
        start = data.index(generated[template])
        prefix, suffix = data[:start], data[start+len(generated[template]):]
        result[path].update(module=next(re.finditer(rb"^module[ \t]+([^\s(]+)", data, re.M))[1].decode(),
                            template=template, offset=start, line=data.count(b"\n", 0, start) + 1,
                            lines=data.count(b"\n") + 1, prefix=_record(prefix), suffix=_record(suffix))
    data = generated[PATHS]
    result[PATHS].update(module="Paths_repoconductor",
                         version=re.findall(rb"^version = (.*)$", data, re.M)[0].decode(),
                         line=data[:data.index(b"\nversion = ")].count(b"\n") + 2)
    if "required.o" in generated:
        result["required.o"].update(relocations=_gmp_table(generated["required.o"]))
    return result


def _check_generated(rows, target, units, source_files, source_root):
    templates = {path for _, path in TEMPLATES.values()}
    names = set(TEMPLATES) | templates | {PATHS}
    if target == audit.MAC:
        names.add("required.o")
    identity._fields(rows, names, "generated source evidence")
    for path in (*TEMPLATES, PATHS):
        _same(rows[path]["exclusions"], dict.fromkeys(GENERATED_MARKERS, 0), "generated source route")
    registry = embedded._registry(target)
    _same(source_files, {name: entry["files"] for name, entry in registry.items()}, "wrong embedded inputs")
    if source_root is not None:
        for package, files in source_files.items():
            for path, digest in files.items():
                embedded._source(source_root, package, path, digest)
    for name, (package, path) in TEMPLATES.items():
        row, template = rows[name], rows[path]
        _check_record(row, "module", "template", "line", "lines", "offset", "prefix", "suffix", "exclusions")
        _check_record(template)
        _need(row["module"] == "Toml.Syntax." + name[:-3] and row["template"] == path and
              template["sha256"] == source_files[package][path], "unverified generator or template")
        identity._number(row["offset"], "template offset", row["size"] - template["size"])
        for key, size in (("prefix", row["offset"]), ("suffix", row["size"] - row["offset"] - template["size"])):
            identity._fields(row[key], ("size", "sha256"), "generated extent")
            identity._hex(row[key]["sha256"])
            _need(type(row[key]["size"]) is int and row[key]["size"] == size
                  and (size > 0 or row[key]["sha256"] == _sha(b"")), "wrong generated extent")
        identity._number(row["lines"], "generated lines", row["size"])
        identity._number(row["line"], "template line", min(row["offset"] + 1, row["lines"]))
        if source_root is not None:
            raw = embedded._source(source_root, package, path, template["sha256"])
            _need(len(raw) == template["size"] and row["line"] + raw.count(b"\n") <= row["lines"],
                  "template extent mismatch")
    paths = rows[PATHS]
    _check_record(paths, "module", "version", "line", "exclusions")
    identity._number(paths["line"], "generated version line", paths["size"])
    version = units[audit.APP]["pkg-version"].replace(".", ",")
    _need(paths["module"] == "Paths_repoconductor" and paths["version"] == f"Version [{version}] []",
          "wrong generated package identity")
    if target == audit.MAC:
        _check_record(rows["required.o"], "relocations")
        required = gmp_table.required()
        refs = rows["required.o"]["relocations"]
        _need(type(refs) is list and len(refs) == len(required), "incomplete GMP table evidence")
        for item in refs:
            identity._fields(item, ("address", "tag", "index", "symbol"), "GMP table slot")
            _need(all(type(item[k]) is int for k in ("address", "tag", "index")) and
                  item["tag"] == 14 and 0 <= item["index"] <= len(required) + 2, "wrong GMP relocation")
        _need(len({r["index"] for r in refs}) == len(refs) and
              {r["address"]: r["symbol"] for r in refs} == {8*i: n for i, n in enumerate(required)},
              "wrong GMP relocation ownership")


def _hashes(rows):
    return {name: row["sha256"] for name, row in rows.items()}


def _inventory(files):
    return _sha(json.dumps(files, sort_keys=True, separators=(",", ":")).encode())


def _compiler(value, target, plan, source_root):
    _same(value["plan"], _plan(target, plan), "wrong planned unit, platform or input")
    root, units, _, _, _ = audit._layout(target, plan)
    planned = value["plan"]["units"]
    boot, inventory = _registrations(value["registrations"], planned, root)
    registered = audit._registrations(units, boot)
    replay, edges, graph = _interfaces(value["interfaces"], units, inventory, planned)
    _same(graph, value["routes"], "changed POSIX reachability")
    _same(edges, value["imports"], "changed qualified interface edges")
    _check_generated(value["generated"], target, units, value["sources"], source_root)
    identity._fields(value["archives"], audit.LIBS, "archive identities")
    for sha in value["archives"].values():
        identity._hex(sha)
    return registered, replay, _indexes(value["indexes"])


def collect(target, plan, registrations, generated, *, hi_digests, local_registrations):
    """Project only a trusted job's raw inputs. The caller retains originals."""
    root, units, _, _, _ = audit._layout(target, plan)
    projection = _plan(target, plan)
    required = {"archives", "archive_hashes", "boot_members", "expected_files", "files", "interfaces",
                "sources", "linked", PATHS, *TEMPLATES, *(path for _, path in TEMPLATES.values())}
    if target == audit.MAC:
        required.add("required.o")
    identity._fields(generated, required, "generated inputs")
    audit._generated(target, generated, units)
    _same(generated["files"], generated["expected_files"], "package inventory mismatch")
    audit._materials(target, generated["files"])
    identity._hex(generated["linked"])
    original = audit._registrations(units, registrations)
    indexes = audit._indexes(generated["archives"])
    identity._fields(hi_digests, generated["interfaces"], "interface digest owners")
    tables = {}
    for pkg, inputs in generated["interfaces"].items():
        identity._fields(hi_digests[pkg], inputs, "interface binary digests")
        tables[pkg] = {m: _interface(data, m, units[pkg]["id"], hi_digests[pkg][m])
                       for m, data in inputs.items()}
    _need(type(local_registrations) is dict and not registrations.keys() & local_registrations.keys(),
          "aliased compiler registrations")
    rows = {uid: _registration(raw) for uid, raw in (registrations | local_registrations).items()}
    _, inventory = _registrations(rows, projection["units"], root)
    _, edges, graph = _interfaces(tables, units, inventory, projection["units"])
    value = dict(schema=1, target=target, plan=projection, registrations=rows,
                 linked=generated["linked"], inventory=_inventory(generated["files"]),
                 interfaces=tables, imports=edges, routes=graph, indexes={p: _archive(raw) for p, raw in generated["archives"].items()},
                 boot_members=generated["boot_members"], archives=generated["archive_hashes"],
                 generated=_generated(generated), sources=generated["sources"])
    # Exercise the same projection after the actual serialization boundary.
    value = identity.decode(identity.encode(value))
    registered, replay, rebuilt = _compiler(value, target, plan, None)
    _need(original == registered and indexes == rebuilt, "changed registration or index semantics")
    for pkg, items in replay.items():
        for mod, text in items.items():
            _need(audit._imports(mod, text) == audit._imports(mod, generated["interfaces"][pkg][mod]),
                  "changed interface semantics")
    return value


def validate(evidence, target, plan, report, *, files, link_map, symbols, source_root=None,
             map_sha256=None, symbols_sha256=None, original_map_sha256=None, original_symbols_sha256=None):
    """Replay the retained primary observations with independently bound inputs.

    map_sha256 and symbols_sha256 identify the replay bytes. Supply the original
    manifest hashes as well when the map contains projected literal rows.
    """
    try:
        identity._fields(evidence, ("schema", "target", "plan", "registrations", "interfaces", "imports",
                                    "indexes", "archives", "generated", "sources", "linked", "inventory", "routes", "boot_members"),
                         "interface projection")
        identity._number(evidence["schema"], "schema", 1)
        _need(evidence["target"] == target, "wrong compiler evidence target")
        registered, replay, indexes = _compiler(evidence, target, plan, source_root)
        root, units, _, paths, libs = audit._layout(target, plan)
        for key, data, projection, original in (
                ("link_map", link_map, map_sha256, original_map_sha256),
                ("symbols", symbols, symbols_sha256, original_symbols_sha256)):
            identity._hex(report[key])
            _need(original is None or original == report[key], "wrong original map or symbol identity")
            _need(_sha(audit._bytes(data)) == (report[key] if projection is None else projection),
                  "wrong replay map or symbol identity")
            if key == "symbols" or target != audit.MAC:
                _need(_sha(data) == report[key], "unexpected projection of exact link input")
        trace = audit._Trace(target, libs, paths[audit.APP], root)
        if target == audit.MAC:
            _need(link_map.startswith(("# Path: " + units[audit.APP]["bin-file"] + "\n").encode()),
                  "wrong dashboard link output")
            audit._darwin(link_map, symbols, trace)
        else:
            audit._linux(link_map, symbols, trace, target)
        actual = trace.finish(indexes)
        actual["owners"] = audit.selected(target, units, trace, link_map, symbols, indexes,
                                           evidence["boot_members"], registered,
                                           {k: row["members"] for k, row in evidence["indexes"].items()},
                                           evidence["archives"])
        audit._interfaces(units, registered, trace, replay)
        audit._materials(target, files)
        app = files["bin/repoconductor"]["sha256"]
        identity._hex(app)
        identity._hex(report["linked"])
        _need(evidence["linked"] == report["linked"] and evidence["inventory"] == _inventory(files),
              "changed application or file inventory")
        _need(target != audit.MAC or report["linked"] == app, "different Darwin input binary")
        actual.update(target=target, packaged=app, linked=report["linked"],
                      registrations={k: v for k, v in _hashes(evidence["registrations"]).items()
                                     if evidence["plan"]["units"][k]["type"] == "pre-existing"},
                      interfaces={p: _hashes(rows) for p, rows in evidence["interfaces"].items()},
                      archives=evidence["archives"], archive_indexes=_hashes(evidence["indexes"]),
                      inventory=evidence["inventory"], generated=_hashes(evidence["generated"]),
                      link_map=report["link_map"], symbols=report["symbols"],
                      conditional=embedded._platform(target),
                      exclusions=[audit.DYNAMIC, audit.VALIDATE + ".Simd"],
                      scope="Exclusions cover the audited code and source kit. Missing named member or "
                            "symbol witnesses alone do not rule out inlining or data contributions.")
        _same(report, actual, "replayed dashboard linkage differs")
        unix = units["unix"]["id"]
        importers, ambiguous = set(), 0
        for pkg, modules in evidence["imports"].items():
            for entries in modules.values():
                for entry in entries:
                    ambiguous += len(entry["candidates"]) > 1
                    if unix in entry["candidates"]:
                        importers.add(pkg)
        _need({"unix", audit.APP} <= importers, "missing qualified unix import boundary")
        return dict(units=len(evidence["plan"]["units"]), registrations=len(evidence["registrations"]),
                    interfaces=sum(map(len, replay.values())), archives=len(indexes), objects=len(trace.objects),
                    possible_unix_importers=sorted(importers), multiple_owner_imports=ambiguous,
                    original_map=report["link_map"], replay_map=_sha(link_map),
                    original_symbols=report["symbols"], replay_symbols=_sha(symbols))
    except (AttributeError, IndexError, KeyError, TypeError, RecursionError, UnicodeError) as error:
        raise ValueError("invalid or incomplete interface evidence") from error
