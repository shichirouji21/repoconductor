"""Isolate the two POSIX re-exports and their only possible importers.

The compiler supplies more interfaces than the application uses. Scan every
one in the reverse dependency closure of unix, including unfoldings. Only
the declarations below can mention the dynamic linker. Keep those declarations
in full for replay. No linker observation can be excused by this check.
"""

from collections import Counter, defaultdict
import re

POSIX = "System.Posix"
BYTES = POSIX + ".ByteString"
COMM = "System.Process.CommunicationHandle"
INTERNAL = COMM + ".Internal"
DYNAMIC = POSIX + ".DynamicLinker"
COMMON = DYNAMIC + ".Common"
PRIM = DYNAMIC + ".Prim"
EXPORTS = {POSIX: DYNAMIC, BYTES: DYNAMIC + ".ByteString"}
CUT = {POSIX, BYTES, COMM, INTERNAL}
SENSITIVE = {DYNAMIC + suffix for suffix in
             ("", ".ByteString", ".Common", ".Prim", ".Module", ".Module.ByteString")}
INCOMING = {INTERNAL: {POSIX}, COMM: {INTERNAL},
            **{name: {dep, COMMON, PRIM} for name, dep in EXPORTS.items()}}
NAMES = {
    DYNAMIC: "dlopen withDL withDL_",
    COMMON: "dlclose dlerror dlsym undl",
    PRIM: "c_dlclose c_dlerror c_dlopen c_dlsym haveRtldLocal haveRtldNext packDL packRTLDFlags",
}
TYPES = {"DL": "DLHandle Next Null", "RTLDFlags": "RTLD_GLOBAL RTLD_LAZY RTLD_LOCAL RTLD_NOW"}
ROUTE = re.compile(r"(?<![\w'])System\.(?:Posix(?:\.ByteString)?(?!\.[A-Z])|"
                   r"Process\.CommunicationHandle(?:\.Internal)?)(?![\w'])")
ENCODED = re.compile(r"Systemzi(?:ProcessziCommunicationHandle|Posix(?:ziByteString)?(?:_|\b))")
HASH = r"[0-9a-f]{32}"
# These are GHC's own source fingerprints. The SHA-256 anchors in
# interface_sources independently authenticate the full files.
FINGERPRINTS = {POSIX: "16d2f5b45b39af7d31215c9d17f0c625", BYTES: "aa1c5f1007456e7b0d954dd4c94ea1f6",
                COMM: "86573e7f6e3a4c89c96005b56fa88779", INTERNAL: "3890c8f73009b9907654707e635f8eac"}
HSC = 'addDependentFile "libraries/process/System/Process/CommunicationHandle/Internal.hsc" '
USES = {
    DYNAMIC: ["exports:", *NAMES[DYNAMIC].split()],
    COMMON: NAMES[COMMON].split(),
    PRIM: [k for name, items in TYPES.items() for k in (name, *items.split())] + NAMES[PRIM].split(),
    INTERNAL: "exports: CommunicationHandle closeCommunicationHandle createCommunicationPipe useCommunicationHandle".split(),
    POSIX: [],
}
USES[EXPORTS[BYTES]] = USES[DYNAMIC]


def need(ok, reason):
    if not ok:
        raise ValueError(reason)


def _declarations(dep):
    def names(group):
        owner = dep if group == DYNAMIC else group
        return [owner + "." + name for name in NAMES[group].split()]

    def types(documentation):
        for name, constructors in TYPES.items():
            items = ([name] if documentation else []) + constructors.split()
            separator = ", " if documentation else " "
            yield PRIM + "." + name + "{" + separator.join(PRIM + "." + k for k in items) + "}"

    exports = names(DYNAMIC) + names(COMMON) + names(PRIM) + list(types(False))
    docs = names(COMMON) + list(types(True)) + names(PRIM) + names(DYNAMIC)
    return (["  " + item for item in exports],
            ["         re-exported module(s): [" + dep + "]", "           [" + ", ".join(docs) + "]"])


def _available(module, lines):
    """Match actual exported names, direct dependency, imports and Haddock re-exports in order."""
    dep = EXPORTS[module]
    exports, docs = _declarations(dep)
    result = {}
    observed = [(i, s) for i, s in enumerate(lines) if "DynamicLinker" in s]
    need(len(observed) == len(exports) + 4 + len(docs), "incomplete or additional DynamicLinker evidence")
    split = len(exports)
    need([s for i, s in observed[:split]] == exports and [s for i, s in observed[-2:]] == docs,
         "unexpected DynamicLinker declaration")
    need(lines.index("exports:") < observed[0][0] and
         observed[-1][0] == observed[-2][0] + 1, "misplaced DynamicLinker exports")
    for i, _ in observed[:split]:
        result[i] = "export"
    for i, _ in observed[-2:]:
        result[i] = "reexport"
    i, row = observed[split]
    need(row.startswith("direct module dependencies: ") and row.count("DynamicLinker") == 1
         and "unix-2.8.7.0:" + dep in row.split(), "wrong DynamicLinker dependency")
    result[i] = "dependencies"
    for (i, row), name in zip(observed[split+1:-2], (dep, COMMON, PRIM), strict=True):
        need(re.fullmatch(r"import safe unix-2\.8\.7\.0-[a-f0-9]{4}:" + re.escape(name) + " " + HASH, row),
             "wrong DynamicLinker import")
        result[i] = "import"
    return result


def _uses(module, lines, result):
    if module not in CUT:
        return
    if module == INTERNAL:
        inputs = [i for i, line in enumerate(lines) if line.startswith(HSC)]
        need(len(inputs) == 1 and lines[inputs[0]] == HSC + FINGERPRINTS[module],
             "wrong process preprocessor source")
        result[inputs[0]] = "hsc"
    else:
        need([s.strip() for s in lines if s.strip().startswith("src_hash:")]
             == ["src_hash: " + FINGERPRINTS[module]], "wrong compiler source fingerprint")
    found = []
    for i, line in enumerate(lines):
        if not line.startswith("import "):
            continue
        words = line.split()
        need(len(words) >= 3, "malformed POSIX import")
        name = words[-2].split(":")[-1]
        if name not in INCOMING[module]:
            continue
        found.append(name)
        for j, identifier in enumerate(USES[name], i + 1):
            need(j < len(lines) and re.fullmatch("  " + re.escape(identifier) + " " + HASH, lines[j]),
                 "missing or changed usage of POSIX route")
            result[j] = "usage"
        end = i + len(USES[name]) + 1
        need(end == len(lines) or not lines[end].startswith((" ", "\t")), "additional POSIX identifier")
    need(Counter(found) == Counter(INCOMING[module]), "missing or duplicate compiler edge")


def inspect(module, text):
    """Return all permitted dynamic declarations, indexed by zero-based line."""
    need("GModule" not in text and not ENCODED.search(text), "encoded or GModule contribution")
    if module not in EXPORTS:
        need("DynamicLinker" not in text, "DynamicLinker contribution")
    lines = text.split("\n")
    result = _available(module, lines) if module in EXPORTS else {}
    _uses(module, lines, result)
    for match in ROUTE.finditer(text):
        name = match[0]
        if module in (BYTES, POSIX + ".PosixString") and name == POSIX:
            # Both upstream umbrella docs compare the API to System.Posix.
            left = text.rfind("\n", 0, match.start()) + 1
            right = text.find("\n", match.end())
            if text[left:right] in ('-- This module exports exactly the same API as "System.Posix", except',
                                    """-- 'ByteString' instead of 'String'.  The "System.Posix" API"""):
                continue
        if module == INTERNAL and name == POSIX:
            left = text.rfind("\n", 0, match.start()) + 1
            right = text.find("\n", match.end())
            need(re.fullmatch(r"import  -/  System\.Posix " + HASH, text[left:right]),
                 "unexpected System.Posix identifier")
        else:
            need(name == module or (module == COMM and name == INTERNAL),
                 "incoming reference to unavailable POSIX route")
    return result


def owners(inventory, units):
    """Names and alias targets matter even when the import omitted a qualifier."""
    wanted = {name: units["unix" if name.startswith(POSIX) else "process"]["id"] for name in CUT | SENSITIVE}
    seen = set()
    for uid, modules in inventory.items():
        for name, alias in modules.items():
            need(not alias or (alias[1] not in wanted and name not in wanted), "sensitive module alias")
            if name in wanted:
                need(uid == wanted[name] and not alias, "ambiguous sensitive module owner")
                seen.add(name)
            else:
                need("DynamicLinker" not in name and "GModule" not in name, "unexpected registered sensitive module")
    need(seen == wanted.keys(), "missing registered POSIX boundary")
    return wanted


def close(inventory, units, tables, edges, dependencies):
    """Check all incoming paths, stronger than starting only from Main.

    Every inspected module outside the four is a possible root. The unit
    closure was fixed by the plan before selecting interfaces. Traverse both
    usage and dependency edges and their registered defining units.
    """
    wanted = owners(inventory, units)
    nodes, arcs = set(), defaultdict(set)
    signatures = {}
    for module in CUT:
        pkg = "unix" if module.startswith(POSIX) else "process"
        need(module in tables[pkg], "missing POSIX interface")
        for item in tables[pkg][module]["metadata"]:
            value = item["value"]
            if value.strip().startswith("ABI hash:"):
                signatures[module] = value.split()[-1]
    need(signatures.keys() == CUT, "missing POSIX ABI")
    for module in CUT:
        pkg = "unix" if module.startswith(POSIX) else "process"
        for item in tables[pkg][module]["metadata"]:
            if item["kind"] == "import":
                words = item["value"].split()
                name = words[-2].split(":")[-1]
                if name in INCOMING[module]:
                    need(signatures.setdefault(name, words[-1]) == words[-1], "inconsistent POSIX import ABI")
    incoming, declarations = defaultdict(list), defaultdict(list)
    for pkg, table in tables.items():
        uid = units[pkg]["id"]
        for name, row in table.items():
            node = (uid, name)
            nodes.add(node)
            need(name not in wanted or wanted[name] == uid, "wrong POSIX interface owner")
            for kind, entries in (("import", edges[pkg][name]), ("dependency", dependencies[pkg][name])):
                for edge in entries:
                    dep = edge["module"]
                    for candidate in edge["candidates"]:
                        arcs[node].add((candidate, dep))
                        origin = inventory.get(candidate, {}).get(dep)
                        if origin:
                            arcs[node].add(tuple(origin))
                    if dep not in wanted:
                        continue
                    need(edge["candidates"] == [wanted[dep]] and dep in INCOMING.get(name, set()),
                         "active or ambiguous POSIX route")
                    if kind == "import":
                        incoming[name].append(dep)
                    else:
                        declarations[name].append(dep)
    for name in CUT:
        need((wanted[name], name) in nodes and Counter(incoming[name]) == Counter(INCOMING[name]),
             "incomplete or duplicated POSIX edge")
        expected = {**EXPORTS, COMM: INTERNAL}.get(name)
        need(declarations[name] == ([expected] if expected else []), "wrong POSIX declaration edges")
    roots = {item for item in nodes if item[1] not in CUT}
    work, reached = list(roots), set()
    while work:
        node = work.pop()
        if node not in reached:
            need(node[1] not in wanted, "reachable POSIX boundary")
            reached.add(node)
            work.extend(arcs[node])
    return dict(boundary=wanted, signatures=signatures, roots=sorted([u, m] for u, m in roots),
                visited=sorted([u, m] for u, m in reached))
