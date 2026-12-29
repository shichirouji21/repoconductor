"""Package notices for the archive dashboard and its emitted TOML templates.

Inputs are authenticated, stable upstream roots with tar hard links already
materialized. Link maps, generated output, embedded works and the project's
own notice have separate checks. No plan-supplied path is opened here.
"""

import hashlib
import json
from pathlib import Path
import re
import stat

import targets

REGISTRY = Path(__file__).with_name("hs_components.json")
GHC = "ghc-9.10.3"
BOOT = frozenset("""
    array base binary bytestring containers deepseq directory exceptions filepath
    ghc-bignum ghc-boot-th ghc-internal ghc-prim mtl os-string pretty process rts
    stm template-haskell text time transformers unix
""".split())
HACKAGE = frozenset("""
    ansi-terminal ansi-terminal-types async colour hashable optparse-applicative
    prettyprinter prettyprinter-ansi-terminal toml-parser transformers-compat
    unordered-containers
""".split())
GENERATORS = {"alex": "3.5.4.2", "happy": "2.1.7", "happy-lib": "2.1.7"}
DASHBOARD = "repoconductor"
EXES = {DASHBOARD, "alex", "happy"}
SUBLIBS = {"happy-lib:" + name for name in
           ("backend-glr", "backend-lalr", "frontend", "grammar", "tabular")}
PACKAGES = BOOT | HACKAGE | GENERATORS.keys()
UNITS = PACKAGES | SUBLIBS | {DASHBOARD}
ALEX = "alex-3.5.4.2/data/AlexTemplate.hs"
HAPPY = "happy-lib-2.1.7/data/HappyTemplate.hs"
LINK = GHC + "/libraries/containers/containers-tests/LICENSE"


def _check(ok, message):
    if not ok:
        raise ValueError(message)


def _directory(path):
    _check(isinstance(path, Path) and stat.S_ISDIR(path.lstat().st_mode),
           "expected a real notice directory")


def _read(root, name):
    _directory(root)
    *parents, filename = name.split("/")
    for parent in parents:
        root /= parent
        _directory(root)
    path = root / filename
    info = path.lstat()
    _check(stat.S_ISREG(info.st_mode) and info.st_nlink == 1 and 0 < info.st_size <= 2**20,
           f"invalid notice input {name}")
    return path.read_bytes()


def _unique(pairs):
    result = dict(pairs)
    _check(len(result) == len(pairs), "duplicate key in Haskell registry")
    return result


def _registry():
    data = json.loads(_read(REGISTRY.parent, REGISTRY.name).decode(), object_pairs_hook=_unique)
    _check(type(data) is dict and data.keys() == {"packages", "depends", "flags", "templates"}
           and all(type(value) is dict for value in data.values()), "invalid Haskell registry")
    _check(data["packages"].keys() == PACKAGES and data["depends"].keys() == UNITS
           and data["templates"].keys() == {ALEX, HAPPY}
           and data["flags"].keys() <= UNITS - BOOT
           and all(type(row) is dict for row in data["packages"].values())
           and all(type(row) is dict and all(type(v) is bool for v in row.values())
                   for row in data["flags"].values()), "unreviewed or missing Haskell package")
    return data


def _unit(row, flags):
    _check(type(row) is dict, "invalid Cabal unit")
    name, version, uid = row.get("pkg-name"), row.get("pkg-version"), row.get("id")
    _check(type(name) is str and name in PACKAGES | {DASHBOARD} and type(version) is str
           and len(version) <= 32 and re.fullmatch(r"[0-9]+(?:\.[0-9]+)+", version)
           and type(uid) is str, "invalid Cabal package or version")
    pkg = f"{name}-{version}"
    if name in BOOT:
        _check(row.keys() == {"id", "pkg-name", "pkg-version", "type", "depends"}
               and row["type"] == "pre-existing"
               and (uid == pkg if name == "rts" else re.fullmatch(re.escape(pkg) + "-[0-9a-f]{4}", uid)),
               f"unexpected compiler package {name}")
        return name
    part = row.get("component-name")
    _check(type(part) is str, "invalid local Cabal component")
    label = name + part[3:] if part.startswith("lib:") else name
    expected = "exe:" + name if name in EXES else "lib" + label[len(name):]
    suffix = "-" + expected.partition(":")[2] if ":" in expected else ""
    allowed = {"id", "pkg-name", "pkg-version", "type", "depends", "component-name",
               "exe-depends", "style", "pkg-revision", "pkg-src", "flags", "dist-dir",
               "build-info", "bin-file"}
    _check(row.keys() <= allowed and label in UNITS and part == expected
           and uid == pkg + "-inplace" + suffix
           and row.get("type") == "configured" and row.get("style") == "local"
           and type(row.get("pkg-revision")) is int and row["pkg-revision"] == 0,
           f"unexpected local Cabal component or revision for {name}")
    src = row.get("pkg-src")
    _check(type(src) is dict and src.keys() == {"type", "path"}
           and src.get("type") == "local" and type(src.get("path")) is str
           and src["path"].startswith("/") and "\0" not in src["path"]
           and (name == DASHBOARD or src["path"].endswith("/" + pkg)),
           f"wrong source package for {name}")
    _check(type(row.get("flags")) is dict and all(type(v) is bool for v in row["flags"].values())
           and row["flags"] == flags.get(label, {})
           and (name != DASHBOARD or row["flags"] == {"archive": True}),
           f"unexpected Cabal flags for {name}")
    return label


def _graph(plan, registry):
    _check(type(plan) is dict and plan.keys() == {"compiler-id", "cabal-version", "cabal-lib-version",
                                                "compiler-abi", "os", "arch", "install-plan"}
           and plan.get("compiler-id") == GHC
           and plan.get("cabal-version") == plan.get("cabal-lib-version") == "3.18.1.0"
           and type(plan.get("compiler-abi")) is str and re.fullmatch("[0-9a-f]{4}", plan["compiler-abi"])
           and type(plan.get("install-plan")) is list and len(plan["install-plan"]) == len(UNITS),
           "unexpected Cabal plan")
    hosts = [target.host.replace("darwin-", "osx-").split("-") for target in targets.TARGETS.values()]
    _check([plan.get("os"), plan.get("arch")] in hosts, "unexpected Cabal platform")
    ids, units, versions = {}, {}, {}
    for row in plan["install-plan"]:
        label = _unit(row, registry["flags"])
        _check(row["id"] not in ids and label not in units, "duplicate Cabal unit")
        ids[row["id"]] = label
        units[label] = row
        name, version = row["pkg-name"], row["pkg-version"]
        _check(versions.setdefault(name, version) == version, "mixed Cabal versions")
    _check(versions.pop(DASHBOARD) == "2.0.0" and GENERATORS.items() <= versions.items(),
           "wrong dashboard or generator version")
    for name, version in versions.items():
        _check(version == registry["packages"][name].get("version"), f"unexpected version for {name}")

    def edges(values):
        _check(type(values) is list and len(values) <= len(ids)
               and all(type(v) is str and v in ids for v in values)
               and len(set(values)) == len(values), "invalid Cabal dependency")
        return sorted(ids[v] for v in values)

    graph = {}
    for label, row in units.items():
        graph[label] = edges(row.get("depends"))
        tools = [] if label in BOOT else edges(row.get("exe-depends"))
        _check(graph[label] == registry["depends"][label]
               and tools == (["alex", "happy"] if label == "toml-parser" else []),
               f"unexpected Cabal dependencies for {label}")
    reached, pending = set(), list(graph[DASHBOARD])
    while pending:
        name = pending.pop()
        if name not in reached:
            reached.add(name)
            pending.extend(graph[name])
    _check(reached == BOOT | HACKAGE, "wrong dashboard library closure")
    return versions


def _declaration(name, version):
    if name == "rts":
        return GHC + "/rts/rts.cabal"
    if name not in BOOT:
        return f"{name}-{version}/{name}.cabal"
    subdir = "containers/containers" if name == "containers" else name
    suffix = ".in" if name in ("base", "ghc-boot-th", "ghc-internal", "template-haskell") else ""
    return f"{GHC}/libraries/{subdir}/{name}.cabal{suffix}"


def _hash(data):
    return hashlib.sha256(data).hexdigest()


def _package(sources, name, version):
    # Derive paths from the actual plan and upstream declaration, never from
    # the registry. Only these pinned, single-line Cabal fields are supported.
    declaration = _declaration(name, version)
    cabal = _read(sources, declaration)
    fields = {}
    for field, value in re.findall(r"^(name|version|license(?:-files?)?)[ \t]*:(.*)$",
                                   cabal.decode(), re.I | re.M):
        _check(field.lower() not in fields, f"duplicate Cabal declaration for {name}")
        fields[field.lower()] = value.strip()
    if name == "ghc-boot-th":
        _check(version == GHC.removeprefix("ghc-"), "wrong ghc-boot-th version")
        raw_version = "@ProjectVersionMunged@"
    elif name == "ghc-internal":
        _check(version == "9.1003.0", "wrong ghc-internal version for GHC 9.10.3")
        raw_version = "@ProjectVersionForLib@.0"
    else:
        raw_version = version
    if name in ("rts", "happy-lib"):
        # Only the RTS uses the compiler root. The non-GLR template and
        # happy-lib.cabal share Happy's project notice at c19a928baa21949c07b23c463c6a84d076633757.
        notice = GHC + "/LICENSE" if name == "rts" else "happy-2.1.7/LICENSE"
    else:
        filename = fields.pop("license-file", None)
        _check(filename in ("LICENSE", "LICENSE.md"), f"unexpected notice path for {name}")
        notice = declaration.rsplit("/", 1)[0] + "/" + filename
    terms = fields.pop("license", "")
    _check(terms and fields == {"name": name, "version": raw_version},
           f"unexpected upstream Cabal declaration for {name}")
    data = _read(sources, notice)
    record = {"version": version, "terms": terms, "declaration": declaration,
              "cabal_sha256": _hash(cabal), "notice": notice, "sha256": _hash(data)}
    if name == "containers":
        _check(_read(sources, LINK) == data, "wrong containers licence link payload")
        record["actual_member"] = LINK
    return record, data


def _derive(sources, plan):
    registry = _registry()
    versions = _graph(plan, registry)
    notices, origins = {}, {}
    for name in sorted(versions):
        record, data = _package(sources, name, versions[name])
        _check(record == registry["packages"][name], f"wrong source or notice for {name}")
        if name in ("alex", "happy"):
            continue
        path = f"haskell/{name}/" + record["notice"].split("/")[-1]
        notices[path], origins[path] = data, record

    alex = _read(sources, ALEX)
    templates = {ALEX: _hash(alex), HAPPY: _hash(_read(sources, HAPPY))}
    _check(templates == registry["templates"], "unreviewed TOML generator template")
    # The scanner template carries its own declaration distinct from Alex.
    path = "haskell/alex/AlexTemplate.txt"
    header = b"".join(alex.splitlines(keepends=True)[:5])
    _check(b"PUBLIC DOMAIN" in header, "missing Alex template declaration")
    notices[path] = header
    origins[path] = {"version": versions["alex"], "terms": "public domain",
                     "template": ALEX, "lines": [1, 5], "sha256": _hash(header)}
    origins["haskell/happy-lib/LICENSE"]["template"] = HAPPY
    metadata = {"notices": origins, "templates": templates}
    notices["haskell/ORIGINS.json"] = (json.dumps(metadata, sort_keys=True, indent=2) + "\n").encode()
    return notices


def collect(sources: Path, plan: dict) -> dict[str, bytes]:
    """Return paths relative to licenses, including independent origins."""
    return _derive(sources, plan)


def verify(sources: Path, plan: dict, files: Path) -> None:
    """Reconcile the extracted licenses/haskell subtree against upstream."""
    expected = _derive(sources, plan)
    _directory(files)
    _check(any(p.name == "haskell" for p in files.iterdir()), "missing haskell notices")
    root = files / "haskell"
    _directory(root)
    names = BOOT | HACKAGE | {"alex", "happy-lib"}
    _check({p.name for p in root.iterdir()} == names | {"ORIGINS.json"},
           "missing or extra Haskell notices")
    # Check the shipped layout independently of the collection path logic.
    actual = {"haskell/ORIGINS.json": _read(root, "ORIGINS.json")}
    for name in names:
        _directory(root / name)
        filename = {"prettyprinter": "LICENSE.md", "prettyprinter-ansi-terminal": "LICENSE.md",
                    "alex": "AlexTemplate.txt"}.get(name, "LICENSE")
        _check([p.name for p in (root / name).iterdir()] == [filename],
               f"unexpected notice path for {name}")
        path = f"haskell/{name}/{filename}"
        actual[path] = _read(files, path)
    _check(actual == expected, "packaged Haskell notice or origin mismatch")
