"""Synthetic source, compiler and link witnesses. No compilation or binary execution."""

from copy import deepcopy
import hashlib
from pathlib import Path
import struct
import tempfile
import unittest
from unittest.mock import patch

import embedded
import gmp
import hs_notices
import identity
import interface_evidence as evidence
import link_audit as audit
import interface_routes as routes
from test_link_owners import fixture_observations
import sources
from test_hs_notices import fixture


TARGET = "linux-x64"
ROOT = Path("/tmp/repoconductor-build-linux-x64")
ABI = "1" * 32
VALIDATE, APP = audit.VALIDATE, audit.APP
UNIX = "System.Posix.Files"
NATIVE = VALIDATE + ".Native"


def sha(data):
    return hashlib.sha256(data).hexdigest()


def plan_fixture(work):
    plan = fixture(work, hs_notices._registry())
    plan.update(os="linux", arch="x86_64")
    for row in plan["install-plan"]:
        if row["type"] != "configured":
            continue
        pkg = row["pkg-name"]
        base = ROOT / "dist/build/x86_64-linux/ghc-9.10.3" / (pkg + "-" + row["pkg-version"])
        if pkg == APP:
            row["pkg-src"]["path"] = str(ROOT / "source")
            base = base / "x" / APP
            row["bin-file"] = str(base / "build" / APP / APP)
        row["dist-dir"] = str(base)
    return plan


def registration(row, modules):
    pkg, version, uid = row["pkg-name"], row["pkg-version"], row["id"]
    sub = row.get("component-name", "").partition(":")[2]
    name = f"z-{pkg}-z-{sub}" if sub else pkg
    body = (f"name: {name}\nversion: {version}\nid: {uid}\nkey: {uid}\n"
            f"depends: {' '.join(row['depends'])}\nmaintainer: fixture@example.invalid\n"
            f"abi: {ABI if pkg in audit.BOOT else 'inplace'}\n")
    if sub:
        body += f"package-name: {pkg}\nlib-name: {sub}\n"
    if pkg != "happy-lib" or sub:
        body += f"hs-libraries: HS{uid}\n"
    if modules:
        body += "exposed-modules:\n    " + " ".join(modules) + "\n"
    return body.encode()


def dump(module, dep):
    return (f"interface {module} 9103\n  interface hash: {ABI}\n  ABI hash: {ABI}\n"
            f"  flag hash: {ABI}\n  where\nexports:\n  omittedDeclaration\n"
            f"module dependencies: {dep}\nimport  -/ {dep} {ABI}\n"
            "  unfolding: private test material\n").encode()


def reexports(module, units):
    prefix = (f"interface {module} 9103\n  interface hash: {ABI}\n  ABI hash: {ABI}\n"
              f"  flag hash: {ABI}\n  src_hash: {routes.FINGERPRINTS[module]}\nexports:\n")
    lines, refs = [], []
    if module in routes.EXPORTS:
        main = routes.EXPORTS[module]
        exports, docs = routes._declarations(main)
        lines.extend(exports)
        lines.append("direct module dependencies: unix-2.8.7.0:" + main)
        for name in (main, routes.COMMON, routes.PRIM):
            refs.append(("safe", units["unix"]["id"] + ":" + name, name))
    elif module == routes.COMM:
        lines.append("direct module dependencies: process-1.6.26.1:" + routes.INTERNAL)
        refs.append((" -/ ", units["process"]["id"] + ":" + routes.INTERNAL, routes.INTERNAL))
    else:
        refs.append((" -/ ", routes.POSIX, routes.POSIX))
    for mode, dep, name in refs:
        lines.append(f"import {mode} {dep} {ABI}")
        lines.extend(f"  {item} {ABI}" for item in routes.USES[name])
    if module in routes.EXPORTS:
        lines.append("trusted: safe")
        lines.extend(docs)
    elif module == routes.INTERNAL:
        lines.append(routes.HSC + routes.FINGERPRINTS[module])
    return (prefix + "\n".join(lines) + "\n").encode()


def linkage(paths, libs, units):
    def symbol(package, module):
        uid = units[package]["id"].replace("-", "zm").replace(".", "zi")
        return uid + "_" + module.replace(".", "zi") + "_name"

    library = {name: key for key, name in libs.items()}
    objects = {
        str(paths[APP] / "app/terminal-size.o"): "repoconductor_terminal_size",
        str(paths[APP] / "app/tag-files.o"): "rc_real_path",
        str(paths[APP] / "app/git-child.o"): "repoconductor_child_exit",
        str(paths[APP] / "Main.o"): "main",
        str(paths[APP] / "Paths_repoconductor.o"): "pkg_Pathszurepoconductor_version",
        library["toml-parser"] + "(Lexer.o)": "pkg_TomlziSyntaxziLexer_info",
        library["toml-parser"] + "(Parser.o)": "pkg_TomlziSyntaxziParser_info",
        library["ghc-bignum"] + "(gmp_wrappers.o)": "integer_gmp_mul",
        library["rts"] + "(RtsStartup.thr_o)": "hs_init_ghc",
        library["rts"] + "(Elf.thr_o)": "elf_object",
        library["unix"] + "(Files.o)": symbol("unix", UNIX),
        library["process"] + "(Process.o)": symbol("process", "System.Process"),
    }
    inclusion = "".join(f"{p}\n                /build/Main.o ({name})\n"
                        for p, name in objects.items() if p.endswith(")"))
    memory = inclusion + "Discarded input sections\nLinker script and memory map\n"
    symbols = (" [ 1] .text PROGBITS 0000000000001000 001000 000100 00 AX 0 0 16\n"
               "Symbol table '.symtab' contains 12 entries:\n")
    for i, (path, name) in enumerate(objects.items()):
        address = 4096 + i * 8
        memory += f" .text.{name} 0x{address:x} 0x8 {path}\n"
        symbols += f"   {i}: {address:016x} 8 FUNC GLOBAL DEFAULT 1 {name}\n"
    return (memory + "OUTPUT(app elf64-x86-64)\n").encode(), symbols.encode()


class Interfaces(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.work = Path(temp.name)
        self.plan = plan_fixture(self.work / "synthetic")
        _, self.units, _, paths, libs = audit._layout(TARGET, self.plan)
        self.link_map, self.symbols = linkage(paths, libs, self.units)
        self.mods = {
            "base": ["GHC.Base"],
            "unix": [UNIX, "System.Posix.Error", "System.Posix.Files.Common", routes.POSIX,
                     routes.BYTES, *sorted(routes.SENSITIVE)],
            "directory": ["System.Directory"], "process": ["System.Process", routes.COMM, routes.INTERNAL],
            "text": [VALIDATE, NATIVE], APP: ["Main", "Paths_repoconductor"],
            "optparse-applicative": [f"Options.Applicative.Test{n}" for n in range(17)],
        }
        self.boot, self.local = {}, {}
        for row in self.plan["install-plan"]:
            name, uid = row["pkg-name"], row["id"]
            if row.get("component-name", "").startswith("exe:"):
                continue
            modules = self.mods.get(name, [])
            if name == "happy-lib":
                if row["component-name"] == "lib:grammar":
                    modules = ["Happy.Grammar"]
                elif row["component-name"] == "lib":
                    modules = ["Happy.Grammar from happy-lib-2.1.7-inplace-grammar:Happy.Grammar"]
            bucket = self.boot if name in audit.BOOT else self.local
            bucket[uid] = registration(row, modules)
        interfaces = {}
        for name in audit._active_units(self.units):
            dep = self.units["unix"]["id"] + ":" + UNIX if name in ("directory", "process", APP) else "GHC.Base"
            interfaces[name] = {mod: dump(mod, NATIVE if mod == VALIDATE else
                                         "System.Posix.Error" if mod == UNIX else dep)
                                for mod in self.mods[name] if not mod.startswith(audit.DYNAMIC)}
        members = {}
        for pkg in ("unix", "process"):
            members[pkg] = [(m.split(".")[-1] + ".o", m) for m in self.mods[pkg]]
            for mod in routes.CUT.intersection(self.mods[pkg]):
                interfaces[pkg][mod] = reexports(mod, self.units)
        self.hi = {pkg: {mod: sha((pkg + mod).encode()) for mod in modules}
                   for pkg, modules in interfaces.items()}
        listings = {name: b"Extra.o\n" for name in audit.LIBS}
        listings.update({"toml-parser": b"Lexer.o\nParser.o\n", "rts": b"RtsStartup.thr_o\nElf.thr_o\n",
                         "text": b"Validate.o\nNative.o\nmeasure_off.o\n",
                         "ghc-bignum": "\n".join(sorted(gmp.GHC_OBJECTS)).encode()})
        listings.update({pkg: "".join(name + "\n" for name, _ in entries).encode()
                         for pkg, entries in members.items()})
        self.files = {"licenses/source/archives/" + name: dict(type="file", sha256=pin["sha256"])
                      for name, pin in sources.lock(TARGET).items() if pin["kind"] in ("native", "haskell")}
        self.files["bin/repoconductor"] = dict(type="file", sha256="4"*64)
        self.generated = dict(interfaces=interfaces, archives=listings,
                              archive_hashes={p: sha(p.encode()) for p in listings},
                              files=self.files, expected_files=self.files, linked="5"*64, sources={})
        self.generated["boot_members"] = fixture_observations(self.units, self.generated["archive_hashes"], members)
        registry = {}
        for name, (pkg, template) in evidence.TEMPLATES.items():
            body = b"private generator bytes " + pkg.encode() + b"\n"
            self.generated[template] = body
            self.generated[name] = b"module Toml.Syntax." + name[:-3].encode() + b" where\n" + body
            self.generated["sources"][pkg] = {template: sha(body)}
            registry[pkg] = dict(files={template: sha(body)})
            path = self.work / embedded.ROOTS[pkg] / template
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(body)
        self.generated[evidence.PATHS] = b"\nmodule Paths_repoconductor (\nversion = Version [2,0,0] []\n"
        self.enterContext(patch.object(embedded, "_registry", return_value=registry))
        self.enterContext(patch.object(embedded, "MARKERS", {}))
        self.report = audit.verify(TARGET, self.plan, self.link_map, self.symbols, self.boot, self.generated)

    def collect(self):
        return evidence.collect(TARGET, self.plan, self.boot, self.generated,
                                hi_digests=self.hi, local_registrations=self.local)

    def verify(self, value, **change):
        options = dict(files=self.files, link_map=self.link_map, symbols=self.symbols, source_root=self.work)
        return evidence.validate(value, TARGET, self.plan, self.report, **(options | change))

    def test_roundtrip(self):
        value = self.collect()
        data = identity.encode(value)
        for marker in (b"example.invalid", b"private generator bytes", b"omittedDeclaration",
                       b"private test material", b"unfolding:"):
            self.assertNotIn(marker, data)
        summary = self.verify(identity.decode(data))
        self.assertEqual(summary["registrations"], 41)
        self.assertEqual(summary["archives"], 35)
        self.assertEqual(summary["possible_unix_importers"], ["directory", "process", APP, "unix"])
        self.assertEqual(value["indexes"]["unix"]["members"].count("Common.o"), 2)
        owner = self.units["unix"]["id"]
        self.assertEqual(value["imports"][APP]["Main"], [
            dict(module=UNIX, qualifier=owner, candidates=[owner])])

    def test_retained_boundary_includes_usage_and_all_plausible_roots(self):
        value = self.collect()
        graph = value["routes"]
        roots = {mod for _, mod in graph["roots"]}
        self.assertTrue({"Main", "System.Directory", "System.Process", UNIX} <= roots)
        self.assertTrue(routes.CUT.isdisjoint(mod for _, mod in graph["visited"]))
        for module in routes.EXPORTS:
            row = value["interfaces"]["unix"][module]
            self.assertEqual(row["exclusions"]["DynamicLinker"], 55)
            for kind in ("export", "reexport", "usage", "import", "dependencies"):
                self.assertIn(kind, [part["kind"] for part in row["metadata"]])
        for kind, reason in (("export", "declaration"), ("usage", "usage"),
                             ("reexport", "declaration"), ("import", "import")):
            changed = deepcopy(value)
            part = next(p for p in changed["interfaces"]["unix"][routes.POSIX]["metadata"]
                        if p["kind"] == kind)
            part["value"] = part["value"].replace("dlopen", "dlOPEN").replace(
                "exports:", "exportX:").replace("unix-", "base-").replace("[System.", "[Fystem.")
            with self.subTest(kind=kind), self.assertRaisesRegex(ValueError, reason):
                self.verify(changed)

    def test_changed_source_identifiers_and_nonzero_import_uses(self):
        for pkg, mod, old, new, diagnostic in (
            ("unix", routes.POSIX, "src_hash: 1", "src_hash: 0", "source fingerprint"),
            ("unix", routes.BYTES, "  haveRtldLocal ", "  haveRtldNext ", "changed usage"),
            ("process", routes.INTERNAL, routes.HSC, "unrelated ", "preprocessor source"),
            ("process", routes.INTERNAL, "System.Posix " + ABI,
             "System.Posix " + ABI + "\n  dlopen " + ABI, "additional POSIX identifier"),
            ("process", routes.INTERNAL, "System.Posix " + ABI, "System.Posix " + "2"*32, "import ABI"),
            ("process", routes.COMM, "  createCommunicationPipe ", "  doSomething ", "changed usage"),
        ):
            table = self.generated["interfaces"][pkg]
            modified = table[mod].replace(old.encode(), new.encode())
            self.assertNotEqual(modified, table[mod])
            with self.subTest(module=mod), patch.dict(table, {mod: modified}), self.assertRaisesRegex(
                    ValueError, diagnostic):
                self.collect()

    def test_joint_omission_in_an_index_and_its_receipt(self):
        value = self.collect()
        # A new hash for a truncated listing cannot remove the module's registration.
        index = value["indexes"]["unix"]
        del index["members"][-1]
        raw = ("\n".join(index["members"]) + "\n").encode()
        index.update(sha256=sha(raw), size=len(raw))
        observed = value["boot_members"]["unix"]
        observed["members"].pop()
        tail = observed["members"][-1]
        observed["size"] = tail["offset"] + tail["size"]
        with patch.dict(self.report["archive_indexes"], unix=sha(raw)), self.assertRaisesRegex(
                ValueError, "registration disagree"):
            self.verify(value)

    def test_no_new_owner_for_existing_umbrella_or_alias_inside_another_unit(self):
        value = self.collect()
        uid = self.units["directory"]["id"]
        fields = value["registrations"][uid]["fields"]
        original = fields["exposed-modules"]
        unix = self.units["unix"]["id"]
        for addon, why in ((routes.POSIX, "ambiguous sensitive"), ("Hidden from " + unix + ":" + routes.POSIX, "alias")):
            with self.subTest(addon=addon), patch.dict(fields, {"exposed-modules": original + " " + addon}), \
                    self.assertRaisesRegex(ValueError, why):
                self.verify(value)

    def test_original_and_replay_bindings(self):
        result = self.collect()
        replay = self.link_map.replace(b"OUTPUT(app ", b"OUTPUT(other ")
        with self.assertRaisesRegex(ValueError, "replay map"):
            self.verify(result, link_map=replay)
        with self.assertRaisesRegex(ValueError, "unexpected projection"):
            self.verify(result, link_map=replay, map_sha256=sha(replay),
                        original_map_sha256=sha(self.link_map))
        with self.assertRaisesRegex(ValueError, "original map"):
            self.verify(result, original_map_sha256=sha(replay))
        changed = self.symbols.replace(b"hs_init_ghc", b"missing")
        with patch.dict(self.report, symbols=sha(changed)), self.assertRaisesRegex(ValueError, "live evidence"):
            self.verify(result, symbols=changed, symbols_sha256=sha(changed))

    def test_lost_or_aliased_evidence(self):
        value = self.collect()
        text = self.units["text"]["id"]
        for path, replacement in (
            (("registrations", text, "fields", "id"), "base"),
            (("registrations", text, "fields", "abi"), "secret"),
            (("registrations", text, "fields", "depends"), "base"),
            (("registrations", text, "fields", "exposed-modules"), audit.VALIDATE + ".Simd"),
            (("plan", "units", text, "version"), "99"),
            (("generated", "Parser.hs", "offset"), 99999),
            (("generated", evidence.PATHS, "version"), "Version [1,2,0] []"),
            (("imports", APP, "Main"), []),
            (("interfaces", APP, "Main", "unit"), text),
            (("interfaces", APP, "Main", "exclusions", "GModule"), 1),
            (("indexes", "unix", "members"), ["Files.o", "Common.o"]),
            (("interfaces", "unix", UNIX, "sha256"), "3"*64),
        ):
            changed = deepcopy(value)
            part = changed
            for key in path[:-1]:
                part = part[key]
            part[path[-1]] = replacement
            with self.subTest(path=path), self.assertRaises(ValueError):
                self.verify(changed)

    def test_raw_controls(self):
        for marker in (b"System.Posix.DynamicLinker.Prim", b"GModule", b"simdutf", b"Validate.Simd"):
            original = self.generated["interfaces"][APP]["Main"]
            with patch.dict(self.generated["interfaces"][APP], Main=original + b"  unfolding: " + marker + b"\n"):
                with self.assertRaises(ValueError):
                    self.collect()
        wrong = dump("Main", UNIX).replace(b"import  -/ ", b"import  -/ base:")
        with patch.dict(self.generated["interfaces"][APP], Main=wrong):
            with self.assertRaisesRegex(ValueError, "unresolved"):
                self.collect()
        payload = dump("Main", UNIX).replace(b"module dependencies:", b"module dependencies: arbitrary material ")
        with patch.dict(self.generated["interfaces"][APP], Main=payload):
            with self.assertRaisesRegex(ValueError, "unreviewed dependency metadata"):
                self.collect()
        key = self.units["unix"]["id"]
        for extra in (b"ld-options: -L/Users/fixture/unapproved\n", b"unknown: arbitrary text\n"):
            with patch.dict(self.boot, {key: self.boot[key] + extra}), self.assertRaises(ValueError):
                self.collect()
        self.hi["text"].pop(NATIVE)
        with self.assertRaises(ValueError):
            self.collect()

    def test_generated_boundary(self):
        for path in (*evidence.TEMPLATES, evidence.PATHS):
            for name in (b"System.Posix", b"System.Process.CommunicationHandle", b"GModule", b"simdutf"):
                altered = self.generated[path] + b"\nimport " + name + b"\n"
                with self.subTest(path=path, name=name), patch.dict(self.generated, {path: altered}), \
                        self.assertRaisesRegex(ValueError, "generated source route"):
                    self.collect()

    def test_authentication_and_metadata_order(self):
        value = self.collect()
        copied = deepcopy(value)
        copied["interfaces"][APP]["Main"]["metadata"].reverse()
        with self.assertRaisesRegex(ValueError, "unordered interface"):
            self.verify(copied)
        path = self.work / embedded.ROOTS["alex"] / "data/AlexTemplate.hs"
        path.write_bytes(b"substitute")
        with self.assertRaisesRegex(ValueError, "changed embedded"):
            self.verify(value)

    def test_gmp_object_projection(self):
        table = evidence.gmp_table
        names = table.required()
        size = len(names) * 8
        start = 32 + 152 + 24
        syms = start + 2 * size
        strings = syms + 16 * (len(names) + 1)
        data = bytearray(strings)
        struct.pack_into("<8I", data, 0, 0xfeedfacf, 0x100000c, 0, 1, 2, 176, 0, 0)
        struct.pack_into("<II", data, 32, 0x19, 152)
        struct.pack_into("<4Q3I", data, 56, 0, size, start, size, 1, 1, 1)
        struct.pack_into("<16s16sQQ8I", data, 104, table.SECTION, table.SEGMENT, 0, size, start,
                         3, start + size, len(names), 0x10000000, 0, 0, 0)
        for i, name in enumerate(names):
            struct.pack_into("<II", data, start + size + 8*i, 8*i, (14 << 24) | i)
            struct.pack_into("<IBBHQ", data, syms + 16*i, len(data) - strings, 1, 0, 0, 0)
            data.extend(name.encode() + b"\0")
        struct.pack_into("<IBBHQ", data, strings - 16, len(data) - strings, 0x1f, 1, 0x20, 0)
        data.extend(table.LABEL.encode() + b"\0")
        struct.pack_into("<6I", data, 184, 2, 24, syms, len(names) + 1, strings, len(data) - strings)
        observed = evidence._gmp_table(bytes(data))
        self.assertEqual([row["symbol"] for row in observed], names)
        self.assertEqual(observed[-1]["address"], size - 8)
        selected = evidence._generated(self.generated | {"required.o": bytes(data)})
        evidence._check_generated(selected, audit.MAC, self.units, self.generated["sources"], self.work)
        selected["required.o"]["relocations"][0]["tag"] = 28
        with self.assertRaisesRegex(ValueError, "GMP relocation"):
            evidence._check_generated(selected, audit.MAC, self.units, self.generated["sources"], self.work)
        data[start] = 1
        with self.assertRaises(ValueError):
            evidence._gmp_table(bytes(data))
