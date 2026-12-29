"""Small synthetic sources, with the reviewed graph and source layout."""

import copy
import hashlib
import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import hs_notices as hs


def write(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(data)
    return hashlib.sha256(data).hexdigest()


def fixture(sources, registry):
    packages = registry["packages"]
    for package, record in packages.items():
        version = {"ghc-internal": "@ProjectVersionForLib@.0",
                   "ghc-boot-th": "@ProjectVersionMunged@"}.get(package, record["version"])
        text = f"Name: {package}\nVersion: {version}\nLicense: {record['terms']}\n"
        if package not in ("rts", "happy-lib"):
            text += f"License-File: {Path(record['notice']).name}\n"
        record["cabal_sha256"] = write(sources / record["declaration"], text.encode())
        notice = ("compiler" if package in ("ghc-boot-th", "rts")
                  else record["notice"]).encode()
        record["sha256"] = write(sources / record["notice"], notice)
        if "actual_member" in record:
            write(sources / record["actual_member"], notice)
    for path in registry["templates"]:
        data = (b"-- -----\n-- ALEX TEMPLATE\n--\n-- PUBLIC DOMAIN\n-- example\n\ncode"
                if "Alex" in path else b"Happy template")
        registry["templates"][path] = write(sources / path, data)

    units = {}
    for label in registry["depends"]:
        name, _, sub = label.partition(":")
        record = packages.get(name, {})
        version = record.get("version", "2.0.0")
        pkg = f"{name}-{version}"
        boot = record.get("declaration", "").startswith("ghc-")
        unit = {"pkg-name": name, "pkg-version": version, "type": "pre-existing",
                "id": pkg if name == "rts" else pkg + "-abcd"}
        if not boot:
            exe = name in ("alex", "happy", "repoconductor")
            part = name if exe else sub
            unit.update({"type": "configured", "style": "local", "pkg-revision": 0,
                         "flags": registry["flags"].get(name, {}), "exe-depends": [],
                         "pkg-src": {"type": "local", "path": "/packages/" + pkg},
                         "id": pkg + "-inplace" + ("-" + part if part else ""),
                         "component-name": "exe:" + name if exe else "lib" + label[len(name):]})
        units[label] = unit
    for label, deps in registry["depends"].items():
        units[label]["depends"] = [units[dep]["id"] for dep in deps]
    units["toml-parser"]["exe-depends"] = [units[name]["id"] for name in ("alex", "happy")]
    return {"compiler-id": "ghc-9.10.3", "cabal-version": "3.18.1.0", "compiler-abi": "abcd",
            "cabal-lib-version": "3.18.1.0", "os": "osx", "arch": "aarch64",
            "install-plan": list(units.values())}


class NoticeTests(unittest.TestCase):
    def setUp(self):
        private = tempfile.TemporaryDirectory()
        self.addCleanup(private.cleanup)
        self.root = Path(private.name)
        self.sources = self.root / "upstream"
        self.files = self.root / "licenses"
        self.registry = json.loads(hs.REGISTRY.read_bytes())
        self.plan = fixture(self.sources, self.registry)
        self.enterContext(patch.object(hs, "REGISTRY", self.root / "registry.json"))
        hs.REGISTRY.write_text(json.dumps(self.registry))
        self.notices = hs.collect(self.sources, self.plan)
        for path, data in self.notices.items():
            write(self.files / path, data)

    def verify(self):
        return hs.verify(self.sources, self.plan, self.files)

    def test_graph_and_templates(self):
        self.assertEqual(len(self.notices), 38)
        self.assertIn(b"PUBLIC DOMAIN", self.notices["haskell/alex/AlexTemplate.txt"])
        self.assertEqual(self.notices["haskell/happy-lib/LICENSE"], b"happy-2.1.7/LICENSE")
        self.assertIn("haskell/prettyprinter/LICENSE.md", self.notices)
        self.assertNotIn(b"/packages/", self.notices["haskell/ORIGINS.json"])
        self.plan["install-plan"].reverse()
        with patch.object(hs, "collect", side_effect=AssertionError):
            self.assertIsNone(self.verify())

    def test_graph_drift(self):
        for name, field, value in (
                ("repoconductor", "depends", []), ("repoconductor", "flags", {"archive": 1}),
                ("base", "pkg-version", "4.20.2.1"), ("base", "type", "configured"),
                ("pretty", "depends", []), ("toml-parser", "exe-depends", []),
                ("alex", "pkg-revision", False), ("happy", "pkg-revision", 1),
                ("alex", "component-name", ""), ("async", "components", {}),
                ("happy-lib", "component-name", "lib:not-reviewed"),
                ("ghc-prim", "pkg-name", "unexpected"), ("rts", "depends", [[]]),
                ("toml-parser", "pkg-src", {"type": "local", "path": "/packages/wrong"})):
            plan = copy.deepcopy(self.plan)
            unit = next(u for u in plan["install-plan"] if u["pkg-name"] == name)
            unit[field] = value
            with self.subTest(name=name, field=field), self.assertRaises(ValueError):
                hs.collect(self.sources, plan)
        units = self.plan["install-plan"]
        units[-1] = units[0]
        with self.assertRaises(ValueError):
            self.verify()

    def test_platform_and_abi(self):
        plan = copy.deepcopy(self.plan)
        plan.update({"os": "linux", "arch": "x86_64", "compiler-abi": "face"})
        for row in plan["install-plan"]:
            row["id"] = row["id"].replace("-abcd", "-ef01")
            row["depends"] = [uid.replace("-abcd", "-ef01") for uid in row["depends"]]
        self.assertEqual(self.notices, hs.collect(self.sources, plan))
        for field, value in (("arch", "mips"), ("os", "windows"), ("compiler-abi", [])):
            with self.subTest(field=field), self.assertRaises(ValueError):
                hs.collect(self.sources, dict(plan, **{field: value}))

    def test_compiler_version_template(self):
        self.registry["packages"]["ghc-internal"]["version"] = "9.9999.0"
        hs.REGISTRY.write_text(json.dumps(self.registry))
        plan = json.loads(json.dumps(self.plan).replace("9.1003.0", "9.9999.0"))
        with self.assertRaisesRegex(ValueError, "ghc-internal"):
            hs.collect(self.sources, plan)

    def test_bad_values(self):
        for value in (None, b"\xff", "", 0, False, [], -1, 2**64, float("nan"),
                      float("inf"), float("-inf")):
            with self.subTest(value=value), self.assertRaises(ValueError):
                hs.collect(self.sources, value)
            plan = dict(self.plan, **{"install-plan": value})
            with self.subTest(units=value), self.assertRaises(ValueError):
                hs.collect(self.sources, plan)

    def test_joint_omission(self):
        del self.registry["packages"]["pretty"]
        hs.REGISTRY.write_text(json.dumps(self.registry))
        (self.files / "haskell/pretty/LICENSE").unlink()
        with self.assertRaisesRegex(ValueError, "package"):
            self.verify()

    def test_substitute_compiler_path_despite_equal_bytes(self):
        packages = self.registry["packages"]
        self.assertEqual(packages["ghc-boot-th"]["sha256"], packages["rts"]["sha256"])
        packages["ghc-boot-th"]["notice"] = packages["rts"]["notice"]
        hs.REGISTRY.write_text(json.dumps(self.registry))
        with self.assertRaisesRegex(ValueError, "ghc-boot-th"):
            self.verify()

    def test_substitute_mapping(self):
        packages = self.registry["packages"]
        for field, value in (("terms", "MIT"), ("declaration", packages["rts"]["declaration"]),
                             ("sha256", packages["rts"]["sha256"]), ("version", "4.20.2.1")):
            changed = copy.deepcopy(self.registry)
            changed["packages"]["base"][field] = value
            hs.REGISTRY.write_text(json.dumps(changed))
            with self.subTest(field=field), self.assertRaisesRegex(ValueError, "base"):
                self.verify()

    def test_declaration_outside_mapping(self):
        record = self.registry["packages"]["array"]
        cabal = self.sources / record["declaration"]
        for extra in (b"license-files: OTHER\n", b"name: extra\n", b"\xff"):
            before = cabal.read_bytes()
            record["cabal_sha256"] = write(cabal, before + extra)
            hs.REGISTRY.write_text(json.dumps(self.registry))
            with self.assertRaises(ValueError):
                hs.collect(self.sources, self.plan)
            cabal.write_bytes(before)

    def test_source_and_output_bytes(self):
        packages = self.registry["packages"]
        for path in (self.sources / packages["containers"]["actual_member"],
                     self.sources / packages["base"]["notice"],
                     *(self.sources / path for path in self.registry["templates"]),
                     self.files / "haskell/ORIGINS.json", self.files / "haskell/base/LICENSE"):
            before = path.read_bytes()
            path.write_bytes(b"compiler")
            with self.subTest(file=path), self.assertRaises(ValueError):
                self.verify()
            path.write_bytes(before)
        (self.files / "haskell/extra").mkdir()
        with self.assertRaises(ValueError):
            self.verify()

    def test_links(self):
        for path in (self.sources / self.registry["packages"]["base"]["declaration"],
                     self.files / "haskell/array/LICENSE", self.files / "haskell"):
            original = path.rename(self.root / "borrowed")
            path.symlink_to(original)
            with self.assertRaises(ValueError):
                self.verify()
            path.unlink()
            if original.is_file():
                path.hardlink_to(original)
                with self.assertRaises(ValueError):
                    self.verify()
                path.unlink()
            original.rename(path)


if __name__ == "__main__":
    unittest.main()
