#!/usr/bin/env python3
"""Check the package, release notes, examples and test expectations before building."""

import argparse
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[1]
NUMBER = r"(?:0|[1-9][0-9]*)"
VERSION = re.compile(rf"{NUMBER}\.{NUMBER}\.{NUMBER}")
NO_TAG = object()


def check(root, tag=NO_TAG):
    """The Cabal version is authoritative. A release must also supply the exact tag."""
    files = {}

    def read(name):
        if name not in files:
            files[name] = (root / name).read_text(encoding="utf-8")
        return files[name]

    def single(name, pattern):
        entries = re.findall(pattern, read(name), re.M)
        if len(entries) != 1:
            raise ValueError(f"{name}: expected one {pattern}, found {len(entries)}")
        return entries[0]

    def expect(name, pattern, wanted):
        if single(name, pattern) != wanted:
            raise ValueError(f"{name}: expected {wanted!r}")

    cabal = "repoconductor.cabal"
    version = single(cabal, r"(?i)^[ \t]*version[ \t]*:[ \t]*(.*)$")
    if not VERSION.fullmatch(version):
        raise ValueError(f"{cabal}: expected a stable three-part version")
    if tag is not NO_TAG and (not isinstance(tag, str) or tag != "v" + version):
        raise ValueError(f"release tag must match {cabal}: v{version}")
    expect(cabal, r"(?i)^[ \t]*name[ \t]*:[ \t]*(.*)$", "repoconductor")
    expect(cabal, r"(?i)^[ \t]*license[ \t]*:[ \t]*(.*)$", "BSD-2-Clause")
    expect(cabal, r"(?i)^[ \t]*license-file[ \t]*:[ \t]*(.*)$", "LICENSE")
    if not read("LICENSE").strip():
        raise ValueError("LICENSE: no license text")

    headings = re.findall(r"^##[ \t]+(.+)$", read("CHANGELOG.md"), re.M)
    if (headings[:2] != ["Unreleased", version] or len(headings) != len(set(headings))
            or any(not VERSION.fullmatch(v) for v in headings[1:])):
        raise ValueError(f"CHANGELOG.md: expected Unreleased then {version} and unique release headings")
    notes = read("CHANGELOG.md").split(f"## {version}\n", 1)
    if len(notes) != 2 or not notes[1].split("\n## ", 1)[0].strip():
        raise ValueError(f"CHANGELOG.md: no release notes for {version}")

    anchor = version.replace(".", "")
    expect("README.md", r"^.*img\.shields\.io/badge/version-.*$",
           f"[![Version {version}](https://img.shields.io/badge/version-{version}-blue)](CHANGELOG.md#{anchor})")
    expect("README.md", r"^.*img\.shields\.io/badge/license-.*$",
           "[![BSD-2-Clause](https://img.shields.io/badge/license-BSD--2--Clause-green)](LICENSE)")
    header = f"[RepoConductor] (v{version})"
    expect("README.md", r"^\[RepoConductor\] \(v.*$", header)
    expect("docs/installation.md", r"^repoconductor [0-9].*$", f"repoconductor {version}")
    expect("docs/installation.md", r"\[RepoConductor [^]]+\]\(\.\./CHANGELOG\.md#[^)]*\)",
           f"[RepoConductor {version}](../CHANGELOG.md#{anchor})")
    for guide in ("README.md", "docs/installation.md"):
        expect(guide, r"\[v[^\]]* release\]\([^)]+\)",
               f"[v{version} release](https://github.com/shichirouji21/RepoConductor/releases)")
    expect("docs/development.md", r"^python3 -B ci/check_version\.py .*$",
           f"python3 -B ci/check_version.py v{version}")

    expect("ci/test_verify.py", r"^VERSION\s*=.*$", f'VERSION = "{version}"')
    expect("test/ConfigTests.hs", r'run \["--version"\] >>= .*$',
           f'run ["--version"] >>= (@?= (ExitSuccess,"repoconductor {version}\\n",""))')
    expect("test/ConfigTests.hs", r'"\[RepoConductor\] \(v[^"]*"', f'"{header}"')
    expect("app/Main.hs", r"^versionString\s*=.*$", 'versionString = "repoconductor " ++ showVersion version')
    expect("app/Static.hs", r"^header\s*=\s*(.*)$", '"[RepoConductor] (v" ++ showVersion version ++ ")"')
    return version


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("tag", help="expected tag, including the leading v")
    parser.add_argument("--source", type=Path, default=ROOT)
    args = parser.parse_args()
    try:
        version = check(args.source, args.tag)
    except (OSError, ValueError) as error:
        parser.exit(1, f"Version check failed: {error}\n")
    print(f"repoconductor {version}")


if __name__ == "__main__":
    main()
