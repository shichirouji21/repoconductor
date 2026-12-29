"""Offline dashboard build. The compiler and source archives are private inputs."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import gmp
import gmp_table
import sources
import targets


def compiler(root):
    for exe, subdir in (("ghc", "ghc/bin"), ("cabal", "cabal-bin")):
        path = root / subdir / exe
        gmp.need(shutil.which(exe) == str(path) and path.resolve(strict=True).is_relative_to(root / subdir),
                 "unbound private tool")
    return root / "ghc/bin/ghc"


def prepare(root, target):
    """Use the archive metadata itself, with no mutable package index."""
    compiler(root)
    gmp.prepare_ghc(root, target)
    if target == "macos-arm64":
        gmp_table.build(root / "required-gmp")
    packages = root / "packages"
    packages.mkdir()
    for name, spec in sources.lock(target).items():
        if spec["kind"] != "haskell":
            continue
        temp = root / "unpacking"
        sources.extract(root / "inputs" / name, temp, spec["sha256"])
        package, = temp.iterdir()
        gmp.need(package.name == name.removesuffix(".tar.gz") and package.is_dir()
                 and not package.is_symlink(), "unexpected Hackage archive root")
        package.rename(packages / package.name)
        temp.rmdir()
    config = root / "cabal"
    config.mkdir()
    (config / "config").write_text(
        "active-repositories: :none\noffline: True\n"
        "install-dirs user\n  prefix: /\n")
    gmp.need(os.environ.get("CABAL_CONFIG") == str(config / "config"), "unexpected Cabal config")


def project(root, target, prefix, output):
    lib = prefix / "lib"
    actual = (lib / gmp.name(target)).resolve(strict=True)
    gmp.need(actual.is_relative_to(lib) and actual.is_file(), "missing private GMP")
    # Reserve room for the separate @rpath fallback control on a disposable
    # copy. Resolve the real application's Linux imports before entering main.
    linker = "-dead_strip,-headerpad,0x400" if target == "macos-arm64" else "--gc-sections,-z,now"
    flag = "-map," if target == "macos-arm64" else "-Map="
    artifact = output / "link.map"
    required = ""
    if target == "macos-arm64":
        obj = root / "required-gmp/required.o"
        gmp.need(obj.resolve(strict=True) == obj and obj.stat().st_nlink == 1, "invalid GMP object path")
        gmp_table.verify(obj.read_bytes())
        required = " -optl" + str(obj)
    directives = f"""packages: source
          packages/*
active-repositories: :none
tests: False
benchmarks: False
write-ghc-environment-files: never
package repoconductor
  flags: +archive
  ghc-options: -Werror -optc-Werror -fforce-recomp -split-sections -L{lib} -lgmp -optl-Wl,{linker} -optl-Wl,{flag}{artifact}{required}
"""
    project = output / "cabal.project"
    project.write_text(directives)
    # The project is next to source and packages, independently of the caller.
    (root / "cabal.project").write_text(directives)


def build(root, target, prefix, output, step):
    targets.check_host(target)
    gmp.need(root.resolve(strict=True) == root and root.stat().st_uid == os.getuid()
             and not root.stat().st_mode & 0o077 and re.fullmatch(r"/[A-Za-z0-9_./-]+", str(root)),
             "private absolute build root required")
    gmp.need(all(path.is_relative_to(root) and path.resolve(strict=True) == path
                 for path in (prefix, output)), "invalid build directories")
    ghc = compiler(root)
    if step == "prepare":
        prepare(root, target)
        return
    project(root, target, prefix, output)
    base = ["--offline", "--builddir=" + str(root / "dist"), "--with-compiler=" + str(ghc),
            "repoconductor:exe:repoconductor"]
    if step == "dependencies":
        gmp.run("cabal", "build", "--only-dependencies", "-j1", "-v2", *base, cwd=root)
    else:
        gmp.need(not (output / "link.map").exists(), "old link map")
        gmp.run("cabal", "build", "-j1", "-v2", *base, cwd=root)
    plan = root / "dist/cache/plan.json"
    shutil.copyfile(plan, output / "plan.json")
    resolved = json.loads(plan.read_bytes())
    gmp.need(resolved["compiler-id"] == "ghc-9.10.3" and resolved["cabal-version"] == "3.18.1.0",
             "unexpected packaging tools")
    app, = [u for u in resolved["install-plan"] if u["pkg-name"] == "repoconductor"]
    gmp.need(app["flags"] == {"archive": True} and app["component-name"] == "exe:repoconductor",
             "wrong dashboard component or flags")
    if step == "dependencies":
        return
    listing = gmp.run("cabal", "list-bin", *base, cwd=root, capture=True).decode().splitlines()
    gmp.need(listing == [app["bin-file"]] and (output / "link.map").is_file()
             and (output / "link.map").stat().st_size > 0,
             "wrong program or missing map")
    binary = Path(app["bin-file"])
    gmp.need(binary.resolve(strict=True) == binary and binary.is_relative_to(root / "dist")
             and binary.is_file() and os.access(binary, os.X_OK), "unbound dashboard executable")
    (output / "binary").write_text(str(binary) + "\n")
    print("linked", binary, hashlib.sha256(binary.read_bytes()).hexdigest())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("step", choices=("prepare", "dependencies", "program"))
    parser.add_argument("target", choices=targets.TARGETS)
    parser.add_argument("root", type=Path)
    parser.add_argument("prefix", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    build(args.root, args.target, args.prefix, args.output, args.step)


if __name__ == "__main__":
    main()
