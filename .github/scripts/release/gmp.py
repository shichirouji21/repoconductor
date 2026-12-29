"""Private GMP build and GHC input checks for the release executable.

The distribution uses a shared library. An archive bundled inside GHC may
otherwise satisfy the same symbols, even when -lgmp is passed at the end.
The marker belongs only to a separate disposable replacement, never the asset.
"""

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import sources
import targets

SOURCE = "gmp-6.3.0.tar.xz"
GHC_OBJECTS = {name + ".o" for name in (
    "Backend", "BigNat", "GMP", "Integer", "Native", "Natural",
    "Primitives", "Selected", "WordArray", "gmp_wrappers",
)}
MARK = "RepoConductor replacement GMP"
DARWIN_LINK = "@loader_path/../lib/libgmp.10.dylib"
LINUX_LINK = "$ORIGIN/../lib/libgmp.so.10"


def need(ok, message):
    if not ok:
        raise ValueError(message)


def run(*args, cwd, capture=False, env=None):
    print("run", *args, flush=True)
    return subprocess.run(args, cwd=cwd, env=env, stdin=subprocess.DEVNULL, check=True,
                          stdout=subprocess.PIPE if capture else None).stdout


def name(target):
    return "libgmp.10.dylib" if target == "macos-arm64" else "libgmp.so.10"


def signature(path):
    # Local ad-hoc signature only. No signing identity or trust change.
    run("/usr/bin/codesign", "--force", "--sign", "-", "--timestamp=none", path, cwd=path.parent)
    run("/usr/bin/codesign", "--verify", "--strict", path, cwd=path.parent)


def instrument(directory):
    """Include a load witness and a distinct arithmetic-use witness."""
    for rel, function in (("version.c", None), ("mpn/generic/mul.c", "mpn_mul"),
                          ("mpn/generic/set_str.c", "mpn_set_str")):
        path = directory / rel
        text = path.read_text()
        marker = MARK + (" " + function if function else " loaded")
        report = ('\n  if (getenv("RC_TEST_GMP")) '
                  f'fputs("{marker}\\n", stderr);\n')
        if function:
            hits = list(re.finditer(r"^" + function + r" \([^;{}]+?\)\s*\{", text, re.MULTILINE))
            need(len(hits) == 1, "unexpected GMP function")
            pos = hits[0].end()
            text = text[:pos] + report + text[pos:]
        else:
            text += "\nstatic void __attribute__((constructor)) rc_loaded(void) {" + report + "}\n"
        path.write_text("#include <stdio.h>\n#include <stdlib.h>\n" + text)


def darwin_flags(driver):
    assignments = driver.splitlines()
    actual = [line for line in assignments if line.startswith("allow_undefined_flag=")]
    need(actual and all(line == 'allow_undefined_flag=""' for line in actual)
         and any(line.startswith("archive_cmds=") and "-dynamiclib" in line for line in assignments)
         and not any(word in line for word in ("flat_namespace", "suppress", "dynamic_lookup")
                     for line in assignments if line.startswith(("archive_cmds=", "archive_expsym_cmds="))),
         "missing or permissive GMP link flags")


def build(target, tarball, work, prefix, *, marker=False):
    targets.check_host(target)
    for path in (work, prefix):
        need(path.is_absolute() and path.resolve() == path and not path.exists(), "need fresh private paths")
    sources.extract(tarball, work, sources.lock(target)[SOURCE]["sha256"])
    directory = work / "gmp-6.3.0"
    if marker:
        instrument(directory)
    options = {
        "macos-arm64": ["--build=aarch64-apple-darwin"],
        "linux-arm64": ["--build=aarch64-unknown-linux-gnu"],
        "linux-x64": ["--build=x86_64-pc-linux-gnu", "--enable-fat"],
    }
    # Libtool in this release assumes 10.0 when the deployment target is
    # unset and adds -flat_namespace -undefined suppress. Use the ARM64
    # baseline for this library only, including the independent replacement.
    environment = os.environ.copy()
    if target == "macos-arm64":
        environment.update(MACOSX_DEPLOYMENT_TARGET="11.0")
    run("./configure", "--prefix=" + str(prefix), "--enable-shared", "--disable-static",
        "--with-pic", *options[target], cwd=directory, env=environment)
    if target == "macos-arm64":
        darwin_flags((directory / "libtool").read_text())
    run("make", "-j4", cwd=directory, env=environment)
    run("make", "install", cwd=directory, env=environment)
    library = (prefix / "lib" / name(target)).resolve(strict=True)
    need(library.is_relative_to(prefix / "lib") and library.is_file(), "wrong library installation")
    if target == "macos-arm64":
        run("/usr/bin/install_name_tool", "-id", DARWIN_LINK, library, cwd=directory)
        signature(library)
    data = library.read_bytes()
    need((MARK.encode() in data) == marker, "wrong GMP variation")
    print("library", library.name, hashlib.sha256(data).hexdigest())


def names(archive):
    listing = run("ar", "t", archive, cwd=archive.parent, capture=True).decode().splitlines()
    members = [s for s in listing if s not in ("__.SYMDEF", "__.SYMDEF SORTED")]
    need(all(re.fullmatch(r"[a-zA-Z0-9._+-]+\.o", s) for s in members), "unknown archive member syntax")
    need(len(members) == len(set(members)) and GHC_OBJECTS <= set(members), "unknown ghc-bignum layout")
    return members


def prepare_ghc(root, target):
    """Operate only on the extracted, pinned compiler inside this private build."""
    targets.check_host(target)
    prefix = root / "ghc"
    archive, = [a for a in prefix.rglob("libHSghc-bignum-1.3-*.a")
                if re.fullmatch(r"libHSghc-bignum-1\.3-[a-z0-9]+\.a", a.name)]
    need(archive.resolve() == archive and archive.is_relative_to(prefix)
         and archive.stat().st_nlink == 1, "invalid private compiler archive")
    before = names(archive)
    extra = sorted(set(before) - GHC_OBJECTS)
    if target == "macos-arm64":
        # Exact pre-removal archive from the reviewed arm64 bindist with
        # ZERO_AR_DATE=1. Fail before deleting any unrecognized object.
        need(bool(extra) and hashlib.sha256(archive.read_bytes()).hexdigest() ==
             "a154e48132afbf621a7c4e10b8d894daffddbac342a5b07d2ad388a1ff5d0614",
             "unreviewed embedded GMP in this GHC distribution")
    else:
        need(not extra, "unreviewed Linux ghc-bignum members")
    original = root / "ghc-bignum-original.a"
    with archive.open("rb") as source, original.open("xb") as dest:
        shutil.copyfileobj(source, dest)
    if extra:
        run("ar", "d", archive, *extra, cwd=root)
        run("ranlib", archive, cwd=root)
    after = names(archive)
    need(set(after) == GHC_OBJECTS, "unexpected remaining ghc-bignum members")
    symbols = run("nm", "-g", archive, cwd=root, capture=True)
    for line in symbols.splitlines():
        if re.search(rb"\s_?__gmp\w*$", line):
            need(b" U " in line, "ghc-bignum still supplies a GMP symbol")
    (root / "bignum.json").write_text(json.dumps({
        "before": before, "after": after,
        "input": hashlib.sha256(original.read_bytes()).hexdigest(),
        "result": hashlib.sha256(archive.read_bytes()).hexdigest(),
    }, sort_keys=True, indent=2))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("target", choices=targets.TARGETS)
    parser.add_argument("tarball", type=Path)
    parser.add_argument("work", type=Path)
    parser.add_argument("prefix", type=Path)
    parser.add_argument("--test-marker", action="store_true")
    args = parser.parse_args()
    build(args.target, args.tarball, args.work, args.prefix, marker=args.test_marker)


if __name__ == "__main__":
    main()
