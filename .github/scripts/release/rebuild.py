"""Rebuild from the extracted source kit in a new private workspace.

Only the explicit fetch step uses the network. All other steps use the
included sources and a verified local copy of each required build tool.
"""

import argparse
import json
import os
from pathlib import Path
import re
import resource
import shutil
import stat
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import archives
import dashboard
import gmp
from gmp import need
import identity
import native
import sources
import targets
import toolchain


RECIPES = (
    "archives.py", "changes.json", "darwin_loader.py", "dashboard.py", "gmp.py", "gmp_table.py",
    "identity.py", "idn.py", "linux_libs.sh", "linux_loader.py", "native.py", "rebuild.py", "record_cc.py",
    "replacement.py", "runtime_probe.py", "sources.json", "sources.py", "targets.py", "toolchain.py",
)


def tools(target, action):
    result = set()
    for name, pin in sources.lock(target).items():
        if pin["kind"] == "tool" and (action == "all" or
                (action == "relink" and name.startswith(("ghc-", "cabal-install-", "patchelf-")))):
            result.add(name)
    return result


def inputs(kit, cache, destination, target, action):
    """Materialize independent copies. A caller's cache never becomes a build tree."""
    selected = tools(target, action)
    destination.mkdir(mode=0o700)
    for name, pin in sources.lock(target).items():
        if name in selected:
            source = cache / name
        elif (name == gmp.SOURCE or (action in ("all", "relink") and pin["kind"] == "haskell") or
              (action == "all" and pin["kind"] == "native")):
            source = kit / "archives" / name
        else:
            continue
        sources.verified(source, pin["sha256"])
        native.install(source, destination / name, 0o644)
        sources.verified(destination / name, pin["sha256"])


def fresh(path, kit):
    parent = path.parent
    need(path.is_absolute() and parent.resolve(strict=True) == parent and parent.is_dir()
         and re.fullmatch(r"/[a-zA-Z0-9_./-]+", str(path))
         and parent.stat().st_uid == os.getuid() and not parent.stat().st_mode & 0o077
         and not path.is_relative_to(kit), "expected a new build path under a private directory")
    path.mkdir(mode=0o700)
    need(path.resolve() == path, "non-canonical build directory")


def environment(root, target, epoch):
    """For a dedicated CLI process only. Do not retain the invoking user's environment."""
    for part in ("home", "tmp", "cache"):
        (root / part).mkdir(mode=0o700)
    resource.setrlimit(resource.RLIMIT_NOFILE, (1024, resource.getrlimit(resource.RLIMIT_NOFILE)[1]))
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    os.umask(0o022)
    os.chdir(root)
    os.environ.clear()
    os.environ.update(HOME=str(root / "home"), TMPDIR=str(root / "tmp"),
                      PATH=f"{root}/ghc/bin:{root}/cabal-bin:{native.SYSTEM}",
                      GIT_CEILING_DIRECTORIES=str(root), GIT_CONFIG_NOSYSTEM="1",
                      GIT_CONFIG_GLOBAL="/dev/null", GIT_ALLOW_PROTOCOL="file", GIT_TERMINAL_PROMPT="0",
                      SOURCE_DATE_EPOCH=str(epoch), ZERO_AR_DATE="1", TZ="UTC", PYTHONDONTWRITEBYTECODE="1",
                      XDG_CACHE_HOME=str(root / "cache"), CLANG_MODULE_CACHE_PATH=str(root / "cache/clang"),
                      CABAL_DIR=str(root / "cabal"), CABAL_CONFIG=str(root / "cabal/config"),
                      GHC_ENVIRONMENT="-", LC_ALL="C.UTF-8")
    if target == native.MAC:
        sdk = subprocess.check_output(["/usr/bin/xcrun", "--sdk", "macosx", "--show-sdk-path"],
                                      timeout=30, stdin=subprocess.DEVNULL).decode().strip()
        need(Path(sdk).is_absolute() and Path(sdk).is_dir(), "missing system SDK")
        os.environ.update(SDKROOT=sdk, LC_ALL="en_US.UTF-8")


def metadata(kit):
    data = identity.decode((kit / "build.json").read_bytes())
    identity._fields(data, ("target", "tag", "epoch"), "source kit")
    targets.version(data["tag"])
    targets.check_host(data["target"])
    identity._number(data["epoch"], "source epoch", 2**32-1)
    need({p.name for p in (kit / "scripts").iterdir()} == set(RECIPES), "unexpected recipe set")
    return data


def prepare_app(root, target):
    toolchain.compiler(target, root)
    dashboard.prepare(root, target)
    for step in ("dependencies", "program"):
        directory = root / step
        directory.mkdir()
        dashboard.build(root, target, root / "prefix", directory, step)
    app = Path((root / "program/binary").read_text().strip())
    native.install(app, root / "stage/bin/repoconductor")
    return app


def install_runtime(root, target):
    """Stage complete programs or libraries only from private, checked prefixes."""
    if target == native.MAC:
        native.install(root / "prefix/lib" / gmp.name(target), root / "stage/lib" / gmp.name(target))
        import darwin_loader
        return darwin_loader.verify(root / "stage", target)
    import linux_loader
    for name in identity.BINARIES:
        native.install(root / "stage" / name, root / "unbound" / name)
    return linux_loader.stage(root / "stage", root / "prefix", target, root / "tools/bin/patchelf")


def bind_relink(root, target):
    """Bind the standalone dashboard relink using the same installed layout."""
    if target == native.MAC:
        return
    import linux_loader
    tarball, = [f for f in tools(target, "relink") if f.startswith("patchelf-")]
    folder = root / "patchelf"
    sources.extract(root / "inputs" / tarball, folder, sources.lock(target)[tarball]["sha256"])
    source = folder / "patchelf-0.19.3"
    gmp.run("./configure", "--prefix=" + str(root / "tools"), cwd=source)
    gmp.run("make", "-j4", cwd=source)
    patch = source / "src/patchelf"
    need(gmp.run(patch, "--version", cwd=root, capture=True) == b"patchelf 0.19.3\n", "wrong patchelf")
    binary = root / "stage/bin/repoconductor"
    info, _, search, _ = linux_loader._inspect(binary, linux_loader.APP, target, False)
    names = info["needed"]
    need("libgmp.so.10" in names, "relink missing GMP")
    arguments = ["--remove-rpath"] if search else []
    for name in names:
        if name in ("libgmp.so.10", "libffi.so.8"):
            arguments.extend(("--replace-needed", name, "$ORIGIN/../lib/" + name))
        else:
            need(name in linux_loader.SYSTEM or name == Path(linux_loader.INTERP[target]).name,
                 "unreviewed relink dependency")
    gmp.run(patch, *arguments, binary, cwd=root)
    after, _, search, _ = linux_loader._inspect(binary, linux_loader.APP, target, True)
    need(not search and gmp.LINUX_LINK in after["needed"], "unbound private GMP")


def execute(action, root, cache, kit, *, marker=False):
    data = metadata(kit)
    target = data["target"]
    fresh(root, kit)
    if action == "fetch":
        sources.fetch(target, root, names=tools(target, "all"))
        return
    if marker:
        need(action in ("gmp", "relink"), "marker allowed only for a test replacement")
    environment(root, target, data["epoch"])
    inputs(kit, cache, root / "inputs", target, action)
    prefix = root / "prefix"
    if action != "all" or target == native.MAC:
        gmp.build(target, root / "inputs" / gmp.SOURCE, root / "integer", prefix, marker=marker)
    if action == "gmp":
        return
    shutil.copytree(kit / "project", root / "source")
    if action == "all":
        native.unpack(root, target)
        build = native.Build(root, target)
        build.tools()
        if target != native.MAC:
            build.linux()
        build.toybox()
        build.git()
        build.crypto()
        build.fido()
        build.ssh()
        build.copy()
    prepare_app(root, target)
    if action == "all":
        install_runtime(root, target)
    else:
        bind_relink(root, target)
    print("dashboard sha256", archives.digest(root / "stage/bin/repoconductor"))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    steps = parser.add_subparsers(dest="action", required=True)
    for step in ("fetch", "gmp", "relink", "all"):
        command = steps.add_parser(step)
        command.add_argument("directory", type=Path)
        if step in ("relink", "all"):
            command.add_argument("tools", type=Path)
        if step in ("relink", "gmp"):
            command.add_argument("--test-marker", action="store_true")
    args = parser.parse_args()
    try:
        execute(args.action, args.directory, getattr(args, "tools", None), HERE.parent,
                marker=getattr(args, "test_marker", False))
    except (OSError, ValueError, subprocess.SubprocessError) as error:
        sys.exit(f"invalid source kit or failed rebuild: {error}")


if __name__ == "__main__":
    main()
