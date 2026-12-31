#!/usr/bin/env python3
"""Builds the release archive for this machine's platform, and the test program that will drive it.

    build.py fetch SOURCES          downloads the pinned inputs and checks their digests
    build.py build SOURCES WORK     builds in the new directory WORK and leaves the results in WORK/out

The compiler, Cabal and GMP come from pinned files and stay below WORK/private, which can go when this has ended.
A failure leaves everything where it is. docs/releasing.md has the whole procedure."""

import argparse
import gzip
import os
import pathlib
import platform
import re
import shutil
import sys
import tarfile
import time

sys.dont_write_bytecode = True
from common import HERE, LIBRARY, MACOS, ROOT, Refused, asset, components, download, native, need, pinned, run, sha256, version  # noqa: E402
import notices  # noqa: E402

INDEX_STATE = "2026-12-20T00:00:00Z"
# The Haskell objects of ghc-bignum. In the compiler for macOS, 525 objects of GMP lie beside them.
BIGNUM = {name + ".o" for name in ("Backend", "BigNat", "GMP", "Integer", "Native", "Natural", "Primitives", "Selected",
                                   "WordArray", "gmp_wrappers")}
EMBEDDED = 525
# Seconds for all downloads and their repeats together. The step of the workflow has two minutes more.
FETCH = 780


def pins():
    """The version of every package that does not come with the compiler. "any" reaches the build tools, too."""
    reviewed = components()
    return [f"any.{name}=={entry['version']}" for part in ("packages", "generators") for name, entry in sorted(reviewed[part].items())
            if not entry["source"].startswith("ghc-")] + ["any.tasty==1.5.3", "any.tasty-hunit==0.10.2"]


def fetch(sources):
    sources.mkdir(exist_ok=True)
    target, until = native(), time.monotonic() + FETCH
    for name, entry in components()["sources"].items():
        if entry.get("target", target) == target and not (sources / name).exists():
            part = sources / (name + ".part")
            download(entry["url"], part, until)
            part.rename(sources / name)
            pinned(sources, name)


class Build:
    def __init__(self, sources, work):
        self.target, self.sources, self.out = native(), sources, work / "out"
        self.private = work / "private"
        self.mac = self.target == "macos-arm64"
        for place in (work, self.out, self.out / "record", self.private, self.private / "home", self.private / "tmp"):
            place.mkdir()
        self.gmp = self.private / "gmp"
        self.linked = self.private / "linked" / LIBRARY[self.target]
        self.env = {
            "PATH": f"{self.private}/ghc/bin:{self.private}/bin:/usr/bin:/bin:/usr/sbin:/sbin",
            "HOME": f"{self.private}/home", "TMPDIR": f"{self.private}/tmp", "CABAL_DIR": f"{self.private}/cabal",
            "LC_ALL": "en_US.UTF-8" if self.mac else "C.UTF-8", "ZERO_AR_DATE": "1",
            # The build tools find the shared GMP here. GCC looks into the system's own directories first, though, and may
            # link them with a GMP from there. What we ship and test is linked with -L, which comes before both.
            "LIBRARY_PATH": str(self.linked.parent),
            **({"MACOSX_DEPLOYMENT_TARGET": MACOS} if self.mac else {"LD_LIBRARY_PATH": str(self.linked.parent)})}

    def run(self, *command, cwd=None, log=None):
        print("run", *(str(word) for word in command[:6]), flush=True)
        return run(*command, cwd=cwd or self.private, env=self.env, log=log and self.out / "record" / log)

    def unpack(self, name, place):
        place.mkdir()
        self.run("tar", "-xf", pinned(self.sources, name), "-C", place)
        return place

    def tool(self, kind):
        name, = (name for name, entry in components()["sources"].items()
                 if name.startswith(kind) and entry.get("tool") and entry["target"] == self.target)
        return name

    def toolchain(self):
        """GMP as a shared library, the pinned compiler and Cabal, all private."""
        source = self.unpack("gmp-6.3.0.tar.xz", self.private / "gmp-source") / "gmp-6.3.0"
        self.run("sh", HERE / "build-gmp.sh", source, self.gmp, log="gmp.log")
        # What is linked here must also run here, the build tools included. They find the library by its full name.
        self.linked.parent.mkdir()
        shutil.copyfile(self.gmp / self.linked.name, self.linked)
        short = self.linked.with_name("libgmp.dylib" if self.mac else "libgmp.so")
        short.symlink_to(self.linked.name)
        if self.mac:
            self.run("install_name_tool", "-id", self.linked, self.linked)
            self.run("codesign", "--force", "--sign", "-", self.linked)
        inside, = self.unpack(self.tool("ghc-"), self.private / "ghc-source").iterdir()
        shutil.rmtree(inside / "doc")  # thousands of pages that nothing here reads
        self.run("./configure", f"--prefix={self.private}/ghc", *([] if self.mac else ["--disable-ld-override"]), cwd=inside, log="ghc.log")
        self.run("make", "install", cwd=inside, log="ghc.log")
        self.unpack(self.tool("cabal-install-"), self.private / "bin")
        if self.mac:
            self.free_bignum()

    def free_bignum(self):
        """Takes GMP's objects out of the private compiler's ghc-bignum and names the shared library instead, as the
        compilers for Linux do."""
        library, = (path for path in (self.private / "ghc").rglob("libHSghc-bignum-1.3-*.a")
                    if re.fullmatch(r"libHSghc-bignum-1\.3-[0-9a-z]+\.a", path.name))
        def objects():
            return [name for name in self.run("ar", "t", library).splitlines() if not name.startswith("__.SYMDEF")]
        members = objects()
        extra = sorted(set(members) - BIGNUM)
        need(BIGNUM <= set(members) and len(members) == len(set(members)) == len(BIGNUM) + EMBEDDED,
             f"ghc-bignum has other objects than reviewed: {len(members)}")
        shutil.copyfile(library, self.private / "embedded-gmp.a")  # for the counterexample
        self.run("ar", "d", library, *extra)
        self.run("ranlib", library)
        need(set(objects()) == BIGNUM, "GMP's objects are still in ghc-bignum")
        description, = (self.private / "ghc").rglob("package.conf.d/ghc-bignum-1.3-*.conf")
        text = description.read_text()
        need(not re.search(r"^extra-libraries:", text, re.M), "ghc-bignum already names a library")
        description.write_text(text + "extra-libraries: gmp\n")
        self.run("ghc-pkg", "recache", "--global")

    def cabal(self, *targets, link=()):
        self.run("cabal", "build", *targets, "--enable-tests", f"--builddir={self.private}/build", f"--index-state={INDEX_STATE}",
                 "--prefix=/repoconductor", *("--constraint=" + pin for pin in pins()),
                 "--ghc-options=" + " ".join(f"-optl{word}" for word in link), cwd=ROOT, log="cabal.log")

    def built(self, name):
        path, = (path for path in (self.private / "build").rglob(name) if path.is_file() and os.access(path, os.X_OK))
        return path

    def program(self):
        """The application, linked once, and then the suite beside it."""
        self.run("cabal", "update", "--ignore-project", f"hackage.haskell.org,{INDEX_STATE}", log="cabal.log")
        record = self.private / "link.map"
        self.link = [f"-L{self.linked.parent}", *(["-Wl,-map," + str(record), "-Wl,-headerpad_max_install_names"] if self.mac else
                     ["-Wl,-Map," + str(record), "-Wl,-rpath,$ORIGIN/../lib", "-Wl,--disable-new-dtags"])]
        found = {}
        for target, name in (("exe:repoconductor", "repoconductor"), ("test:suite", "suite")):
            self.cabal(target, link=self.link)
            found[name] = self.built(name)
            if name == "repoconductor":
                # Of Apple's record only the list of inputs; the rest is 20 MB of addresses.
                (self.out / "record/link.map").write_text(record.read_text(errors="replace").partition("# Sections:")[0])
                linked = sha256(found[name])
        need(sha256(found["repoconductor"]) == linked, "the application was linked twice")
        shutil.copyfile(self.private / "build/cache/plan.json", self.out / "record/plan.json")
        (self.out / "record/runtime.txt").write_text("".join(self.from_system()))
        return found["repoconductor"], found["suite"]

    def from_system(self):
        """On Linux the C compiler adds files of the system to the program: each with its package and version."""
        for path in sorted(set(re.findall(r"^LOAD (/(?:usr/)?lib\S*/\S+\.[oa])$", (self.out / "record/link.map").read_text(), re.M))):
            package = self.run("dpkg-query", "-S", os.path.realpath(path)).split(": ")[0]
            yield f"{path} {package} {self.run('dpkg-query', '--show', '--showformat=${Version}', package)}\n"

    def tree(self, program, name, place):
        """A program with its library beside it. It finds the library relative to itself."""
        (place / "bin").mkdir(parents=True)
        (place / "lib").mkdir()
        binary, library = place / "bin" / name, place / "lib" / LIBRARY[self.target]
        shutil.copyfile(program, binary)
        shutil.copyfile(self.gmp / library.name, library)
        for path in (binary, library):
            path.chmod(0o755)
        if self.mac:
            self.run("install_name_tool", "-change", self.linked, f"@loader_path/../lib/{library.name}", binary)
            self.run("codesign", "--force", "--sign", "-", binary)
        else:
            # GHC writes its link options with our paths into every ELF program, to see whether it has to link again.
            self.run("objcopy", "--remove-section=.debug-ghc-link-info", binary)

    def embedded(self):
        """For a counterexample, the same program with GMP's objects from the compiler's original ghc-bignum in it."""
        self.built("repoconductor").unlink()  # other linker options alone do not make GHC link again
        self.cabal("exe:repoconductor", link=[f"-Wl,-force_load,{self.private}/embedded-gmp.a", *self.link])
        shutil.copyfile(self.built("repoconductor"), self.out / "embedded-gmp")

    def assemble(self, program, suite, clean):
        """The archive, the test program with its own copy of the library, and what was built."""
        commit = run("git", "rev-parse", "HEAD", cwd=ROOT).strip()
        stage, archive = self.private / "stage", self.out / asset(self.target)
        self.tree(program, "repoconductor", stage)
        self.tree(suite, "suite", self.out / "suite")
        if self.mac:
            self.embedded()
        notices.write(components(), self.sources, self.target, stage / "licenses")
        pack(stage, archive, int(run("git", "show", "-s", "--format=%ct", commit, cwd=ROOT)))
        (self.out / "record/build.txt").write_text(
            f"commit {commit}\nclean {clean}\nversion {version()}\ntarget {self.target}\n"
            f"run {os.environ.get('GITHUB_RUN_ID', 'none')}/{os.environ.get('GITHUB_RUN_ATTEMPT', '0')}\n"
            f"program {sha256(stage / 'bin/repoconductor')}\nlibrary {sha256(stage / 'lib' / self.linked.name)}\nprivate {self.private}\n"
            f"system {platform.platform()}\nindex {INDEX_STATE}\ncabal {self.run('cabal', '--numeric-version')}{self.run('ghc', '--info')}\n")
        print(archive, sha256(archive), flush=True)


def pack(tree, archive, moment):
    """The same tree gives the same bytes: sorted names, one time, no owner."""
    def plain(info):
        info.uid = info.gid = 0
        info.uname = info.gname = ""
        info.mtime = moment
        info.mode = 0o755 if info.isdir() or info.mode & 0o100 else 0o644
        return info
    with open(archive, "xb") as raw, gzip.GzipFile("", "wb", 9, raw, moment) as packed, \
            tarfile.open(fileobj=packed, mode="w", format=tarfile.GNU_FORMAT) as tar:
        for path in sorted(tree.rglob("*")):
            tar.add(path, str(path.relative_to(tree)), recursive=False, filter=plain)


def build(sources, work, unclean):
    clean = not run("git", "status", "--porcelain", "--untracked-files=all", cwd=ROOT)
    need(clean or unclean, "the checkout is not clean")
    this = Build(sources, work)
    this.toolchain()
    this.assemble(*this.program(), clean)


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("fetch").add_argument("sources", type=pathlib.Path)
    command = commands.add_parser("build")
    command.add_argument("sources", type=pathlib.Path)
    command.add_argument("work", type=pathlib.Path)
    command.add_argument("--unclean", action="store_true", help="build uncommitted changes; such an archive is never released")
    given = parser.parse_args()
    try:
        if given.command == "fetch":
            fetch(given.sources.resolve())
        else:
            build(given.sources.resolve(), given.work.resolve(), given.unclean)
    except (Refused, OSError, ValueError) as problem:
        sys.exit(f"build: {problem}")


if __name__ == "__main__":
    main()
