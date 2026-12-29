"""Rebuild private Git, its shell utilities and the OpenSSH client offline.

Each stage runs in a newly owned build root with authenticated inputs under
inputs/. pristine/ is retained for comparison. Only native/ is modified by
the recipes. The copy step selects individual files, never a build prefix.
"""

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import shlex
import stat
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import archives
import identity
import sources
import targets
from gmp import need

EDITS = HERE / "changes.json"
CHANGE_DIGEST = "c8ae9e17dc7f61ab86f1048b908519658ed3c72ce443f4b9b7b02525533fb1b6"
SYSTEM = "/usr/bin:/bin:/usr/sbin:/sbin"
MAC = "macos-arm64"
APPLETS = ("basename", "cat", "rm", "rmdir", "sed", "uname")
GIT_PROGRAMS = ("git", "git-sh-i18n--envsubst", "git-remote-http", "git-http-fetch", "git-http-push")
GIT_FILES = (*GIT_PROGRAMS, "git-submodule", "git-sh-setup", "git-sh-i18n",
             "git-merge-one-file", "git-merge-octopus", "git-merge-resolve")
SSH = ("ssh", "ssh-sk-helper")


def changes(path=EDITS):
    data = path.read_bytes()
    need(hashlib.sha256(data).hexdigest() == CHANGE_DIGEST, "unreviewed change set")
    return json.loads(data)


def adjust(data, spec):
    need(hashlib.sha256(data).hexdigest() == spec["before"], "wrong original file")
    lines = data.decode("utf-8").splitlines(True)
    end = len(lines)
    for start, old, new in reversed(spec["hunks"]):
        expected = old.splitlines(True)
        stop = start + len(expected)
        need(type(start) is int and 0 <= start < stop <= end and lines[start:stop] == expected,
             "wrong patch context")
        lines[start:stop] = new.splitlines(True)
        end = start
    result = "".join(lines).encode()
    need(hashlib.sha256(result).hexdigest() == spec["after"], "wrong patched source")
    return result


def install(source, path, mode=0o755):
    need(source.resolve(strict=True) == source and stat.S_ISREG(source.lstat().st_mode),
         "expected regular file in private tree")
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("xb") as dest, source.open("rb") as src:
        shutil.copyfileobj(src, dest)
    path.chmod(mode)
    need(archives.digest(source) == archives.digest(path), "copy changed installed file")


def ssh_features(config):
    for feature in ("GSSAPI", "ENABLE_SK_INTERNAL", "ENABLE_SK", "ENABLE_PKCS11"):
        need([s for s in config if s.startswith("#define " + feature + " ")] in
             ([f"#define {feature} 1"], [f"#define {feature} /**/"]),
             "missing OpenSSH capability " + feature)


def git_options(target, root):
    prefix = root / "prefix"
    config = "/usr/bin/curl-config" if target == MAC else str(prefix / "bin/curl-config")
    options = ["V=1", "prefix=/repoconductor-private", "sysconfdir=/etc", "RUNTIME_PREFIX=1",
               "NO_HOMEBREW=1", "NO_FINK=1", "NO_DARWIN_PORTS=1", "NO_RUST=1", "NO_PERL=1",
               "NO_TCLTK=1", "NO_PYTHON=1", "NO_GETTEXT=1", "NO_OPENSSL=1", "CC=record-cc",
               "CURL_CONFIG=" + config, f"CFLAGS=-O2 -ffile-prefix-map={root}=."]
    if target != MAC:
        options += [f"CURLDIR={prefix}", f"EXPATDIR={prefix}", f"ZLIB_PATH={prefix}",
                    f"LDFLAGS=-L{prefix}/lib -Wl,-rpath-link,{prefix}/lib"]
    return options


def unpack(root, target):
    pristine = root / "pristine"
    pristine.mkdir()
    build = root / "native"
    build.mkdir()
    for name, spec in sources.lock(target).items():
        if spec["kind"] not in ("native", "tool") or name.startswith(("ghc-", "cabal-install-")):
            continue
        temp = root / "unpacking"
        sources.extract(root / "inputs" / name, temp, spec["sha256"])
        package, = temp.iterdir()
        need(package.is_dir() and not package.is_symlink(), "invalid native source root")
        if spec["kind"] == "native":
            dest = pristine / package.name
            package.rename(dest)
            shutil.copytree(dest, build / dest.name, symlinks=True)
        else:
            package.rename(build / package.name)
        temp.rmdir()
    for name, spec in changes().items():
        path = build / name
        need(path.resolve(strict=True) == path, "unexpected link in modified source")
        path.write_bytes(adjust(path.read_bytes(), spec))
        print("modified", name, archives.digest(path), flush=True)


class Build:
    def __init__(self, root, target):
        need(root.is_absolute() and root.is_dir() and root.resolve() == root and
             root.stat().st_uid == os.getuid() and not root.stat().st_mode & 0o077 and
             re.fullmatch(r"/[A-Za-z0-9_./-]+", str(root)), "need a private absolute root")
        targets.check_host(target)
        self.root, self.target = root, target
        self.mac = target == MAC
        self.build = root / "native"
        self.prefix = root / "prefix"
        self.bin = root / "tools/bin"
        self.maps = root / "maps"
        self.cflags = f"-O2 -ffile-prefix-map={root}=."
        self.env = {name: os.environ[name] for name in
                    ("HOME", "TMPDIR", "SOURCE_DATE_EPOCH", "SDKROOT", "MACOSX_DEPLOYMENT_TARGET",
                     "CLANG_MODULE_CACHE_PATH", "XDG_CACHE_HOME", "GIT_CEILING_DIRECTORIES",
                     "GIT_CONFIG_NOSYSTEM", "GIT_CONFIG_GLOBAL", "GIT_ALLOW_PROTOCOL")
                    if name in os.environ}
        for key in ("HOME", "TMPDIR"):
            path = Path(self.env[key])
            need(path.resolve(strict=True) == path and path.is_relative_to(root), "non-private build environment")
        need(re.fullmatch(r"[1-9][0-9]{8,9}", self.env["SOURCE_DATE_EPOCH"]), "invalid source epoch")
        self.env.update(PATH=str(self.bin) + ":" + SYSTEM, LC_ALL="C", TZ="UTC", ZERO_AR_DATE="1",
                        PYTHONDONTWRITEBYTECODE="1", CONFIG_SITE="/dev/null", RC_MAPS=str(self.maps),
                        RC_TARGET=self.target, RC_NATIVE=str(self.build))
        if not self.mac:
            self.env["LD_LIBRARY_PATH"] = str(self.prefix / "lib")

    def run(self, *args, cwd, capture=False, **variables):
        print("run", cwd, *args, flush=True)
        return subprocess.run(args, cwd=cwd, env=self.env | variables,
                              stdin=subprocess.DEVNULL, check=True,
                              stdout=subprocess.PIPE if capture else None).stdout

    def tools(self):
        self.maps.mkdir()
        self.bin.mkdir(parents=True)
        for file in ("record_cc.py","idn.py","linux_libs.sh"):
            install(HERE / file, self.root / "recipes" / file, 0o644)
        executable = Path(sys.executable).resolve(strict=True)
        # Keep the shell recipe, Meson and compiler recorder on the same
        # reviewed interpreter. Run Meson from its pinned source directory.
        (self.bin / "python3").symlink_to(executable)
        (self.bin / "python").symlink_to(executable)
        need(Path(shutil.which("python3", path=self.env["PATH"])).samefile(executable),
             "wrong native build Python")
        pkg = self.build / "pkgconf-pkgconf-2.5.1"
        # Makefile.lite emits HAVE_* but bsdstubs.c tests HAVE_DECL_*.
        # macOS and our glibc 2.39 build hosts declare all three. The lite
        # source list also predates buffer.c, required by fileio.c.
        modules = sorted(f.relative_to(pkg).as_posix() for f in (pkg / "libpkgconf").glob("*.c"))
        need(len(modules) == 15 and "libpkgconf/buffer.c" in modules, "unexpected pkgconf sources")
        modules += ["cli/getopt_long.c", "cli/main.c"]
        definitions = ["STRLCPY", "STRLCAT", "STRNDUP"]
        if not self.mac:
            definitions.append("REALLOCARRAY")
        self.run("make", "-j1", "-f", "Makefile.lite", "SYSTEM_LIBDIR=/usr/lib",
                 "SYSTEM_INCLUDEDIR=/usr/include", f"PKG_DEFAULT_PATH={self.prefix}/lib/pkgconfig",
                 "CPPFLAGS=" + " ".join("-DHAVE_DECL_" + item + "=1" for item in definitions),
                 "SRCS=" + " ".join(modules), cwd=pkg)
        install(pkg / "pkgconf-lite", self.bin / "pkg-config")
        need(self.run("pkg-config", "--version", cwd=pkg, capture=True).strip() == b"2.5.1",
             "unexpected pkgconf version")
        if self.mac:
            sed = self.build / "sed-4.10"
            self.run("./configure", "--disable-nls", f"--prefix={self.bin.parent}", cwd=sed)
            self.run("make", "-j4", cwd=sed)
            install(sed / "sed/sed", self.bin / "sed")
        else:
            for folder, program in (("gperf-3.3", "src/gperf"), ("patchelf-0.19.3", "src/patchelf")):
                tool = self.build / folder
                self.run("./configure", f"--prefix={self.bin.parent}", cwd=tool)
                self.run("make", "-j4", cwd=tool)
                install(tool / program, self.bin / Path(program).name)
            cmake = self.cmake()
            ninja = self.build / "ninja-1.13.2"
            self.run(cmake, "-S", ".", "-B", "out", "-G", "Unix Makefiles",
                     "-DBUILD_TESTING=OFF", "-DCMAKE_BUILD_TYPE=Release", "-DNINJA_BUILD_BINARY=ON",
                     "-DCMAKE_DISABLE_FIND_PACKAGE_GTest=ON", cwd=ninja)
            self.run("make", "-C", "out", "-j4", "ninja", cwd=ninja)
            install(ninja / "out/ninja", self.bin / "ninja")
            script = self.build / "meson-1.12.1/meson.py"
            self.wrapper("meson", f'exec {shlex.quote(str(executable))} -BEs {script} "$@"\n')
            need(self.run("meson", "--version", cwd=self.root, capture=True).strip() == b"1.12.1",
                 "wrong meson")
        self.cmake()
        # Record compilation inputs and final links without changing the
        # user's compiler, configuration or PATH outside this build.
        driver = shlex.join([str(Path(sys.executable).resolve()), "-IB", str(self.root / "recipes/record_cc.py")])
        self.wrapper("record-cc", f'exec {driver} "$@"\n')

    def wrapper(self, name, body):
        file = self.bin / name
        with file.open("x") as stream:
            stream.write("#!/bin/sh\nset -eu\n" + body)
        file.chmod(0o755)

    def cmake(self):
        folder, = self.build.glob("cmake-4.5.1-*")
        path = folder / ("CMake.app/Contents/bin/cmake" if self.mac else "bin/cmake")
        need(path.resolve(strict=True) == path and
             self.run(path, "--version", cwd=self.root, capture=True).splitlines()[0] == b"cmake version 4.5.1",
             "unexpected CMake")
        return path

    def linux(self):
        need(not self.mac, "Linux libraries require a Linux host")
        self.prefix.mkdir()
        self.run("/bin/bash", self.root / "recipes/linux_libs.sh", self.build, self.prefix, "4", cwd=self.root,
                 CC="record-cc", CFLAGS=self.cflags, LDFLAGS="-Wl,-z,now")

    def toybox(self):
        work = self.build / "toybox-0.8.15"
        selection = self.build / "selection"
        selection.write_text("".join(f"CONFIG_{app.upper()}=y\n" for app in ("toybox", *APPLETS)))
        config = dict(CPUS="4", VERSION="0.8.15", KCONFIG_ALLCONFIG=str(selection),
                      KCONFIG_CONFIG=".config", CC="record-cc", HOSTCC="cc",
                      SED=str(self.bin / "sed") if self.mac else "/usr/bin/sed")
        self.run("scripts/genconfig.sh", "-n", cwd=work, **config)
        self.run("make", "-j4", "V=1", "toybox", cwd=work, **config)
        programs = self.run("./toybox", cwd=work, capture=True).decode().split()
        need(sorted(programs) == sorted(APPLETS), "wrong toybox applets")
        self.maps_for("toybox")

    def maps_for(self, *names):
        for name in names:
            path = self.maps / (name + ".map")
            need(archives.size(path) > 0, "missing program link map")
            print("map", name, archives.digest(path))

    def git(self):
        work = self.build / "git-2.56.1"
        self.run("make", "-j4", *git_options(self.target, self.root), *GIT_FILES, cwd=work)
        self.run("make", "-j4", "-C", "templates", cwd=work)
        self.maps_for(*GIT_PROGRAMS)

    def crypto(self):
        work = self.build / "openssl-3.5.10"
        platform = {MAC: "darwin64-arm64-cc", "linux-x64": "linux-x86_64", "linux-arm64": "linux-aarch64"}
        self.run("/usr/bin/perl", "Configure", platform[self.target], "no-shared", "no-module",
                 "no-tests", "--prefix=/usr", "--openssldir=/etc/ssl", "--libdir=lib", cwd=work, CC="cc")
        for rule in ("build_generated", "libcrypto.a"):
            self.run("make", "-j4", "V=1", rule, cwd=work, CC="cc")
        crypto = self.root / "crypto"
        install(work / "libcrypto.a", crypto / "lib/libcrypto.a", 0o644)
        shutil.copytree(work / "include", crypto / "include")
        print("SSH libcrypto", archives.digest(crypto / "lib/libcrypto.a"))

    def fido(self):
        pc = self.root / "pc"
        pc.mkdir()
        crypto = self.root / "crypto"
        self.package("libcrypto", crypto / "include/openssl/opensslv.h",
                     r'^# define OPENSSL_VERSION_STR "([0-9.]+)"', f"-L{crypto}/lib -lcrypto", crypto / "include")
        if self.mac:
            sdk = Path(self.env["SDKROOT"])
            self.package("zlib", sdk / "usr/include/zlib.h", r'^#define ZLIB_VERSION "([0-9.]+)"',
                         "-lz", sdk / "usr/include")
        pkg = str(self.bin / "pkg-config")
        path = str(pc) if self.mac else str(pc) + ":" + str(self.prefix / "lib/pkgconfig")
        settings = dict(PKG_CONFIG_LIBDIR=path, CC="cc")
        cmake = self.cmake()
        for name, folder, extra in (
            ("cbor", "libcbor-0.14.1", ["-DWITH_EXAMPLES=OFF", "-DWITH_TESTS=OFF",
                                      "-DCMAKE_INTERPROCEDURAL_OPTIMIZATION_RELEASE=OFF"]),
            ("fido2", "libfido2-1.17.0", ["-DBUILD_STATIC_LIBS=ON", "-DBUILD_MANPAGES=OFF",
                                         "-DBUILD_TOOLS=OFF", "-DBUILD_TESTS=OFF",
                                         "-DBUILD_EXAMPLES=OFF", "-DUSE_HIDAPI=OFF",
                                         "-DPKG_CONFIG_EXECUTABLE=" + pkg])):
            work = self.build / folder
            stage = self.root / name
            platform = ([f"-DCMAKE_OSX_SYSROOT={self.env['SDKROOT']}", "-DCMAKE_OSX_ARCHITECTURES=arm64"]
                        if self.mac else [f"-DCMAKE_PREFIX_PATH={self.prefix}"])
            self.run(cmake, "-S", ".", "-B", "out", "-G", "Unix Makefiles", "-DCMAKE_MAKE_PROGRAM=/usr/bin/make",
                     "-DCMAKE_BUILD_TYPE=Release", f"-DCMAKE_INSTALL_PREFIX={stage}",
                     "-DCMAKE_INSTALL_LIBDIR=lib", "-DCMAKE_EXPORT_COMPILE_COMMANDS=ON",
                     f"-DCMAKE_C_FLAGS=-ffile-prefix-map={self.root}=.",
                     "-DCMAKE_IGNORE_PREFIX_PATH=/opt/homebrew;/usr/local;/opt/local;/sw",
                     "-DBUILD_SHARED_LIBS=OFF", *platform, *extra, cwd=work, **settings)
            self.run("make", "-j4", "-C", "out", "VERBOSE=1", cwd=work, **settings)
            self.run(cmake, "--install", "out", cwd=work, **settings)
            print(name, archives.digest(stage / f"lib/lib{name}.a"))
            install(stage / f"lib/pkgconfig/lib{name}.pc", pc / f"lib{name}.pc", 0o644)
        file = pc / "libfido2.pc"
        text = file.read_text()
        requirements = "libcbor libcrypto zlib" + ("" if self.mac else " libudev")
        text, changes = re.subn(r"^Requires: libcrypto$", "Requires: " + requirements, text, flags=re.M)
        need(changes == 1, "unexpected security key dependencies")
        if self.mac:
            text, changes = re.subn(r"^Libs: .+$", r"\g<0> -framework IOKit -framework CoreFoundation",
                                    text, flags=re.M)
            need(changes == 1, "unexpected security key library flags")
        file.write_text(text)
        self.run(pkg, "--print-errors", "--libs", "--cflags", "libfido2", cwd=self.root, **settings)

    def package(self, name, header, pattern, flags, include):
        version, = re.findall(pattern, header.read_text(), re.M)
        need(name != "libcrypto" or version == "3.5.10", "unexpected private OpenSSL")
        print(name, version, header, hashlib.sha256(header.read_bytes()).hexdigest())
        (self.root / f"pc/{name}.pc").write_text(
            f"Name: {name}\nDescription: Private {name} input\nVersion: {version}\n"
            f"Libs: {flags}\nCflags: -I{include}\n")

    def ssh(self):
        work = self.build / "openssh-10.6p2"
        pkg = str(self.bin / "pkg-config")
        settings = dict(CC="cc", CFLAGS=self.cflags, PKGCONFIG=pkg, PKG_CONFIG=pkg,
                        PKG_CONFIG_LIBDIR=str(self.root / "pc"))
        kerberos = "/usr" if self.mac else str(self.prefix)
        if not self.mac:
            settings["PKG_CONFIG_LIBDIR"] += ":" + str(self.prefix / "lib/pkgconfig")
            settings.update(CPPFLAGS=f"-I{self.prefix}/include",
                            LDFLAGS=f"-L{self.prefix}/lib -Wl,-rpath-link,{self.prefix}/lib")
        self.run("./configure", "--prefix=/usr", "--sysconfdir=/etc/ssh", "--libexecdir=/usr/libexec",
                 "--without-rpath", f"--with-ssl-dir={self.root}/crypto", f"--with-kerberos5={kerberos}",
                 "--with-security-key-builtin", cwd=work, **settings)
        config = (work / "config.h").read_text().splitlines()
        ssh_features(config)
        self.run("make", "-j4", "CC=record-cc", "LD=record-cc", *SSH, cwd=work, **settings)
        self.maps_for(*SSH)

    def copy(self):
        runtime = self.root / "stage"
        git = self.build / "git-2.56.1"
        core = runtime / identity.CORE
        for name in GIT_FILES:
            install(git / name, core / name, 0o644 if name in ("git-sh-setup", "git-sh-i18n") else 0o755)
        for name in ("https", "ftp", "ftps"):
            install(git / "git-remote-http", core / ("git-remote-" + name))
        for name in ("receive-pack", "upload-pack", "upload-archive"):
            install(git / "git", core / ("git-" + name))
        for name in SSH:
            install(self.build / "openssh-10.6p2" / name, runtime / "libexec/ssh" / name)
        install(self.build / "toybox-0.8.15/toybox", runtime / "libexec/toybox")
        template = git / "templates/blt"
        for path in sorted(template.rglob("*")):
            need(not path.is_symlink(), "linked template")
            if not path.is_dir():
                name = path.relative_to(template)
                install(path, runtime / "share/git-core/templates" / name,
                        0o755 if name.parts[0] == "hooks" else 0o644)
        for path in runtime.rglob("*"):
            if path.is_dir():
                path.chmod(0o755)
        for name in identity.BINARIES:
            if name != "bin/repoconductor":
                targets.check_header(runtime / name, self.target)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("step", choices=("unpack", "tools", "linux", "toybox", "git", "crypto",
                                         "fido", "ssh", "copy"))
    parser.add_argument("target", choices=targets.TARGETS)
    parser.add_argument("root", type=Path)
    args = parser.parse_args()
    build = Build(args.root, args.target)
    if args.step == "unpack":
        unpack(args.root, args.target)
    else:
        getattr(build, args.step)()


if __name__ == "__main__":
    main()
