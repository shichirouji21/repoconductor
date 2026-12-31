#!/usr/bin/env python3
"""Checks a release archive on its own platform, starting from the packed file.

    check.py ARCHIVE --out OUT --sources SOURCES --evidence DIR

OUT is what build.py left: the test program, the build plan and the linker's record. The compiler and the build
directory have to be gone. The order matters: no program of the archive runs, and nothing may leave the job, before the
members, the binaries and the notices are right. The problems of independent steps are reported together. Then the terminal cases of the test suite drive the unpacked program,
judged by ci/verify.py. Last come the counterexamples; each must be refused for its own reason.

The terminal cases take about six minutes. --part 1/5 to --part 5/5, started together, share them; the first part also
builds GMP twice, and the last one has the other counterexamples. The archive is checked when every part has succeeded.

A run without a single problem removes its private directory. After any problem the directory stays and is named."""

import argparse
import collections
import gzip
import io
import json
import pathlib
import re
import shutil
import struct
import sys
import tarfile
import zlib

sys.dont_write_bytecode = True
from common import LIBRARY, MACOS, Refused, asset, components, native, need, pinned, sha256, version  # noqa: E402
import check_notices  # noqa: E402
import notices  # noqa: E402
import session  # noqa: E402
import verify  # noqa: E402

PROGRAM = "bin/repoconductor"
# What the loader may take from the system. The first are part of every macOS since 11, the others are glibc itself.
SYSTEM = {"macos-arm64": {"/usr/lib/libSystem.B.dylib", "/usr/lib/libiconv.2.dylib", "/usr/lib/libcharset.1.dylib", "/usr/lib/libffi.dylib"},
          "linux-arm64": {"libc.so.6", "libm.so.6", "ld-linux-aarch64.so.1"}, "linux-x64": {"libc.so.6", "libm.so.6", "ld-linux-x86-64.so.2"}}
LOADER = {"linux-arm64": "/lib/ld-linux-aarch64.so.1", "linux-x64": "/lib64/ld-linux-x86-64.so.2"}
# No file may demand a later glibc. The archive's program is started with this version, too.
GLIBC = "2.34"
CPU = {"macos-arm64": "darwin-aarch64", "linux-arm64": "linux-aarch64", "linux-x64": "linux-x86_64"}
# Where build machines keep their files. /usr/local/share is a default of the directory library and no such place.
FOREIGN = re.compile(rb"/(?:(?:Users|home|root|private|nix/store|opt|var/folders|tmp|Volumes|Applications|Library/Developer|builds|__w|github)/"
                     rb"|usr/local/(?!share/))[\x21-\x7e]+")


# ---------------------------------------------------------------------------------------------------------------------
# The packed file

def members(archive):
    """Every member of an archive as {name: (mode, content or None for a directory)}, or a refusal. Nothing is written."""
    found = {}
    try:
        with gzip.open(archive) as stream:
            data = stream.read(1 << 30)
        with tarfile.open(fileobj=io.BytesIO(data), mode="r:") as tar:
            for member in tar:
                name = member.name
                need(name and not name.startswith("/") and not set(name.split("/")) & {"", ".", ".."}, f"unsafe member name {name!r}")
                need(name.casefold() not in {other.casefold() for other in found}, f"duplicate member {name}")
                need(member.isreg() or member.isdir(), f"{name} is neither a file nor a directory")
                need(member.type in (tarfile.REGTYPE, tarfile.DIRTYPE) and not member.pax_headers, f"{name} has an extended header")
                need(member.uid == member.gid == 0 and not member.uname and not member.gname, f"{name} has an owner")
                found[name] = (member.mode, tar.extractfile(member).read() if member.isreg() else None)
            need(not data[tar.offset:].strip(b"\0"), "something follows the last member")
    except (OSError, EOFError, zlib.error, tarfile.TarError) as problem:
        raise Refused(f"damaged archive: {problem}") from problem
    return found


def layout(found, target):
    """Which files, types and modes there are. The notices are compared one by one later."""
    files = {name for name, (_, data) in found.items() if data is not None}
    programs = {PROGRAM, f"lib/{LIBRARY[target]}"}
    others = {name for name in files - programs if not name.startswith("licenses/")}
    need(programs <= files, f"missing: {sorted(programs - files)}")
    need(not others, f"files that do not belong here: {sorted(others)}")
    folders = {"/".join(name.split("/")[:depth]) for name in files for depth in range(1, name.count("/") + 1)}
    need(found.keys() - files == folders, f"other directories than the files need: {sorted((found.keys() - files) ^ folders)}")
    for name, (mode, _) in found.items():
        wanted = 0o755 if name in programs or name in folders else 0o644
        need(mode == wanted, f"{name} has mode {mode:o} and not {wanted:o}")


def unpack(found, place):
    place.mkdir()
    for name, (mode, data) in sorted(found.items()):
        if data is None:
            (place / name).mkdir()
        else:
            with open(place / name, "xb") as out:
                out.write(data)
        (place / name).chmod(mode)


def inventory(place):
    return {str(path.relative_to(place)): (path.lstat().st_mode & 0o7777, path.read_bytes() if path.is_file() else None)
            for path in place.rglob("*")}


# ---------------------------------------------------------------------------------------------------------------------
# The check itself

class Check(verify.Verification):
    """A private directory, owned processes, a clean environment and the judgement of the suite, all from ci/verify.py."""

    def __init__(self, given):
        given.evidence.mkdir()
        self.build = dict(line.split(" ", 1) for line in (given.out / "record/build.txt").read_text().splitlines()[:10])
        super().__init__(verify.arguments(["--total-limit=2100", *(["--keep"] if given.keep else [])]))
        self.archive, self.out, self.sources, self.evidence = given.archive, given.out, given.sources, given.evidence
        self.target, self.read_sources, self.part = native(), {}, given.part

    def close(self):
        """Keeps the record as a file, too."""
        checked = super().close()
        self.keep("record.json", json.dumps(self.record, indent=2) + "\n")
        return checked

    def keep(self, name, text):
        (self.evidence / name).write_text(text)

    def tool(self, *command):
        """The output of a tool of the system about one of the binaries."""
        status, out, err = self.answer(*command)
        need(status == 0, f"{pathlib.Path(command[0]).name} ended with status {status}: {err[-500:]}")
        return out

    def each(self, *steps):
        """Runs steps that do not depend on each other, the later ones after a refusal, too, so that one run shows all it
        can. Every refusal is a problem, and with a single problem the whole check is no success."""
        for step in steps:
            need(not verify.told_to_stop, "told to stop between two steps")
            try:
                step()
            except (Refused, verify.Unusable, OSError) as problem:
                self.failed(str(problem))

    def recorded(self, tree):
        """The two files are those of the build whose records lie beside the archive."""
        for word, name in (("program", PROGRAM), ("library", f"lib/{LIBRARY[self.target]}")):
            need(sha256(tree / name) == self.build[word], f"{name} is not the {word} in build.txt")

    def files(self, tree):
        """What the two files are, and that they know nothing of the build machine."""
        for path in (tree / PROGRAM, tree / "lib" / LIBRARY[self.target]):
            data = path.read_bytes()
            need(verify.binary_target(data[:20]) == CPU[self.target], f"{path.name} is for {verify.binary_target(data[:20])} and not {CPU[self.target]}")
            foreign = {place.decode() for place in re.findall(re.escape(self.build["private"]).encode() + rb"[\x21-\x7e]*", data)} | \
                {match[0].decode() for match in FOREIGN.finditer(data)}
            need(not foreign, f"{path.name} contains paths of another machine: {sorted(foreign)[:5]}")

    def loads(self, tree):
        """What the two files ask the loader for, and where GMP's functions are."""
        return "\n".join((self.macho if self.target == "macos-arm64" else self.elf)(tree / PROGRAM, tree / "lib" / LIBRARY[self.target]))

    def binaries(self, tree):
        self.files(tree)
        self.loads(tree)

    def macho(self, program, library):
        name, said = f"@loader_path/../lib/{library.name}", []
        symbols = self.tool("nm", "-m", program).splitlines()
        need(any(line.endswith(" external _hs_main") for line in symbols), "the program has no symbols that could show an embedded library")
        own = [line for line in symbols if re.search(r" ___gmp\w*$", line) and "(undefined)" not in line]
        need(not own, f"the program contains GMP itself: {len(own)} symbols, such as {own[:1]}")
        lost = [line.strip() for line in symbols if "(undefined)" in line and not re.search(r" \(from [\w.+-]+\)$", line)]
        need(not lost, f"left to dynamic lookup or from nowhere: {lost[:5]}")
        for path in (program, library):
            self.tool("codesign", "--verify", "--strict", path)
            commands = self.tool("otool", "-l", path)
            # Only ordinary commands: a program starts without a library that it loads weakly.
            asked = re.findall(r"cmd LC_LOAD_DYLIB\n.*\n +name (.*) \(offset \d+\)", commands)
            need(len(asked) == len(re.findall(r"cmd \S*DYLIB\S*\n", commands)) - (path == library), f"{path.name} has another kind of load command")
            need(not re.search(r"cmd LC_(RPATH|DYLD_ENVIRONMENT)\n", commands), f"{path.name} changes the loader's search")
            wanted = [name] if path == program else []
            other = [item for item in asked if item not in SYSTEM[self.target] and item not in wanted]
            need(not other, f"{path.name} asks the loader for {other}")
            need(set(wanted) <= set(asked), f"{path.name} does not ask for the library in the archive")
            lowest = re.findall(r"\n +minos (\S+)\n", commands)
            need(lowest == [MACOS], f"{path.name} demands macOS {lowest} and not {MACOS}")
            said.append(f"{path.name}: macOS {lowest[0]}, loads {asked}")
        need(self.tool("otool", "-D", library).splitlines()[1:] == [name], f"{library.name} has another install name")
        imported = {match[1] for line in symbols for match in [re.search(r"\(undefined\).* (___gmp\w*) \(from libgmp\.10\)$", line)] if match}
        exported = {line.split()[-1] for line in self.tool("nm", "-gU", library).splitlines() if line}
        need(imported and imported <= exported, f"GMP functions that the library lacks: {sorted(imported - exported) or 'none is imported'}")
        return said + [f"{len(imported)} functions from {library.name}: {' '.join(sorted(imported))}", "undefined:"] + \
            [line.strip() for line in symbols if "(undefined)" in line]

    def elf(self, program, library):
        """The same for Linux, from readelf and nm."""
        symbols, said = self.tool("nm", program).splitlines(), []
        need(any(line.endswith(" T hs_main") for line in symbols), "the program has no symbols that could show an embedded library")
        own = [line for line in symbols if re.search(r" [^Uw] __gmp\w*$", line)]
        need(not own, f"the program contains GMP itself: {len(own)} symbols, such as {own[:1]}")
        need(re.findall(r"program interpreter: (.*)\]", self.tool("readelf", "-lW", program)) == [LOADER[self.target]], "the program asks for another loader")

        def undefined(path):
            """What a file takes from others. Everything of glibc has a version, so what has none is GMP's or is missing."""
            names = [line.split()[-1] for line in self.tool("nm", "-D", path).splitlines() if re.match(r" +U ", line)]
            return names, {name for name in names if "@" not in name}
        for path in (program, library):
            entries = re.findall(r"^ *0x[0-9a-f]+ \((\w+)\) +.*\[(.*)\]$", self.tool("readelf", "-dW", path), re.M)
            asked, wanted = [name for kind, name in entries if kind == "NEEDED"], [library.name] if path == program else []
            other = [name for name in asked if name not in SYSTEM[self.target] and name not in wanted]
            need(not other, f"{path.name} asks the loader for {other}")
            need(set(wanted) <= set(asked), f"{path.name} does not ask for the library in the archive")
            # RPATH and not RUNPATH: only that comes before LD_LIBRARY_PATH.
            rest = [entry for entry in entries if entry[0] != "NEEDED"]
            need(rest == ([("RPATH", "$ORIGIN/../lib")] if path == program else [("SONAME", library.name)]), f"{path.name} tells the loader {rest}")
            demanded = set(re.findall(r" Name: (\S+) ", self.tool("readelf", "-VW", path).partition("Version needs section")[2]))
            strange = sorted(name for name in demanded if not re.fullmatch(r"GLIBC_\d+(\.\d+)+", name))
            need(demanded and not strange, f"{path.name} demands {strange or 'no version of glibc'}")
            highest = max(([*map(int, name[6:].split("."))], name) for name in demanded)
            need(highest[0] <= [*map(int, GLIBC.split("."))], f"{path.name} demands {highest[1]} and not at most {GLIBC}")
            said.append(f"{path.name}: {highest[1]}, loads {asked}, demands {sorted(demanded)}")
        exported = {line.split()[-1] for line in self.tool("nm", "-D", "--defined-only", library).splitlines() if line}
        (names, imported), missing = undefined(program), undefined(library)[1]
        need(imported and imported <= exported, f"GMP functions that the library lacks: {sorted(imported - exported) or 'none is imported'}")
        need(not missing, f"{library.name} lacks {sorted(missing)[:5]}")
        return said + [f"{len(imported)} functions from {library.name}: {' '.join(sorted(imported))}", "undefined:", *names]

    def notices(self, tree, reviewed=None):
        return check_notices.check(tree, self.sources, self.out / "record", self.target, reviewed, self.read_sources)

    def loaded(self, program, expected=None):
        """The program's answer to --version, and the GMP library that the loader reports. The program can be a command."""
        status, out, err = self.answer(*(program if isinstance(program, list) else [program]), "--version", env={**self.clean, "DYLD_PRINT_LIBRARIES": "1", "LD_DEBUG": "libs"})
        need((status, out) == (0, f"repoconductor {expected or self.build['version']}\n"), f"--version: status {status}, {out!r}, {err[-500:]!r}")
        return re.findall(r"^(?:dyld\[\d+\]: <\S+>| +\d+:\tcalling init:) (/.*libgmp.*)$", err, re.M), err

    def loader(self, program):
        """The loader takes the library of the archive, also for a start through a link."""
        link = self.place / "work/link"
        link.symlink_to(program)
        for start, name in ((program, "loader.txt"), (link, "loader-link.txt")):
            paths, said = self.loaded(start)
            self.keep(name, said)
            need([pathlib.Path(path).resolve() for path in paths] == [self.tree.resolve() / "lib" / LIBRARY[self.target]], f"{name}: the loader took {paths}")

    def replacement(self, tree):
        """Follows the shell commands in the archive's own README, with a change to GMP that can be seen."""
        copy, before = self.place / "work/replaced", sha256(tree / PROGRAM)
        shutil.copytree(tree, copy)
        block, = re.findall(r"^```sh\n(.*?)^```$", (copy / "licenses/README.md").read_text(), re.M | re.S)
        lines = block.splitlines()
        at, = (number for number, line in enumerate(lines) if line.startswith("# Change the files in "))
        lines[at] = """printf '#include <unistd.h>\\n__attribute__((constructor)) static void seen(void) { write(2, "changed GMP\\\\n", 12); }\\n' >> "$work/gmp-6.3.0/version.c\""""
        status = self.run(["/bin/bash", "-c", "\n".join(lines)], "replacement", 600, cwd=copy)
        said = self.read("replacement")
        self.keep("replacement.txt", f"status {status}\n{said[-20000:]}")
        need(status == 0 and said.endswith(f"changed GMP\nrepoconductor {self.build['version']}\n"), f"the replaced library: status {status}, {said[-600:]}")
        need(sha256(copy / PROGRAM) == before, "the program changed with its library")
        need("changed GMP" not in self.loaded(tree / PROGRAM)[1], "the supplied library shows the change, too")

    def rebuilt(self, tree):
        """The source and the script in the archive give the library in the archive."""
        work, name = self.place / "work/rebuilt", LIBRARY[self.target]
        work.mkdir()
        status = self.run(["/bin/sh", "-c", """tar -xf "$1/gmp-6.3.0.tar.xz" -C "$2" && sh "$1/build-gmp.sh" "$2/gmp-6.3.0" "$2/new" """, "sh",
                           tree / "licenses/gmp-6.3.0", work], "rebuilt", 600)
        need(status == 0, f"the build of the shipped source ended with status {status}: {self.read('rebuilt')[-600:]}")

        def same(library):
            need(sha256(library) == sha256(work / "new" / name), f"{name} is not what the shipped source gives")
        same(tree / "lib" / name)
        self.keep("rebuilt.txt", f"{sha256(work / 'new' / name)} from the shipped source\n{sha256(tree / 'lib' / name)} in the archive\n")
        self.refused("a library from another source", "is not what the shipped source gives", same, self.place / "work/replaced/lib" / name)
        self.refused("an archive beside another build's records", "is not the library in build.txt", self.recorded, self.place / "work/replaced")

    def without(self, tree):
        """On macOS the program does not start without its library. On Linux the system may have one of the same name."""
        copy = self.place / "work/without"
        shutil.copytree(tree / "bin", copy / "bin")
        status, out, err = self.answer(copy / PROGRAM, "--version")
        self.keep("without.txt", f"status {status}\n{out}{err}")
        need(status != 0 and not out and "libgmp" in err, f"the program starts without its library: status {status}, {out!r}")

    def short(self, program):
        """Status and one local Fetch, driven as in the public check, with the system's own Git and nothing else on PATH."""
        env = {**self.clean, "PATH": "/usr/bin:/bin"}
        said = self.tool("/usr/bin/git", "--version")
        self.keep("session.txt", said + session.dashboard(program, self.place / "work/session", "/usr/bin/git", env))

    def oldest(self, program):
        """On Linux: the same with the lowest glibc that we claim. Its loader and libraries come from a package that is for
        this only. The report has to show that they ran, because the system's own would start the program as well."""
        lowest, place = components()["lowest glibc"], self.place / "work/oldest"
        self.tool("dpkg-deb", "--extract", pinned(self.sources, lowest[self.target]), place)
        loader, = place.glob("lib/*/ld-linux-*")
        start = [loader, "--library-path", loader.parent]
        banner = self.tool(*start, loader.parent / "libc.so.6").splitlines()[0]
        need(f" release version {lowest['version']}." in banner, f"this is not glibc {lowest['version']}: {banner}")
        said = self.loaded([*start, program])[1]
        taken = {str(pathlib.Path(path).resolve()) for path in re.findall(r"calling init: (/.*)$", said, re.M) if "/ld-linux-" not in path}
        wanted = {str(path.resolve()) for path in (self.tree / "lib" / LIBRARY[self.target], loader.parent / "libc.so.6", loader.parent / "libm.so.6")}
        need(taken == wanted, f"with glibc {lowest['version']} the program took {sorted(taken)}")
        env = {**self.clean, "PATH": "/usr/bin:/bin"}
        self.keep("oldest.txt", "\n".join((banner, said, self.ask(*start, program, "--help"),
                                           session.dashboard([*start, program], self.place / "work/oldest-session", "/usr/bin/git", env))))

    def sums(self, archive, listed):
        """What a user's own tool says about a file and the SHA256SUMS beside it."""
        place = self.place / "work/sums"
        shutil.rmtree(place, ignore_errors=True)
        place.mkdir()
        shutil.copyfile(archive, place / self.archive.name)
        (place / "SHA256SUMS").write_text(f"{listed}  {self.archive.name}\n")
        status, out, err = self.answer(*(["shasum", "-a", "256"] if self.target.startswith("macos") else ["sha256sum"]), "--check", "SHA256SUMS", cwd=place)
        need(status == 0 and out == f"{self.archive.name}: OK\n", f"checksum mismatch: {out}{err}")

    def refused(self, name, reason, action, *given):
        """A counterexample: the action has to refuse it, and for this reason."""
        try:
            action(*given)
        except Refused as problem:
            need(re.search(reason, str(problem)), f"counterexample {name!r} was refused for another reason: {str(problem)[:1500]}")
            self.record.setdefault("counterexamples", {})[name] = str(problem).replace(str(self.place), "")[:300]
        else:
            raise Refused(f"counterexample {name!r} was accepted")

    def archives(self, found):
        """Damaged and misarranged archives, made from the real one."""
        library = f"lib/{LIBRARY[self.target]}"

        def inspected(change):
            entries = [[name, tarfile.REGTYPE if data is not None else tarfile.DIRTYPE, mode, data or b""] for name, (mode, data) in found.items()]
            change(entries)
            path = self.place / "work/changed.tar.gz"
            with tarfile.open(path, "w:gz", compresslevel=1) as tar:
                for name, kind, mode, data in entries:
                    info = tarfile.TarInfo(name)
                    info.type, info.mode, info.size, info.linkname = kind, mode, len(data), "bin" if kind == tarfile.SYMTYPE else ""
                    tar.addfile(info, io.BytesIO(data))
            layout(members(path), self.target)

        def one(entries, name):
            return next(entry for entry in entries if entry[0] == name)
        inspected(lambda entries: None)  # what is not changed passes
        for name, reason, change in (
                ("escaping member", "unsafe member name '../outside'", lambda entries: entries.append(["../outside", tarfile.REGTYPE, 0o644, b"x"])),
                ("absolute member", "unsafe member name '/outside'", lambda entries: entries.append(["/outside", tarfile.REGTYPE, 0o644, b"x"])),
                ("duplicate member", f"duplicate member {PROGRAM}", lambda entries: entries.append(one(entries, PROGRAM))),
                ("link", "licenses/link is neither", lambda entries: entries.append(["licenses/link", tarfile.SYMTYPE, 0o755, b""])),
                ("extra file", r"do not belong here: \['bin/git'\]", lambda entries: entries.append(["bin/git", tarfile.REGTYPE, 0o755, b"x"])),
                ("a file of the C library", r"do not belong here: \['lib/libc.so.6'\]", lambda entries: entries.append(["lib/libc.so.6", tarfile.REGTYPE, 0o755, b"x"])),
                ("misplaced library", rf"missing: \['{library}'\]", lambda entries: one(entries, library).__setitem__(0, f"bin/{LIBRARY[self.target]}")),
                ("wrong mode", f"{PROGRAM} has mode 644 and not 755", lambda entries: one(entries, PROGRAM).__setitem__(2, 0o644))):
            self.refused(name, reason, inspected, change)
        packed = self.archive.read_bytes()
        extended = self.place / "work/extended.tar.gz"
        with tarfile.open(extended, "w:gz", format=tarfile.PAX_FORMAT, pax_headers={"comment": "x"}) as tar:
            tar.addfile(tarfile.TarInfo("bin/repoconductor"), io.BytesIO(b""))
        self.refused("extended header", "has an extended header", members, extended)
        hidden = self.place / "work/hidden.tar.gz"
        hidden.write_bytes(gzip.compress(gzip.decompress(packed) + b"behind the end", 1))
        self.refused("data behind the end", "something follows the last member", members, hidden)
        for name, data in (("shortened archive", packed[:-1000]), ("changed byte", packed[:len(packed) // 2] + bytes([packed[len(packed) // 2] ^ 1]) + packed[len(packed) // 2 + 1:])):
            (self.place / "work/damaged.tar.gz").write_bytes(data)
            self.refused(name, "^damaged archive: ", members, self.place / "work/damaged.tar.gz")
        self.sums(self.archive, sha256(self.archive))
        self.refused("a file that is not the one in SHA256SUMS", r"^checksum mismatch: \S+: FAILED", self.sums, self.place / "work/damaged.tar.gz", sha256(self.archive))

    def programs(self, tree):
        """Programs that would run on the build machine or lean on another library."""
        name = f"@loader_path/../lib/{LIBRARY[self.target]}"

        def changed(change):
            copy = self.place / "work/changed"
            shutil.rmtree(copy, ignore_errors=True)
            for part in ("bin", "lib"):
                shutil.copytree(tree / part, copy / part)
            change(copy / PROGRAM)
            self.binaries(copy)

        def renamed(other):
            def change(program):
                self.tool("install_name_tool", "-change", name, other, program)
                self.tool("codesign", "--force", "--sign", "-", program)
            return change

        def stripped(program):
            shutil.copyfile(self.out / "embedded-gmp", program)
            self.tool("strip", program)
            self.tool("codesign", "--force", "--sign", "-", program)

        def weak(program):
            data = bytearray(program.read_bytes())
            at = data.index(name.encode()) - 24
            data[at:at + 4] = struct.pack("<I", 0x80000018)  # LC_LOAD_WEAK_DYLIB in the place of LC_LOAD_DYLIB
            program.write_bytes(data)
            self.tool("codesign", "--force", "--sign", "-", program)

        def patched(at, data):
            def change(program):
                with open(program, "r+b") as file:
                    file.seek(at)
                    file.write(data)
            return change

        def swapped(old, new):
            """Another name of the same length in the place of one, so that nothing else in the file moves."""
            def change(program):
                data = program.read_bytes()
                need(len(old) == len(new) and data.count(b"\0" + old + b"\0") == 1, f"{old} is not there once")
                program.write_bytes(data.replace(b"\0" + old + b"\0", b"\0" + new + b"\0"))
            return change
        changed(lambda program: None)
        for name_, reason, change in (
                ("loader path beside the library", r"asks the loader for \['@loader_path/../lib64/", renamed(name.replace("/lib/", "/lib64/"))),
                ("weakly loaded library", "has another kind of load command", weak),
                ("absolute library path", r"asks the loader for \['/usr/lib/", renamed("/usr/lib/libgmp.10.dylib")),
                ("another processor", "is for darwin-x86_64 and not", patched(4, bytes([7, 0, 0, 1]))),
                ("GMP inside the program", "the program contains GMP itself: ", lambda program: shutil.copyfile(self.out / "embedded-gmp", program)),
                ("GMP inside the program without its symbols", "has no symbols that could show", stripped),
                ("broken signature", "codesign ended with status", patched(4 << 20, b"changed"))) if self.target == "macos-arm64" else (
                ("loader path beside the library", r"tells the loader \[\('RPATH', '\$ORIGIN/../lab'\)\]", swapped(b"$ORIGIN/../lib", b"$ORIGIN/../lab")),
                ("absolute library path", r"asks the loader for \['/usr/lib/gmp'\]", swapped(b"libgmp.so.10", b"/usr/lib/gmp")),
                ("a later C library", "repoconductor demands GLIBC_2.35 and not at most 2.34", swapped(b"GLIBC_2.34", b"GLIBC_2.35")),
                ("another processor", r"is for linux-\w+ and not", patched(18, bytes([62 if self.target == "linux-arm64" else 183]))),
                ("a program without symbols", "has no symbols that could show", lambda program: self.tool("strip", program))):
            self.refused(name_, reason, changed, change)
        self.refused("another program beside the build's records", "is not the program in build.txt", self.recorded, self.place / "work/changed")
        self.refused("another version", "--version: status 0", self.loaded, tree / PROGRAM, "9.9.9")

    def texts(self, tree):
        """Notices that are wrong in ways that have happened. Where the reviewed list is wrong, too, the packager writes from it."""
        def changed(change):
            copy = self.place / "work/notices"
            shutil.rmtree(copy, ignore_errors=True)
            shutil.copytree(tree / "licenses", copy / "licenses")
            change(copy / "licenses")
            self.notices(copy)

        def rewritten(change):
            reviewed, copy = components(), self.place / "work/notices"
            change(reviewed)
            shutil.rmtree(copy, ignore_errors=True)
            notices.write(reviewed, self.sources, self.target, copy / "licenses")
            self.notices(copy, reviewed)

        def copied(source, name):
            return lambda place: (place / name).write_bytes((place / source).read_bytes() if isinstance(source, str) else source.read_bytes())

        def false_readme(place):
            path = place / "README.md"
            path.write_text(path.read_text().replace("complete and unchanged source", "source, which we have changed"))

        def without_holder(reviewed):
            reviewed["packages"]["rts"]["credits"].remove("(c) Lennart Augustsson")

        def without_credit(reviewed):
            credits = reviewed["packages"]["ghc-internal"]["credits"]
            credits.remove("stolen from HBC")

        def without_tables(reviewed):
            del reviewed["origins"]["hoehrmann"]

        def without_xxhash(reviewed):
            entry = reviewed["packages"]["hashable"]
            del entry["passages"]

        def without_musl(reviewed):
            del reviewed["origins"]["musl"]
            reviewed["accounted"]["origins"]["rts"] = {said: why for said, why in reviewed["accounted"]["origins"]["rts"].items() if "musl" not in str(why)}
            reviewed["packages"]["rts"]["credits"] = [said for said in reviewed["packages"]["rts"]["credits"] if "MUSL" not in said]
        rewritten(lambda reviewed: None)
        library, other = "packages/bytestring-0.12.2.0/LICENSE", "packages/ansi-terminal-1.1.5/LICENSE"
        for name, reason, action, change in (
                ("the compiler's licence for a library", rf"licenses/{library} differs from its source", changed, copied("packages/rts-1.0.2/LICENSE", library)),
                ("the notice of another version", rf"licenses/{other} differs from its source", changed, copied(self.sources / "ansi-terminal-1.0.2.LICENSE", other)),
                ("GMP without its source", "missing: licenses/gmp-6.3.0/gmp-6.3.0.tar.xz", changed, lambda place: (place / "gmp-6.3.0/gmp-6.3.0.tar.xz").unlink()),
                ("an embedded work missing from list and archive", r"hashable: the archive lacks a statement of xxHash-0.8.3/xxhash.h", rewritten, without_xxhash),
                ("a credited origin missing from list and archive", r"rts: unreviewed origin in RtsUtils.c", rewritten, without_musl),
                ("a work found by reading missing from list and archive", r"text: \S+Utf8.hs:\d+ needs origins/hoehrmann", rewritten, without_tables),
                ("a false README", "licenses/README.md differs from its source", changed, false_readme),
                ("a holder without a year missing from list and archive", r"rts: the archive lacks a statement of StgPrimFloat.c:3", rewritten, without_holder),
                *((f"an object with nothing but {rest} searched", f"rts: {made}.thr_o is linked, and no source file of that name was searched", rewritten,
                   lambda reviewed, source=source: reviewed["accounted"]["passed over"].append([f"^rts/{source}$", "nothing"]))
                  for rest, made, source in (("its header", "fs", r"fs\.c"), ("the header of its generator", "AutoApply", r"genapply/Main\.hs"))),
                ("a credit missing from list and archive", r"ghc-internal: the archive lacks the credit of \S*OldList.hs", rewritten, without_credit),
                ("the generator's library missing from list and archive", "missing: licenses/packages/happy-lib-2.1.7/LICENSE", rewritten,
                 lambda reviewed: reviewed["generators"].pop("happy-lib")),
                *(() if self.target == "macos-arm64" else (
                    ("a start file that nobody reviewed", "nobody reviewed crtbegin", rewritten, lambda reviewed: reviewed["runtime"]["gcc"]["objects"].pop(0)),
                    ("another C library than the reviewed one", "the review is about glibc 2.38", rewritten, lambda reviewed: reviewed["runtime"]["glibc"].update(version="2.38")),
                    ("libffi missing from list and archive", "missing: licenses/packages/libffi-3.4.6/LICENSE", rewritten, lambda reviewed: reviewed["packages"].pop("libffi")))),
                ("a changed source pin", "ghc-9.10.3-src.tar.xz is missing or not the reviewed file", changed, None)):
            if change is None:
                reviewed = components()
                reviewed["sources"]["ghc-9.10.3-src.tar.xz"]["sha256"] = "0" * 64
                self.refused(name, reason, self.notices, tree, reviewed)
            else:
                self.refused(name, reason, action, change)

    def terminal(self, program):
        """The terminal group of the test suite, driving this program."""
        suite, selection = self.out / "suite/bin/suite", ["--pattern", '$2 == "terminal"']
        names = self.ask(*verify.BOUNDED, suite, "--list-tests", *selection).splitlines()
        need({verify.group_of(name) for name in names} == {"terminal"} and len(names) >= verify.LEAST_CASES["terminal"],
             f"the suite lists {len(names)} terminal cases")
        need(not pathlib.Path(self.build["private"]).exists(), "the compiler and the build directory are still there")
        if self.part[1] > 1:
            # Whole groups, the largest first, each to the part that has the fewest cases so far.
            sizes, parts = collections.Counter(name.split(".")[2] for name in names), [[] for _ in range(self.part[1])]
            for group, _ in sorted(sizes.items(), key=lambda item: (-item[1], item[0])):
                min(parts, key=lambda groups: sum(sizes[other] for other in groups)).append(group)
            mine = {*parts[self.part[0] - 1], "the executable under test"}  # every run says which program it drove
            selection[1] += " && (" + " || ".join(f'$3 == "{group}"' for group in sorted(mine)) + ")"
            names = [name for name in names if name.split(".")[2] in mine]
            need(names and self.ask(*verify.BOUNDED, suite, "--list-tests", *selection).splitlines() == names, "the suite would run other cases than this part")
        self.suite("Driving the unpacked program", "terminal", suite, program, f"repoconductor {self.build['version']}", selection, names, 1500)
        self.keep("terminal.txt", self.read("terminal"))

    def check(self):
        need(self.build["target"] == self.target and self.build["version"] == version(), f"the build was for {self.build}")
        need(self.archive.name == asset(self.target), f"unexpected name {self.archive.name}")
        found = members(self.archive)
        self.each(lambda: layout(found, self.target))
        self.tree = self.place / "work/it's moved – é"
        unpack(found, self.tree)
        need(inventory(self.tree) == found, "the unpacked tree differs from the archive")
        self.record["part"] = "{}/{}".format(*self.part)
        self.record["archive"] = {"name": self.archive.name, "sha256": sha256(self.archive)}
        self.keep("files.txt", "".join(f"{mode:o} {sha256(self.tree / name) if data is not None else 'directory'} {name}\n" for name, (mode, data) in sorted(found.items())))
        self.each(lambda: self.recorded(self.tree), lambda: self.files(self.tree), lambda: self.keep("binaries.txt", self.loads(self.tree) + "\n"),
                  lambda: self.keep("notices.txt", "\n".join(self.notices(self.tree)) + "\n"))
        if self.problems:
            return  # and nothing of the archive has run
        print("The members, the binaries and the notices are right.", flush=True)
        program = self.tree / PROGRAM
        steps = [lambda: self.program_itself(program, self.build["version"]), lambda: self.loader(program)]
        if self.part[0] == 1:
            steps += [lambda: self.replacement(self.tree), lambda: self.rebuilt(self.tree)]
        if self.part[0] == self.part[1]:
            steps += [lambda: self.without(self.tree) if self.target == "macos-arm64" else self.oldest(program)]
            steps += [lambda: self.short(program), lambda: self.archives(found), lambda: self.programs(self.tree), lambda: self.texts(self.tree)]
        self.each(*steps)
        if "counterexamples" in self.record:
            print(f"{len(self.record['counterexamples'])} counterexamples were refused, each for its own reason.", flush=True)
        self.each(lambda: self.terminal(program))
        need(inventory(self.tree) == found, "the tree changed during the tests")


def part(text):
    first, count = map(int, text.split("/"))
    if not 1 <= first <= count <= 20:
        raise ValueError
    return first, count


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("archive", type=lambda text: pathlib.Path(text).resolve())
    for name in ("--out", "--sources", "--evidence"):
        parser.add_argument(name, type=lambda text: pathlib.Path(text).resolve(), required=True)
    parser.add_argument("--keep", action="store_true", help="keep the private directory after a success, too")
    parser.add_argument("--part", type=part, default=(1, 1), metavar="K/N", help="only this share of the terminal cases")
    verify.take_signals()
    check = Check(parser.parse_args())
    try:
        check.check()
    except (Refused, verify.Unusable) as problem:
        check.failed(str(problem))
    except BaseException as problem:  # whatever it is, it is no success
        check.failed(f"stopped by {type(problem).__name__}: {problem}")
        raise
    finally:
        checked = check.close()
    sys.exit(0 if checked else 1)


if __name__ == "__main__":
    main()
