"""Prove the dashboard imports and exercises the intended shared GMP.

The caller supplies extracted, independently verified files in a private
directory. All mutations affect private copies. The controls never run an
unverified replacement or allow Git access to a real repository.
"""

import hashlib
import json
import os
import time
from pathlib import Path
import re
import shutil
import stat
import subprocess
import tempfile

import archives
import gmp
from gmp import need
from runtime_probe import SessionRecord, session, terminal


def link_map(data: bytes, lib: Path):
    # Link maps contain literal data sections that are not UTF-8.
    objects = data.split(b"# Sections:")[0].decode("utf-8")
    members = set(re.findall(r"libHSghc-bignum-[^/\s]+\.a\(([^)]+)\)", objects))
    need("gmp_wrappers.o" in members and members <= gmp.GHC_OBJECTS,
         "unexpected embedded GMP archive member")
    need(any(line.split()[-1:] == [str(lib)] for line in objects.splitlines())
         and "libgmp.a(" not in objects, "wrong GMP in link map")
    return sorted(members)


def _output(*args):
    return subprocess.check_output(args, timeout=30, stdin=subprocess.DEVNULL).decode("utf-8")


def darwin_loads(commands, header):
    flags = header.split()
    need("TWOLEVEL" in flags and "FORCE_FLAT" not in flags, "flat executable import lookup")
    found = []
    for block in re.split("^Load command [0-9]+$", commands, flags=re.M):
        names = re.findall(r"^\s*name (.*) \(offset [0-9]+\)$", block, re.M)
        if any("libgmp" in name for name in names):
            need(re.findall(r"^\s*cmd (\S+)$", block, re.M) == ["LC_LOAD_DYLIB"],
                 "GMP is not a required load")
            found.extend(names)
    need(found == [gmp.DARWIN_LINK], "wrong private GMP load path")


DARWIN_ABI = "16.0.0"


def darwin_abi(commands):
    ids = [block for block in re.split("^Load command [0-9]+$", commands, flags=re.M)
           if re.search(r"^\s*cmd LC_ID_DYLIB$", block, re.M)]
    need(len(ids) == 1 and
         re.findall(r"^\s*name (.*) \(offset [0-9]+\)$", ids[0], re.M) == [gmp.DARWIN_LINK] and
         re.findall(r"^\s*(current|compatibility) version (\S+)$", ids[0], re.M) ==
         [("current", DARWIN_ABI), ("compatibility", DARWIN_ABI)], "wrong GMP ABI or ID")


DATA_SYMBOLS = {"__gmp_version", "__gmp_bits_per_limb", "__gmp_errno",
                "__gmp_allocate_func", "__gmp_free_func", "__gmp_reallocate_func"}


def darwin_symbols(application, library):
    need("dynamically looked up" not in application, "deferred executable symbol")
    imports = set()
    for line in application.splitlines():
        if re.search(r"\b___gmp\w*", line):
            selected = re.fullmatch(r"\s*\(undefined\) external (___gmp\w+) \(from libgmp\.10\)", line)
            need(selected, "GMP bound outside the private library")
            imports.add(selected[1])
    exports = set()
    for section, symbol in re.findall(r"^[0-9a-f]+ \(([^)]+)\) external (___gmp\w+)$", library, re.M):
        if symbol in imports:
            data = symbol[1:] in DATA_SYMBOLS
            valid = ("__DATA,__data", "__DATA_CONST,__const", "__TEXT,__const", "__DATA,__bss")
            need(section in (valid if data else ("__TEXT,__text",)), "wrong GMP definition type")
            exports.add(symbol)
    need("___gmpn_mul" in imports and imports <= exports, "GMP symbol missing")
    return sorted(imports)


def _elf_symbols(table, *, imports, requested=None):
    # readelf --dyn-syms -W retains the symbol type, binding and version.
    symbols = set()
    for line in table.splitlines():
        symbol = re.search(r"\b__gmp\w*", line)
        if not symbol or (requested is not None and symbol[0] not in requested):
            continue
        match = re.fullmatch(
            r"\s*\d+:\s+[0-9a-f]+\s+\d+\s+(FUNC|OBJECT)\s+GLOBAL\s+DEFAULT\s+"
            r"(UND|[1-9]\d*)\s+(__gmp\w+)(?:(@@?)([.\w-]+))?(?:\s+\(\d+\))?\s*", line)
        need(match, "unexpected GMP symbol binding")
        kind, section, name, suffix, version = match.groups()
        need((section == "UND") == imports and not (imports and suffix == "@@"),
             "GMP bound outside the private library")
        need(kind == ("OBJECT" if name in DATA_SYMBOLS else "FUNC"), "wrong GMP definition type")
        if version:
            symbols.add(name + "@" + version)
        if not version or suffix == "@@":
            symbols.add(name)
    return symbols


def linux_symbols(application, library):
    required = _elf_symbols(application, imports=True)
    exports = _elf_symbols(library, imports=False, requested={n.partition("@")[0] for n in required})
    need(any(s.partition("@")[0] == "__gmpn_mul" for s in required) and required <= exports,
         "GMP symbol missing")
    return sorted(required)


def _version_indices(report):
    """Join .dynsym version indices to a specific .gnu.version_r entry."""
    table = {}
    provider = None
    for line in report.splitlines():
        owner = re.search(r"Version: 1\s+File: (\S+)\s+Cnt: \d+", line)
        item = re.search(r"Name: (\S+)\s+Flags: (\S+)\s+Version: (\d+)\s*$", line)
        if owner:
            provider = owner[1]
        elif item:
            need(provider and item[2] == "none" and int(item[3]) > 1 and item[3] not in table,
                 "invalid ELF version index")
            table[item[3]] = provider, item[1]
    return table


def providers(reports, edges, capabilities):
    """Check selected bindings against the *whole* private link graph.

    Call after checking exact NEEDED paths and SONAMEs. Keep unrelated exports
    in the raw evidence. They are not required to be callable functions.
    """
    gmp_owner = "lib/libgmp.so.10"
    owners = {key: "lib/" + name for group in capabilities.values() for key, name in group.items()}
    imports, exports, indices = {}, {}, {}
    for path, report in reports.items():
        indices[path] = _version_indices(report)
        imports[path] = {}
        dynamic = True
        for line in report.splitlines():
            if line.startswith("Symbol table "):
                dynamic = line.startswith("Symbol table '.dynsym'")
                continue
            fields = line.split()
            if len(fields) < 8 or not re.fullmatch(r"\d+:", fields[0]):
                continue
            key, _, tag = fields[7].partition("@")
            if key.startswith("__gmp"):
                owner = gmp_owner
            elif key in owners:
                owner = owners[key]
            else:
                continue
            defined = fields[6] != "UND"
            need(not defined or path == owner, "competing ELF definition")
            if not dynamic:
                continue
            if defined:
                exports.setdefault(key, []).append((tag, fields))
            else:
                need(key not in imports[path] and not tag.startswith("@"), "ambiguous ELF import")
                imports[path][key] = owner, tag, fields

    result = {}
    for path, symbols in imports.items():
        result[path] = []
        need(set(capabilities.get(path, {})) <= symbols.keys(), "missing capability binding")
        for key, (owner, tag, request) in symbols.items():
            dest = Path(owner).name
            matches = [dep for dep in edges[path] if dep in (dest, "$ORIGIN/" + os.path.relpath(
                owner, Path(path).parent))]
            need(len(matches) == 1, "wrong or missing ELF provider")
            if tag:
                index = re.fullmatch(r"\((\d+)\)", request[-1])
                need(len(request) == 9 and index and indices[path].get(index[1]) in
                     ((dest, tag), (matches[0], tag)), "ELF version index refers to another provider")
            else:
                need(len(request) == 8, "unidentified ELF import version")
            candidates = [fields for version, fields in exports.get(key, [])
                          if (version.lstrip("@") == tag if tag else not version or version.startswith("@"))]
            need(len(candidates) == 1, "missing or ambiguous ELF export")
            definition, = candidates
            required = ["OBJECT" if key in DATA_SYMBOLS else "FUNC", "GLOBAL", "DEFAULT"]
            need(request[3:6] == definition[3:6] == required and
                 re.fullmatch("[1-9][0-9]*", definition[6]), "wrong ELF symbol type or visibility")
            result[path].append(key + ("@" + tag if tag else ""))
        result[path].sort()
    need(any(k.partition("@")[0] == "__gmpn_mul" for k in result["bin/repoconductor"]),
         "missing dashboard GMP arithmetic import")
    return result


def binding(tree, target):
    binary = tree / "bin/repoconductor"
    library = tree / "lib" / gmp.name(target)
    for path in (binary, library):
        need(path.resolve() == path and path.is_file() and stat.S_ISREG(path.lstat().st_mode),
             "missing private program or GMP")
    if target == "macos-arm64":
        darwin_abi(_output("otool", "-l", library))
        darwin_loads(_output("otool", "-l", binary), _output("otool", "-hv", binary))
        return darwin_symbols(_output("nm", "-m", binary), _output("nm", "-m", library))
    needed = _output("readelf", "-dW", binary)
    names = re.findall(r"\(NEEDED\).*?\[([^\]]*libgmp[^\]]*)\]", needed)
    need(names == [gmp.LINUX_LINK], "wrong private GMP load path")
    return linux_symbols(_output("readelf", "--dyn-syms", "-W", binary),
                         _output("readelf", "--dyn-syms", "-W", library))


class Observation:
    """Keep local failure evidence outside disposable loader fixtures."""

    def __init__(self, path, target, label, directory, binary, **files):
        self.target, self.label = target, label
        self.directory, self.start, self.record = directory, time.monotonic_ns(), SessionRecord()
        self.path = path
        self.files = dict(executable=binary, **files)
        self.initial = {role:_fingerprint(file) for role,file in self.files.items()}
        self.identities = {}
        for role, file in self.files.items():
            present = file.is_file()
            self.identities[role] = archives.digest(file) if present else None
            if present and role != "source":
                if self.target == "macos-arm64":
                    metadata = _output("otool", "-hv", "-l", file)
                else:
                    metadata = _output("readelf", "-h", "-d", "-V", "-W", file)
                self.write(role + ".loads", metadata.encode())
        self.save("before")
        need(self.stable(), "loader input changed during inspection")

    def stable(self):
        return self.initial == {role:_fingerprint(f) for role,f in self.files.items()}

    def write(self, name, data):
        file = self.path / (self.label + "." + name)
        with file.open("xb") as stream:
            stream.write(data)

    def save(self, phase):
        stream = self.directory / "trace"
        raw = stream.read_bytes() if stream.is_file() else b""
        self.write(phase + ".stderr", raw)
        self.write(phase + ".pty", self.record.output)
        final = {role: archives.digest(f) if f.is_file() else None for role, f in self.files.items()}
        code = self.record.events[-1]["exit"] if self.record.events else None
        info = dict(case=self.label, start=self.start, end=time.monotonic_ns(),
                    events=self.record.events, inputs=self.identities, observed=final,
                    stderr_present=stream.is_file(), stderr_sha256=hashlib.sha256(raw).hexdigest(),
                    pty_sha256=hashlib.sha256(self.record.output).hexdigest(), pty_size=self.record.size,
                    marker=raw.count(gmp.MARK.encode()), status=code,
                    loaded=raw.count((gmp.MARK + " loaded").encode()),
                    calls=raw.count((gmp.MARK + " mpn_mul").encode()))
        if self.label in ("missing", "no-symbols"):
            info["no_marker"] = info["marker"] == 0
            info["expected_exit"] = code == (-6 if self.target == "macos-arm64" else 127)
        self.write(phase + ".json", json.dumps(info, indent=2, sort_keys=True).encode())
        stable = self.stable()
        stamp = dict(phase=phase, stable=stable, case=self.label, input_id=hashlib.sha256(
            json.dumps(self.initial,sort_keys=True).encode()).hexdigest())
        self.write(phase + ".identity", json.dumps(stamp,sort_keys=True).encode())
        need(stable, "loader input changed during the measured session")


def _command(directory, binary):
    # Long decimal input forces arithmetic when the dashboard actually
    # schedules its status check. --version alone bypasses that evaluation.
    repo = directory / "fixture"
    (repo / ".git").mkdir(parents=True)
    trace = directory / "trace"
    empty = directory / "empty"
    empty.mkdir()
    env = dict(HOME=str(directory), PATH=str(empty), TERM="xterm", RC_TEST_GMP="1",
               LC_ALL="C", RC_ERR=str(trace), GIT_CONFIG_NOSYSTEM="1",
               GIT_CONFIG_GLOBAL="/dev/null", GIT_ALLOW_PROTOCOL="file")
    return (directory, env, "/bin/sh", "-c", 'ulimit -c 0 && exec "$@" 2>"$RC_ERR"',
            "sh", str(binary), "--jobs", "9" * 1200, "--path", str(repo), "--no-recurse")


def _exercise(directory, binary, marked, observation):
    try:
        with terminal(*_command(directory, binary), record=observation.record) as channel:
            screen = channel.step()
            observation.save("screen")
            need(b"RepoConductor" in screen, "replacement dashboard failed")
    finally:
        observation.save("final")
    lines = (directory / "trace").read_text().splitlines()
    if not marked:
        need(not lines, "unexpected GMP marker in shipped build")
        return 0
    need(lines.count(gmp.MARK + " loaded") == 1, "wrong replacement library loaded")
    count = lines.count(gmp.MARK + " mpn_mul")
    need(count > 0 and len(lines) == count + 1, "replacement arithmetic was not exercised")
    return count


def loader_error(target, code, present, diagnostic):
    """Distinguish a missing library or import from another startup failure."""
    mac = target == "macos-arm64"
    need(gmp.MARK not in diagnostic and code == (-6 if mac else 127),
         "unexpected loader exit or alternative selected")
    if present:
        if mac:
            match = re.search(r"Symbol not found: ___gmp\w+", diagnostic)
            need(match and "Expected in:" in diagnostic and gmp.name(target) in diagnostic,
                 "missing Mach-O symbol evidence")
        else:
            need("symbol lookup error:" in diagnostic and
                 re.search(r"undefined symbol: __gmp\w+", diagnostic), "missing ELF symbol evidence")
    elif mac:
        need("Library not loaded: " + gmp.DARWIN_LINK in diagnostic and "no such file" in diagnostic,
             "wrong missing Mach-O dependency")
    else:
        need("error while loading shared libraries:" in diagnostic and
             "/lib/libgmp.so.10: cannot open shared object file: No such file or directory" in diagnostic,
             "wrong missing ELF dependency")


EMPTY_SOURCE = "int rc_empty_library(void) { return 0; }\n"


def empty_flags(target):
    if target == "macos-arm64":
        return ["-dynamiclib", "-Wl,-install_name," + gmp.DARWIN_LINK, "-current_version",
                DARWIN_ABI, "-compatibility_version", DARWIN_ABI, "-fvisibility=hidden"]
    return ["-fPIC", "-shared", "-Wl,-soname," + gmp.name(target)]


def _fingerprint(path):
    if not os.path.lexists(path):
        return None
    info = path.lstat()
    need(stat.S_ISREG(info.st_mode) and info.st_nlink == 1 and path.resolve() == path,
         "unexpected link in loader control")
    return [info.st_dev, info.st_ino, info.st_size, info.st_mtime_ns, info.st_ctime_ns, archives.digest(path)]


def empty_image(target, source, private, evidence):
    """Inspect an isolated, unmodified fixture immediately before its one use."""
    mac = target == "macos-arm64"
    before = _fingerprint(private)
    machine = {"macos-arm64":"arm64","linux-arm64":"aarch64","linux-x64":"x86_64"}[target]
    if mac:
        gmp.run("/usr/bin/codesign","--verify","--strict",private,cwd=private.parent)
        load = _output("otool","-hv","-l",private)
        darwin_abi(load)
        need({"ARM64","DYLIB","TWOLEVEL","NOUNDEFS"} <= set(load.split()), "wrong empty GMP image")
        symbols = _output("nm","-gU",private)
        need(not symbols.strip(), "exported symbol in controlled empty library")
        names = []
    else:
        load = _output("readelf","-hW","-dW",private)
        data = private.read_bytes()
        need(data.startswith(b"\x7fELF\x02\x01\x01") and int.from_bytes(data[16:18],"little")==3
             and int.from_bytes(data[18:20],"little")== (183 if machine=="aarch64" else 62)
             and re.findall(r"\(SONAME\).*?\[([^\]]+)\]",load)==[gmp.name(target)],
             "wrong empty ELF image or SONAME")
        symbols = _output("readelf","--dyn-syms","-W",private)
        names = [x[7] for line in symbols.splitlines() if len(x:=line.split())>=8
                 and x[0].endswith(":") and x[6]!="UND" and x[4] in ("GLOBAL","WEAK")]
        need(names == ["rc_empty_library"], "unexpected empty fixture definition")
    need(before == _fingerprint(private) and source.read_bytes()==EMPTY_SOURCE.encode(), "changed test image")
    result = dict(target=target, source=archives.digest(source), command=empty_flags(target), machine=machine,
                  image=before[-1], size=before[2], exports=names, signature="ad-hoc" if mac else None,
                  identity=gmp.DARWIN_LINK if mac else gmp.name(target), version=DARWIN_ABI if mac else None,
                  inspected_ns=time.monotonic_ns(), load_metadata=hashlib.sha256(load.encode()).hexdigest(),
                  export_metadata=hashlib.sha256(symbols.encode()).hexdigest())
    for name,value in (("bad-header",load),("bad-exports",symbols),("bad-image.json",json.dumps(result))):
        with (evidence/name).open("x") as stream:
            stream.write(value)
    return before


def observed_diagnostic(target,case,app,provider,status,pid,diagnostic,required):
    """Record the exact classified error without exposing any path or diagnostic text."""
    present = case=="no-symbols"
    loader_error(target,status,present,diagnostic)
    mac = target=="macos-arm64"
    symbol = None
    if present:
        found = re.findall(r"(?:Symbol not found|undefined symbol): (_+gmp\w+)",diagnostic)
        need(len(found)==1 and found[0] in {v.partition("@")[0] for v in required}, "unrelated absent import")
        symbol = found[0]
    if mac:
        need(diagnostic.startswith("dyld["+str(pid)+"]:") and str(app) in diagnostic,
             "wrong diagnostic consumer")
        if present:
            need(str(provider) in diagnostic,"wrong provider in loader failure")
    else:
        need(str(app) in diagnostic and (present or gmp.name(target) in diagnostic),
             "wrong diagnostic subject")
    return dict(case=case,target=target,app=archives.digest(app),provider=gmp.name(target),
                private=archives.digest(provider) if present else None, status=status,pid=pid,
                stderr=hashlib.sha256(diagnostic.encode()).hexdigest(),
                reason="missing import" if present else "missing library",symbol=symbol)


def _contrast(target, root, original, changed, patchelf, evidence, required):
    """Exercise a real fallback, then remove the private provider from an exact copy."""
    mac = target == "macos-arm64"
    name = gmp.name(target)
    shipped = original / "bin/repoconductor"
    box = root / "loader"
    shutil.copytree(original / "lib", box / "lib")
    private = box / "lib" / name
    private.unlink()
    alt = box / "alt" / name
    alt.parent.mkdir()
    shutil.copyfile(changed, alt)
    alt.chmod(0o755)
    app = box / "bin/repoconductor"
    app.parent.mkdir()
    shutil.copyfile(shipped, app)
    app.chmod(0o755)
    fixture = app.with_name("fallback")
    shutil.copyfile(app, fixture)
    fixture.chmod(0o755)
    if mac:
        search = "@loader_path/../alt"
        lookup = "@rpath/" + name
        gmp.run("/usr/bin/install_name_tool", "-change", gmp.DARWIN_LINK, lookup,
                "-add_rpath", search, fixture, cwd=box)
        gmp.signature(fixture)
        metadata = _output("otool", "-l", fixture)
        need(re.findall(r"^\s*path (.+) \(offset \d+\)$", metadata, re.M) == [search]
             and re.findall(r"^\s*name (.*libgmp.*) \(offset \d+\)$", metadata, re.M) == [lookup],
             "wrong controlled Mach-O alternative")
    else:
        search = "$ORIGIN/../alt"
        need(isinstance(patchelf, Path) and patchelf.resolve(strict=True) == patchelf,
             "private patchelf required")
        gmp.run(patchelf, "--replace-needed", gmp.LINUX_LINK, name, "--set-rpath", search, fixture, cwd=box)
        metadata = _output("readelf", "-dW", fixture)
        need(re.findall(r"\((?:RUNPATH|RPATH)\).*?\[([^\]]+)\]", metadata) == [search]
             and re.findall(r"\(NEEDED\).*?\[([^\]]*libgmp[^\]]*)\]", metadata) == [name],
             "wrong controlled ELF alternative")
    need(archives.digest(fixture) != archives.digest(shipped)
         and archives.digest(alt) == archives.digest(changed), "invalid alternate fixture identity")
    alternate = Observation(evidence, target, "fallback", box, fixture, alternative=alt,
                            private=private, pristine=shipped)
    route = dict(provider=archives.digest(alt),subject=archives.digest(fixture),original=archives.digest(app),
                 lookup=lookup if mac else name, search=search, target=target,
                 load_metadata=hashlib.sha256(metadata.encode()).hexdigest(), signature="ad-hoc" if mac else None)
    if mac:
        need(darwin_symbols(_output("nm","-m",fixture),_output("nm","-m",alt))==required,
             "altered control imported a different GMP API")
    else:
        need(linux_symbols(_output("readelf","--dyn-syms","-W",fixture),
                           _output("readelf","--dyn-syms","-W",alt))==required,
             "altered control imported a different GMP API")
    hits = _exercise(box, fixture, True, alternate)

    # A valid library with the correct install name but no GMP exports.
    # This exercises actual import lookup even with lazy binding.
    flags = empty_flags(target)
    source = box / "empty.c"
    source.write_text(EMPTY_SOURCE)
    results = {}
    for case in ("missing", "no-symbols"):
        directory = box / case
        directory.mkdir()
        if case == "no-symbols":
            gmp.run("cc", *flags, source, "-o", private, cwd=box)
            if mac:
                gmp.signature(private)
            inspected = empty_image(target, source, private, evidence)
            try:
                binding(box, target)
            except ValueError as error:
                need(str(error) == "GMP symbol missing", "unexpected import rejection")
            else:
                raise ValueError("provider without GMP exports accepted")
        need(archives.digest(app) == archives.digest(shipped)
             and archives.digest(alt) == archives.digest(changed), "loader inputs changed")
        negative = Observation(evidence, target, case, directory, app, alternative=alt,
                               private=private, pristine=shipped, source=source)
        need(negative.initial["private"] == (inspected if case=="no-symbols" else None),
             "inspected provider changed before launch")
        try:
            with session(*_command(directory, app), record=negative.record) as channel:
                channel.drain()
                code = channel.child.returncode
                negative.save("observed")
                diagnostic = (directory / "trace").read_text()
                subject = observed_diagnostic(target,case,app,private,code,channel.child.pid,diagnostic,required)
        finally:
            negative.save("final")
        results[case] = {"exit": code, "diagnostic": diagnostic, "subject": subject}
    need(archives.digest(app) == archives.digest(shipped)
         and archives.digest(alt) == archives.digest(changed), "loader inputs changed")
    return {"alternative": archives.digest(alt), "control": archives.digest(fixture),
            "calls": hits, "failures": results, "route": route}


def prove(target: str, original: Path, changed: Path, relinked: Path, work: Path,
          *, evidence: Path, patchelf=None) -> dict:
    """Compare original, in-place compatible substitution and actual relink."""
    binary = original / "bin/repoconductor"
    library = original / "lib" / gmp.name(target)
    imports = binding(original, target)
    before = archives.digest(binary), archives.digest(library)
    need(before[1] != archives.digest(changed), "replacement is identical to shipped GMP")
    hits = {}
    with tempfile.TemporaryDirectory(dir=work, prefix="replacement proof ") as directory:
        root = Path(directory)
        contrast = _contrast(target, root, original, changed, patchelf, evidence, imports)
        for label, executable, provider in (("normal", binary, library),
                                            ("changed", binary, changed),
                                            ("relinked", relinked, changed)):
            tree = root / label
            app = tree / "bin/repoconductor"
            lib = tree / "lib" / library.name
            app.parent.mkdir(parents=True)
            shutil.copytree(original / "lib", lib.parent)
            lib.unlink()
            shutil.copyfile(executable, app)
            app.chmod(0o755)
            for incorrect in (None, binary):
                if incorrect:
                    shutil.copyfile(incorrect, lib)
                try:
                    binding(tree, target)
                except ValueError as error:
                    reason = "missing private program or GMP"
                    if incorrect:
                        reason = ("wrong GMP ABI or ID" if target == "macos-arm64"
                                  else "GMP bound outside the private library")
                    need(str(error) == reason, "wrong reason for rejecting GMP")
                else:
                    raise ValueError("unusable or missing GMP accepted")
                if incorrect:
                    lib.unlink()
            shutil.copyfile(provider, lib)
            lib.chmod(0o755)
            need(binding(tree, target) == imports, "relink changed required GMP API")
            observation = Observation(evidence, target, label, tree, app, private=lib,
                                      pristine=binary, proposed=provider)
            hits[label] = _exercise(tree, app, label != "normal", observation)
    need(before == (archives.digest(binary), archives.digest(library)), "shipped files changed")
    return {"contrast": contrast, "required": imports, "import_count": len(imports), "hits": hits, "original": before[0],
            "relinked": archives.digest(relinked), "library": before[1],
            "replacement": archives.digest(changed)}
