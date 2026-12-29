"""Reconcile native compiler inputs, link contributions and installed files.

The caller authenticates the source trees, retained build evidence and archive.
This module reads those files only. It does not import the notices inventory
or invoke a compiler, linker, archive utility or any program in the tree.
"""

from collections import defaultdict
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import stat
import struct

import identity
import linux_loader
import native
import record_cc
import targets
from gmp import need


GIT = "git-2.56.1"
SSH = "openssh-10.6p2"
TOY = "toybox-0.8.15"
SSL = "openssl-3.5.10"
FIDO = "libfido2-1.17.0"
CBOR = "libcbor-0.14.1"
MAC = "macos-arm64"


class SystemArchiveError(ValueError):
    """Keep the unresolved system boundary available to report-only jobs."""

    def __init__(self, target, program, link_map, system, members):
        names = ", ".join(sorted(members))
        super().__init__(f"unreviewed system archive contribution to {program}: {names}")
        self.report = dict(target=target, program=program, link_map=link_map, system=sorted(system),
                           system_members=members, status="blocked")


TOOLS = {"git", "git-http-fetch", "git-http-push", "git-remote-http", "git-sh-i18n--envsubst"}
OWNERS = {**dict.fromkeys(TOOLS, GIT), "ssh": SSH, "ssh-sk-helper": SSH, "toybox": TOY}
APPLETS = {"basename", "cat", "rm", "rmdir", "sed", "uname"}
ARCHIVES = {
    f"native/{GIT}/libgit.a": GIT, f"native/{SSH}/libssh.a": SSH,
    f"native/{SSH}/openbsd-compat/libopenbsd-compat.a": SSH,
    "crypto/lib/libcrypto.a": SSL, "fido2/lib/libfido2.a": FIDO, "cbor/lib/libcbor.a": CBOR,
}
SCRIPTS = {"git-sh-setup", "git-sh-i18n", "git-submodule", "git-merge-resolve",
           "git-merge-one-file", "git-merge-octopus"}
TEMPLATES = {"description", "info/exclude"} | {
    "hooks/" + s + ".sample" for s in ("applypatch-msg commit-msg fsmonitor-watchman post-update "
    "pre-applypatch pre-commit pre-merge-commit pre-push pre-rebase pre-receive prepare-commit-msg "
    "push-to-checkout sendemail-validate update").split()}
# generate-script.sh and templates/Makefile rewrite these four inputs.
# All remaining files must equal their respective patched or pristine bytes.
GENERATED_GIT = {
    "git-sh-i18n": "44074ba54b67b5e91410defb6d07133106a0b4776ee99e56dc801cf6b2539e8e",
    "git-sh-setup": "740265c1a6cf6fd0a2d3b3db9aa5d17ec632da392e769d9777d5da5841bd14b6",
    "hooks/pre-rebase.sample": "ad176f419eb1b1205eec45d4ee40f9851f24ae2133e64f5de75728a50c01fb11",
    "hooks/prepare-commit-msg.sample": "ec987a6afc21999023ff43379d1af062eb734f5dc5385d225fbab075950cd365",
}


def _read(path):
    need(path.resolve(strict=True) == path and stat.S_ISREG(path.lstat().st_mode),
         f"linked or non-regular input {path.name}")
    return path.read_bytes()


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _file(path):
    return _sha(_read(path))


def _json(path):
    return json.loads(_read(path), object_pairs_hook=identity._object)


def _path(base, word, boundary):
    path = Path(os.path.normpath(base / word))
    need(path.is_relative_to(boundary), "build evidence escapes owner")
    return path


def _members(data):
    """Regular ar archives, including BSD extended names and GNU string tables.

    A basename is not a key. The archive path, ordinal and member bytes are
    needed even in Git's one libgit.a (fsck.o and tree.o each occur twice).
    """
    need(data.startswith(b"!<arch>\n"), "invalid or thin archive")
    at, names, count = 8, None, 0
    while at < len(data):
        header = data[at:at + 60]
        need(len(header) == 60 and header[58:] == b"`\n" and header[48:58].strip().isdigit(), "bad ar header")
        name, size = header[:16].rstrip(), int(header[48:58])
        body = data[at + 60:at + 60 + size]
        at += 60 + size + size % 2
        need(len(body) == size and at <= len(data), "truncated archive member")
        if name == b"//":
            need(names is None, "duplicate ar string table")
            names = body
            continue
        if name in (b"/", b"/SYM64/"):
            continue
        if name.startswith(b"#1/"):
            length = int(name[3:])
            need(0 < length < size, "bad ar extended name")
            name, body = body[:length].rstrip(b"\0"), body[length:]
        elif name.startswith(b"/"):
            offset = int(name[1:])
            need(names is not None and 0 <= offset < len(names)
                 and (not offset or names[offset-1:offset] == b"\n"), "bad ar name reference")
            name, sep, _ = names[offset:].partition(b"/\n")
            need(sep, "unterminated ar name")
        else:
            name = name.removesuffix(b"/")
        if name in (b"__.SYMDEF", b"__.SYMDEF SORTED", b"__.SYMDEF_64", b"__.SYMDEF_64 SORTED"):
            continue
        need(body and re.fullmatch(rb"[\w.+-]+\.(?:o|os|so|obj)", name), "unexpected archive member")
        count += 1
        yield count, name.decode("ascii"), _sha(body)
    need(count, "empty archive")


def _darwin(data, program):
    table, sep, more = data.partition(b"# Sections:\n")
    header = table.decode().splitlines()
    name = "generated/unstripped/toybox" if program == "toybox" else program
    need(sep and header[:3] == ["# Path: " + name, "# Arch: arm64", "# Object files:"],
         "wrong Apple link map")
    rows = []
    for i, line in enumerate(header[3:]):
        match = re.fullmatch(r"\[ *(\d+)\] (.+)", line)
        need(match and int(match[1]) == i, "ambiguous link-map ordinal")
        rows.append((match[2], set()))
    _, sep, symbols = more.partition(b"# Symbols:\n")
    need(sep and rows and rows[0][0] == "linker synthesized", "missing linker evidence")
    live = symbols.split(b"# Dead Stripped Symbols:", 1)[0]
    for size, index, label in re.findall(rb"^0x[\da-fA-F]+\s+0x([\da-fA-F]+)\s+\[ *(\d+)\] ([^\n]*)", live, re.M):
        need(int(index) < len(rows), "unknown contributing object")
        if int(size, 16):
            rows[int(index)][1].add(label)
    need(any(symbols for _, symbols in rows[1:]), "no live Apple objects")
    return rows[1:]


def _gnu(data):
    """Use surviving input sections, not the initial archive search list."""
    pre, sep, body = data.partition(b"Linker script and memory map\n")
    need(sep and b"Linker script and memory map" not in body, "wrong GNU link map")
    inputs = {}
    member = rb"[^\s()]+\.a\([^\s()]+\)"
    for item in re.findall(rb"^(" + member + rb")(?:\s|$)", pre, re.M):
        inputs[item] = set()
    loads = re.findall(rb"^LOAD (\S+)[ \t]*$", body, re.M)
    need(loads and len(loads) == len(re.findall(rb"^LOAD\b", body, re.M)), "bad linker LOAD")
    for name in loads:
        inputs.setdefault(name, set())
    # GNU ld wraps a long input section name onto its own line.
    section = rb"^ (\.[^\s]+)[ \t]*(?:\n[ \t]+)?0x[\da-f]+[ \t]+0x([\da-f]+)[ \t]+(\S+)[ \t]*$"
    for row in re.finditer(section, body, re.M):
        kind, size, token = row.groups()
        if token.endswith(b")") and re.fullmatch(member, token):
            inputs.setdefault(token, set())
        if token.endswith((b".o", b".os", b".obj", b".so")):
            need(token in inputs, "unaccounted contributing object")
        if token in inputs and int(size, 16) and not kind.startswith((b".debug", b".comment", b".note")):
            inputs[token].add(kind)
            if token.endswith((b"libgit.a(tree.o)", b"libgit.a(fsck.o)")):
                # GNU ld repeats the same *printed* member name for two
                # owners. Retain the public definitions after its section.
                for line in body[row.end():row.end()+65536].splitlines()[1:]:
                    match = re.fullmatch(rb"\s+0x[0-9a-f]+\s+(\w+)", line)
                    if not match:
                        break
                    inputs[token].add(match[1])
    need(any(inputs.values()), "no live GNU objects")
    return [(path.decode(), flags) for path, flags in inputs.items()]


def _code(data, mac):
    """Compare actual instructions across strip and patchelf transformations."""
    regions = {}
    if mac:
        need(data.startswith(b"\xcf\xfa\xed\xfe"), "wrong Mach-O file")
        at = 32
        for _ in range(struct.unpack_from("<I", data, 16)[0]):
            tag, length = struct.unpack_from("<II", data, at)
            need(length >= 8 and at + length <= len(data), "invalid load command")
            if tag == 0x19:
                for i in range(struct.unpack_from("<I", data, at + 64)[0]):
                    name, seg, _, size, offset = struct.unpack_from("<16s16sQQI", data, at + 72 + 80 * i)
                    if seg.rstrip(b"\0") == b"__TEXT" and name.rstrip(b"\0") == b"__text":
                        need("text" not in regions and size and offset + size <= len(data), "bad text")
                        regions["text"] = _sha(data[offset:offset+size])
            at += length
    else:
        need(data.startswith(b"\x7fELF\x02\x01"), "wrong ELF file")
        start, = struct.unpack_from("<Q", data, 40)
        width, count, strings = struct.unpack_from("<HHH", data, 58)
        need(width == 64 and 0 < strings < count and start + width * count <= len(data), "bad ELF sections")
        names, length = struct.unpack_from("<QQ", data, start + strings * width + 24)
        for i in range(count):
            ix, kind, flags, _, offset, size = struct.unpack_from("<II4Q", data, start + i * width)
            if not (flags & 4 and size):
                continue
            name = data[names + ix:data.index(0, names + ix, names + length)].decode()
            need(name not in regions and kind == 1 and offset + size <= len(data), "bad executable section")
            regions[name] = _sha(data[offset:offset+size])
        need(".text" in regions, "missing ELF instructions")
    need(regions, "missing instructions")
    return regions


def _scripts(root, tree):
    pristine, work = root / "pristine" / GIT, root / "native" / GIT
    templates = tree / "share/git-core/templates"
    need({str(p.relative_to(templates)) for p in templates.rglob("*") if not p.is_dir()} == TEMPLATES,
         "wrong installed template set")
    output = {}
    for name in sorted(SCRIPTS | TEMPLATES):
        if name in SCRIPTS:
            original, generated, path = name + ".sh", work / name, identity.CORE + name
            generator = "tools/generate-script.sh"
        else:
            original = "templates/" + name
            generated, path = work / "templates/blt" / name, "share/git-core/templates/" + name
            generator = "templates/Makefile"
        before, transformed = _file(pristine / original), _file(work / original)
        if name in TEMPLATES:
            need(before == transformed, "modified template input")
        actual = _file(tree / path)
        need(_file(generated) == actual == GENERATED_GIT.get(name, transformed),
             f"unaccounted script or template transformation {name}")
        need(_file(work / generator) == _file(pristine / generator), "changed Git generator")
        output[path] = dict(source=f"{GIT}/{original}", before=before, transformed=transformed,
                            generator=generator, generator_sha256=_file(work / generator), sha256=actual)
    return output


LINUX = {
    "libz.so.1": "zlib-1.4", "libexpat.so.1": "expat-2.11.0", "libgmp.so.10": "gmp-6.3.0",
    "libffi.so.8": "libffi-3.8.3", "libnettle.so.8": "nettle-3.10.2", "libhogweed.so.6": "nettle-3.10.2",
    "libtasn1.so.6": "libtasn1-4.21.0", "libunistring.so.5": "libunistring-1.4.2",
    "libidn2.so.0": "rc-idn", "libpsl.so.5": "libpsl-0.23.3", "libnghttp2.so.14": "nghttp2-1.71.0",
    "libudev.so.1": "eudev-3.3.2", "libkeyutils.so.1": "keyutils-1.6.3",
    "libp11-kit.so.0": "p11-kit-0.26.5", "libgnutls.so.30": "gnutls-3.8.14",
    "libcurl.so.4": "curl-8.24.0", **dict.fromkeys(("libgssapi_krb5.so.2", "libkrb5.so.3",
        "libkrb5support.so.0", "libk5crypto.so.3", "libcom_err.so.3", "spake.so"), "krb5-1.22.3"),
}
GENERATORS = {
    GIT: {"command-list.h": "tools/generate-cmdlist.sh", "config-list.h": "tools/generate-configlist.sh",
          "hook-list.h": "tools/generate-hooklist.sh", "version-def.h": "GIT-VERSION-GEN"},
    SSH: {"config.h": "config.h.in", **{"openbsd-compat/include/" + name: "configure" for name in
          ("endian.h", "glob.h", "netgroup.h", "sys/queue.h", "sys/tree.h")}},
    CBOR: {"out/src/cbor/cbor_export.h": "src/CMakeLists.txt",
           "out/cbor/configuration.h": "src/cbor/configuration.h.in"},
    TOY: {"generated/" + s + ".h": "scripts/make.sh" for s in
          ("config", "flags", "globals", "help", "newtoys", "tags")},
}


def _deps(data):
    # -MP adds phony rules after the actual one.
    line = data.decode().replace("\\\n", " ").splitlines()
    need(line and ": " in line[0] and all(not row.strip() or row.rstrip().endswith(":") for row in line[1:]),
         "malformed dependency file")
    _, deps = line[0].split(": ", 1)
    need(deps.strip() and "$" not in deps and "\\" not in deps, "ambiguous compiler inputs")
    return deps.split()


def _krb_change(key, original, current):
    if key.endswith("plugins.c"):
        before = b"    if (!err) {\n        err = krb5int_plugin_file_handle_array_init (&h);"
        start = original.index(before)
        delta = len(current) - len(original)
        need(delta == 780 and current[:start] + current[start+delta:] == original
             and _sha(current[start:start+delta]) ==
             "408b6d695e68501c7324191d13bbda4ef73be04c32aba2effede8b4688a8c439", "wrong plugin patch")
    else:
        folder = b"libkrb5" if key.endswith("locate_kdc.c") else b"authdata"
        old = b'LIBDIR "/krb5/plugins/' + folder + b'"'
        need(original.count(old) == (2 if folder == b"libkrb5" else 1)
             and original.replace(old, b'"$ORIGIN/krb5/plugins/' + folder + b'"') == current,
             "wrong Kerberos directory patch")


class Evidence:
    def __init__(self, root, target):
        self.root, self.target = root, target
        self.mac = target == MAC
        self.build = root / "native"
        self.pristine = root / "pristine"
        self.sources, self.units, self.archives = {}, {}, {}
        self.commands, self.links, self.archive_index = defaultdict(list), [], {}
        self.headers, self.snapshots, self.input_hashes = {}, {}, {}
        self.changes = native.changes()
        for path, spec in self.changes.items():
            need(_file(self.pristine / path) == spec["before"] and _file(self.build / path) == spec["after"],
                 "unreviewed native source modification")
        for entry in (root / "maps/cc").iterdir():
            record = entry / "command.json"
            command = _json(record)
            need(command["target"] == target, "foreign compilation record")
            if command["status"]:
                continue  # Failed configure attempts cannot witness an output.
            cwd = _path(self.build, command["cwd"], self.build)
            obj = _path(cwd, command["output"], self.build)
            need(record_cc.classify(command["argv"], command["cwd"], self.mac)
                 == (command["kind"], command["output"], command["source"]), "command does not match output")
            if command["kind"] == "object":
                dep = entry / "inputs.d" if "inputs.d" in command else None
                need(not dep or _file(dep) == command["inputs.d"], "modified dependency record")
                source = _path(cwd, command["source"], self.build)
                if source.parent == self.build / GIT and source.name in ("git.c", "exec-cmd.c", "connect.c"):
                    need({"-DNO_OPENSSL", "-DRUNTIME_PREFIX", "-DSHA1_DC", "-DSHA256_BLK", "-DNO_GETTEXT"}
                         <= set(command["argv"]), "incorrect Git feature flags")
                token = _file(record)
                self.snapshots[token] = command["inputs"]
                self.commands[obj].append((command["sha256"], cwd, source, dep, token))
            else:
                link = entry / "link.map"
                need(command["kind"] in ("program", "shared") and _file(link) == command["link.map"],
                     "invalid final link record")
                self.links.append((obj, command["sha256"], cwd, link, _file(record)))
        self.openssl()
        for pkg in (FIDO, CBOR):
            folder = self.build / pkg / "out"
            for record in _json(folder / "compile_commands.json"):
                obj = _path(folder, record["output"], folder)
                cwd = _path(folder, record["directory"], folder)
                source = _path(cwd, record["file"], self.build / pkg)
                argv = shlex.split(record["command"])
                need("-c" in argv and "-o" in argv and str(source) in
                     {os.path.normpath(cwd / s) for s in argv if s.endswith(".c")}
                     and _path(cwd, argv[argv.index("-o") + 1], folder) == obj, "CMake object/source mismatch")
                self.commands[obj].append((_file(obj), cwd, source, Path(str(obj) + ".d"),
                                           _sha(identity.encode(record))))
        self.compiled = defaultdict(lambda: defaultdict(set))
        for obj, builds in self.commands.items():
            owner = obj.relative_to(self.build).parts[0]
            for sha, *_ in builds:
                self.compiled[owner][obj.name, sha].add(obj)

    def snapshot(self, path):
        if path not in self.input_hashes:
            real = path.resolve(strict=True)
            need(real.is_relative_to(self.root), "compiler input escapes the build")
            self.input_hashes[path] = _file(real)
        return self.input_hashes[path]

    def openssl(self):
        folder = self.build / SSL
        # Read Configure's emitted data. Do not execute configdata.pm.
        config = _read(folder / "configdata.pm")
        pairs = re.findall(r'^        "([^"]+)" => \[\n            "([^"]+)"', config.decode(), re.M)
        self.perlasm = {k: v for k, v in pairs if v.endswith((".in", ".pl"))}
        sources = {k: v for k, v in pairs if k.endswith(".o") and v.endswith((".c", ".S", ".s"))}
        make = _read(folder / "Makefile")
        for obj in folder.rglob("*.o"):
            key = str(obj.relative_to(folder))
            if key not in sources:
                continue
            src = sources[key]
            need(key.encode() in make and src.encode() in make, "missing OpenSSL build rule")
            dep = obj.with_suffix(".d")
            if not dep.exists():
                need(src.endswith((".S", ".s")) and src in self.perlasm, "untraced OpenSSL input")
                dep = None
            self.commands[obj].append((_file(obj), folder, _path(folder, src, folder), dep, _sha(config)))

    def _installed_header(self, path):
        if path not in self.headers:
            owner, kind, rel = path.relative_to(self.root).as_posix().split("/", 2)
            need(kind == "include", "unqualified private header")
            if owner == "prefix" and not self.mac:
                possible = (candidate for pkg in set(LINUX.values())
                            for candidate in (self.build / pkg).rglob(path.name))
            else:
                pkg = {"crypto": SSL, "cbor": CBOR, "fido2": FIDO}.get(owner)
                need(pkg, "unexpected header provider")
                possible = (self.build / pkg / suffix / rel for suffix in ("include", "src", "out", "out/src"))
            digest = _file(path)
            candidates = {p.resolve() for p in possible if p.is_file() and p.resolve().is_relative_to(self.build)
                          and _file(p.resolve()) == digest}
            need(len(candidates) == 1, f"ambiguous or missing installed header origin {path.name}")
            self.headers[path] = candidates.pop()
        return self.headers[path]

    def input(self, path):
        if not path.is_relative_to(self.root):
            allowed = (r"/(?:Library/Developer/CommandLineTools|Applications/Xcode[^/]*/Contents/Developer)/"
                       r".*?/(?:include|Headers)/.*" if self.mac else r"/usr/(?:include|lib/gcc)/.*")
            need(re.fullmatch(allowed, str(path)), f"unreviewed host input {path.name}")
            return str(path)
        if not path.is_relative_to(self.build):
            path = self._installed_header(path)
        path = path.resolve(strict=True)
        need(path.is_relative_to(self.build), "header escapes build tree")
        key = str(path.relative_to(self.build))
        if key in self.sources:
            return key
        pkg, rel = key.split("/", 1)
        need(pkg in (GIT, TOY, SSH, SSL, FIDO, CBOR) or (not self.mac and pkg in LINUX.values()),
             "unreviewed native source owner")
        original = self.pristine / key
        sha = _file(path)
        if original.is_file():
            before = _file(original)
            if before != sha and key not in self.changes:
                need(not self.mac and key in {
                    "krb5-1.22.3/src/lib/krb5/os/locate_kdc.c", "krb5-1.22.3/src/lib/krb5/krb/authdata.c",
                    "krb5-1.22.3/src/util/support/plugins.c"},
                    f"unreviewed source change {key}")
                _krb_change(key, _read(original), _read(path))
            row = {"pristine": before}
        else:
            generator = self.perlasm.get(rel) if pkg == SSL else GENERATORS.get(pkg, {}).get(rel)
            if generator:
                source = _path(self.pristine / pkg, generator, self.pristine / pkg)
                need(_file(source) == _file(self.build / pkg / generator), "changed generator")
                row = dict(generator=f"{pkg}/{generator}", generator_sha256=_file(source))
                if pkg == SSL and rel.endswith((".S", ".s")):
                    translator = "crypto/perlasm/" + ("x86_64-xlate.pl" if self.target == "linux-x64"
                                                       else "arm-xlate.pl")
                    need(_file(self.pristine / SSL / translator) == _file(self.build / SSL / translator),
                         "changed OpenSSL assembly translator")
                    row.update(translator=translator, translator_sha256=_file(self.build / SSL / translator))
            else:
                need(not self.mac and pkg in LINUX.values(), f"unreviewed generated input {key}")
                row = self.linux_generated(pkg, rel, path)
        self.sources[key] = dict(row, sha256=sha)
        return key

    def members(self, path, owner, member, symbols):
        rel = str(path.relative_to(self.root))
        if rel not in self.archives:
            data = _read(path)
            self.archives[rel] = _sha(data)
            if owner == SSL:
                need(self.archives[rel] == _file(self.build / SSL / "libcrypto.a"),
                     "libcrypto differs from the native archive")
            if owner in (CBOR, FIDO):
                # CMake may regenerate the symbol index at install time.
                original = self.build / owner / "out/src" / path.name
                need(list(_members(_read(original))) == list(_members(data)), "CMake archive members changed")
            groups = defaultdict(list)
            for number, name, sha in _members(data):
                groups[name].append((number, sha))
            self.archive_index[rel] = groups
        candidates = self.archive_index[rel].get(member, [])
        need(candidates, "missing static member")
        # A match must be in the actual archive and in this owner's build.
        index = self.compiled[owner]
        matched = []
        for number, sha in candidates:
            paths = index.get((member, sha), set())
            need(len(paths) == 1, f"untraceable or ambiguous {rel}({member})")
            obj, = paths
            if len(candidates) > 1:
                marker = {"fsck.o": "list_config_fsck_msg_ids", "tree.o": "read_tree_at",
                          "reftable/tree.o": "tree_search", "reftable/fsck.o": "reftable_fsck_check"}
                key = str(obj.relative_to(self.build / owner))
                need(owner == GIT and key in marker, "ambiguous archive member")
                if not {marker[key].encode(), ("_" + marker[key]).encode()} & symbols:
                    continue
            matched.append((obj, number))
        need(matched and (not self.mac or len(matched) == 1), "missing archive member discriminator")
        return matched

    def link(self, source, program, owner):
        digest = _file(source)
        links = [(cwd, path, command) for out, sha, cwd, path, command in self.links
                 if out.is_relative_to(self.build / owner) and sha == digest]
        need(len(links) == 1, f"missing or ambiguous native linker record {program}")
        cwd, path, command = links[0]
        data = _read(path)
        if program in OWNERS:
            need(_read(self.root / "maps" / (program + ".map")) == data, "final link map mismatch")
        rows = _darwin(data, program) if self.mac else _gnu(data)
        objects, system, used = {}, [], set()
        if not self.mac:
            system = _system_inputs(rows, self.root, cwd, program, self.target, _sha(data))
        for name, symbols in rows:
            if self.mac and name.endswith(".tbd"):
                need(_sdk(name), "unreviewed SDK stub")
                system.append(name.partition(".sdk/")[2])
                continue
            item = re.fullmatch(r"(.+\.a)\(([^()]+)\)", name)
            link = Path(os.path.normpath(cwd / (item[1] if item else name)))
            if not self.mac and not link.is_relative_to(self.root):
                continue  # Validated before processing any private objects.
            need(link.is_relative_to(self.root), "link input outside native build")
            rel = str(link.relative_to(self.root))
            if not self.mac and link.is_relative_to(self.root / "prefix/lib"):
                need(re.fullmatch(r"lib[\w+-]+\.so(?:\.\d+)*", link.name)
                     and link.resolve(strict=True).is_relative_to(self.root / "prefix/lib"),
                     "unreviewed private linkage")
                continue
            if item or link.suffix == ".a":
                package = ARCHIVES.get(rel)
                if package is None:
                    need(owner in LINUX.values() and owner != "rc-idn" and
                         link.is_relative_to(self.build / owner), f"unexpected static archive {rel}")
                    package = owner
                _allowed(program, owner, package)
                if not item:
                    _read(link)
                    continue
                selected = self.members(link, package, item[2], symbols)
            else:
                need(link.is_relative_to(self.build / owner), f"foreign link object {rel}")
                selected, package = [(link, None)], owner
            for obj, ordinal in selected:
                key = self.unit(obj, package)
                need(key not in objects, "duplicate qualified link object")
                objects[key] = dict(live=bool(symbols), archive=rel if ordinal else None,
                                    member=ordinal, evidence=_sha(b"\n".join(sorted(symbols))))
                if symbols:
                    used.add(self.units[key]["source"])
        need(used, "no live private objects")
        _boundaries(program, used, self.mac)
        return dict(link_map=_sha(data), linker_command=command, objects=objects, system=sorted(system))

    def linux_generated(self, pkg, rel, path):
        if pkg == "rc-idn":
            import idn
            if rel == "config.h":
                need(_read(path) == idn.CONFIG, "unreviewed libidn2 configuration")
            else:
                original = self.pristine / "libidn2-2.3.8/lib" / rel
                data = _read(original)
                need(_read(path) == (idn.version_change(data) if rel == "version.c" else data),
                     "unreviewed IDN source")
            return dict(recipe="idn.py", evidence=_file(path.parent / "inputs.json"))
        build = self.build / pkg
        recipes = [p for p in ("config.status", "Makefile", "src/config.status", "build/build.ninja")
                   if (build / p).is_file()]
        need(recipes and any(path.name.encode() in _read(build / p) for p in recipes)
             and path.suffix in (".h", ".inc", ".S", ".s", ".c"), f"unknown generation rule {pkg}/{rel}")
        return dict(rules={p: _file(build / p) for p in recipes})

    def unit(self, obj, owner):
        key = str(obj.relative_to(self.build))
        need(obj.is_relative_to(self.build / owner), "object outside claimed package")
        if key not in self.units:
            sha = _file(obj)
            records = {(cwd, src, dep and _file(dep)): (dep, command)
                       for digest, cwd, src, dep, command in self.commands.get(obj, ()) if digest == sha}
            need(len(records) == 1, f"missing or ambiguous compilation for {key}")
            (cwd, source, _), (dep, command) = next(iter(records.items()))
            need(source.is_relative_to(self.build / owner), "foreign compilation input")
            if dep:
                inputs = {Path(os.path.normpath(cwd / token)) for token in _deps(_read(dep))}
                need(source in inputs, f"missing translation unit in {key} dependencies")
            else:
                need(source.suffix in (".S", ".s", ".asm"), "missing compiler header evidence")
                inputs = {source}
            if command in self.snapshots:
                paths = {str(p.relative_to(self.root)): self.snapshot(p)
                         for p in inputs if p.is_relative_to(self.root)}
                need(paths == self.snapshots[command], f"compiler inputs changed for {key}")
            self.units[key] = dict(sha256=sha, source=self.input(source), command=command,
                                   dependencies=sorted({self.input(p) for p in inputs if p != source}),
                                   depfile=_file(dep) if dep else None)
        return key


def _sdk(name):
    base, _, suffix = name.partition(".sdk/")
    return (".." not in Path(name).parts and re.fullmatch(
        r"/(?:Library/Developer/CommandLineTools|Applications/Xcode[^/]*/Contents/Developer)/"
        r"(?:Platforms/MacOSX.platform/Developer/)?SDKs/MacOSX[\d.]*", base) and re.fullmatch(
        r"(?:System/Library/Frameworks/.*|usr/lib/(?:system/)?\w+)\.tbd", suffix) and Path(name).stem in
        {"CoreServices", "CoreFoundation", "IOKit", "FSEvents", "libSystem", "libiconv", "libkrb5",
         "libz", "libexpat", "libcurl", "libm", "libresolv", "libutil", "libcompiler_rt", "libdyld",
         "libcommonCrypto", "libdispatch", "libsystem_asl", "libsystem_c", "libsystem_info",
         "libsystem_kernel", "libsystem_malloc", "libsystem_platform", "libsystem_pthread", "libsystem_m"})


def _system(path):
    return (str(path).startswith(("/lib/", "/lib64/", "/usr/lib/")) and re.fullmatch(
        r"(?:(?:S?crt1|crti|crtn|crtbeginS|crtendS)\.o|"
        r"(?:lib(?:c|c_nonshared|gcc|gcc_s|m|mvec|dl|pthread|resolv|util|rt)|ld-linux-[\w-]+)"
        r"\.(?:a|so(?:\.\d+)*))", path.name))


def _system_inputs(rows, root, cwd, program, target, digest):
    system, archives = [], {}
    for token, symbols in rows:
        item = re.fullmatch(r"(.+\.a)\(([^()]+)\)", token)
        path = Path(os.path.normpath(cwd / (item[1] if item else token)))
        if path.is_relative_to(root):
            continue
        need(_system(path) and re.fullmatch(r"/[\w+./-]+", str(path)), "unexpected system link input")
        if item:
            need(re.fullmatch(r"[\w.+-]+", item[2]), "malformed system archive member")
            qualified = f"{path}({item[2]})"
            archives[qualified] = sorted(s.decode("ascii") for s in symbols)
        else:
            system.append(str(path))
    if archives:
        # An archive search (LOAD) alone adds no code. A selected member
        # needs separate review, even if it has no named live section.
        raise SystemArchiveError(target, program, digest, system, archives)
    return system


def _allowed(program, owner, package):
    permitted = {owner}
    if program in ("ssh", "ssh-sk-helper"):
        permitted.add(SSL)
    if program == "ssh-sk-helper":
        permitted.update((FIDO, CBOR))
    need(package in permitted, f"foreign archive linked into {program}")


def _boundaries(program, used, mac):
    def contains(pkg, files):
        need({pkg + "/" + s for s in files.split()} <= used, f"missing {pkg} contribution to {program}")

    if program in TOOLS:
        contains(GIT, "common-main.c exec-cmd.c connect.c xdiff/xhistogram.c sha1dc/sha1.c sha1dc/ubc_check.c "
                 "sha256/block/sha256.c ewah/ewah_bitmap.c reftable/tree.c reftable/fsck.c fsck.c tree.c utf8.c")
        contains(GIT, {"git": "git.c versioncmp.c builtin/fetch.c builtin/pull.c",
                       "git-remote-http": "remote-curl.c http.c http-walker.c",
                       "git-http-fetch": "http-fetch.c http.c http-walker.c",
                       "git-http-push": "http-push.c http.c",
                       "git-sh-i18n--envsubst": "sh-i18n--envsubst.c"}[program])
    elif program in ("ssh", "ssh-sk-helper"):
        contains(SSL, "crypto/init.c crypto/evp/digest.c crypto/evp/p_lib.c")
        need(any(s.startswith(SSL + "/") and s.endswith((".S", ".s")) for s in used),
             "no selected crypto assembly")
        contains(SSH, "libcrux-mlkem-mldsa.c")
        if program == "ssh":
            contains(SSH, "ssh.c ssh-sk-client.c ssh-pkcs11.c umac.c umac128.c gss-genr.c")
        else:
            contains(SSH, "ssh-sk-helper.c ssh-sk.c sk-usbhid.c")
            contains(CBOR, "src/cbor.c")
            contains(FIDO, "src/hid_osx.c" if mac else "src/hid_linux.c src/nfc_linux.c")
    elif program == "toybox":
        contains(TOY, "main.c lib/lib.c")
        need({p for p in used if "/toys/" in p} == {f"{TOY}/toys/posix/{n}.c" for n in APPLETS},
             "unreviewed Toybox applet selection")
    else:
        owner = LINUX[program]
        for key in {"libcurl.so.4": ("lib/vtls/gtls.c", "lib/vtls/vtls.c"),
                    "libudev.so.1": ("src/libudev/libudev-enumerate.c",),
                    "libidn2.so.0": ("lookup.c", "version.c", "tr46map.c"),
                    "libpsl.so.5": ("src/psl.c",), "libkeyutils.so.1": ("keyutils.c",)}.get(program, ()):
            contains(owner, key)


def _programs(evidence, tree):
    config = _read(evidence.build / TOY / ".config").decode().splitlines()
    enabled = {s[7:-2].lower() for s in config if s.startswith("CONFIG_") and s.endswith("=y")}
    need({s for s in enabled if not s.startswith("toybox_")} == APPLETS | {"toybox"},
         "unexpected Toybox configuration")
    native.ssh_features(_read(evidence.build / SSH / "config.h").decode().splitlines())
    output = {}
    for program, pkg in sorted(OWNERS.items()):
        work = evidence.build / pkg
        binary = work / program
        linked = work / "generated/unstripped/toybox" if program == "toybox" else binary
        report = evidence.link(linked, program, pkg)
        code = _code(_read(linked), evidence.mac)
        need(_code(_read(binary), evidence.mac) == code, "unexpected stripping changes")
        before = _file(binary)
        if pkg == GIT:
            names = [identity.CORE + program]
            if program == "git":
                names.extend(identity.CORE + "git-" + n for n in ("receive-pack", "upload-archive", "upload-pack"))
            if program == "git-remote-http":
                names.extend(identity.CORE + "git-remote-" + n for n in ("https", "ftp", "ftps"))
        else:
            names = [("libexec/ssh/" if pkg == SSH else "libexec/") + program]
        installed = {}
        for name in names:
            raw = _read(tree / name)
            targets.check_header(tree / name, evidence.target)
            if evidence.mac:
                need(_sha(raw) == before, "program differs from native build")
            else:
                need(_file(evidence.root / "unbound" / name) == before and _code(raw, False) == code,
                     "unaccounted ELF transformation")
            installed[name] = _sha(raw)
        need(len(set(installed.values())) == 1, "inconsistent installed aliases")
        report.update(linked=_file(linked), built=before, code=code, installed=installed)
        output[program] = report
    names = {path for info in output.values() for path in info["installed"]}
    need(names == set(identity.BINARIES) - {"bin/repoconductor"}, "unmapped release executable")
    return output


def _selection(evidence, live):
    """Keep distinct evidence for direct inputs, generators and exclusions.

    An unreferenced path is not a claim that no bytes derived from a tool
    or a copied table could survive. Keep the independent source survey.
    """
    selected = {path for obj in live for path in
                (evidence.units[obj]["source"], *evidence.units[obj]["dependencies"])}
    need({GIT + "/unicode-width.h", GIT + "/list.h", SSH + "/libcrux_internal.h",
          SSH + "/config.h", TOY + "/generated/config.h"} <= selected, "missing contributing header")
    excluded = (GIT + "/t/", GIT + "/contrib/", SSH + "/regress/", SSH + "/ssh-keysign.c",
                SSH + "/ssh-pkcs11-client.c", SSL + "/test/", SSL + "/external/perl/", FIDO + "/examples/",
                "gnutls-3.8.14/doc/", "nghttp2-1.71.0/third-party/mruby/", "nghttp2-1.71.0/tests/",
                "zlib-1.4/contrib/", "libidn2-2.3.8/gl/")
    need(not any(s.startswith(excluded) for s in selected), "source-only code linked")
    surveyed = {"git": {GIT + "/" + s for s in (
        "compat/obstack.c", "compat/regex/regcomp.c", "sha1dc/sha1.c", "xdiff/xhistogram.c",
        "reftable/tree.c", "reftable/fsck.c", "versioncmp.c", "sh-i18n--envsubst.c")},
        "ssh": {SSH + "/" + s for s in ("ssh-keysign.c", "ssh-pkcs11-client.c", "umac.c", "umac128.c",
                "ssh-pkcs11.c", "ssh-sk-client.c", "libcrux-mlkem-mldsa.c", "libcrux_internal.h")},
        "fido": {FIDO + "/src/" + s for s in ("hid_osx.c", "hid_linux.c", "nfc_linux.c")}}
    return {key: {path: dict(direct=path in selected, sha256=_file(evidence.pristine / path))
                  for path in sorted(paths)} for key, paths in surveyed.items()}


def verify(root: Path, tree: Path, target: str) -> dict:
    """Return private, path-qualified inclusion evidence for both inspections."""
    need(target in targets.TARGETS and all(path.resolve(strict=True) == path and path.is_dir()
         for path in (root, tree)), "expected native build evidence and a verified tree")
    evidence = Evidence(root, target)
    scripts = _scripts(root, tree)
    programs = _programs(evidence, tree)
    libraries = {}
    if not evidence.mac:
        need(set(LINUX) == linux_loader.PRIVATE | {"spake.so"}, "unmapped Linux library")
        for name, owner in sorted(LINUX.items()):
            rel = linux_loader.SPAKE if name == "spake.so" else "lib/" + name
            source = linux_loader._source(root / "prefix", rel)
            report = evidence.link(source, name, owner)
            code = _code(_read(source), False)
            need(_code(_read(tree / rel), False) == code, "modified private library instructions")
            report.update(owner=owner, code=code, built=_file(source), installed=_file(tree / rel))
            libraries[rel] = report
    live = {k for report in (*programs.values(), *libraries.values())
            for k, item in report["objects"].items() if item["live"]}
    selection = _selection(evidence, live)
    excluded = sorted(str(obj.relative_to(evidence.build)) for obj in evidence.commands
                      if str(obj.relative_to(evidence.build)) not in live)
    headers = {str(path.relative_to(root)): str(origin.relative_to(evidence.build))
               for path, origin in evidence.headers.items()}
    build_files = {rel: _file(evidence.build / rel) for rel in (
        GIT + "/GIT-BUILD-OPTIONS", GIT + "/GIT-CFLAGS", GIT + "/Makefile", TOY + "/.config",
        TOY + "/generated/build.sh", SSH + "/Makefile", SSH + "/config.h", SSL + "/configdata.pm",
        SSL + "/Makefile", CBOR + "/out/compile_commands.json", FIDO + "/out/compile_commands.json")}
    return dict(target=target, programs=programs, libraries=libraries, scripts=scripts,
                build_files=build_files, installed_headers=headers, selection=selection,
                archives=evidence.archives, sources=evidence.sources, units=evidence.units, not_live=excluded)
