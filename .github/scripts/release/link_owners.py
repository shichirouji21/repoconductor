"""Join unix and process link records to individual members of the boot archives.

The linker prints a basename even when the archive has many objects of that
name. Keep the order and inspect the definitions of every occurrence. The
caller independently checks the plan, archive hashes, listing order, module
registrations and the complete map and executable.
"""

from bisect import bisect_right
from collections import Counter, defaultdict
import hashlib
import re
import struct

import map_evidence


MAC = "macos-arm64"
PACKAGES = ("unix", "process")
CPUS = {"linux-x64": 62, "linux-arm64": 183}
C = {
    ("unix", "HsUnix.o"): {"__hscore_readdir", "__hscore_d_name", "__hsunix_clocks_per_second"},
    ("unix", "execvpe.o"): {"__hsunix_execvpe"},
    ("process", "runProcess.o"): {"runInteractiveProcess", "terminateProcess", "waitForProcess"},
    ("process", "fork_exec.o"): {"do_spawn_fork"},
    ("process", "posix_spawn.o"): {"do_spawn_posix"},
    ("process", "find_executable.o"): {"find_executable"},
}
RTLD = {"__hsunix_rtldNext", "__hsunix_rtldDefault"}
BLOCKED = re.compile(rb"DynamicLinker|GModule|CommunicationHandle|simdutf|validate(?:zi|\.)simd|"
                     rb"_hs_text_is_valid_utf8|SystemziPosix(?:ziByteString)?(?:_|ZC|\b)|"
                     rb"System\.Posix(?:\.ByteString)?(?![\w.])", re.I)
QUALIFIED = re.compile(rb"(?:unix|process)zm")
LABEL = re.compile(r"[a-zA-Z0-9_.$+-]{1,512}")
MEMBER = re.compile(r"[a-zA-Z0-9_]+\.o")
LIMIT = 64 << 20


def _need(ok, error):
    if not ok:
        raise ValueError(error)


def _number(value, maximum):
    return type(value) is int and 0 <= value <= maximum


def _label(text):
    return type(text) is str and LABEL.fullmatch(text) and not map_evidence.PRIVATE.search(text.encode())


def _fields(row, keys):
    _need(type(row) is dict and row.keys() == set(keys.split()), "invalid archive observation")


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _extent(data, pos, size):
    _need(0 <= pos <= pos + size <= len(data), "truncated archive input")
    return data[pos:pos + size]


def _string(table, pos):
    end = table.find(b"\0", pos, pos + 513)
    _need(0 <= pos <= end, "invalid archive string offset")
    return table[pos:end].decode("ascii")


def _objects(data):
    """BSD extended names and GNU long name indexes. Never extract a file."""
    _need(type(data) is bytes and data.startswith(b"!<arch>\n") and len(data) <= LIMIT, "invalid boot archive")
    pos, names = 8, {}
    while pos < len(data):
        header = _extent(data, pos, 60)
        name, size = header[:16].rstrip(), header[48:58].rstrip()
        _need(size.isdigit() and header[58:] == b"`\n", "invalid boot archive member")
        offset, size = pos + 60, int(size)
        pos = offset + size
        if size % 2:
            _need(_extent(data, pos, 1) == b"\n", "missing archive padding")
            pos += 1
        if name == b"//":
            _need(not names, "repeated GNU name table")
            at = 0
            for entry in _extent(data, offset, size).splitlines(keepends=True):
                if entry != b"\n":
                    _need(entry.endswith(b"/\n"), "invalid GNU member spelling")
                    names[at] = entry[:-2]
                at += len(entry)
            continue
        if name.startswith(b"#1/"):
            _need(name[3:].isdigit() and 0 < int(name[3:]) < size, "invalid BSD member name")
            count = int(name[3:])
            name = _extent(data, offset, count).rstrip(b"\0")
            offset += count
            size -= count
        elif name.startswith(b"/") and name[1:].isdigit():
            _need(int(name[1:]) in names, "unknown GNU member name")
            name = names[int(name[1:])]
        elif name != b"/":
            name = name.removesuffix(b"/")
        raw = _extent(data, offset, size)
        if name in (b"/", b"__.SYMDEF", b"__.SYMDEF SORTED"):
            continue
        _need(MEMBER.fullmatch(name.decode("ascii")), "unknown boot archive member")
        yield name.decode("ascii"), offset, raw


def _mach(data):
    magic, cpu, _, kind, count, size, _, _ = struct.unpack_from("<8I", data)
    _need((magic, cpu, kind) == (0xfeedfacf, 0x0100000c, 1)
          and 0 < count <= 128 and 32 + size <= len(data), "unexpected boot Mach-O object")
    sections, bases, symbols = [], [], None
    pos = 32
    for _ in range(count):
        tag, length = struct.unpack_from("<II", data, pos)
        _need(length >= 8 and pos + length <= 32 + size, "bad archive load command")
        if tag == 25:
            n, = struct.unpack_from("<I", data, pos + 64)
            _need(length == 72 + 80*n and len(sections) + n <= 255, "bad archive section count")
            for i in range(n):
                sec, _, base, extent = struct.unpack_from("<16s16sQQ", data, pos + 72 + 80*i)
                sections.append([sec.rstrip(b"\0").decode("ascii"), extent])
                bases.append(base)
        elif tag == 2:
            _need(length == 24 and not symbols, "ambiguous archive symbols")
            symbols = struct.unpack_from("<4I", data, pos + 8)
        pos += length
    _need(pos == 32 + size and sections and symbols, "missing Mach-O archive evidence")
    table, count, start, size = symbols
    names = _extent(data, start, size)
    defined, imports = [], []
    _need(count <= 100_000, "excessive archive symbols")
    for index, flags, sec, _, value in struct.iter_unpack("<IBBHQ", _extent(data, table, count*16)):
        name = _string(names, index)
        if sec:
            _need(sec <= len(bases) and flags in (14, 15, 30, 31), "unknown Mach-O definition")
            defined.append([name, sec-1, value-bases[sec-1]])
        else:
            _need(flags == 1 and not value, "ambiguous Mach-O reference")
            imports.append(name)
    return sections, defined, imports


def _elf(data, cpu):
    _need(data[:6] == b"\x7fELF\x02\x01" and struct.unpack_from("<HH", data, 16) == (1, cpu),
          "unexpected boot ELF object")
    start, = struct.unpack_from("<Q", data, 40)
    width, count, strings = struct.unpack_from("<HHH", data, 58)
    _need(width == 64 and 0 < strings < count < 0xff00, "invalid boot ELF section layout")
    rows = list(struct.iter_unpack("<IIQQQQIIQQ", _extent(data, start, count*width)))
    _need(rows[strings][1] == 3, "missing ELF section names")
    names = _extent(data, *rows[strings][4:6])
    sections = [[_string(names, item[0]), item[5]] for item in rows[1:]]
    tables = [r for r in rows if r[1] == 2]
    _need(len(tables) == 1 and tables[0][9] == 24, "missing ELF object symbols")
    table, size, index = tables[0][4:7]
    _need(size <= 24*100_000 and 0 < index < count and rows[index][1] == 3,
          "invalid ELF symbol string table")
    names = _extent(data, *rows[index][4:6])
    defined, imports = [], []
    for index, flags, _, sec, value, _ in struct.iter_unpack("<IBBHQQ", _extent(data, table, size)):
        if not index or flags & 15 in (3, 4):  # Null, section and file records.
            continue
        name = _string(names, index)
        if sec:
            _need(sec < count, "unknown ELF definition")
            defined.append([name, sec-1, value])
        else:
            imports.append(name)
    return sections, defined, imports


def _bare(name, mac):
    return name.removeprefix("_") if mac else name


def _module(label, uid, mac):
    name = _bare(label, mac)
    prefix = uid.replace("-", "zm").replace(".", "zi")
    match = re.fullmatch(r"([a-z0-9]+)_(Systemzi[A-Za-z0-9]+?)_.+", name)
    if not match:
        match = re.fullmatch(r"ghczuwrapperZC\d+ZC([a-z0-9]+)ZC(Systemzi[A-Za-z0-9]+?)ZC.+", name)
    if not match:
        _need(not QUALIFIED.search(name.encode()), "unresolved compiler qualification")
        return None
    _need(match[1] == prefix, "wrong boot unit qualifier")
    module = match[2].replace("zi", ".")
    _need(re.fullmatch(r"System(?:\.[A-Z][A-Za-z0-9]*)+", module), "invalid boot module spelling")
    return module


def _owner(pkg, uid, member, mac):
    modules = {_module(name, uid, mac) for name, _, _ in member["defined"]} - {None}
    key = pkg, member["name"]
    if key in C:
        _need(not modules and C[key].intersection(_bare(n, mac) for n, _, _ in member["defined"]),
              "unknown C member definitions")
        return None
    _need(len(modules) == 1, "ambiguous boot archive owner")
    module, = modules
    _need(module.rsplit(".", 1)[1] + ".o" == key[1], "wrong boot member basename")
    return module


def archive(target, units, archives):
    """Record the two original symbol tables before any names are collapsed."""
    try:
        _fields(archives, "unix process")
        result = {}
        for pkg in PACKAGES:
            data = archives[pkg]
            members = []
            for name, offset, obj in _objects(data):
                sections, defined, imports = _mach(obj) if target == MAC else _elf(obj, CPUS[target])
                member = dict(name=name, ordinal=len(members), offset=offset, size=len(obj), sha256=_sha(obj),
                              sections=sections, defined=defined, imports=imports)
                member["module"] = _owner(pkg, units[pkg]["id"], member, target == MAC)
                members.append(member)
            result[pkg] = dict(size=len(data), sha256=_sha(data), members=members)
        _validate(result, units, target == MAC)
        return result
    except (AttributeError, IndexError, KeyError, TypeError, struct.error, UnicodeError) as error:
        raise ValueError("invalid boot object evidence") from error


def _validate(records, units, mac):
    _fields(records, "unix process")
    for pkg, archive in records.items():
        uid = units[pkg]["id"]
        _need(re.fullmatch(pkg + r"-\d+(?:\.\d+)+-[a-f0-9]{4}", uid), "invalid boot unit")
        _fields(archive, "sha256 size members")
        _need(_number(archive["size"], LIMIT) and re.fullmatch("[a-f0-9]{64}", archive["sha256"])
              and type(archive["members"]) is list and 0 < len(archive["members"]) <= 512,
              "invalid boot archive size or identity")
        last, seen = 8, set()
        for ordinal, row in enumerate(archive["members"]):
            _fields(row, "name ordinal offset size sha256 sections defined imports module")
            _need(type(row["ordinal"]) is int and ordinal == row["ordinal"]
                  and MEMBER.fullmatch(row["name"]) and re.fullmatch("[a-f0-9]{64}", row["sha256"])
                  and _number(row["offset"], LIMIT) and _number(row["size"], LIMIT)
                  and row["offset"] >= last+60 and row["size"] > 0, "bad archive member extent or order")
            last = row["offset"] + row["size"]
            sections = row["sections"]
            _need(last <= archive["size"] and type(sections) is list and 0 < len(sections) < 0xff00,
                  "invalid archive member size or section count")
            for pair in sections:
                _need(type(pair) is list and len(pair) == 2 and _label(pair[0])
                      and _number(pair[1], LIMIT), "unrecognized archive section")
            _need(type(row["defined"]) is list and type(row["imports"]) is list and
                  0 < len(row["defined"]) + len(row["imports"]) <= 100_000, "invalid boot symbol records")
            for item in row["defined"]:
                _need(type(item) is list and len(item) == 3 and _label(item[0])
                      and _number(item[1], len(sections)-1) and _number(item[2], sections[item[1]][1]),
                      "invalid boot symbol definition")
            _need(all(_label(s) for s in row["imports"]), "invalid boot reference")
            module = _owner(pkg, uid, row, mac)
            _need(row["module"] == module and (row["name"], module) not in seen,
                  "wrong or repeated boot module")
            seen.add((row["name"], module))
        _need(last + last % 2 == archive["size"], "trailing archive data")


def _clean(data):
    # Do this before projecting Darwin strings and again on replay. Decisions
    # about ownership always use records other than printed string bodies.
    lower = data.lower()
    _need(not any(s in lower for s in (b"dynamiclinker", b"gmodule", b"communicationhandle", b"simdutf",
                                       b"validatezisimd", b"validate.simd", b"_hs_text_is_valid_utf8"))
          and not re.search(rb"system(?:ziposix(?:zibytestring)?(?:_|zc|\b)|\.posix(?:\.bytestring)?(?![\w.]))",
                            lower), "excluded label in link evidence")


def _definitions(member):
    result = {}
    for symbol, section, offset in member["defined"]:
        # AArch64 ELF mapping symbols ($x, $d) can repeat. They aren't
        # public definitions or evidence for any module.
        if not symbol.startswith("$"):
            _need(symbol not in result, "duplicate boot symbol definition")
            result[symbol] = (member["sections"][section][0], offset)
    return result


def _references(observations):
    """Resolve qualified, potentially inlined dependencies even in unselected members."""
    definitions = {}
    imports = {}
    for package, record in observations.items():
        for member in record["members"]:
            key = package, member["ordinal"]
            imports[key] = [s for s in member["imports"] if QUALIFIED.search(s.encode())]
            for name, _, _ in member["defined"]:
                if QUALIFIED.search(name.encode()):
                    _need(name not in definitions, "multiple boot archive definitions")
                    definitions[name] = key
    result = {}
    for key, names in imports.items():
        _need(all(name in definitions for name in names), "unresolved boot archive reference")
        counts = Counter(definitions[name] for name in names)
        result[key] = [dict(package=p, archive_ordinal=i, count=n) for (p, i), n in sorted(counts.items())]
    return result


def _anchor(pkg, uid, member, name, mac):
    if member["module"] is None:
        return _bare(name, mac) in C[pkg, member["name"]]
    return _module(name, uid, mac) == member["module"] and not _bare(name, mac).startswith("ghczuwrapper")


def _selection(pkg, uid, member, ordinal, trace_index):
    for label in ([r[0] for r in member["defined"]] + member["imports"] + [s[0] for s in member["sections"]]):
        _need(not BLOCKED.search(label.encode()), "inactive dependency in selected archive member")
    return dict(unit=uid, member=member["name"], module=member["module"], ordinal=ordinal,
                trace=trace_index, archive_ordinal=member["ordinal"], sha256=member["sha256"],
                live=0, zero=0, dead=0, literals=0, aliases=0, witness=None, rtld=[])


def _record(result, pkg, member, label, address, section, size, mac):
    bare = _bare(label, mac)
    if bare in RTLD:
        _need((pkg, member["name"]) == ("unix", "HsUnix.o") and address is None, "live or misplaced RTLD helper")
        result["rtld"].append(bare)
    if address is not None and size and section.startswith("__text" if mac else ".text"):
        if not result["witness"] and _anchor(pkg, result["unit"], member, label, mac):
            result["witness"] = dict(address=address, name=label, section=section)


def _darwin(units, trace, data, symbols, candidates):
    """Resolve each ordinal by all its definitions, then check every alias."""
    header, rest = data.split(b"# Sections:\n")
    live, dead = rest.split(b"# Symbols:\n")[1].split(b"# Dead Stripped Symbols:\n")
    paths = header.split(b"# Object files:\n")[1].splitlines()
    _need(len(paths) == len(trace.objects), "wrong Darwin owner count")
    events = {}
    for index, (package, member) in enumerate(trace.objects):
        if package in PACKAGES:
            path = paths[index].split(b"] ", 1)[1]
            _need(candidates[path][0] == package and candidates[path][1] == member, "changed archive owner")
            events[index] = (path, [])
    for discarded, block in ((False, live), (True, dead)):
        for line in block.split(b"\n")[1:]:
            if not line:
                continue
            start, _, tail = line.partition(b"[")
            index, _, label = tail.partition(b"] ")
            owner = int(index)
            if owner not in events:
                _need(not QUALIFIED.search(label) and b"__hsunix_rtld" not in label, "foreign boot definition")
                continue
            addr, size = start.split()
            _need(discarded == (addr == b"<<dead>>"), "misclassified Darwin symbol")
            name = None if label.startswith(b"literal string: ") else label.decode("ascii")
            events[owner][1].append((name, None if discarded else int(addr, 16), int(size, 16)))

    selected, expected, literals = [], {}, {}
    for index, (path, rows) in events.items():
        pkg, _, members = candidates[path]
        # Include dead, local and zero-width symbols. 'anon' is a zero-width
        # linker label. A literal row has an ordinal but no definition name.
        labels = {s for s, _, _ in rows if s and s != "anon"}
        owners = [(m, defs) for m, defs in members if labels <= defs.keys()]
        _need(len(owners) == 1, "unresolved or mixed Darwin member definitions")
        member, defs = owners[0]
        result = _selection(pkg, units[pkg]["id"], member, index, index)
        selected.append(result)
        for label, address, size in rows:
            result["dead" if address is None else "live" if size else "zero"] += 1
            if label is None:
                _need(any(sec == "__cstring" for sec, _ in member["sections"]), "missing archive string section")
                if address is not None:
                    _need(address not in literals and size, "ambiguous boot literal")
                    literals[address] = (defs, result)
                result["literals"] += 1
            elif label == "anon":
                _need(address is not None and not size, "unexpected anonymous Darwin region")
            else:
                section, _ = defs[label]
                _record(result, pkg, member, label, address, section, size, True)
                if address is not None and label.startswith("_"):
                    _need((address, label) not in expected, "repeated Darwin definition")
                    expected[address, label] = section

    # nm publishes the names of __cstring constants. The Darwin linker
    # instead prints the literal, so match those aliases by address and
    # independently check the supplying member's definition.
    aliases = set()
    for line in symbols.split(b"\n"):
        if not line or line.lstrip().startswith(b"(undefined) "):
            continue
        label = line.rsplit(None, 1)[-1].decode("ascii")
        if not label.startswith("_"):
            continue
        addr = int(line[:16], 16)
        key = addr, label
        if key in expected:
            _need(line.split()[1].endswith(b"," + expected.pop(key).encode() + b")"),
                  "Darwin archive section disagrees with nm")
        elif QUALIFIED.search(label.encode()) or "__hsunix_rtld" in label:
            _need(addr in literals and key not in aliases and line.split()[1] == b"(__TEXT,__cstring)",
                  "unattributed Darwin boot alias")
            definitions, result = literals[addr]
            _need(label in definitions and definitions[label][0] == "__cstring", "wrong Darwin alias owner")
            result["aliases"] += 1
            aliases.add(key)
    _need(not expected, "missing boot definition in nm")
    return selected, []


def _gnu(units, trace, data, symbols, candidates):
    """Keep distinct GNU inclusion rows even when the printed paths coincide.

    The inclusion symbol identifies the actual archive member. Each material
    section must then identify a unique selected member by its size, input
    section name and any boot definitions in its address range.
    """
    before, memory = data.split(b"Linker script and memory map\n")
    inclusion, discarded = before.split(b"Discarded input sections\n")
    paths = defaultdict(list)
    selected = []
    zeroes = []
    rows = re.finditer(rb"^(/\S+\.a\([^)]+\))[ \t]*(?:\n[ \t]+)?([^\n]*)$", inclusion, re.M)
    for ordinal, match in enumerate(rows):
        path, reason = match.groups()
        if path not in candidates:
            _need(b"/libHSunix-" not in path and b"/libHSprocess-" not in path, "unknown GNU boot input")
            continue
        pkg, name, objects = candidates[path]
        trigger = re.search(rb"\(([\w.$+-]+)\)$", reason)
        _need(trigger, "unknown GNU inclusion reason")
        symbol = trigger[1].decode("ascii")
        matches = [(m, defs) for m, defs in objects if symbol in defs]
        _need(len(matches) == 1, "ambiguous GNU archive selection")
        member, defs = matches[0]
        index = trace.objects.index((pkg, name))
        result = _selection(pkg, units[pkg]["id"], member, ordinal, index)
        result["trigger"] = symbol
        paths[path].append((member, defs, result))
        selected.append(result)

    _, symtab = symbols.split(b"Symbol table '.symtab' contains ")
    names = defaultdict(set)
    for line in symtab.splitlines()[1:]:
        fields = line.split()
        if len(fields) >= 8 and (QUALIFIED.search(fields[7]) or b"__hsunix_rtld" in fields[7]):
            _need(fields[6].isdigit(), "undefined ELF boot symbol")
            names[int(fields[1], 16)].add(fields[7].decode("ascii"))
    starts = sorted(names)
    pending = {(addr, name) for addr in starts for name in names[addr]}
    extents = re.compile(rb"^ +(\.\S+)\s+(0x[\da-f]+)\s+(0x[\da-f]+)\s+(/\S+)\s*$", re.M)
    for dead, part in ((True, discarded), (False, memory)):
        for row in extents.finditer(part):
            section, a, n, path = row.groups()
            if path not in paths:
                _need(b"/libHSunix-" not in path and b"/libHSprocess-" not in path, "missing GNU boot selection")
                continue
            start, size, sec = int(a, 16), int(n, 16), section.decode("ascii")
            possible = [(m, defs, r) for m, defs, r in paths[path] if [sec, size] in m["sections"]]
            _need(possible, "unknown GNU archive section")
            if not size:
                # GNU has no ordinal for a zero extent. Keep each occurrence
                # once and all candidates, never credit it as a definition.
                if len(possible) == 1:
                    possible[0][2]["zero"] += 1
                else:
                    zeroes.append(dict(discarded=dead, section=sec, address=start,
                                       selections=[r["ordinal"] for _, _, r in possible]))
                continue
            labels = []
            if not dead:
                first = bisect_right(starts, start-1)
                end = bisect_right(starts, start+size-1)
                labels = [(addr, name) for addr in starts[first:end] for name in names[addr]]
                possible = [(m, defs, r) for m, defs, r in possible if all(
                    defs.get(label) == (sec, addr-start) for addr, label in labels)]
            _need(len(possible) == 1, "unresolved GNU archive section owner")
            member, defs, result = possible[0]
            result["dead" if dead else "live"] += 1
            pkg = candidates[path][0]
            for name, (source, offset) in defs.items():
                if source == sec and name in RTLD:
                    _record(result, pkg, member, name, None if dead else start+offset, sec, size, False)
            for addr, name in sorted(labels):
                _need((addr, name) in pending, "overlapping GNU boot ownership")
                pending.remove((addr, name))
                _record(result, pkg, member, name, addr, sec, size, False)
            if not dead and member["module"] is None:
                for name in sorted(C[pkg, member["name"]]):
                    if name in defs and defs[name][0] == sec:
                        addr = start + defs[name][1]
                        _need(re.search(rb"^ +\d+: 0*" + format(addr, "x").encode() +
                                        rb" +\S+ FUNC +\S+ +\S+ +\d+ +" + name.encode() + rb"$",
                                        symtab, re.M), "missing ELF C definition")
                        _record(result, pkg, member, name, addr, sec, size, False)
    _need(not pending, "unattributed ELF boot symbol")
    return selected, zeroes


def verify(target, units, trace, link_map, symbols, indexes, observations):
    """Recompute the selected occurrence table from the native job or replay."""
    try:
        _need(target == MAC or target in CPUS, "unknown boot platform")
        for raw in (link_map, symbols):
            _need(type(raw) is bytes and 0 < len(raw) <= 256 << 20, "invalid boot link input")
            _clean(raw)
        _validate(observations, units, target == MAC)
        references = _references(observations)
        candidates = {}
        for pkg in PACKAGES:
            members = observations[pkg]["members"]
            _need(Counter(m["name"] for m in members) == indexes[pkg], "archive listing differs")
            lib, = [name for name, owner in trace.libraries.items() if owner == pkg]
            _need(lib.endswith("/libHS" + units[pkg]["id"] + ".a"), "wrong boot library path")
            for member in members:
                path = (lib + "(" + member["name"] + ")").encode()
                candidates.setdefault(path, (pkg, member["name"], []))[2].append((member, _definitions(member)))
        selected, zeroes = (_darwin if target == MAC else _gnu)(units, trace, link_map, symbols, candidates)
        modules = {pkg: [] for pkg in PACKAGES}
        seen, unix = set(), defaultdict(set)
        for record in selected:
            i = record["trace"]
            pkg, filename = trace.objects[i]
            order = pkg, record["archive_ordinal"]
            _need(filename == record["member"] and order not in seen, "repeated boot member selection")
            seen.add(order)
            record["references"] = references[order]
            _need(record["witness"], "missing live qualified boot witness")
            member = observations[pkg]["members"][record["archive_ordinal"]]
            helpers = [_bare(s, target == MAC) for s, _, _ in member["defined"] if _bare(s, target == MAC) in RTLD]
            _need(sorted(record["rtld"]) == sorted(helpers), "unaccounted RTLD helper")
            if record["module"]:
                modules[pkg].append(record["module"])
                if pkg == "unix":
                    unix[i].add(record["module"])
        _need({row["trace"] for row in selected} == {i for i, (p, _) in enumerate(trace.objects) if p in PACKAGES}
              and all(modules.values()), "incomplete boot selections")
        _need(unix == trace.modules, "inconsistent unix object qualification")
        return dict(modules={pkg: sorted(names) for pkg, names in modules.items()}, selected=selected,
                    shared_empty_extents=zeroes)
    except (AttributeError, IndexError, KeyError, TypeError, UnicodeError) as error:
        raise ValueError("invalid boot ownership proof") from error
