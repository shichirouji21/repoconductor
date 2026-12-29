"""Private link evidence review. No I/O and no publication authority.

Project only displayed Darwin string bodies. Keep the unaltered original in
the producer's private workspace. Bind the returned manifest independently.
An identifier can carry information even when it passes syntax checks. The
caller must separately review all disclosures and resolve every dependency
on omitted text before any transfer.
"""

from bisect import bisect_right
import hashlib
import json
from pathlib import Path
import re
import struct

import targets

MAC = "macos-arm64"
LIMIT = 128 << 20
LITERAL = b"literal string: "
CAPSULE = re.compile(rb"sha256=([a-f0-9]{64}) bytes=(0|[1-9][0-9]{0,4})")
SHA = re.compile("[0-9a-f]{64}")
PRIVATE = re.compile(rb"(?i)(?:/Users/|/home/|/root/|/var/folders/|/tmp/(?!repoconductor-build-|ghc\d+_\d+/ghc_\d+\.o$)|"
                     rb"github_pat_|gh[pousr]_[a-z0-9]{16}|AKIA[A-Z0-9]{16}|"
                     rb"-----BEGIN |(?:token|secret|password|credential|api_key)=|Bearer [\w.-]{16})")
PROGRAM = rb"(?:git(?:-http-(?:fetch|push)|-remote-http|-sh-i18n--envsubst)?|ssh(?:-sk-helper)?|generated/unstripped/toybox)"
APP = rb"dist/build/(?:aarch64-osx|aarch64-linux|x86_64-linux)/ghc-9\.10\.3/repoconductor-[\d.]+/x/repoconductor/build/repoconductor/repoconductor"
NATIVE = re.compile(rb"(?:(?:builtin/|generated/unstripped/obj/)?[\w-]+\.o|"
                    rb"(?:libgit|\.\/libssh|openbsd-compat/libopenbsd-compat)\.a\([\w.+-]+\.o\))")
PRIVATE_INPUT = re.compile(
    rb"(?:" + APP + rb"-tmp/(?:app/|Publish/|Tags/)?[\w-]+\.o|"
    rb"(?:dist/build/[\w-]+/ghc-9\.10\.3/[\w.-]+/build|ghc/lib/ghc-9\.10\.3/lib/[\w.-]+/[\w.-]+)/"
    rb"libHS[\w.-]+\.a\([\w.+-]+\.(?:o|thr_o)\)|"
    rb"(?:crypto/lib/libcrypto|fido2/lib/libfido2|cbor/lib/libcbor)\.a\([\w.+-]+\.o\)|"
    rb"(?:program|exe[0-9]+|tmp)(?:/tmp)?/ghc\d+_\d+/ghc_\d+\.o|"
    rb"(?:prefix|normal-lib|changed-lib|marked-lib)/lib/libgmp\.dylib|required-gmp/required\.o)")
SDK = re.compile(
    rb"/(?:Library/Developer/CommandLineTools|Applications/Xcode[\d_.-]*\.app/Contents/Developer)/"
    rb"(?:Platforms/MacOSX\.platform/Developer/)?SDKs/MacOSX[\d.]*\.sdk/"
    rb"(?:usr/lib/(?:system/)?lib(?:System|charset\.1|curl|dl|expat|ffi|iconv|krb5|m|resolv|util|z|"
    rb"commonCrypto|compiler_rt|dispatch|dyld|system_(?:asl|c|info|kernel|m|malloc|platform|pthread))|"
    rb"System/Library/Frameworks/(?:CoreServices\.framework/Versions/A/Frameworks/)?"
    rb"(CoreServices|CoreFoundation|FSEvents|IOKit)\.framework/(?:Versions/A/)?\1)\.tbd")
SECTIONS = re.compile(
    rb"(?:__TEXT,__(?:text|stubs|stub_helper|cstring|const|unwind_info|eh_frame|init_offsets)|"
    rb"__DATA_CONST,__(?:got|mod_init_func|const|rc_gmp|cfstring)|"
    rb"__DATA,__(?:la_symbol_ptr|data|thread_vars|thread_bss|bss|common))")
SYMBOL = re.compile(rb"[A-Za-z_.$][A-Za-z0-9_.$]{0,511}")
ROW = re.compile(rb"(0x[0-9A-Fa-f]{1,16}|<<dead>>)\t0x([0-9A-Fa-f]{1,16})\t\[ *([0-9]{1,6})\] (.*)")
SPECIAL = {b"compact unwind info", b"init-offset", b"8-byte-literal", b"16-byte-literal"}


def _need(ok, reason):
    if not ok:
        raise ValueError(reason)


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _guard(data, kind, target, root):
    _need(type(target) is str and target in targets.TARGETS and kind in ("map", "symbols"),
          "unrecognized link evidence")
    fixed = Path("/private/tmp" if target == MAC else "/tmp") / ("repoconductor-build-" + target)
    _need(isinstance(root, Path) and root in (fixed, fixed / "verification/relink"), "unexpected builder root")
    _need(type(data) is bytes and 0 < len(data) <= LIMIT and data.endswith(b"\n")
          and b"\0" not in data and data.count(b"\n") <= 1_500_000, "invalid evidence bytes")
    return str(root).encode() + b"/"


def _apple_object(path, prefix):
    _need(len(path) <= 1024 and b".." not in path and not PRIVATE.search(path), "unsafe object path")
    if path.startswith(prefix):
        _need(PRIVATE_INPUT.fullmatch(path[len(prefix):]), "unrecognized private link input")
    else:
        _need(SDK.fullmatch(path) or NATIVE.fullmatch(path), "outside approved link locations")


def _apple_label(name):
    if name not in SPECIAL:
        label = name.removeprefix(b"FDE for: ")
        _need(SYMBOL.fullmatch(label) and not PRIVATE.search(label), "unrecognized linker label")


def _layout(lines, prefix):
    _need(lines and lines[0].startswith(b"# Path: ") and len(lines[0]) <= 1024, "missing linker output")
    out = lines[0][8:]
    _need(re.fullmatch(PROGRAM, out) or out.startswith(prefix) and re.fullmatch(APP, out[len(prefix):]),
          "unapproved Mach-O output")
    _need(lines[1:3] == [b"# Arch: arm64", b"# Object files:"], "wrong Mach-O header")
    owners = []
    for i, line in enumerate(lines[3:]):
        match = re.fullmatch(rb"\[ *(\d{1,6})\] (.+)", line)
        _need(match and i < 65536 and int(match[1]) == i, "ambiguous object ordinal")
        if i:
            _apple_object(match[2], prefix)
        else:
            _need(match[2] == b"linker synthesized", "missing linker owner")
        owners.append(dict(ordinal=i, name_sha256=_sha(match[2]), live=0, dead=0, size=0,
                           live_literals=0, dead_literals=0))
    _need(len(owners) >= 2, "missing link owners")
    return owners


def _sections(lines):
    _need(2 <= len(lines) <= 128 and lines[0] == b"# Address\tSize    \tSegment\tSection",
          "invalid Mach-O section header")
    spans = {}
    end = 0
    for line in lines[1:]:
        fields = line.split(b"\t")
        _need(len(fields) == 4 and all(re.fullmatch(rb"0x[0-9A-Fa-f]{1,16}", x) for x in fields[:2])
              and SECTIONS.fullmatch(b",".join(fields[2:])), "unknown Mach-O section")
        addr, size = (int(x, 16) for x in fields[:2])
        _need(size and addr >= end and addr + size < 2**64, "overlapping Mach-O sections")
        end = addr + size
        spans[addr] = dict(address=addr, size=size, segment=fields[2].decode(), section=fields[3].decode())
    names = {(s["segment"], s["section"]) for s in spans.values()}
    _need(len(names) == len(spans) and ("__TEXT", "__text") in names, "missing or repeated section")
    return spans


def _literal(body, size, replay):
    if replay:
        match = CAPSULE.fullmatch(body)
        _need(match, "unexpected cleartext in literal projection")
        length, digest = int(match[2]), match[1]
        _need(length or digest == _sha(b"").encode(), "incorrect empty literal")
    else:
        _need(not any(c in body for c in (b"\r", b"\t", b"\n")), "multiline or ambiguous literal")
        length, digest = len(body), _sha(body).encode()
        _need(length + 1 - size <= len(re.findall(rb'\\[nrt"]', body)), "unrecognized literal encoding")
    _need(0 < size and size - 1 <= length <= min(65535, 2 * (size - 1)), "inconsistent literal length")
    capsule = b"sha256=" + digest + b" bytes=" + str(length).encode()
    return LITERAL + capsule, length


def _apple(data, prefix, replay, image):
    header, rest = data.split(b"# Sections:\n")
    section_rows, symbols = rest.split(b"# Symbols:\n")
    live, divider, dead = symbols.partition(b"# Dead Stripped Symbols:\n")
    _need(header.endswith(b"\n") and section_rows.endswith(b"\n"), "broken map boundary")
    if header.startswith((b"# Path: " + prefix, b"# Path: generated/unstripped/toybox\n")):
        _need(divider and dead, "missing discarded records")
    owners = _layout(header[:-1].split(b"\n"), prefix)
    spans = _sections(section_rows[:-1].split(b"\n"))
    starts = list(spans)
    original_labels, review_labels = ([set() for _ in owners] for _ in range(2))
    output = bytearray(data[:len(data) - len(symbols)])
    recovered = hashlib.sha256(output)
    complete = True
    order = [(hashlib.sha256(), hashlib.sha256()) for _ in owners]
    distinct = [set(), set()]
    counters = dict(live_literals=0, dead_literals=0, nonempty_dead_literals=0,
                    empty_live_literals=0, empty_dead_literals=0)
    if image is not None:
        _need(image[0] == list(spans.values()), "loaded image section layout differs")
    delta = last = previous = checked = 0
    for discarded, block, title in ((False, live, b"# Address\tSize    \tFile  Name"),
                                    (True, dead, b"#        \tSize    \tFile  Name")):
        if discarded:
            if not divider:
                break
            output.extend(divider)
            recovered.update(divider)
        rows = block.split(b"\n")
        _need(len(rows) >= 3 and rows[0] == title and not rows[-1], "invalid symbol table header")
        output.extend(title + b"\n")
        recovered.update(title + b"\n")
        for i, line in enumerate(rows[1:-1], 1):
            if not line and i == len(rows) - 2 and not discarded and divider:
                output.extend(b"\n")
                recovered.update(b"\n")
                continue
            _need(0 < len(line) <= 65792 and len(output) <= LIMIT, "oversize or empty symbol record")
            m = ROW.fullmatch(line)
            _need(m and (m[1] == b"<<dead>>") == discarded, "invalid or misplaced symbol row")
            size, owner, label = int(m[2], 16), int(m[3]), m[4]
            _need(owner < len(owners), "unknown object ordinal")
            owners[owner]["dead" if discarded else "live"] += 1
            original_label = projected = label
            if not discarded:
                address = int(m[1], 16)
                pos = bisect_right(starts, address) - 1
                _need(address >= previous and
                      ((pos >= 0 and address < starts[pos] + spans[starts[pos]]["size"]) or
                       (not size and not owner and label == b"__mh_execute_header")),
                      "unmapped or unsorted symbol")
                previous = address
                if size:
                    _need(pos >= 0 and address >= last and address + size <= starts[pos] + spans[starts[pos]]["size"],
                          "invalid live region")
                    last = address + size
                    owners[owner]["size"] += size
                    _need((spans[starts[pos]]["section"] == "__cstring") == label.startswith(LITERAL),
                          "wrong literal classification")
            if label.startswith(LITERAL):
                body = label[len(LITERAL):]
                projected, length = _literal(body, size, replay)
                field = "dead_literals" if discarded else "live_literals"
                counters[field] += 1
                counters["empty_" + field] += length == 0
                owners[owner][field] += 1
                distinct[discarded].add((owner, projected))
                if replay:
                    original_label = None if length else LITERAL
                if discarded:
                    counters["nonempty_dead_literals"] += bool(length)
                else:
                    section = spans[starts[pos]]
                    _need(section["section"] == "__cstring", "literal outside C-string section")
                    if image is not None:
                        original_label = LITERAL + _loaded_literal(image, section, address, size, projected)
                        checked += 1
                delta += len(projected) - len(LITERAL) - length
                line = line[:m.start(4)] + projected
            else:
                _apple_label(label)
            # Ordered evidence uses the original row prefix and a commitment
            # for each literal occurrence, even if its body is empty.
            order[owner][discarded].update(line + b"\n")
            output.extend(line + b"\n")
            if original_label is None:
                complete = False
            else:
                recovered.update(line[:m.start(4)] + original_label + b"\n")
            if not discarded and size:
                review_labels[owner].add(projected)
                original_labels[owner].add(original_label)
    _need(last and len(output) <= LIMIT, "empty or excessive Mach-O projection")
    for item, initial, projected, (kept, removed) in zip(owners, original_labels, review_labels, order):
        # Match native_audit's label set per occurrence, including repeated
        # archive/member names. Duplicated label rows remain in the replay.
        item["distinct"] = len(projected)
        item["evidence"] = None if None in initial else _sha(b"\n".join(sorted(initial)))
        item["replay_evidence"] = _sha(b"\n".join(sorted(projected)))
        item["ordered_live"] = kept.hexdigest()
        item["ordered_dead"] = removed.hexdigest()
    counters["repeated_live_literals"] = counters["live_literals"] - len(distinct[0])
    counters["repeated_dead_literals"] = counters["dead_literals"] - len(distinct[1])
    return bytes(output), dict(owners=owners, sections=list(spans.values()), checked=checked,
                               original_size=len(output) - delta,
                               recovered_sha256=recovered.hexdigest() if complete else None, **counters)


def _mach_image(data):
    _need(type(data) is bytes and 32 <= len(data) <= 1 << 30, "invalid Mach-O input")
    magic, cpu, _, kind, count, length, _, _ = struct.unpack_from("<8I", data)
    _need(magic == 0xfeedfacf and cpu == 0x100000c and kind == 2 and
          0 < count <= 1024 and 32 + length <= len(data), "wrong Mach-O header")
    spans, offsets = [], {}
    at = 32
    for _ in range(count):
        _need(at + 8 <= 32 + length, "truncated load command")
        tag, size = struct.unpack_from("<II", data, at)
        _need(size >= 8 and size % 8 == 0 and at + size <= 32 + length, "wrong command length")
        if tag == 0x19:
            _need(size >= 72, "short segment command")
            name, base, extent, off, actual, _, _, nsects, _ = struct.unpack_from("<16s4Q4I", data, at + 8)
            _need(size == 72 + 80*nsects and nsects <= 128 and off + actual <= len(data),
                  "invalid Mach-O segment extent")
            for i in range(nsects):
                record = at + 72 + i*80
                sec, seg, addr, nbytes, pos = struct.unpack_from("<16s16sQQI", data, record)
                seg, sec = seg.rstrip(b"\0"), sec.rstrip(b"\0")
                _need(name.rstrip(b"\0") == seg and SECTIONS.fullmatch(seg + b"," + sec)
                      and base <= addr and addr + nbytes <= base + extent and addr not in offsets,
                      "wrong segment or section")
                if seg == b"__TEXT":
                    _need(pos == off + addr - base and 32 + length <= pos and pos + nbytes <= off + actual,
                          "invalid text file range")
                spans.append(dict(address=addr, size=nbytes, segment=seg.decode(), section=sec.decode()))
                offsets[addr] = pos
        at += size
    _need(at == 32 + length and spans, "incomplete Mach-O load commands")
    return spans, offsets, data


def _loaded_literal(image, section, address, size, projected):
    _, offsets, data = image
    start = section["address"]
    pos = offsets[start] + address - start
    value = data[pos:pos + size]
    _need(len(value) == size and value.endswith(b"\0") and b"\0" not in value[:-1],
          "wrong loaded C-string boundary")
    # Render from the binary towards the display. A source backslash followed
    # by n differs from a newline even if a map prints the same pair.
    rendered = (value[:-1].replace(b"\n", b"\\n").replace(b"\r", b"\\r")
                .replace(b"\t", b"\\t").replace(b'"', b'\\"'))
    _need(_literal(rendered, size, False)[0] == projected, "loaded literal disagrees with map")
    return rendered


def _nm(data):
    defined = undefined = 0
    for line in data.split(b"\n")[:-1]:
        _need(len(line) <= 720 and not PRIVATE.search(line), "unsafe nm row")
        if line.startswith(b"                 (undefined) "):
            m = re.fullmatch(rb" +\(undefined\) external (\S+) \(from "
                             rb"(?:lib(?:System|curl|z|gmp\.10|iconv|expat|ffi|resolv|charset)|"
                             rb"CoreServices|CoreFoundation|IOKit|Kerberos)\)", line)
            _need(m and SYMBOL.fullmatch(m[1]), "unexpected nm import")
            undefined += 1
        else:
            m = re.fullmatch(rb"[0-9a-f]{16} \(([\w,]+)\) (?:\[referenced dynamically\] )?"
                             rb"(?:non-)?external (?:\(was a private external\) )?(\S+)", line)
            _need(m and (SECTIONS.fullmatch(m[1]) or m[1] == b"absolute") and SYMBOL.fullmatch(m[2]),
                  "unexpected nm definition")
            defined += 1
    _need(defined, "empty nm definitions")
    return dict(defined=defined, undefined=undefined)


def _readelf(data):
    """Recognize wide section and symbol tables, never command transcripts."""
    names = set()
    declared = remaining = count = 0
    sections = {}
    section_count = None
    _need(data.count(b"Section Headers:\n") == 1, "missing ELF section header")
    for line in data.split(b"\n"):
        _need(len(line) <= 1024 and not PRIVATE.search(line), "unsafe readelf line")
        line = b" ".join(line.split())
        if not line:
            continue
        header = re.fullmatch(rb"Symbol table '(\.(?:dynsym|symtab))' contains (\d{1,7}) entr(?:y|ies):", line)
        if header:
            _need(not remaining and header[1] not in names and sections, "unbalanced ELF tables")
            names.add(header[1])
            declared = remaining = int(header[2])
            _need(declared, "empty ELF table")
        elif names:
            if line == b"Num: Value Size Type Bind Vis Ndx Name":
                continue
            match = re.fullmatch(
                rb"(\d{1,7}): [\da-f]{16} (?:\d+|0x[\da-f]+) (?:NOTYPE|OBJECT|FUNC|SECTION|FILE|TLS|IFUNC) "
                rb"(?:LOCAL|GLOBAL|WEAK|UNIQUE) (?:DEFAULT|INTERNAL|HIDDEN|PROTECTED) (UND|ABS|COM|\d{1,6})"
                rb"(?: [\w.$+-]{1,512}(?:@@?[\w.]+)?(?: \(\d+\))?)?", line)
            _need(match and remaining and int(match[1]) == declared - remaining
                  and (not match[2].isdigit() or int(match[2]) in sections), "invalid ELF symbol row")
            remaining -= 1
            count += 1
        elif line.startswith(b"[") and not line.startswith(b"[Nr]"):
            match = re.fullmatch(rb"\[ ?(\d{1,6})\] (?:(\.[\w.$+-]+) )?[A-Z0-9_]+ "
                                 rb"([\da-f]{16}) [\da-f]+ ([\da-f]+) [\da-f]+ (?:[A-Za-z]+ )?\d+ \d+ \d+", line)
            _need(match and len(sections) < 65536 and
                  (int(match[1]) == next(reversed(sections)) + 1 if sections else int(match[1]) in (0, 1)),
                  "invalid ELF section row")
            sections[int(match[1])] = match[2]
        elif line.startswith(b"There are "):
            item = re.fullmatch(rb"There are (\d{1,5}) section headers, starting at offset 0x[\da-f]+:", line)
            _need(item and section_count is None and not sections, "unknown readelf preamble")
            section_count = int(item[1])
        else:
            _need(line in (b"Section Headers:", b"[Nr] Name Type Address Off Size ES Flg Lk Inf Al",
                           b"Key to Flags:", b"W (write), A (alloc), X (execute), M (merge), S (strings), I (info),",
                           b"L (link order), O (extra OS processing required), G (group), T (TLS),",
                           b"C (compressed), x (unknown), o (OS specific), E (exclude),",
                           b"D (mbind), l (large), p (processor specific)", b"D (mbind), p (processor specific)"),
                  "unknown readelf record")
    _need(not remaining and b".symtab" in names and b".text" in sections.values(), "incomplete ELF tables")
    _need(section_count is None or section_count == len(sections), "incomplete ELF section list")
    return dict(section_count=len(sections), symbol_count=count)


def _gnu_path(word, prefix):
    _need(0 < len(word) <= 1024 and not PRIVATE.search(word), "unsafe GNU input")
    if word.startswith(prefix):
        private = word[len(prefix):]
        _need(b".." not in private and (
            PRIVATE_INPUT.fullmatch(private) or
            re.fullmatch(rb"(?:prefix|lib|native|crypto|fido2|cbor|dist|ghc|program)/[\w+./-]+"
                         rb"(?:\.a(?:\([\w.+-]+\))?|\.so(?:\.\d+)*|\.o|\.os|\.obj)", private)),
            "unknown GNU build input")
    elif word.startswith(b"/"):
        _need(re.fullmatch(
            rb"/(?:usr/)?lib(?:64)?/(?:gcc/)?(?:(?:x86_64|aarch64)-linux-gnu/)?"
            rb"(?:\d+/)?(?:\.\./){0,4}(?:(?:x86_64|aarch64)-linux-gnu/)?"
            rb"(?:[A-Za-z]*crt[\w.-]*\.o|(?:lib(?:c|c_nonshared|gcc|gcc_s|m|mvec|dl|pthread|resolv|util|rt)"
            rb"|ld-linux-[\w-]+)\.(?:a(?:\([\w.-]+\))?|so(?:\.\d+)*))", word),
            "unapproved GNU system input")
    else:
        _need(b".." not in word and re.fullmatch(
            rb"(?:\.\/)?(?:[\w.-]+/)*[\w.+-]+\.(?:o|os|obj|a(?:\([\w.-]+\))?|so(?:\.\d+)*)", word),
            "invalid GNU relative input")


def _gnu(data, prefix, target):
    """Accept only modeled GNU ld records. Keep even discarded lines verbatim."""
    pre, memory = data.split(b"Linker script and memory map\n")
    archive, discarded = pre.split(b"Discarded input sections\n")
    discarded, config = discarded.split(b"Memory Configuration\n")
    fmt = b"elf64-x86-64" if target == "linux-x64" else b"elf64-littleaarch64"
    outputs = re.findall(rb"^OUTPUT\(([^ ]+) ([\w-]+)\)$", memory, re.M)
    _need(len(outputs) == 1 and outputs[0][1] == fmt, "wrong GNU output")
    output = outputs[0][0]
    _need(re.fullmatch(PROGRAM, output) or
          output.startswith(prefix) and re.fullmatch(APP, output[len(prefix):]) or
          re.fullmatch(rb"(?:\.libs/)?lib[\w+-]+\.so(?:\.\d+)*", output), "unexpected GNU output name")
    # GNU ld can spell multiple archive members identically without assigning
    # them distinct IDs. Preserve the printed input and all occurrence rows.
    # Native archive member ordinals must come from the separate archive audit.
    owners = {}

    def owner(path):
        _gnu_path(path, prefix)
        if path not in owners:
            _need(len(owners) < 65536, "excessive GNU input names")
            owners[path] = (dict(name_sha256=_sha(path), live=0, dead=0, size=0, selections=0),
                            set(), hashlib.sha256(), hashlib.sha256())
        return owners[path]

    for line in config.split(b"\n"):
        _need(not line or re.fullmatch(rb"Name +Origin +Length +Attributes *|\*default\* +0x[\da-f]+ +0x[\da-f]+ *", line),
              "unknown GNU memory configuration")
    for line in archive.split(b"\n"):
        if not line or line in (b"Archive member included to satisfy reference by file (symbol)",
                                b"As-needed library included to satisfy reference by file (symbol)"):
            continue
        _need(len(line) <= 4096 and not PRIVATE.search(line), "unsafe GNU inclusion")
        for i, token in enumerate(line.split()):
            if token.startswith(b"("):
                _need(re.fullmatch(rb"\([\w.$@+-]+\)", token), "unrecognized GNU dependency")
            else:
                _gnu_path(token, prefix)
                if not i and not line.startswith((b" ", b"\t")):
                    owner(token)[0]["selections"] += 1
    counters = dict(loads=0, live=0, dead=0)
    text = None
    for dead, part in ((True, discarded), (False, memory)):
        pending = continuation = None
        for raw in part.split(b"\n"):
            _need(len(raw) <= 4096 and not PRIVATE.search(raw), "unsafe GNU record")
            line = b" ".join(raw.split())
            if not line or not dead and (line in (b"START GROUP", b"END GROUP")
                                         or raw == b"OUTPUT(" + output + b" " + fmt + b")"):
                _need(not pending, "broken GNU section continuation")
                continuation = None
                continue
            if line.startswith(b"LOAD "):
                _need(not dead and not pending, "misplaced GNU load")
                owner(line[5:])
                continuation = None
                counters["loads"] += 1
                continue
            # Input section, possibly wrapped onto two lines.
            if re.fullmatch(rb"\.[\w.$+-]+", line):
                _need(not pending, "missing GNU section extent")
                pending = raw
                continue
            section = re.fullmatch(rb"(?:(\.[\w.$+-]+|\*fill\*) )?(0x[\da-f]+) (0x[\da-f]+)(?: (\S+))?", line)
            if section:
                label, start, size, path = section.groups()
                _need(not pending or not label, "broken GNU section continuation")
                if pending:
                    label = pending.strip()
                continuation = None
                if path and label != b"*fill*":
                    _need(label, "unqualified GNU input section")
                    entry, names, live_hash, dead_hash = owner(path)
                    entry["dead" if dead else "live"] += 1
                    record = (pending + b"\n" if pending else b"") + raw + b"\n"
                    (dead_hash if dead else live_hash).update(record)
                    if not dead and int(size, 16) and not label.startswith((b".debug", b".comment", b".note")):
                        names.add(label)
                        entry["size"] += int(size, 16)
                        if path.endswith((b"libgit.a(tree.o)", b"libgit.a(fsck.o)")):
                            continuation = names
                elif label == b"*fill*" and path:
                    _need(re.fullmatch(rb"[\da-f]+", path), "invalid GNU fill")
                if label == b".text" and not path and not dead and not raw.startswith(b" "):
                    _need(text is None, "repeated GNU text output")
                    text = [int(start, 16), int(size, 16)]
                counters["dead" if dead else "live"] += 1
                pending = None
                continue
            _need(not pending, "missing GNU section continuation")
            if re.fullmatch(rb"0x[\da-f]+ [\w.$@+-]+", line):
                if continuation is not None and re.fullmatch(rb"0x[\da-f]+ \w+", line):
                    continuation.add(line.split()[1])
                continue
            # Linker-script selectors, arithmetic and generated definitions.
            continuation = None
            line = re.sub(rb'"(?:text|rodata|data|ldata)-segment"', b"SEGMENT", line)
            _need(not dead and not any(c in line for c in (b"/", b"\\", b":", b"@", b'"', b"'"))
                  and re.fullmatch(rb"(?:\*\(.*\)|(?:0x[\da-f]+|\[!provide\]) "
                                   rb"(?:PROVIDE(?:_HIDDEN)? \(.+\)|[\w.]+ = .+)|"
                                   rb"(?:\.|[\w.]+) = .+|(?:0x[\da-f]+ )?\(size before relaxing\))", line)
                  and re.fullmatch(rb"[\w.$*=+!<>&~ |,()\[\]?-]+", line), "unrecognized GNU map record")
        _need(not pending, "truncated GNU section")
    _need(counters["loads"] and counters["live"] and text and text[1], "missing live GNU map records")
    rows = []
    for entry, labels, live_hash, dead_hash in owners.values():
        digest = _sha(b"\n".join(sorted(labels)))
        rows.append(dict(entry, distinct=len(labels), evidence=digest, replay_evidence=digest,
                         ordered_live=live_hash.hexdigest(), ordered_dead=dead_hash.hexdigest()))
    return dict(text=text, owners=rows, **counters)


def _elf_text(data, target, expected):
    _need(type(data) is bytes and 64 <= len(data) <= 1 << 30 and data[:6] == b"\x7fELF\x02\x01",
          "invalid ELF image")
    machine, = struct.unpack_from("<H", data, 18)
    start, = struct.unpack_from("<Q", data, 40)
    width, count, strings = struct.unpack_from("<HHH", data, 58)
    _need(machine == (62 if target == "linux-x64" else 183) and width == 64
          and 0 < strings < count and start + count*width <= len(data), "wrong ELF section table")
    offset, length = struct.unpack_from("<QQ", data, start + strings*width + 24)
    _need(offset + length <= len(data), "invalid ELF name table")
    found = []
    for i in range(count):
        name, kind, flags, address, pos, size = struct.unpack_from("<IIQQQQ", data, start + i*width)
        if name + 6 <= length and data[offset + name:offset + name + 6] == b".text\0":
            _need(kind == 1 and flags & 6 == 6 and size and pos + size <= len(data)
                  and [address, size] == expected, "wrong ELF text coverage")
            found.append(_sha(data[pos:pos + size]))
    _need(len(found) == 1, "missing or ambiguous ELF text")
    return found[0]


def _parse(data, kind, target, root, *, replay=False, image=None):
    prefix = _guard(data, kind, target, root)
    if target == MAC and kind == "map":
        result, info = _apple(data, prefix, replay, image)
        size = info.pop("original_size")
        digest = info.pop("recovered_sha256")
        info.pop("checked")
    else:
        _need(data.isascii() and all(v in (9, 10) or 32 <= v < 127 for v in data),
              "unknown bytes in linker or symbol record")
        if kind == "symbols":
            info = _nm(data) if target == MAC else _readelf(data)
        else:
            info = _gnu(data, prefix, target)
        result, size, digest = data, len(data), _sha(data)
    _need(0 < size <= LIMIT, "invalid reconstructed map size")
    return dict(schema=1, kind=kind, target=target, size=size, sha256=digest,
                replay_size=len(result), replay_sha256=_sha(result), **info), result


def project(data: bytes, kind: str, target: str, root: Path) -> tuple[dict, bytes]:
    """Produce a private manifest and byte-preserving replay except literal bodies."""
    manifest, result = _parse(data, kind, target, root)
    _need(manifest["size"] == len(data) and manifest["sha256"] == _sha(data),
          "source map was not consumed exactly")
    return manifest, result


def validate(data: bytes, kind: str, target: str, root: Path) -> dict:
    return project(data, kind, target, root)[0]


def _compare(actual, manifest):
    # Without the original the trust anchor for these exact fields is the
    # separately authenticated producer manifest. Never label them rechecked.
    _need(type(manifest) is dict, "missing map manifest")
    if actual["sha256"] is None:
        digest = manifest.get("sha256")
        _need(type(digest) is str and SHA.fullmatch(digest), "invalid original digest")
        actual["sha256"] = digest
    if "owners" in actual:
        owners = manifest.get("owners")
        _need(type(owners) is list and len(owners) == len(actual["owners"]), "changed owner count")
        for owner, item in zip(actual["owners"], owners):
            if owner["evidence"] is None:
                _need(type(item) is dict and type(item.get("evidence")) is str and SHA.fullmatch(item["evidence"]),
                      "invalid original owner digest")
                owner["evidence"] = item["evidence"]
    try:
        _need(json.dumps(actual, sort_keys=True, allow_nan=False) ==
              json.dumps(manifest, sort_keys=True, allow_nan=False), "link evidence differs")
    except (TypeError, RecursionError) as exc:
        raise ValueError("invalid link evidence manifest") from exc


def verify_projection(replay: bytes, manifest: dict, kind: str, target: str, root: Path, *,
                      original: bytes | None = None) -> dict:
    """Reparse the replay. Supply original inside the job before any transfer."""
    actual, canonical = _parse(replay, kind, target, root, replay=True)
    _need(canonical == replay, "noncanonical link projection")
    raw_verified = actual["sha256"] is not None
    _compare(actual, manifest)
    if original is not None:
        proof, expected = project(original, kind, target, root)
        _need(expected == replay, "projection does not reproduce original records")
        _compare(proof, manifest)
        raw_verified = True
    return dict(original_verified=raw_verified, replay_sha256=actual["replay_sha256"])


def verify_loaded(replay: bytes, image: bytes, target: str, root: Path, *, manifest=None) -> dict:
    """Check a shipped image. Never infer discarded bytes from a running image.

    Compare text_sha256 with the independent unstripped code witness. On
    Darwin, supplying manifest additionally checks the full original live
    label-set digests per owner. The raw digest cannot be reconstructed if
    any discarded literal was nonempty.
    """
    info = _mach_image(image) if target == MAC else None
    actual, canonical = _parse(replay, "map", target, root, replay=True, image=info)
    _need(canonical == replay, "noncanonical link projection")
    recovered = actual["sha256"]
    if manifest is not None:
        _compare(actual, manifest)
    if target == MAC:
        section, = [s for s in info[0] if s["section"] == "__text"]
        start = info[1][section["address"]]
        text = _sha(image[start:start + section["size"]])
    else:
        text = _elf_text(image, target, actual["text"])
    return dict(checked=actual.get("live_literals", 0), unrecoverable=actual.get("nonempty_dead_literals", 0),
                image_sha256=_sha(image), text_sha256=text, recovered_sha256=recovered,
                replay_sha256=actual["replay_sha256"], owners=actual.get("owners", []))
