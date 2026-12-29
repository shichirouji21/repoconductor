"""Reconcile build log spellings with already validated compiler arguments.

Keep whitespace, quoting and physical continuations as typed observations.
A shell command printed by make and an echo of existing arguments are
different formats. Never evaluate either one or infer argv from an echo.
"""

import hashlib
import re
import shlex

from gmp import need


CONTINUATION = b"\\\n"


def _forms(word, literal):
    if literal:
        return [word]
    escaped = word.replace('"', '\\"')
    forms = [word, escaped, '"' + word + '"', "'" + word + "'"]
    if "=" in word:
        key, _, arg = word.partition("=")
        forms.extend([key + '="' + escaped.partition("=")[2] + '"', key + "='" + arg + "'"])
    if word.startswith("-I"):
        forms.append('-I"' + word[2:] + '"')
    return forms


def capture(raw, argv, literal=False):
    """The input is one bounded command, without its final line terminator."""
    need(type(raw) is bytes and 0 < len(raw) <= 256 << 10, "bad compiler display size")
    parts = raw.split(CONTINUATION)
    breaks, offset = [], 0
    for part in parts[:-1]:
        offset += len(part)
        breaks.append(offset)
    line = b"".join(parts).decode("ascii")
    gaps, style = [], []
    pos = 0
    for word in argv:
        end = re.compile(r"[ \t]*").match(line, pos).end()
        gaps.append(line[pos:end].replace(" ", "s").replace("\t", "t"))
        for index, form in enumerate(_forms(word, literal)):
            pos = end + len(form)
            if line.startswith(form, end) and (pos == len(line) or line[pos] in " \t"):
                style.append(index)
                break
        else:
            raise ValueError("unrecognized compiler display spelling")
    gaps.append(line[pos:].replace(" ", "s").replace("\t", "t"))
    value = dict(style=style, gaps=gaps, breaks=breaks, size=len(raw), sha256=hashlib.sha256(raw).hexdigest())
    need(replay(value, argv, literal) == raw, "compiler display lost bytes")
    return value


def replay(row, argv, literal=False):
    need(type(row) is dict and row.keys() == {"style","gaps","breaks","size","sha256"}
         and type(row["style"]) is list and type(row["gaps"]) is list and type(row["breaks"]) is list
         and type(row["size"]) is int and 0 < row["size"] <= 256 << 10 and len(row["breaks"]) <= 128
         and 0 < len(argv) == len(row["style"]) == len(row["gaps"]) - 1 <= 8192,
         "invalid compiler display")
    parts = []
    for gap in row["gaps"]:
        need(type(gap) is str and re.fullmatch("[st]{0,128}", gap), "invalid display separator")
    for word, style, gap in zip(argv, row["style"], row["gaps"][:-1], strict=True):
        forms = _forms(word, literal)
        need(type(style) is int and 0 <= style < len(forms), "unknown compiler display quote")
        parts.extend([gap.replace("s", " ").replace("t", "\t"), forms[style]])
    parts.append(row["gaps"][-1].replace("s", " ").replace("t", "\t"))
    line = "".join(parts)
    need(line.isascii() and all(c.isprintable() or c == "\t" for c in line)
         and (line.split(" ") if literal else shlex.split(line)) == argv, "compiler display disagrees with arguments")
    pieces, pos = [], 0
    for end in row["breaks"]:
        need(not literal and type(end) is int and pos < end < len(line)
             and (line[end-1].isspace() or line[end].isspace()), "invalid compiler display continuation")
        pieces.append(line[pos:end].encode())
        pos = end
    raw = CONTINUATION.join([*pieces, line[pos:].encode()])
    need(len(raw) == row["size"] and hashlib.sha256(raw).hexdigest() == row["sha256"],
         "changed compiler display")
    return raw


def _rows(data):
    lines = data.split(b"\n")
    pos = 0
    while pos < len(lines):
        start = pos
        while lines[pos].endswith(b"\\"):
            pos += 1
            need(pos < len(lines) and pos - start <= 128, "truncated compiler display")
        yield start + 1, b"\n".join(lines[start:pos + 1])
        pos += 1


# One measured combined stream. The entire command lies between two
# fragments of one diagnostic. These identities apply only to that stream.
SSH_LOG = "5c8672e3dcee3ab38a1cbd3d66f5930b755bd9ead2f886fb1303466d62ad1037"
SSH_COMMAND = "4c41825b962772c1408ed0d63c2dc088a1daf11e4ee905f09a063b1ebe2c2368"


def _boundary(stage, digest, key, row):
    if stage != "ssh" or digest != SSH_LOG or key != SSH_COMMAND:
        need(row["prefix"] is None, "uncertain compiler display boundary")
        return
    expected = dict(size=64, sha256="721fb6a72d9338aadd54274198625cc01c21a46911017eedf48a467c4ea9c993",
                    next_size=9, next_sha256="a48eea167dc516d5b854505c26637eab5fd084ae8efa8ca51b537edfa0e53470")
    need(row["line"] == 1045 and row["prefix"] == expected and row["layout"]["size"] == 1508
         and row["layout"]["sha256"] == "e17af55320057c949b01c94bdd31a72e240846a1f7a34d8dcf34694a4f9765a4",
         "changed interleaved diagnostic or command")


def recorded(data, stage, records):
    """Match the separate command records, preserving each actual spelling."""
    found = {}
    digest = hashlib.sha256(data).hexdigest()
    pending = {tuple(record["argv"]): key for key, record in records.items()}
    need(len(pending) == len(records), "ambiguous compiler command")
    for number, line in _rows(data):
        prefix, sep, body = line.partition(b"record-cc ")
        if not sep or line.startswith(b"run "):
            continue
        if stage == "toybox" and body.endswith(b" -o /dev/null"):
            # These are link capability probes, not the applet build.
            need(b"TOYBOX_VERSION" not in body and b"generated/unstripped" not in body,
                 "unexpected Toybox probe")
            continue
        diagnostic = None
        if prefix:
            need(stage == "ssh" and digest == SSH_LOG, "uncertain compiler display boundary")
            suffix = data.split(b"\n")[number]
            diagnostic = dict(size=len(prefix), sha256=hashlib.sha256(prefix).hexdigest(),
                              next_size=len(suffix), next_sha256=hashlib.sha256(suffix).hexdigest())
        literal = stage == "toybox"
        command = body.replace(CONTINUATION, b"").decode("ascii")
        words = tuple(command.split(" ") if literal else shlex.split(command))
        need(words in pending, "compiler display without matching command")
        key = pending.pop(words)
        found[key] = dict(line=number, prefix=diagnostic, layout=capture(
            sep + body, ["record-cc", *records[key]["argv"]], literal))
        _boundary(stage, digest, key, found[key])
    need(not pending, "missing compiler display")
    return found


def reconcile(stage, info, records):
    rows = info["recorded"]
    need(type(rows) is dict and rows.keys() == records.keys(), "wrong compiler display set")
    if stage == "ssh" and info["sha256"] == SSH_LOG:
        need(SSH_COMMAND in rows, "missing interleaved SSH command")
    occupied = {r["line"] for r in info["invocations"]}
    for marker in info["markers"]:
        need(type(marker["physical"]) is int and 1 <= marker["physical"] <= 3,
             "bad generator physical extent")
        occupied.update(range(marker["line"], marker["line"] + marker["physical"]))
    for digest, row in rows.items():
        need(type(row) is dict and row.keys() == {"line","prefix","layout"}
             and type(row["line"]) is int and 0 < row["line"] <= info["size"], "bad compiler display index")
        body = replay(row["layout"], ["record-cc", *records[digest]["argv"]], stage == "toybox")
        _boundary(stage, info["sha256"], digest, row)
        region = set(range(row["line"], row["line"] + body.count(b"\n") + 1))
        if row["prefix"] is not None:
            region.add(row["line"] + 1)
        need(not region.intersection(occupied), "overlapping compiler displays")
        occupied.update(region)
