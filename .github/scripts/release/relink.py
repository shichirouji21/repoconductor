"""Private verification of two independent kit invocations.

Both invocations start at the same absent pathname. Keep the first
directory intact at a new name. Guessing which bytes matter in a UUID
or a signature is not a valid equality test.
"""

import ctypes
import hashlib
import os
from pathlib import Path
import re
import stat
import sys
import time

import archives
import gmp
from gmp import need
import identity
import rebuild
import sources


def digest(value):
    return hashlib.sha256(identity.encode(value)).hexdigest()


def _id(info):
    return digest([info.st_dev, info.st_ino, info.st_uid, info.st_mode])


def directory(path):
    info = path.lstat()
    need(path.resolve(strict=True) == path and stat.S_ISDIR(info.st_mode)
         and info.st_uid == os.getuid() and stat.S_IMODE(info.st_mode) == 0o700,
         "expected a private, owned kit directory")
    return _id(info)


def _file(path):
    info = path.lstat()
    need(stat.S_ISREG(info.st_mode) and info.st_uid == os.getuid() and info.st_nlink == 1
         and path.resolve(strict=True) == path, "shared or indirect build file")
    return dict(identity=_id(info), size=info.st_size, sha256=archives.digest(path))


def snapshot(root):
    """Cover the complete first build on both sides of the move."""
    original = directory(root)
    device = root.stat().st_dev
    entries = {}
    for path in root.rglob("*"):
        rel = path.relative_to(root).as_posix()
        info = path.lstat()
        need(info.st_dev == device and info.st_uid == os.getuid(), "foreign build entry")
        if stat.S_ISLNK(info.st_mode):
            link = os.readlink(path)
            need(not Path(link).is_absolute() and path.resolve(strict=True).is_relative_to(root),
                 "external link in kit workspace")
            row = dict(identity=_id(info), link=link)
        elif stat.S_ISDIR(info.st_mode):
            row = dict(identity=_id(info))
        else:
            row = _file(path)
        entries[rel] = row
    need(entries and directory(root) == original, "empty or changed build workspace")
    return dict(root=original, files=digest(entries), count=len(entries))


def exclusive(fd, src, dest):
    """One same-parent rename. Never fall back to a check followed by replace."""
    libc = ctypes.CDLL(None, use_errno=True)
    if sys.platform == "darwin":
        change, flag = libc.renameatx_np, 4  # RENAME_EXCL
    elif sys.platform == "linux":
        change, flag = libc.renameat2, 1  # RENAME_NOREPLACE
    else:
        raise ValueError("unsupported kit verification platform")
    change.argtypes = [ctypes.c_int, ctypes.c_char_p, ctypes.c_int, ctypes.c_char_p, ctypes.c_uint]
    change.restype = ctypes.c_int
    if change(fd, os.fsencode(src), fd, os.fsencode(dest), flag) != 0:
        error = ctypes.get_errno()
        raise OSError(error, os.strerror(error))


def move(work, parent, initial, owner):
    """Leave a failed move in place. Never overwrite or discard either side."""
    current, saved = work / "relink", work / "substitute"
    need(directory(work) == parent, "changed workspace parent")
    need(not os.path.lexists(saved), "occupied substitution destination")
    need(snapshot(current) == initial, "changed build before move")
    owner.idle()
    fd = os.open(work, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
    try:
        owner = os.fstat(fd)
        child = os.stat(current.name, dir_fd=fd, follow_symlinks=False)
        need(_id(owner) == parent and child.st_dev == owner.st_dev and
             _id(child) == initial["root"], "different build workspace")
        exclusive(fd, current.name, saved.name)
        need(not os.path.lexists(current) and directory(work) == parent and snapshot(saved) == initial,
             "changed build after move")
    finally:
        os.close(fd)


def provider(root, target):
    """Resolve the private link and loader names to the same regular file."""
    folder = root / "prefix/lib"
    need(folder.resolve(strict=True) == folder and folder.is_dir(), "indirect GMP directory")
    mac = target == "macos-arm64"
    names = (gmp.name(target), "libgmp.dylib" if mac else "libgmp.so")
    aliases = {}
    image = None
    pattern = r"libgmp(?:\.10)?\.dylib" if mac else r"libgmp\.so(?:\.10(?:\.\d+\.\d+)?)?"
    for name in names:
        path = folder / name
        seen = set()
        while path.is_symlink():
            link = os.readlink(path)
            need(path.name not in seen and re.fullmatch(pattern, link), "unreviewed GMP link")
            seen.add(path.name)
            aliases[path.name] = link
            path = folder / link
        need(path.is_file() and (image is None or image == path), "missing or different GMP provider")
        image = path
    record = _file(image)
    return image, dict(record, basename=image.name, aliases=aliases)


# Authenticated GMP 6.3.0 source and the exact separate marker edits.
EDITS = {
    "version.c": ("a7e4f8e3312209a75c2d8257b898463c910dc91715595377d5a263f601189de2",
                  "095352d3b2dcad91f6530fa5f74a4cd1a499676bfadcaa67b7779c59cd0a25c9"),
    "mpn/generic/mul.c": ("923f006b6b7e407f8c4ea5dbc3516473068e6498ee4cc775480bde34593d90d7",
                          "9e5839bf1a3d9a6b64fbe845ad900f30340b6fbb894ae0dfda28e39ba224cdd0"),
    "mpn/generic/set_str.c": ("fdcf85794b8febceb857f0680e7001ec659db6d1d95b25f2d0cec551ab21e92a",
                              "926f7d2fe2de77730a6bbc4097a3cfef09e329d36755d5106bd89ab581100772"),
}


def _inputs(target):
    pins = sources.lock(target)
    tools = rebuild.tools(target, "relink")
    return {name: pin["sha256"] for name, pin in pins.items()
            if name in tools or name == gmp.SOURCE or pin["kind"] == "haskell"}


def _plan(target, role):
    action = "gmp" if role == "substitute" else "relink"
    platform = {"macos-arm64": ["--build=aarch64-apple-darwin"],
                "linux-arm64": ["--build=aarch64-unknown-linux-gnu"],
                "linux-x64": ["--build=x86_64-pc-linux-gnu", "--enable-fat"]}[target]
    return dict(action=action, flags=["-IB", "--test-marker"], path="relink",
                cache=action == "relink", jobs=4, deployment="11.0" if target=="macos-arm64" else None,
                options=["--enable-shared", "--disable-static", "--with-pic", *platform])


def _review(tree, tools, target):
    kit = tree / "licenses/source"
    scripts = kit / "scripts"
    need({p.name for p in scripts.iterdir()} == set(rebuild.RECIPES), "wrong relink recipe set")
    for name in rebuild.RECIPES:
        need(archives.digest(scripts / name) == archives.digest(Path(__file__).with_name(name)),
             "changed relink recipe")
    inputs = _inputs(target)
    cache = rebuild.tools(target, "relink")
    need({p.name for p in tools.iterdir()} == cache, "wrong relink tool cache")
    for name, expected in inputs.items():
        path = (tools if name in cache else kit / "archives") / name
        need(path.resolve(strict=True) == path and archives.digest(path) == expected, "changed kit input")
    import tarfile
    expected = {"gmp-6.3.0/" + key: hashes[0] for key, hashes in EDITS.items()}
    with tarfile.open(kit / "archives" / gmp.SOURCE, "r|xz") as reader:
        for record in reader:
            if record.name in expected:
                need(record.isfile() and record.size <= 2 << 20, "invalid GMP marker source")
                with reader.extractfile(record) as raw:
                    need(hashlib.file_digest(raw, "sha256").hexdigest() == expected.pop(record.name),
                         "unreviewed GMP marker source")
    need(not expected, "missing GMP marker source")
    return dict(inputs=inputs, recipes={p: archives.digest(scripts / p) for p in rebuild.RECIPES},
                interpreter=archives.digest(Path(sys.executable).resolve()))


def _built(path, target, role):
    inputs = _inputs(target)
    if role == "substitute":
        inputs = {gmp.SOURCE: inputs[gmp.SOURCE]}
    files = path / "inputs"
    need({p.name for p in files.iterdir()} == inputs.keys(), "unexpected kit build inputs")
    identities = {}
    for key, h in inputs.items():
        item = _file(files / key)
        need(item["sha256"] == h, "stale copied kit input")
        identities[key] = item["identity"]
    edited = {}
    for key, pair in EDITS.items():
        f = _file(path / "integer/gmp-6.3.0" / key)
        need(f["sha256"] == pair[1], "unexpected GMP marker edit")
        edited[key] = f["identity"]
    image, details = provider(path, target)
    need(gmp.MARK.encode() in image.read_bytes(), "missing provider marker")
    return dict(directory=directory(path), provider=details, inputs=identities, edits=edited)


def _log(raw, workspace, target, role, image):
    # This log is private. Retain the checked command positions, not build output.
    lines = raw.splitlines()
    prefix = workspace / "relink/prefix"
    options = _plan(target, role)["options"]
    expected = ["run ./configure --prefix=" + str(prefix) + " " + " ".join(options),
                "run make -j4", "run make install",
                "library " + image["basename"] + " " + image["sha256"]]
    # A Linux relink can build patchelf after GMP using the same make command.
    # Delimit this build by the exact library receipt.
    marker = expected[-1].encode()
    need(lines.count(marker) == 1, "wrong GMP library receipt")
    lines = lines[:lines.index(marker) + 1]
    positions = []
    for command in expected:
        encoded = command.encode()
        need(lines.count(encoded) == 1, "missing or ambiguous GMP build command")
        positions.append(lines.index(encoded) + 1)
    need(positions == sorted(positions), "unordered GMP commands")
    return dict(sha256=hashlib.sha256(raw).hexdigest(), size=len(raw), lines=positions)


def _build(tree, work, tools, target, role, parent, reviewed, owner):
    owner.check()
    script = tree / "licenses/source/scripts/rebuild.py"
    spec = _plan(target, role)
    base = work / spec["path"]
    argv = [str(Path(sys.executable).resolve()), "-IB", str(script), spec["action"], str(base)]
    if spec["cache"]:
        argv.append(str(tools))
    argv.append("--test-marker")
    log = work / (role + ".log")
    scratch = work / (role + "-private")
    scratch.mkdir(mode=0o700)
    isolated = directory(scratch)
    need(directory(work) == parent and _review(tree, tools, target) == reviewed, "changed workspace inputs")
    need(not os.path.lexists(base) and not os.path.lexists(log.with_suffix(".log.json")),
         "occupied build destination")
    start = time.monotonic_ns()
    launch = owner.run(role, argv, work, log,
                       {"PATH":rebuild.native.SYSTEM, "HOME":str(scratch), "TMPDIR":str(scratch)})
    owner.check()
    end = time.monotonic_ns()
    need(directory(work) == parent and directory(scratch) == isolated
         and _review(tree, tools, target) == reviewed, "changed kit input during build")
    result = _built(base, target, role)
    raw = log.read_bytes()
    receipt = identity.decode(log.with_suffix(".log.json").read_bytes())
    proof = _log(raw, work, target, role, result["provider"])
    need(receipt == dict(exit=0, sha256=proof["sha256"]), "changed kit process receipt")
    return dict(plan=spec, argv=digest(argv), scratch=isolated, start=start, end=end,
                exit=0, waited=launch["pid"], group_clear=True, start_record=launch["owner"],
                completion=launch["completion"], log=proof, built=result)


def _save(path, value):
    with path.open("xb") as file:
        file.write(identity.encode(value))


def build_pair(tree, work, tools, target, owner):
    """Run only on private, authenticated data in a dedicated verifier."""
    parent = directory(work)
    current, saved = work / "relink", work / "substitute"
    need(not os.path.lexists(saved) and not os.path.lexists(current), "occupied build workspace")
    reviewed = _review(tree, tools, target)
    first = _build(tree, work, tools, target, "substitute", parent, reviewed, owner)
    initial = snapshot(current)
    need(first["built"]["directory"] == initial["root"], "stale first build")
    _save(work / "before-move.json", dict(first=first, tree=initial, parent=parent, reviewed=reviewed))
    owner.check()
    move(work, parent, initial, owner)
    owner.idle()
    moved = _built(saved, target, "substitute")
    need(moved == first["built"] and not os.path.lexists(current), "changed first build")
    after = time.monotonic_ns()
    _save(work / "after-move.json", dict(moved=moved, at=after, tree=initial))
    second = _build(tree, work, tools, target, "relink", parent, reviewed, owner)
    result = dict(schema=1, target=target, parent=parent, reviewed=reviewed,
                  modifications={k: dict(before=a, after=b) for k,(a,b) in EDITS.items()},
                  first=first, second=second, original=initial, moved=moved, moved_ns=after,
                  scope=archives.digest(work / "scope.json"),
                  link_provider="relink", active_copy_source="substitute")
    check_pair(work, target, result)
    owner.require(("substitute", "relink"))
    return result


def check_pair(work, target, result):
    """Revalidate both physical outputs and compare every provider byte."""
    first, second = result["first"]["built"], result["second"]["built"]
    left, right = work / "substitute", work / "relink"
    need(directory(work) == result["parent"] and snapshot(left) == result["original"]
         and first == result["moved"] == _built(left, target, "substitute")
         and second == _built(right, target, "relink"), "changed independent output")
    a, _ = provider(left, target)
    b, _ = provider(right, target)
    need(not a.samefile(b) and a.read_bytes() == b.read_bytes(), "different test providers in relink and replacement")
    need(first["directory"] != second["directory"] and result["first"]["scratch"] != result["second"]["scratch"],
         "reused physical build workspace")
    return a, b


def consumer(root, target, result):
    binary = Path((root / "program/binary").read_text().strip())
    need(binary.is_relative_to(root / "dist") and binary.resolve(strict=True) == binary,
         "indirect relink binary")
    library = "libgmp.dylib" if target == "macos-arm64" else "libgmp.so"
    link = root / "prefix/lib" / library
    _, supplied = provider(root.parent / "substitute", target)
    selected, built = provider(root, target)
    need(link.resolve(strict=True) == selected and built == result["second"]["built"]["provider"]
         and supplied == result["first"]["built"]["provider"], "wrong private link input")
    return dict(binary=archives.digest(binary), installed=archives.digest(root / "stage/bin/repoconductor"),
                plan=archives.digest(root / "program/plan.json"), map=archives.digest(root / "program/link.map"),
                linked_from=built["identity"], supplied_from=supplied["identity"])


def recheck(tree, work, target, pair):
    need((work / "kit-built.json").read_bytes() == identity.encode(pair) and
         pair["scope"] == archives.digest(work / "scope.json") and
         _review(tree, work / "tools", target) == pair["reviewed"], "changed kit proof scope or inputs")
    check_pair(work, target, pair)
    need(consumer(work / "relink", target, pair) == pair["consumer"], "relinked consumer changed")
    for role, key in (("substitute", "first"), ("relink", "second")):
        file = work / (role + ".log")
        log = pair[key]["log"]
        need(archives.digest(file) == log["sha256"] and archives.size(file) == log["size"]
             and identity.decode(file.with_suffix(".log.json").read_bytes()) ==
             {"exit": 0, "sha256": log["sha256"]}, "rebuild log or status changed")


def _alias_check(item, target):
    identity._fields(item, ("identity", "size", "sha256", "basename", "aliases"), "kit provider")
    identity._hex(item["identity"])
    identity._hex(item["sha256"])
    identity._number(item["size"], "provider size", 256 << 20)
    links = item["aliases"]
    need(type(links) is dict and len(links) <= 2, "wrong kit aliases")
    mac = target == "macos-arm64"
    names = (gmp.name(target), "libgmp.dylib" if mac else "libgmp.so")
    pattern = r"libgmp\.10\.dylib" if mac else r"libgmp\.so\.10(?:\.\d+\.\d+)?"
    need(type(item["basename"]) is str and re.fullmatch(pattern, item["basename"])
         and links.keys() <= set(names), "unreviewed kit library version")
    for name in names:
        visited = set()
        while name in links:
            need(name not in visited, "cyclic kit library alias")
            visited.add(name)
            name = links[name]
            need(type(name) is str and re.fullmatch(pattern, name), "unsafe kit library alias")
        need(name == item["basename"], "disconnected kit provider")


def validate(result, row, active, linkage):
    """Check both builds against the separately bound archive, map and active proof."""
    try:
        _validate(result, row, active, linkage)
    except (AttributeError, IndexError, KeyError, TypeError, RecursionError, UnicodeError) as exc:
        raise ValueError("invalid or incomplete kit evidence") from exc


def _validate(result, row, active, linkage):
    target = row["target"]
    identity._fields(result, ("schema", "target", "parent", "reviewed", "first", "second", "original", "modifications",
                              "moved", "moved_ns", "scope", "link_provider", "active_copy_source",
                              "consumer", "after"), "kit proof")
    identity._number(result["schema"], "kit schema", 1)
    need(result["modifications"] == {k:dict(before=a, after=b) for k,(a,b) in EDITS.items()},
         "changed GMP transformation")
    identity._hex(result["parent"])
    need(result["target"] == target and result["scope"] == active["window"]["scope"] and
         result["link_provider"] == "relink" and result["active_copy_source"] == "substitute",
         "wrong kit proof scope or roles")
    reviewed = result["reviewed"]
    identity._fields(reviewed, ("inputs", "recipes", "interpreter"), "kit inputs")
    identity._hex(reviewed["interpreter"])
    recipes = {k: row["files"]["licenses/source/scripts/" + k]["sha256"] for k in rebuild.RECIPES}
    for h in recipes.values():
        identity._hex(h)
    inputs = _inputs(target)
    need(reviewed["inputs"] == inputs and reviewed["recipes"] == recipes and
         active["relink_inputs"]["recipe"] == recipes["rebuild.py"], "stale kit inputs")
    need(row["files"]["licenses/source/archives/" + gmp.SOURCE]["sha256"] == inputs[gmp.SOURCE],
         "wrong GMP source archive")
    original = result["original"]
    identity._fields(original, ("root", "files", "count"), "first workspace")
    identity._hex(original["files"])
    identity._number(original["count"], "workspace entries")
    seen = {result["parent"]}
    for index, role in (("first", "substitute"), ("second", "relink")):
        record = result[index]
        identity._fields(record, ("plan", "argv", "scratch", "start", "end", "exit", "waited", "group_clear",
                                  "start_record", "completion", "log", "built"), "kit invocation")
        identity._hex(record["argv"])
        for key in ("start_record", "completion"):
            identity._hex(record[key])
            need(record[key] not in seen, "stale kit generation")
            seen.add(record[key])
        for name in ("waited", "start", "end"):
            identity._number(record[name], "kit process identity or timing")
        need(identity.encode(record["plan"]) == identity.encode(_plan(target, role))
             and type(record["exit"]) is int and record["exit"] == 0 and record["group_clear"] is True,
             "unsuccessful or unexpected kit invocation")
        log = record["log"]
        identity._fields(log, ("sha256", "size", "lines"), "kit command log")
        identity._hex(log["sha256"])
        identity._number(log["size"], "kit log bytes", 1 << 30)
        need(type(log["lines"]) is list and len(log["lines"]) == 4 and
             all(type(t) is int and 0 < t <= log["size"] for t in log["lines"])
             and sorted(set(log["lines"])) == log["lines"], "incomplete GMP build commands")
        built = record["built"]
        identity._fields(built, ("directory", "provider", "inputs", "edits"), "GMP construction")
        identity._fields(built["inputs"], {gmp.SOURCE} if role == "substitute" else inputs, "kit source set")
        identity._fields(built["edits"], EDITS, "kit marker edits")
        _alias_check(built["provider"], target)
        for h in (record["scratch"], built["directory"], built["provider"]["identity"],
                  *built["inputs"].values(), *built["edits"].values()):
            identity._hex(h)
            need(h not in seen, "shared workspace or build input")
            seen.add(h)
    first, second = result["first"], result["second"]
    identity._number(result["moved_ns"], "move time")
    need(first["start"] <= first["end"] < result["moved_ns"] <= second["start"] <= second["end"]
         <= active["window"]["begin"] <= active["window"]["end"] <= result["after"],
         "unordered kit creation or measurement")
    identity._number(result["after"], "final check")
    need(first["argv"] != second["argv"] and first["log"]["sha256"] != second["log"]["sha256"]
         and first["built"]["directory"] == original["root"]
         and identity.encode(first["built"]) == identity.encode(result["moved"]),
         "changed inputs across workspace move")
    left = first["built"]["provider"]
    right = second["built"]["provider"]
    need(left["sha256"] == right["sha256"] == active["replacement"] == active["relink_inputs"]["provider"]
         and left["size"] == right["size"] and left["sha256"] != active["library"],
         "different test providers in relink and replacement")
    consumer = dict(binary=active["relink_inputs"]["binary"], installed=active["relinked"],
                    plan=active["relink_inputs"]["plan"], map=active["relink_inputs"]["map"],
                    linked_from=right["identity"], supplied_from=left["identity"])
    need(result["consumer"] == consumer and linkage["map"]["sha256"] == consumer["map"]
         and linkage["image"]["image_sha256"] == consumer["installed"], "wrong relink or active proof copy")
    for label in ("changed", "relinked"):
        values = active["observations"][label]
        need(values["inputs"]["proposed"] == values["observed"]["private"] == left["sha256"],
             "wrong supplier for active test copy")
