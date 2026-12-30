"""Private archive construction and extracted release gates.

No transfer functions. Keep the work and evidence roots private. A caller
must separately authorize and validate an export after every gate succeeds.
"""

from contextlib import contextmanager
from copy import deepcopy
import gzip
import tarfile
import json
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import time

import archives
import build_history
import darwin_loader
import embedded
import gmp
from gmp import need
import identity
import interface_sources
import link_audit
import linux_loader
import materials
import native
import native_audit
import provenance
import rebuild
import relink as kit_relink
import replacement
import runtime_probe
import sources
import targets
import transport_probe


def reject(cases, case, reason, operation):
    need(case not in cases, "duplicate control")
    try:
        operation()
    except ValueError as failure:
        need(reason in str(failure), f"{case} rejected for another reason: {failure}")
        cases[case] = reason
    else:
        raise ValueError(f"{case} was accepted")


@contextmanager
def displace(path, work):
    """Temporarily remove a member only from an owned, disposable fixture."""
    with tempfile.TemporaryDirectory(dir=work) as temp:
        saved = Path(temp) / "original"
        path.rename(saved)
        try:
            yield saved
        finally:
            saved.replace(path)


@contextmanager
def unavailable(root, retained, owner):
    """Make build paths unavailable to the extracted kit and runtime.

    Restore partial setup and settled fixtures. Leave the private tree
    untouched if ownership or a child wait is unresolved.
    """
    need(retained.parent == root and retained.is_dir() and retained.resolve() == retained,
         "invalid retained test root")
    owner.idle()
    hidden = retained / "unavailable"
    hidden.mkdir(mode=0o700)
    moved = []
    try:
        for folder in sorted(root.iterdir()):
            if folder == retained or folder.is_file():
                continue
            need(folder.is_dir() and not folder.is_symlink(), "invalid build directory")
            owner.check()
            folder.rename(hidden / folder.name)
            moved.append(folder)
        need({"source", "ghc", "dist", "cabal"} <= {p.name for p in moved}
             and all(not os.path.lexists(p) for p in moved), "build directories still available")
        yield
    finally:
        owner.idle()
        for folder in reversed(moved):
            owner.check()
            need(not os.path.lexists(folder), "unexpected recreation of a build directory")
            (hidden / folder.name).rename(folder)
        hidden.rmdir()


def corruption(tree, target, archive, work):
    cases = {}
    original = archives.inventory(tree)
    app = tree / "bin/repoconductor"
    helper = tree / "libexec/git-core/git-remote-https"
    with tempfile.TemporaryDirectory(dir=work) as place:
        reject(cases, "forged checksum", "SHA-256 mismatch",
               lambda: archives.unpack(archive, Path(place) / "wrong", "0"*64))
        truncated = Path(place) / "corrupt"
        with archive.open("rb") as f:
            truncated.write_bytes(f.read(80))
        reject(cases, "corrupt archive", "truncated",
               lambda: archives.unpack(truncated, Path(place) / "short", archives.digest(truncated)))

        bad = Path(place) / "traversal"
        entry = tarfile.TarInfo("../outside")
        bad.write_bytes(gzip.compress(entry.tobuf(tarfile.GNU_FORMAT) + bytes(1024),mtime=0))
        reject(cases,"tar traversal","unsafe archive path",
               lambda: archives.unpack(bad,Path(place)/"extracted",archives.digest(bad)))
        need(not (Path(place)/"outside").exists(), "traversal escaped fixture")

    def intact():
        need(original == archives.inventory(tree), "runtime inventory changed")

    for path, label in ((app, "missing dashboard"), (helper, "missing Git helper")):
        with displace(path, work):
            reject(cases, label, "missing or empty executable" if path == app else "runtime inventory", intact)
    with displace(app, work) as genuine:
        app.write_bytes(b"#!/bin/sh\necho 'repoconductor 2.0.0'\n")
        app.chmod(0o755)
        reject(cases, "right version, wrong program", "runtime inventory", intact)
        with genuine.open("rb") as f:
            data = bytearray(f.read(64))
        data[4 if target == native.MAC else 18] ^= 1
        app.write_bytes(data)
        reject(cases, "wrong CPU", "program header", lambda: targets.check_header(app, target))
    with displace(helper, work) as saved:
        helper.symlink_to(saved)
        reject(cases, "linked helper", "regular file", intact)
    with displace(helper, work) as saved:
        shutil.copyfile(saved, helper)
        helper.chmod(0o644)
        reject(cases, "wrong helper mode", "runtime inventory", intact)
    intact()
    return cases


def material_mutations(files, expected):
    def compare():
        provenance.compare(files, expected)

    cases = {}
    for case, filename, data in (
        ("compiler licence for bytestring", "haskell/bytestring/LICENSE", (files / "haskell/rts/LICENSE").read_bytes()),
        ("missing relink implementation", "source/scripts/rebuild.py", None),
        ("removed source", "source/archives/git-2.56.1.tar.xz", None),
        ("changed source", "source/archives/git-2.56.1.tar.xz", b"changed"),
        ("damaged installation instructions", "REBUILD.md", b"incomplete"),
        ("lost native credit", "native/git/ATTRIBUTIONS.txt", b"omitted"),
        ("missing RTS xxHash", "embedded/rts/ATTRIBUTIONS.txt", None),
        ("changed SSH licence", "native/openssh/LICENCE", b"altered"),
    ):
        path = files / filename
        with tempfile.TemporaryDirectory(dir=files.parent.parent) as private:
            old = Path(private) / "intact"
            path.rename(old)
            try:
                if data is not None:
                    path.write_bytes(data)
                    path.chmod(0o644)
                reason = "missing or extra source" if data is None else "incorrect release material " + filename
                reject(cases, case, reason, compare)
            finally:
                old.replace(path)
    compare()
    return cases


def _joint(cases, tree, target):
    """Even matching lies in the packager's metadata must fail."""
    files = tree / "licenses"
    for case, section, key, change in (
        ("wrong component version", "haskell", "packages", lambda x:x["bytestring"].update(version="0.0.0")),
        ("wrong terms", "native", "git", lambda x:x.update(terms="fixture")),
        ("false exclusion", "native", "git", lambda x:x.update(source_only=["COPYING"])),
        ("joint generator omission", "embedded", "rts", lambda x:x.clear()),
    ):
        tables = materials.tables()
        change(tables[section][key])
        path = files / provenance.CATALOG[section]
        before = path.read_bytes()
        try:
            path.write_bytes(identity.encode(tables[section]))
            tables[section] = identity.decode(path.read_bytes())
            reject(cases, case, "terms or classification", lambda: provenance.decisions(tables))
        finally:
            path.write_bytes(before)
    # This required line does not rely on the general comment scanner.
    row = materials.tables()["native"]["git"]
    source = "utf8.c"
    header = files / "native/git/ATTRIBUTIONS.txt"
    data = header.read_bytes()
    with tempfile.TemporaryDirectory(dir=files.parent.parent) as tmp:
        selected, _ = provenance.inspect_source(files / "source/archives" / row["archive"],
                                                row["sha256"], {"git-2.56.1/" + source})
        upstream = selected["git-2.56.1/" + source]
        span = provenance.anchors()["passages"]["native"]["git"][source][0]
        provenance.passage(data, upstream, source, span)
        try:
            header.write_bytes(data.replace(upstream.splitlines()[span[0]-1], b"omitted"))
            row["attributions_sha256"] = archives.digest(header)
            altered = Path(tmp) / "agreeing-producer.json"
            altered.write_bytes(identity.encode(row))
            need(identity.decode(altered.read_bytes())["attributions_sha256"] == archives.digest(header),
                 "control failed to substitute both inputs")
            reject(cases, "joint missing explicit credit", "missing credit",
                   lambda: provenance.passage(header.read_bytes(), upstream, source, span))
        finally:
            header.write_bytes(data)
    if target != native.MAC:
        psl = files / "source/archives/psl.tar.gz"
        reject(cases, "changed public suffix list pin", "source digest",
               lambda: sources.verified(psl, "0"*64))
    reject(cases, "changed source pin", "source digest",
           lambda: sources.verified(files / "source/archives" / row["archive"], "0"*64))


def _save(root, name, value):
    path = root / name
    with path.open("xb") as stream:
        stream.write(identity.encode(value))
    return archives.digest(path)


def _run(*args, cwd, out, env):
    with out.open("xb") as log:
        proc = subprocess.run(args, cwd=cwd, env=env, stdin=subprocess.DEVNULL, stdout=log,
                              stderr=subprocess.STDOUT)
    _save(out.parent, out.name + ".json", {"exit":proc.returncode, "sha256":archives.digest(out)})
    proc.check_returncode()


def prepare(source, root, snapshot, target, tag):
    """Populate only a new private root, after authorization and prebuild checks."""
    targets.check_host(target)
    need(root.resolve() == root and root.stat().st_uid == os.getuid() and stat.S_IMODE(root.stat().st_mode) == 0o700
         and not any(root.iterdir()), "expected exclusive empty build root")
    for name, digest in snapshot["files"].items():
        path = source / name
        copied = root / "source" / name
        native.install(path, copied, stat.S_IMODE(path.stat().st_mode))
        need(archives.digest(copied) == digest, "source changed during staging")
    _save(root, "origin.json", dict(snapshot=snapshot, target=target, tag=tag))
    sources.fetch(target, root / "inputs")
    materials.prep_refs(target, root / "references")


def construct(root, target, tag, epoch):
    """Run in the dedicated build process after prepare()."""
    rebuild.environment(root, target, epoch)
    history = root / "build-history"
    history.mkdir(mode=0o700)
    with build_history.stage(history, "unpack"):
        native.unpack(root, target)
    build = native.Build(root, target)
    for step in ("tools", "linux", "toybox", "git", "crypto", "fido", "ssh", "copy"):
        if step == "linux" and target == native.MAC:
            continue
        with build_history.stage(history, step):
            getattr(build, step)()
    if target == native.MAC:
        with build_history.stage(history, "gmp"):
            gmp.build(target, root / "inputs" / gmp.SOURCE, root / "integer", root / "prefix")
    with build_history.stage(history, "dashboard"):
        original = rebuild.prepare_app(root, target)
        before = archives.digest(original)
    with build_history.stage(history, "stage"):
        graph = rebuild.install_runtime(root, target)
        _save(root, "stage-loader.json", graph)
    with build_history.stage(history, "materials"):
        plan = json.loads((root / "program/plan.json").read_bytes())
        materials.evidence(root, target)
        materials.supply(root, target, tag, epoch, plan)
    with build_history.stage(history, "pack"):
        stage = root / "stage"
        expected = archives.inventory(stage)
        work = root / "verification"
        work.mkdir(mode=0o700)
        archive = work / targets.asset(tag, target)
        need(archives.pack(stage, archive, epoch) == expected, "packager changed input inventory")
        _save(root, "packed.json", dict(sha256=archives.digest(archive), size=archives.size(archive),
                                      files=expected, linked=before))
    return archive


def unpack(root, target, tag):
    folder = root / "verification"
    archive = folder / targets.asset(tag, target)
    packed = identity.decode((root / "packed.json").read_bytes())
    need(archives.size(archive) == packed["size"] and archives.inventory(root / "stage") == packed["files"],
         "changed staged release")
    extracted = folder / "extracted"
    loaded = archives.unpack(archive, extracted, packed["sha256"])
    moved = folder / "user's 50% relocated tree"
    extracted.rename(moved)
    need(loaded == packed["files"] == archives.inventory(moved), "unpacked release changed")
    manual = folder / "manual"
    manual.mkdir(mode=0o700)
    _run("/bin/sh", "-ec", 'umask 077; exec /usr/bin/tar -xpf "$1" -C "$2"', "sh", archive, manual,
         cwd=folder, out=folder / "manual.log", env={"HOME":str(folder), "PATH":"/usr/bin:/bin", "LC_ALL":"C"})
    need(archives.inventory(manual) == loaded, "manual extraction changed the package")
    return moved


def _links(root, tree, target, plan, packed):
    binary = Path((root / "program/binary").read_text().strip())
    need(binary.resolve(strict=True) == binary and binary.is_relative_to(root / "dist")
         and archives.digest(binary) == packed["linked"], "stale dashboard link")
    if target != native.MAC:
        need(archives.digest(root / "unbound/bin/repoconductor") == packed["linked"],
             "wrong pre-relocation Linux executable")
        need(native_audit._code(binary.read_bytes(), False) ==
             native_audit._code((tree / "bin/repoconductor").read_bytes(), False),
             "unknown ELF dashboard transformation")
    command = ["/usr/bin/nm", "-m"] if target == native.MAC else ["/usr/bin/readelf", "-W", "-S", "-s"]
    symbols = subprocess.check_output([*command, binary], stdin=subprocess.DEVNULL, timeout=90)
    (root / "program/symbols").write_bytes(symbols)
    config, generated = link_audit.evidence(root, root / "pristine", target, plan, tree, packed["files"],
                                            retain=root / "link-private-evidence")
    result = link_audit.verify(target, plan, (root / "program/link.map").read_bytes(), symbols,
                               config, generated)
    import interface_evidence
    _, units, _, paths, _ = link_audit._layout(target, plan)
    hi = {name: {module: archives.digest(paths[name] / (module.replace(".", "/") + ".hi"))
                 for module in modules} for name, modules in generated["interfaces"].items()}
    registration_dir = root / "dist/packagedb" / plan["compiler-id"]
    local = {file.stem:file.read_bytes() for file in registration_dir.glob("*.conf")}
    primary = _save(root, "interfaces.json", interface_evidence.collect(
        target, plan, config, generated, hi_digests=hi, local_registrations=local))
    members = replacement.link_map((root / "program/link.map").read_bytes(),
                                    root / "prefix/lib" / ("libgmp.dylib" if target == native.MAC else "libgmp.so"))
    boundary = interface_sources.collect(root / "inputs" / interface_sources.BOOT, tree)
    need(boundary["target"] == target, "wrong source boundary target")
    return dict(graph=result, interfaces=primary, source_boundary=boundary,
                bignum=json.loads((root / "bignum.json").read_bytes()), selected=members)


def inspect(root, tree, target, tag, epoch):
    targets.check_host(target)
    plan = json.loads((root / "program/plan.json").read_bytes())
    packed = identity.decode((root / "packed.json").read_bytes())
    graph = (darwin_loader if target == native.MAC else linux_loader).verify(tree, target)
    need(identity.encode(graph) == (root / "stage-loader.json").read_bytes(),
         "moved runtime dependency mismatch")
    _save(root, "loader.json", graph)
    found = provenance.verify(root, target, tag, epoch, plan, tree)
    _save(root, "obligations.json", found)
    _save(root, "application-link.json", _links(root, tree, target, plan, packed))
    try:
        private = native_audit.verify(root, tree, target)
    except native_audit.SystemArchiveError as error:
        _save(root, "system-archive.json", error.report)
        raise
    _save(root, "runtime-link.json", private)
    import compile_evidence
    _save(root, "compiler.json", compile_evidence.collect(root, target, private))
    return found["materials"]


def prepare_relink(tree, target, workspace, cache, owner):
    owner.check()
    pair = kit_relink.build_pair(tree, workspace, cache, target, owner)
    relink = workspace / "relink"
    raw_binary = Path((relink / "program/binary").read_text().strip())
    need(raw_binary.is_relative_to(relink / "dist") and raw_binary.resolve() == raw_binary, "bad relink path")
    inspection = ["/usr/bin/nm", "-m"] if target == native.MAC else ["/usr/bin/readelf", "-W", "-S", "-s"]
    symbols = subprocess.check_output([*inspection, raw_binary], stdin=subprocess.DEVNULL, timeout=90)
    with (relink / "program/symbols").open("xb") as file:
        file.write(symbols)
    members = replacement.link_map((relink / "program/link.map").read_bytes(),
                                   relink / "prefix/lib" / ("libgmp.dylib" if target == native.MAC else "libgmp.so"))
    need(members and (relink / "program/plan.json").is_file(), "missing relink plan")
    pair["consumer"] = kit_relink.consumer(relink, target, pair)
    _save(workspace, "kit-built.json", pair)
    return pair


def prove_relink(tree, target, workspace, pair, owner):
    owner.check()
    relink = workspace / "relink"
    path = relink / "stage/bin/repoconductor"
    kit_relink.recheck(tree, workspace, target, pair)
    # The kit links against the second build. The active loader fixtures
    # independently copy the first build for both marked executions.
    library, _ = kit_relink.provider(workspace / "substitute", target)
    evidence = workspace / "loader-evidence"
    evidence.mkdir()
    patch = None if target == native.MAC else relink / "patchelf/patchelf-0.19.3/src/patchelf"
    window=dict(scope=archives.digest(workspace / "scope.json"),begin=time.monotonic_ns())
    try:
        owner.check()
        result = replacement.prove(target, tree, library, path, workspace, evidence=evidence, patchelf=patch)
    finally:
        _save(evidence,"window.json",window | {"end":time.monotonic_ns()})
    kit_relink.recheck(tree, workspace, target, pair)
    need(result["replacement"] == pair["first"]["built"]["provider"]["sha256"]
         and result["relinked"] == pair["consumer"]["installed"], "changed active proof identities")
    _save(workspace, "kit-verified.json", pair | {"after": time.monotonic_ns()})
    return result


def exercise(root, tree, target, tag, expected, owner):
    owner.check()
    work = root / "verification"
    cache = work / "tools"
    cache.mkdir()
    for name in rebuild.tools(target, "relink"):
        native.install(root / "inputs" / name, cache / name, 0o644)
    archive = work / targets.asset(tag, target)
    packed = identity.decode((root / "packed.json").read_bytes())
    need(packed["files"] == archives.inventory(tree), "changed verified release")
    import curl_probe
    history = work / "history"
    with build_history.stage(history, "curl"):
        curl = work / "curl"
        curl.mkdir()
        owner.check()
        _save(work, "curl.json", curl_probe.verify(root, tree, target, curl))
    with build_history.stage(history, "negative"):
        negative = corruption(tree, target, archive, work)
        negative.update(material_mutations(tree / "licenses", expected))
        _joint(negative, tree, target)
        provenance.compare(tree / "licenses", expected)
        need(packed["files"] == archives.inventory(tree), "negative test changed the installation")
        _save(work, "negative.json", negative)
    with unavailable(root, work, owner):
        with build_history.stage(history, "relink"):
            pair = prepare_relink(tree, target, work, cache, owner)
            _save(work, "replacement.json", prove_relink(tree, target, work, pair, owner))
        runtime, transport = work / "runtime", work / "transport"
        with runtime_probe.observe() as operations:
            try:
                with build_history.stage(history, "runtime"):
                    owner.check()
                    runtime.mkdir()
                    result = runtime_probe.exercise(tree, runtime, targets.version(tag))
                with build_history.stage(history, "transport"):
                    owner.check()
                    transport.mkdir()
                    result.update(transport_probe.exercise(tree, transport, target))
            finally:
                _save(work, "operations.json", {"commands":operations})
        if target != native.MAC:
            with build_history.stage(history, "linux-loader"):
                import linux_probe
                linux = work / "loader"
                owner.check()
                linux.mkdir()
                result["linux"] = linux_probe.verify(tree, target, linux)
                _run(sys.executable, "-IB", Path(__file__).with_name("idn.py"), "probe", tree,
                     cwd=work, out=work / "idn.log",
                     env=dict(PATH=native.SYSTEM, HOME=str(work), TMPDIR=str(work), LC_ALL="C.UTF-8"))
                result["idn"] = archives.digest(work / "idn.log")
        _save(work, "runtime.json", result)
    with build_history.stage(history, "restored"):
        need(archives.digest(archive) == packed["sha256"] and archives.inventory(tree) == packed["files"],
             "native tests changed release bytes")
