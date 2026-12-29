"""Native glibc resolution check after authentication and linux_loader.verify.

Use the system interpreter's --list mode only. No entry point, module API,
provider registration, credential or device is used. Inspecting SPAKE as a
loader root establishes its dependencies, not Kerberos' runtime selection.
"""

import hashlib
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

import archives
import identity
import linux_loader as elf
import targets
from gmp import need


ROOTS = (*identity.BINARIES, elf.SPAKE)
KR_LIB = "lib/libkrb5.so.3"
SUPPORT = "lib/libkrb5support.so.0"
P11 = "lib/libp11-kit.so.0"


def _configuration(tree, target):
    multiarch = "/usr/lib/" + targets.TARGETS[target].machine + "-linux-gnu"
    markers = {
        KR_LIB: ["KRB5_CONFIG", "/etc/krb5.conf", "plugin_base_dir", "$ORIGIN/krb5/plugins",
                 "$ORIGIN/krb5/plugins/libkrb5", "$ORIGIN/krb5/plugins/authdata"],
        SUPPORT: ["dlopen", "dladdr", "krb5int_open_plugin_dirs"],
        elf.SPAKE: ["clpreauth_spake_initvt"],
        "lib/libgssapi_krb5.so.2": ["/etc/gss/mech", "GSS_MECH_CONFIG", multiarch + "/gss/"],
        P11: ["/etc/pkcs11/modules", "/usr/share/p11-kit/modules", "~/.config/pkcs11/modules",
              "P11_MODULE_PATH", multiarch + "/pkcs11", "p11_kit_modules_load"],
        "lib/libgnutls.so.30": ["p11_kit_modules_load"],
    }
    for name, tokens in markers.items():
        data = (tree / name).read_bytes()
        for token in tokens:
            need(token.encode() + b"\0" in data, f"missing module configuration marker in {name}: {token}")
    expected = _module(tree)
    return {"compiled_markers": markers, "module": elf.SPAKE, "module_sha256": archives.digest(expected),
            "runtime_plugin_discovery_tested": False, "providers_activated": False}


def _module(tree):
    expected = (tree / SUPPORT).parent / "krb5/plugins/preauth/spake.so"
    need(expected == tree / elf.SPAKE and expected.is_file() and expected.resolve(strict=True) == expected
         and list(expected.parent.iterdir()) == [expected], "unexpected SPAKE location or competing module")
    return expected


def _missing_module(tree, cwd):
    # A literal $ORIGIN directory in the caller's repository must never
    # satisfy the static location check. No code from either path runs.
    module = _module(tree)
    aside = cwd / "$ORIGIN/krb5/plugins/preauth/spake.so"
    aside.parent.mkdir(parents=True)
    module.rename(aside)
    try:
        try:
            _module(tree)
        except ValueError:
            return True
        raise ValueError("unbound SPAKE path accepted")
    finally:
        aside.rename(module)


def _relocate(tree, dest, target):
    names = set(ROOTS) | {"lib/" + name for name in elf.PRIVATE}
    elf._layout(tree, names | set(elf.TEXT))
    edges, hashes = {}, {}
    for name in sorted(names):
        source, copy = tree / name, dest / name
        copy.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(source, copy)
        hashes[name] = archives.digest(source)
        need(archives.digest(copy) == hashes[name], "relocation changed a verified ELF image")
        deps, _, search, _ = elf._header(copy.read_bytes(), name, target)
        need(not search, "unexpected library search path")
        for dep in deps:
            if dep in elf.SYSTEM or dep == Path(elf.INTERP[target]).name:
                continue
            base = Path(dep).name
            need(base in elf.PRIVATE and dep == elf._origin(name, base), "non-private dependency")
        edges[name] = deps
    return edges, hashes


def _closure(edges, start):
    required, seen, pending = {}, set(), [start]
    while pending:
        name = pending.pop()
        if name in seen:
            continue
        seen.add(name)
        for dep in edges[name]:
            base = Path(dep).name
            required.setdefault(base, set()).add(dep)
            if base in elf.PRIVATE:
                pending.append("lib/" + base)
    return required


def _system_file(path, target):
    """Keep glibc and the loader in the OS multiarch directories."""
    arch = targets.TARGETS[target].machine + "-linux-gnu"
    home = Path("/usr/lib") / arch
    interpreter = Path(elf.INTERP[target])
    if path.name == interpreter.name:
        need(path.resolve(strict=True) == interpreter.resolve(strict=True), "unexpected dynamic loader")
    else:
        need(path.name in elf.SYSTEM and path.resolve(strict=True) == (home / path.name).resolve(strict=True),
             "unexpected system object")
    resolved = path.resolve(strict=True)
    need(resolved.parent in (home, Path("/usr/lib64"), Path("/lib") / arch) and resolved.is_file(),
         "system load outside platform directories")


def _alternative(target, private):
    # Inspect the normal system zlib name, without loading it. The negative
    # run below must fail even though this alternative exists on the host.
    arch = targets.TARGETS[target].machine + "-linux-gnu"
    host = Path("/usr/lib") / arch / "libz.so.1"
    real = host.resolve(strict=True)
    need(real.parent == host.parent and real.is_file() and not real.samefile(private),
         "no independent host zlib contrast")
    return str(host)


def _loader(target):
    loader = Path(elf.INTERP[target])
    _system_file(loader, target)
    need(not os.path.lexists("/etc/ld.so.preload"), "system-wide preload prevents an isolated loader check")
    return loader


def _list(loader, image, cwd):
    # No inherited LD_*, search path, plugin settings, agent socket or token.
    # Do not use ldd or ask for relocations by enabling initialization.
    env = {"HOME": str(cwd), "TMPDIR": str(cwd), "PATH": str(cwd / "empty"), "LC_ALL": "C"}
    result = subprocess.run([loader, "--list", image], cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                            capture_output=True, timeout=15)
    return result.returncode, os.fsdecode(result.stdout), os.fsdecode(result.stderr)


def _requested(word, needed, tree):
    base = Path(word).name
    return (base in elf.PRIVATE and base in needed and
            (word in needed[base] or Path(os.path.normpath(word)) == tree / "lib" / base))


def _trace(result, tree, target, needed, missing=None):
    status, stdout, stderr = result
    if missing and status == 127:
        match = re.fullmatch(r"[^\n]+: error while loading shared libraries: (.+): "
                             r"cannot open shared object file: No such file or directory\n?", stderr)
        need(not stdout and match and Path(match[1]).name == missing and _requested(match[1], needed, tree),
             "unexpected missing-library diagnostic")
        return {"status": status, "missing": missing}
    need(status == 0 and not stderr and stdout, "glibc could not list required objects")
    found, absent = {}, []
    for line in stdout.splitlines():
        text = line.strip()
        if text.endswith(" => not found"):
            word = text.removesuffix(" => not found")
            need(missing and _requested(word, needed, tree), "unresolved dependency")
            absent.append(Path(word).name)
            continue
        match = re.fullmatch(r"(.+) \(0x[0-9a-fA-F]+\)", text)
        need(match, "unexpected glibc loader output")
        label, _, value = match[1].rpartition(" => ")
        path = Path(value)
        base = path.name
        need(base not in found and (not label or Path(label).name == base), "ambiguous library selection")
        if value == "linux-vdso.so.1" and not label:
            found[base] = "kernel"
        elif base in elf.PRIVATE:
            expected = tree / "lib" / base
            need(base in needed and base != missing and _requested(value, needed, tree)
                 and path.is_absolute() and path.resolve(strict=True) == expected,
                 "private library resolved outside the installation")
            found[base] = "lib/" + base
        else:
            need(path.is_absolute() and (base in elf.SYSTEM or base == Path(elf.INTERP[target]).name),
                 "unexpected host library")
            _system_file(path, target)
            found[base] = value
    if missing:
        # Some trace-mode loaders print the unresolved request instead of
        # exiting 127. Its transitive children can then be absent as well.
        need(absent == [missing] and missing not in found, "deletion did not stop resolution")
        return {"status": status, "missing": missing}
    need(set(needed) <= found.keys(), "incomplete glibc load set")
    return {"status": status, "resolved": found}


def _architecture(image, target):
    # Change a private copy in memory, never give an alien image to ld.so.
    data = bytearray(image.read_bytes())
    data[18:20] = (62 if target == "linux-arm64" else 183).to_bytes(2, "little")
    try:
        elf._header(bytes(data), elf.APP, target)
    except ValueError as error:
        need(str(error) == "wrong ELF machine: " + elf.APP, "wrong CPU rejection reason")
        return "wrong ELF machine"
    raise ValueError("foreign architecture accepted")


class ProbeError(ValueError):
    def __init__(self, reason, name, missing, status, stdout, stderr):
        super().__init__(f"{name}: {reason}")
        self.report = dict(root=name, removed=missing, status=status,
                           stdout_sha256=hashlib.sha256(os.fsencode(stdout)).hexdigest(),
                           stderr_sha256=hashlib.sha256(os.fsencode(stderr)).hexdigest())


def verify(tree: Path, target: str, work: Path) -> dict:
    """Check all program roots plus SPAKE after the static verifier passes."""
    need(target in elf.INTERP, "Linux target required")
    targets.check_host(target)
    elf._root(tree)
    elf._root(work)
    need(not any(work.iterdir()) and not work.is_relative_to(tree) and " => " not in str(work),
         "expected a separate empty workspace")
    loader = _loader(target)
    with tempfile.TemporaryDirectory(dir=work) as temporary:
        cwd = Path(temporary)
        (cwd / "empty").mkdir()
        moved = cwd / "reader's 75% installation"
        edges, hashes = _relocate(tree, moved, target)
        metadata = _configuration(moved, target)
        metadata["missing_module_rejected_statically"] = _missing_module(moved, cwd)
        wrong_machine = _architecture(moved / elf.APP, target)
        host = _alternative(target, moved / "lib/libz.so.1")
        requirements = {name: _closure(edges, name) for name in ROOTS}
        def observe(name, missing=None):
            result = _list(loader, moved / name, cwd)
            try:
                return _trace(result, moved, target, requirements[name], missing=missing)
            except (OSError, ValueError, RuntimeError) as error:
                reason = str(error) if isinstance(error, ValueError) else "unresolved object"
                raise ProbeError(reason, name, missing, *result) from None

        traces = {name: observe(name) for name in ROOTS}
        controls = {}
        for base in sorted(elf.PRIVATE):
            consumers = [name for name in ROOTS if base in requirements[name]]
            need(consumers, f"private library never loaded: {base}")
            name = min(consumers, key=lambda n: len(requirements[n]))
            # Keep the actual approved specimen under its bare name in cwd.
            # No environment change is permitted to locate it there.
            path = moved / "lib" / base
            aside = path.rename(cwd / base)
            try:
                controls[base] = observe(name, base) | {"consumer": name}
            finally:
                aside.rename(path)
            need(observe(name) == traces[name],
                 "restoring the private library changed resolution")
        need(all(archives.digest(moved / p) == sha for p, sha in hashes.items()), "loader inputs changed")
    return dict(target=target, interpreter=str(loader), roots=traces, controls=controls, images=hashes,
                system_zlib_available=host, wrong_architecture=wrong_machine, configuration=metadata)
