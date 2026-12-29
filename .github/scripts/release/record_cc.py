"""Compiler driver for release evidence. No shell interpretation of arguments."""

import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile


PROGRAMS = {
    "git-2.56.1": ("git", "git-sh-i18n--envsubst", "git-remote-http", "git-http-fetch", "git-http-push"),
    "openssh-10.6p2": ("ssh", "ssh-sk-helper"),
    "toybox-0.8.15": ("generated/unstripped/toybox",),
}


def _option(args, key):
    for i, word in enumerate(args):
        if word == key and i + 1 < len(args):
            return args[i + 1]
        if word.startswith(key) and len(word) > len(key):
            return word[len(key):]
    return None


def classify(args, folder, mac):
    """Only record compilations and the requested final links."""
    out = _option(args, "-o")
    if any(arg in args for arg in ("-E", "-S", "-M", "-MM", "-fsyntax-only")):
        return None
    sources = [arg for arg in args if not arg.startswith("-") and
               Path(arg).suffix in (".c", ".S", ".s", ".cc", ".cpp", ".asm", ".m")]
    if any("conftest" in path or "CMakeScratch" in path or "sanitycheck" in path
           for path in (folder, out or "", *sources)):
        return None
    package = folder.split("/", 1)[0]
    if "-c" in args and len(sources) == 1:
        if out is None:
            out = Path(sources[0]).with_suffix(".o").name
        if out.endswith((".o", ".lo", ".so", ".os", ".po", ".obj")):
            return "object", out, sources[0]
    if out in PROGRAMS.get(folder, ()):
        return "program", out, None
    if not mac and out and package not in PROGRAMS and "-shared" in args and re.search(r"\.so(\.\d+)*$", out):
        return "shared", out, None
    return None


def flags(args, plan, scratch, maps, mac):
    kind, out, source = plan
    if kind == "object":
        if source.endswith((".s", ".asm")):
            return [], None, None
        dep = _option(args, "-MF")
        if dep or "-MD" in args or "-MMD" in args:
            return [], Path(dep) if dep else Path(out).with_suffix(".d"), None
        dep = scratch / "inputs.d"
        return ["-MMD", "-MF", str(dep)], dep, None
    existing = [arg.partition("-Map=")[2].split(",")[0] for arg in args if "-Map=" in arg]
    if existing:
        # idn.py already requests its independently inspected map.
        if kind != "shared" or existing != ["link.map"]:
            raise ValueError("unexpected pre-existing linker map")
        return [], None, Path(existing[0])
    path = (maps / (Path(out).name + ".map")) if kind == "program" else scratch / "link.map"
    if os.path.lexists(path):
        raise ValueError("would overwrite a linker map")
    return [("-Wl,-map," if mac else "-Wl,-Map=") + str(path)], None, path


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def private_inputs(root, cwd, source, dep):
    # Snapshot generated inputs before another build step can replace them.
    # The audit parses the dependency record independently and checks closure.
    files = [source]
    if dep is not None:
        rule = dep.read_text().replace("\\\n", " ").splitlines()[0]
        files.extend(rule.partition(":")[2].split())
    inputs = {}
    for token in files:
        path = Path(os.path.normpath(cwd / token))
        if path.is_relative_to(root):
            real = path.resolve(strict=True)
            if not real.is_relative_to(root) or not real.is_file():
                raise ValueError("invalid private compiler input")
            inputs[str(path.relative_to(root))] = digest(real)
    return inputs


def main(args):
    cwd = Path.cwd()
    native = Path(os.environ["RC_NATIVE"])
    maps = Path(os.environ["RC_MAPS"])
    target = os.environ["RC_TARGET"]
    mac = target == "macos-arm64"
    folder = str(cwd.relative_to(native)) if cwd.is_relative_to(native) else ""
    plan = classify(args, folder, mac) if folder else None
    if not plan:
        os.execvp("cc", ["cc", *args])

    units = maps / "cc"
    units.mkdir(exist_ok=True)
    scratch = Path(tempfile.mkdtemp(dir=units))
    kind, out, source = plan
    extra, dep, link = flags(args, plan, scratch, maps, mac)
    data = dict(kind=kind, target=target, cwd=folder, output=out, source=source, argv=args, extra=extra)
    status = subprocess.run(["cc", *args, *extra]).returncode
    data["status"] = status
    if not status:
        data["sha256"] = digest(Path(out))
        if source:
            data["inputs"] = private_inputs(native.parent, cwd, source, dep)
        for key, path in (("inputs.d", dep), ("link.map", link)):
            if path is not None:
                body = path.read_bytes()
                if path != scratch / key:
                    with (scratch / key).open("xb") as file:
                        file.write(body)
                data[key] = hashlib.sha256(body).hexdigest()
    with (scratch / "command.json").open("x") as file:
        json.dump(data, file, sort_keys=True)
    return status if status >= 0 else 128 - status


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
