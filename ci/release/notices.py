"""Writes the directory licenses/ of an archive from the reviewed components.json and the pinned sources.

licenses/README.md             what the archive contains, under which terms, and what you may do with GMP
licenses/repoconductor/        this project's licence
licenses/packages/NAME-VERSION/  a library's own licence file, and CREDITS.txt with the other statements in its sources
licenses/origins/NAME-VERSION/ the terms of a project that some of those statements name
licenses/runtime/              the terms of what the C compiler adds to every program on Linux
licenses/gmp-6.3.0/            GMP's licences, complete source, and how to build and replace it

check_notices.py verifies the result. It shares no code with this file and reads the statements from the sources."""

import io
import shutil
import tarfile

from common import CREDITS, HERE, LIBRARY, ROOT, need, pinned

GMP = "gmp-6.3.0"


def members(sources, archive, names, nested=None):
    """The bytes of some files of a pinned source, or of an archive inside it; a link leads to the file it names."""
    found, links = {}, {}
    data = members(sources, archive, [nested])[nested] if nested else pinned(sources, archive).read_bytes()
    with tarfile.open(fileobj=io.BytesIO(data)) as tar:
        for member in tar:
            if member.name in names and member.isfile():
                found[member.name] = tar.extractfile(member).read()
            elif member.name in names:
                links[member.name] = member
        for name, member in links.items():
            found[name] = tar.extractfile(member).read()
    need(found.keys() == set(names), f"{archive} lacks {sorted(set(names) - found.keys())}")
    return found


def package_root(name, notice):
    """Where a library's sources begin. Only the runtime system's licence lies outside of them."""
    return "ghc-9.10.3/rts/" if name == "rts" else notice.rpartition("/")[0] + "/"


def write(manifest, sources, target, place):
    def put(name, data):
        path = place / name
        path.parent.mkdir(parents=True, exist_ok=True)
        with open(path, "xb") as out:
            out.write(data)

    libraries = {name: entry for name, entry in {**manifest["packages"], **manifest["generators"]}.items() if target in entry.get("targets", [target])}
    wanted = {}
    for name, entry in libraries.items():
        root, nested = package_root(name, entry["notice"]), entry.get("nested")
        wanted.setdefault((entry.get("notice in", entry["source"]), nested), set()).add(entry["notice"])
        wanted.setdefault((entry["source"], nested), set()).update(root + path for path in (*entry.get("files", ()), *entry.get("passages", ())))
    read = {(archive, nested): members(sources, archive, names, nested) for (archive, nested), names in wanted.items() if names}
    rows = [("RepoConductor", "", "BSD-2-Clause", "repoconductor/LICENSE", "the program")]
    put("repoconductor/LICENSE", (ROOT / "LICENSE").read_bytes())
    for name, entry in sorted(libraries.items()):
        root, home, nested = package_root(name, entry["notice"]), f"packages/{name}-{entry['version']}/", entry.get("nested")
        texts = read.get((entry["source"], nested), {})
        put(home + entry["notice"].rpartition("/")[2], read[entry.get("notice in", entry["source"]), nested][entry["notice"]])
        for path in entry.get("files", ()):
            put(home + path, texts[root + path])
        said = [CREDITS.format(name=name, version=entry["version"]), *(line + "\n" for line in entry.get("credits", ()))]
        for path, ranges in entry.get("passages", {}).items():
            lines = texts[root + path].decode().splitlines(keepends=True)
            for first, last in ranges:
                said.append(f"\nFrom {path}:\n\n" + "".join(lines[first - 1:last]))
        if len(said) > 1:
            put(home + "CREDITS.txt", "".join(said).encode())
        rows.append((name, entry["version"], entry["licence"], home + entry["notice"].rpartition("/")[2],
                     "generated a part of the TOML reader" if name in manifest["generators"] else "a library of the program"))
    for name, entry in sorted(manifest["origins"].items()):
        text = members(sources, entry["source"], [entry["notice"]])[entry["notice"]] if "notice" in entry \
            else pinned(sources, entry["source"]).read_bytes()
        home = f"origins/{name}{'-' + entry['version'] if entry['version'] else ''}/"
        put(home + entry["file"], text)
        rows.append((name, entry["version"], entry["licence"], home + entry["file"], f"credited in {entry['in']}"))
    archive = f"{GMP}.tar.xz"
    for path, text in members(sources, archive, [f"{GMP}/{name}" for name in ("COPYING.LESSERv3", "COPYINGv3")]).items():
        put(path, text)
    shutil.copyfile(pinned(sources, archive), place / GMP / archive)
    put(f"{GMP}/build-gmp.sh", (HERE / "build-gmp.sh").read_bytes())
    rows.append(("GMP", "6.3.0", "LGPL-3.0-or-later", f"{GMP}/COPYING.LESSERv3", f"lib/{LIBRARY[target]}"))
    runtime = {} if target.startswith("macos") else {name: entry for name, entry in sorted(manifest["runtime"].items()) if "file" in entry}
    for name, entry in runtime.items():
        path = f"runtime/{name}-{entry['version']}/{entry['file']}"
        put(path, pinned(sources, entry["source"]).read_bytes())
        rows.append((entry["name"], entry["version"], entry["licence"], path, "added by the C compiler"))
    table = "".join(f"| {' | '.join(row)} |\n" for row in rows)
    # The credits for which the review found no terms besides the library's own.
    unsettled = "".join(f"- {name}: {said}\n" for name, texts in sorted(manifest["accounted"]["origins"].items())
                        for said, entry in texts.items() if entry.get("open"))
    put("README.md", (HERE / "NOTICE.md").read_text().replace("LIBRARY", LIBRARY[target]).replace("OPEN\n", unsettled)
        .replace("RUNTIME\n", manifest["runtime note"] + "\n\n" if runtime else "")
        .replace("TABLE\n", table).encode())
