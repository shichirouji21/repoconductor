#!/usr/bin/env python3
"""Puts the three checked archives together with their SHA256SUMS.

    collect.py INPUT OUT --commit SHA --run ID/ATTEMPT

INPUT has one directory for each platform, named like it, with the archive, the directory record that build.py wrote and
the directory evidence with the record.json of each part of check.py. The platforms, the parts, the commit, the
workflow run with its attempt, and every digest have to fit together. OUT gets the four files for the release, and beside them the record of where they are from."""

import argparse
import json
import pathlib
import re
import shutil
import sys

sys.dont_write_bytecode = True
from common import Refused, TARGETS, asset, need, sha256, version  # noqa: E402


def parts(place, archive):
    """The records of a complete check of this archive, by part."""
    found = {}
    for path in sorted(place.rglob("record.json")):
        record = json.loads(path.read_text())
        need(record.get("outcome") == "verified" and not record.get("problems"), f"{path}: not a success")
        need(record["archive"] == {"name": archive.name, "sha256": sha256(archive)}, f"{path}: about another archive than {archive.name}")
        need(record["part"] not in found, f"{path}: part {record['part']} twice")
        found[record["part"]] = record
    counts = {part.split("/")[1] for part in found}
    need(len(counts) == 1 and set(found) == {f"{number}/{count}" for count in counts for number in range(1, int(count) + 1)},
         f"{archive.name}: the parts {sorted(found)} are no complete check")
    refused = set().union(*(record.get("counterexamples", {}) for record in found.values()))
    need("a library from another source" in refused and "a changed source pin" in refused, f"{archive.name}: the counterexamples are missing")
    need(all(record["terminal"]["passed"] == record["terminal"]["expected"] > 0 for record in found.values()), f"{archive.name}: terminal cases are missing")
    return found


def collect(given, out, commit, run):
    need(re.fullmatch("[0-9a-f]{40}", commit), "a full commit is needed")
    targets = sorted(TARGETS.values())
    need(sorted(path.name for path in given.iterdir()) == targets, f"other platforms than {targets}")
    out.mkdir()
    (out / "release").mkdir()
    summary, sums = {"commit": commit, "version": version(), "run": run, "platforms": {}}, []
    for target in targets:
        place = given / target
        archives = sorted(path.name for path in place.glob("*.tar.gz"))
        need(archives == [asset(target)], f"{target}: archives {archives}")
        archive = place / asset(target)
        built = dict(line.split(" ", 1) for line in (place / "record/build.txt").read_text().splitlines()[:5])
        need(built == {"commit": commit, "clean": "True", "version": version(), "target": target, "run": run}, f"{target}: built from {built}")
        records = parts(place / "evidence", archive)
        program = next(iter(records.values()))["program"]
        summary["platforms"][target] = {"archive": sha256(archive), "program": program["sha256"], "parts": sorted(records),
                                        "terminal cases": sum(record["terminal"]["passed"] for record in records.values()),
                                        "counterexamples": sorted(set().union(*(record.get("counterexamples", {}) for record in records.values())))}
        shutil.copyfile(archive, out / "release" / archive.name)
        sums.append(f"{sha256(out / 'release' / archive.name)}  {archive.name}\n")
    (out / "release/SHA256SUMS").write_text("".join(sums))
    summary["SHA256SUMS"] = sha256(out / "release/SHA256SUMS")
    (out / "record.json").write_text(json.dumps(summary, indent=2) + "\n")
    print(json.dumps(summary, indent=2))


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("input", type=pathlib.Path)
    parser.add_argument("out", type=pathlib.Path)
    parser.add_argument("--commit", required=True)
    parser.add_argument("--run", required=True)
    given = parser.parse_args()
    try:
        collect(given.input, given.out, given.commit, given.run)
    except (Refused, OSError, ValueError, KeyError) as problem:
        sys.exit(f"collect: {type(problem).__name__}: {problem}")


if __name__ == "__main__":
    main()
