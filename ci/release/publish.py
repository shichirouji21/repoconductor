#!/usr/bin/env python3
"""The four steps that publish the checked files, each run by an authorized person with their own login of gh.

    publish.py tag     REPOSITORY VERSION COMMIT DIGEST
    publish.py draft   REPOSITORY VERSION COMMIT DIGEST --tag-object ID
    publish.py attach  REPOSITORY VERSION COMMIT DIGEST --tag-object ID --release ID FILES
    publish.py publish REPOSITORY VERSION COMMIT DIGEST --tag-object ID --release ID

DIGEST is the approved SHA-256 of SHA256SUMS. A step checks everything it depends on, makes its one change, reads it back
and prints the identity that the next step needs. It never builds, runs, overwrites, deletes or repeats anything. What
it cannot see clearly it refuses. Only what its own change made may appear a moment late: it looks for that again for
about a minute. Only "refused" means that nothing was changed. From the write on every other end says that the change may
have happened, and leaves the rest to a person. GitHub has no lock for this: keep every other writer out until the end."""

import argparse
import hashlib
import json
import pathlib
import re
import subprocess
import sys
import time

sys.dont_write_bytecode = True
from common import ROOT, Passing, Refused, TARGETS, asset, need, patient, run, version  # noqa: E402

FILES = sorted([*(asset(target) for target in TARGETS.values()), "SHA256SUMS"])
WRITES = {"tag": "creation of the tag", "draft": "creation of the draft", "attach": "upload", "publish": "publication"}


class Missing(Refused):
    """GitHub says that there is no such thing."""


class Unclear(Refused):
    """A step ended without its result after it had begun to write."""


class GitHub:
    """The one way to GitHub, through gh. A test puts a stand-in in the place of call and pause."""
    pause = staticmethod(time.sleep)

    def __init__(self, repository):
        need(re.fullmatch(r"[\w.-]+/[\w.-]+", repository), f"no repository name: {repository!r}")
        self.repository, self.base = repository, f"repos/{repository}"

    def call(self, method, path, body=None, headers=(), file=None):
        command = ["gh", "api", "--method", method, path, *(word for header in headers for word in ("--header", header))]
        data = json.dumps(body).encode() if body is not None else None
        if body is not None or file:
            command += ["--input", str(file) if file else "-"]
        done = subprocess.run(command, input=data, stdin=None if data else subprocess.DEVNULL, capture_output=True, timeout=900)
        if done.returncode:
            said = done.stderr.decode(errors="replace")[-600:]
            raise (Missing if "(HTTP 404)" in said else Refused)(f"{method} {path.split('?')[0]}: gh ended with status {done.returncode}: {said}")
        return done.stdout

    def json(self, method, path, body=None):
        try:
            return json.loads(self.call(method, f"{self.base}/{path}".rstrip("/"), body))
        except ValueError as problem:
            raise Refused(f"{method} {path}: no JSON in the answer") from problem

    def releases(self):
        """Every release and draft, from all pages."""
        found = []
        for page in range(1, 100):
            rows = self.json("GET", f"releases?per_page=100&page={page}")
            need(isinstance(rows, list), "the list of releases is no list")
            found += rows
            if not rows:
                return found
        raise Refused("the list of releases does not end")

    def download(self, item):
        return self.call("GET", f"{self.base}/releases/assets/{item['id']}", headers=["Accept: application/octet-stream"])


class Step:
    def __init__(self, github, given):
        self.github, self.commit, self.digest = github, given.commit, given.digest
        self.object, self.release = getattr(given, "tag_object", None), getattr(given, "release", None)
        self.wrote = None  # the step whose change was made
        for name, value, length in (("commit", self.commit, 40), ("digest", self.digest, 64), ("tag object", self.object, 40)):
            need(value is None or re.fullmatch(f"[0-9a-f]{{{length}}}", value), f"the {name} is not {length} hexadecimal digits")
        need(given.version == version(), f"this checkout is version {version()} and not {given.version}")
        need(run("git", "rev-parse", "HEAD", cwd=ROOT).strip() == self.commit, "this checkout is another commit")
        need(not run("git", "status", "--porcelain", "--untracked-files=all", "--ignored", cwd=ROOT), "this checkout is not clean")
        self.tag, self.title = f"v{given.version}", f"RepoConductor {given.version}"
        self.message = f"{self.title}\n\nSHA256SUMS {self.digest}\n"
        text = run("git", "show", f"{self.commit}:CHANGELOG.md", cwd=ROOT).replace("\r\n", "\n")
        self.notes = text.split(f"\n## {given.version}\n", 1)[1].split("\n## ", 1)[0].strip()

    # What is there, and what has to be

    def mine(self):
        return [row for row in self.github.releases() if self.tag in (row.get("tag_name"), row.get("name")) or row.get("name") == self.title]

    def seen(self):
        """For a person: what GitHub shows of this version now."""
        try:
            refs = [ref["object"] for ref in self.github.json("GET", f"git/matching-refs/tags/{self.tag}") if ref["ref"] == f"refs/tags/{self.tag}"]
            rows = [{key: row[key] for key in ("id", "draft", "tag_name")} | {"files": [item["name"] for item in row["assets"]]} for row in self.mine()]
            return json.dumps({"tag": refs, "releases": rows})
        except (Refused, KeyError, TypeError) as problem:
            return f"nothing certain ({problem})"

    def read(self, path, new):
        """What a step made may be missing for a moment after it. Everything else that is missing is a contradiction."""
        try:
            return self.github.json("GET", path)
        except Missing as problem:
            raise (Passing if self.wrote == new else Refused)(str(problem)) from problem

    def shows(self, look):
        """Looks for our own change, for about a minute. Nothing is written again."""
        patient(look, [5] * 12, self.github.pause)

    def tagged(self):
        ref = self.read(f"git/ref/tags/{self.tag}", "tag")
        need(ref["ref"] == f"refs/tags/{self.tag}" and (ref["object"]["type"], ref["object"]["sha"]) == ("tag", self.object),
             f"the tag {self.tag} is {ref['object']} and not the given object")
        found = self.read(f"git/tags/{self.object}", "tag")
        need((found["tag"], found["object"]["type"], found["object"]["sha"], found["message"].strip()) ==
             (self.tag, "commit", self.commit, self.message.strip()), "the tag object has another commit or message")

    def expect(self, draft, files):
        """The given release, as this version's only one, with these files."""
        row = self.read(f"releases/{self.release}", "draft")
        need((row["id"], row["prerelease"], row["tag_name"], row["name"], row["body"].replace("\r\n", "\n").strip()) ==
             (self.release, False, self.tag, self.title, self.notes) and (row["draft"] or not draft), "the release was changed")
        need(row["draft"] == draft, "the release is not public", passing=self.wrote == "publish")
        names = sorted(item["name"] for item in row["assets"])
        need(names == files, f"the release has the files {names} and not {files}", passing=self.wrote == "attach" and set(names) < set(files))
        need(all(item["state"] == "uploaded" for item in row["assets"]), "a file is not completely uploaded", passing=self.wrote == "attach")
        others = {row["id"] for row in self.mine()}
        need(others <= {self.release}, f"this version has the releases {sorted(others)} and not only {self.release}")
        need(others, f"the list of releases lacks {self.release}", passing=bool(self.wrote))  # which exists, as seen above
        if files:
            self.sums({item["name"]: self.github.download(item) for item in row["assets"]})

    def sums(self, contents):
        """The approved digest covers SHA256SUMS, and that covers the archives."""
        found = {name: hashlib.sha256(data).hexdigest() for name, data in contents.items()}
        need(found.pop("SHA256SUMS", None) == self.digest, "SHA256SUMS is not the approved file")
        listed = dict(reversed(line.split("  ")) for line in contents["SHA256SUMS"].decode().splitlines())
        need(found == listed and sorted([*found, "SHA256SUMS"]) == FILES, "the archives are not those of SHA256SUMS")

    # The steps

    def do_tag(self, _files):
        repository = self.github.json("GET", "")
        need(repository["full_name"].lower() == self.github.repository.lower(), f"this is {repository['full_name']}")
        need(repository.get("permissions", {}).get("push") is True, "this login cannot see drafts and cannot publish here")
        head = self.github.json("GET", f"git/ref/heads/{repository['default_branch']}")["object"]["sha"]
        need(head == self.commit, f"{repository['default_branch']} is at {head}")
        refs = self.github.json("GET", f"git/matching-refs/tags/{self.tag}")
        need(isinstance(refs, list) and f"refs/tags/{self.tag}" not in [ref["ref"] for ref in refs], f"the tag {self.tag} exists")
        need(not self.mine(), f"this version has a release: {self.seen()}")
        yield
        self.object = self.github.json("POST", "git/tags", {"tag": self.tag, "message": self.message, "object": self.commit, "type": "commit"})["sha"]
        self.github.json("POST", "git/refs", {"ref": f"refs/tags/{self.tag}", "sha": self.object})
        self.shows(self.tagged)
        yield {"tag object": self.object}

    def do_draft(self, _files):
        self.tagged()
        need(not self.mine(), f"this version has a release: {self.seen()}")
        yield
        self.release = self.github.json("POST", "releases", {"tag_name": self.tag, "target_commitish": self.commit, "name": self.title,
                                                              "body": self.notes, "draft": True, "prerelease": False})["id"]
        self.tagged()
        self.shows(lambda: self.expect(True, []))
        yield {"release": self.release}

    def do_attach(self, files):
        self.tagged()
        self.expect(True, [])
        need(sorted(path.name for path in files.iterdir()) == FILES, f"{files} has other files than {FILES}")
        self.sums({name: (files / name).read_bytes() for name in FILES})
        yield
        for name in FILES:
            kind = "text/plain" if name == "SHA256SUMS" else "application/gzip"
            self.github.call("POST", f"https://uploads.github.com/{self.github.base}/releases/{self.release}/assets?name={name}",
                             headers=[f"Content-Type: {kind}"], file=files / name)
        self.tagged()
        self.shows(lambda: self.expect(True, FILES))
        yield {"release": self.release, "files": FILES}

    def do_publish(self, _files):
        self.tagged()
        self.expect(True, FILES)
        yield
        self.github.json("PATCH", f"releases/{self.release}", {"draft": False, "make_latest": "true"})
        self.tagged()
        self.shows(lambda: self.expect(False, FILES))
        yield {"release": self.release, "public": f"https://github.com/{self.github.repository}/releases/tag/{self.tag}"}


def perform(name, github, given):
    """Everything up to the first yield only looks. After it, whatever ends the step before its result is printed means that
    something may have changed. The first line stays on the screen even if this program or the machine is gone."""
    step = Step(github, given)
    work = getattr(step, f"do_{name}")(getattr(given, "files", None))
    next(work)
    step.wrote = name
    try:
        print(f"The {WRITES[name]} begins. Unless its result follows, it may have happened.", file=sys.stderr, flush=True)
        result = {"version": given.version, "commit": step.commit, "SHA256SUMS": step.digest, **next(work)}
        print(json.dumps(result, indent=2), flush=True)
        return result
    except BaseException as problem:
        try:
            shown = step.seen()
        except BaseException as second:  # a second interrupt, for example
            shown = f"nothing certain ({type(second).__name__}: {second})"
        raise Unclear(f"{type(problem).__name__}: {problem}\nThe {WRITES[name]} may have happened, in part or as a whole. "
                      f"Nothing was repeated.\nGitHub shows: {shown}") from problem


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    commands = parser.add_subparsers(dest="command", required=True)
    for name in WRITES:
        command = commands.add_parser(name)
        for word in ("repository", "version", "commit", "digest"):
            command.add_argument(word)
        if name != "tag":
            command.add_argument("--tag-object", required=True)
        if name in ("attach", "publish"):
            command.add_argument("--release", type=int, required=True)
        if name == "attach":
            command.add_argument("files", type=pathlib.Path)
    given = parser.parse_args()
    try:
        perform(given.command, GitHub(given.repository), given)
    except Unclear as problem:
        sys.exit(f"publish: stopped: {problem}")
    except Exception as problem:  # before the write
        sys.exit(f"publish: refused: {type(problem).__name__}: {problem}")


if __name__ == "__main__":
    main()
