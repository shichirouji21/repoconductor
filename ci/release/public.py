#!/usr/bin/env python3
"""Checks the published release on this platform the way a user meets it, without changing anything.

    public.py REPOSITORY VERSION COMMIT DIGEST --tag-object ID --release ID --check-commit SHA --evidence DIR

All identities come from the publisher's record. The tag, the release and this check itself have to be the ones named
there, even if the files were the same without that. Then the commands of docs/installation.md run as they are written,
with the name of the repository as the only thing that may be replaced, in a private home and without credentials."""

import argparse
import datetime
import json
import os
import pathlib
import re
import sys
import time
import urllib.request

sys.dont_write_bytecode = True
from common import ROOT, Passing, Refused, asset, components, download, native, need, patient, run, sha256  # noqa: E402
import check  # noqa: E402
import publish  # noqa: E402
import session  # noqa: E402
import verify  # noqa: E402

DOCUMENTED = "shichirouji21/RepoConductor"
# Seconds for everything. The job of the workflow has five minutes more.
LIMIT = 2400


def blocks(text, start):
    """The documented command block that begins with these words."""
    found = [block for block in re.findall(r"^```bash\n(.*?)^```$", text.replace("\r\n", "\n"), re.M | re.S) if block.startswith(start)]
    need(len(found) == 1, f"docs/installation.md has {len(found)} blocks that begin with {start!r}")
    return found[0]


def identity(api, given):
    """Refuses unless GitHub shows exactly the published objects. Returns the time of the publication and the version of
    the latest release, which is this one or a newer one."""
    tag, base = f"v{given.version}", f"repos/{given.repository}"
    ref = api(f"{base}/git/ref/tags/{tag}")["object"]
    need((ref["type"], ref["sha"]) == ("tag", given.tag_object), f"the tag is {ref} and not the published object")
    found = api(f"{base}/git/tags/{given.tag_object}")
    need((found["tag"], found["object"]["type"], found["object"]["sha"]) == (tag, "commit", given.commit), "the tag object names another commit")
    release = api(f"{base}/releases/{given.release}")
    need((release["id"], release["draft"], release["prerelease"], release["tag_name"]) == (given.release, False, False, tag), "this is not the public release")
    need(sorted(item["name"] for item in release["assets"]) == publish.FILES, f"the release has the files {[item['name'] for item in release['assets']]}")
    latest = api(f"{base}/releases/latest")
    numbers = [re.fullmatch(r"v(\d+)\.(\d+)\.(\d+)", name) for name in (latest["tag_name"], tag)]
    need(latest["id"] == given.release or numbers[0] and [*map(int, numbers[0].groups())] > [*map(int, numbers[1].groups())],
         f"the latest release is {latest['tag_name']}")
    need(api(f"{base}/releases/tags/{tag}")["id"] == given.release, "the tag leads to another release")
    return datetime.datetime.strptime(release["published_at"], "%Y-%m-%dT%H:%M:%SZ").replace(tzinfo=datetime.timezone.utc), latest["tag_name"][1:]


def without_version(status, installed, version, own, asked, tool, published, now):
    """What the command without a version gave: this version, or not yet because of mise's age rule. The command itself has
    to show the last, by its own words about this version or by a success with an older one. Only after such a success it
    counts what mise says when it is asked for this version. Everything else is a failure."""
    if status == 0 and installed == [version]:
        return "installed"
    older = status == 0 and len(installed) == 1 and re.fullmatch(r"\d+(\.\d+)*", installed[0]) and \
        [*map(int, installed[0].split("."))] < [*map(int, version.split("."))]
    said = asked() if older else own if status else ""
    eligible = published + datetime.timedelta(hours=24)
    reason = (rf"no versions found for {re.escape(tool)} matching minimum_release_age \(24h\): it hid \d+ releases?, the newest being "
              rf"{re.escape(version)} \(released {published:%Y-%m-%d}, eligible {eligible:%Y-%m-%d %H:%M} UTC\)")
    need(re.search(reason, " ".join(said.split())) and now < eligible,
         f"without a version mise gave {installed or 'nothing'} (status {status}), and not because of its age rule: {(said or own)[-600:]}")
    return f"pending until {eligible:%Y-%m-%d %H:%M} UTC"


class Public(verify.Verification):
    def __init__(self, given):
        given.evidence.mkdir()
        super().__init__(verify.arguments([f"--total-limit={LIMIT}"]))
        self.given, self.target = given, native()

    def api(self, path):
        """Reads from GitHub's API. The token of a workflow only raises the number of requests; the downloads have none."""
        token = os.environ.get("GH_TOKEN")
        request = urllib.request.Request(f"https://api.github.com/{path}", headers={"Accept": "application/vnd.github+json", "User-Agent": "release-check",
                                                                                     **({"Authorization": f"Bearer {token}"} if token else {})})

        def attempt():
            need(time.monotonic() < self.ending, f"no time left for {path}")
            try:
                with urllib.request.urlopen(request, timeout=60) as answer:
                    return json.loads(answer.read())
            except OSError as problem:  # an answer with an error status is one, too
                status = getattr(problem, "code", 500)
                raise (Passing if status in (408, 429) or status >= 500 else Refused)(f"{path}: {problem}") from problem
        return patient(attempt, (5, 20, 60))

    def shell(self, script, place, name, env=None):
        status = self.run(["/bin/bash", "-c", script], name, 900, cwd=place, env=env or self.clean)
        (self.given.evidence / f"{name}.txt").write_text(f"{script}\n--- status {status}\n{self.read(name)}")
        return status

    def documented(self, start):
        text = blocks((ROOT / "docs/installation.md").read_text(), start)
        return text.replace(DOCUMENTED, self.given.repository)

    def installed(self, name, tree):
        """The same files as in the approved archive, and a program that works."""
        files = {path: entry for path, entry in check.inventory(tree).items() if not path.startswith(".mise.")}
        need(files == self.files, f"{name}: other files than in the approved archive: {sorted(set(files) ^ set(self.files))[:5]}")
        program = tree / check.PROGRAM
        self.program_itself(program, self.given.version)
        env = {**self.clean, "HOME": str(self.place / "home")}
        (self.given.evidence / f"{name}-screens.txt").write_text(session.dashboard(program, self.place / "work" / f"{name}-session", self.git, env))
        self.record[name] = "as approved, and works"

    def manual(self):
        place = self.place / "work/manual"
        place.mkdir()
        for name in ("SHA256SUMS", asset(self.target)):
            download(f"https://github.com/{self.given.repository}/releases/download/v{self.given.version}/{name}", place / name, self.ending)
        need(sha256(place / "SHA256SUMS") == self.given.digest, "SHA256SUMS is not the approved file")
        need(f"{sha256(place / asset(self.target))}  {asset(self.target)}\n" in (place / "SHA256SUMS").read_text(), "the archive is not that of SHA256SUMS")
        self.files = check.members(place / asset(self.target))
        check.layout(self.files, self.target)
        status = self.shell(self.documented("set -eu\ncase "), place, "manual")
        need(status == 0, f"the documented installation by hand ended with status {status}: {self.read('manual')[-800:]}")
        self.installed("by hand", self.place / f"home/.local/opt/repoconductor-{self.given.version}")

    def mise(self, published, latest):
        pin, client = components()["mise"], self.place / "bin/mise"
        download(f"https://github.com/jdx/mise/releases/download/v{pin['version']}/mise-v{pin['version']}-{self.target}", client, self.ending)
        need(sha256(client) == pin["sha256"][self.target], "mise is not the pinned file")
        client.chmod(0o755)
        tool = f"github:{self.given.repository}"

        def home(name):
            """A home of its own for each command, without tokens and with mise's rules as they are."""
            place = self.place / "work" / name
            place.mkdir()
            return place, {**self.clean, "HOME": str(place), "TZ": "UTC", "PATH": f"{place}/.local/share/mise/shims:{self.clean['PATH']}",
                           "MISE_GITHUB_GH_CLI_TOKENS": "0", "MISE_GITHUB_USE_GIT_CREDENTIALS": "0", "MISE_YES": "1",
                           **{f"XDG_{kind}_HOME": f"{place}/{path}" for kind, path in (("CONFIG", ".config"), ("DATA", ".local/share"), ("CACHE", ".cache"), ("STATE", ".local/state"))}}
        place, env = home("mise-exact")
        status = self.shell("set -eu\n" + self.documented(f"mise use -g github:{DOCUMENTED}@"), place, "mise-exact", env)
        need(status == 0, f"the documented command with a version ended with status {status}: {self.read('mise-exact')[-800:]}")

        def compared(name):
            self.installed(name, pathlib.Path(self.ask("mise", "which", "repoconductor", env=env, cwd=place)).resolve().parent.parent)
        compared("mise")
        if latest != self.given.version:  # the command is about that one now, and nothing here can judge it
            self.record["mise without a version"] = f"superseded by {latest}"
            return
        place, env = home("mise-latest")
        status = self.shell(self.documented(f"mise use -g github:{DOCUMENTED}\n"), place, "mise-latest", env)
        chosen = [entry["version"] for entry in json.loads(self.ask("mise", "ls", "--json", env=env, cwd=place)).get(tool, []) if entry.get("installed")]
        result = self.record["mise without a version"] = without_version(
            status, chosen, self.given.version, self.read("mise-latest"),
            lambda: "".join(self.answer("mise", "install", "--dry-run", f"{tool}@prefix:{self.given.version}", env=env, cwd=place)[1:]),
            tool, published, datetime.datetime.now(datetime.timezone.utc))
        if result == "installed":
            compared("mise without a version")

    def check(self):
        head = run("git", "rev-parse", "HEAD", cwd=ROOT).strip()
        need(head == self.given.check_commit == os.environ.get("GITHUB_SHA", head), f"this check is from {head} and not from the reviewed {self.given.check_commit}")
        self.record["identities"] = {name: str(value) for name, value in vars(self.given).items() if name != "evidence"}
        known = identity(self.api, self.given)
        self.manual()
        self.mise(*known)
        need(identity(self.api, self.given) == known, "the release changed during the check")

    def close(self):
        checked = super().close()
        (self.given.evidence / "record.json").write_text(json.dumps(self.record, indent=2) + "\n")
        return checked


def arguments(words=None):
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    for word in ("repository", "version", "commit", "digest"):
        parser.add_argument(word)
    parser.add_argument("--tag-object", required=True)
    parser.add_argument("--release", type=int, required=True)
    parser.add_argument("--check-commit", required=True)
    parser.add_argument("--evidence", type=lambda text: pathlib.Path(text).resolve(), required=True)
    return parser.parse_args(words)


def main():
    given = arguments()
    verify.take_signals()
    subject = Public(given)
    try:
        subject.check()
    except (Refused, verify.Unusable) as problem:
        subject.failed(str(problem))
    except BaseException as problem:  # whatever it is, it is no success
        subject.failed(f"stopped by {type(problem).__name__}: {problem}")
        raise
    finally:
        checked = subject.close()
    sys.exit(0 if checked else 1)


if __name__ == "__main__":
    main()
