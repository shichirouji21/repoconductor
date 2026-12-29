"""Verify public installations after the caller authenticates the bundle and record.

Run without credentials on the native host. Unpinned discovery uses an empty
home, including when a separately authorized age exception is exercised.
Failure reports contain command statuses and digests, never client output.
"""

from datetime import datetime, timedelta, timezone
import hashlib
import json
import os
from pathlib import Path
import re
import stat
import subprocess
import tempfile
import time
import tomllib
import urllib.parse
import urllib.request

import archives
import identity
import runtime_probe
import targets
import transport_probe


PIN = json.loads(Path(__file__).with_name("mise.json").read_bytes(), object_pairs_hook=identity._object)
AGE = timedelta(hours=24)
UTC = timezone.utc
APP = "bin/repoconductor"


class InstallError(ValueError):
    def __init__(self, reason, report):
        super().__init__(reason)
        self.report = report


class _Rejected(ValueError):
    """Only our own constant diagnostics can be copied into an evidence report."""


def require(condition, reason):
    if not condition:
        raise _Rejected(reason)


def _time(text):
    require(type(text) is str and re.fullmatch(r"\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ", text),
            "expected a UTC publication time")
    return datetime.fromisoformat(text)


def _stamp(value):
    return value.isoformat().replace("+00:00", "Z")


def _now():
    return datetime.now(UTC)


class _ReleaseRedirect(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        host = urllib.parse.urlsplit(newurl)
        require(host.scheme == "https" and host.netloc == "release-assets.githubusercontent.com",
                "unexpected installer redirect")
        return super().redirect_request(req, fp, code, msg, headers, newurl)


def _get(url, accept):
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}), _ReleaseRedirect())
    return opener.open(urllib.request.Request(url, headers={"Accept": accept,
                       "User-Agent": "RepoConductor-release-check"}), timeout=45)


def _pin(target):
    require(set(PIN["assets"]) == set(targets.TARGETS) and PIN["repository"] == "jdx/mise",
            "wrong mise pin set")
    pin = PIN["assets"][target]
    targets.version("v" + PIN["version"])
    require(pin["name"] == f'mise-v{PIN["version"]}-{target}' and re.fullmatch("[a-f0-9]{64}", pin["sha256"])
            and 0 < pin["size"] < 512 << 20 and type(pin["id"]) is int and pin["id"] > 0, "invalid mise pin")
    return pin


def _client(path, target):
    pin = _pin(target)
    require(path.is_absolute() and path.resolve(strict=True) == path and archives.size(path) == pin["size"]
            and archives.digest(path) == pin["sha256"], "mise executable digest mismatch")
    targets.check_header(path, target)
    require(stat.S_IMODE(path.stat().st_mode) in (0o700, 0o755), "unexpected mise executable mode")
    return pin


def download(destination: Path, target: str, *, endpoint="release") -> dict:
    """Fetch once. The API route is an explicit alternate for the same asset."""
    targets.check_host(target)
    pin = _pin(target)
    require(destination.parent.resolve(strict=True) == destination.parent and not os.path.lexists(destination),
            "need a fresh absolute mise destination")
    require(endpoint in ("release", "api"), "unknown mise endpoint")
    url = (f'https://github.com/jdx/mise/releases/download/v{PIN["version"]}/{pin["name"]}'
           if endpoint == "release" else f'https://api.github.com/repos/jdx/mise/releases/assets/{pin["id"]}')
    with tempfile.TemporaryDirectory(dir=destination.parent) as scratch:
        staged = Path(scratch) / "mise"
        until = time.monotonic() + 600
        with _get(url, "application/octet-stream") as response, staged.open("xb") as file:
            require(response.status == 200, "mise download failed")
            while block := response.read(256 << 10):
                require(time.monotonic() <= until and file.tell() + len(block) <= pin["size"],
                        "mise download time or size exceeded")
                file.write(block)
        staged.chmod(0o700)
        _client(staged, target)
        os.link(staged, destination)  # Atomic, refuses existing files, including dangling links.
    return dict(_client(destination, target), url=url, version=PIN["version"])


def _environment(root, override):
    for folder in ("home", "work", "config", "cache", "data", "state", "tmp", "system"):
        (root / folder).mkdir(parents=True)
    env = dict(PATH="/usr/bin:/bin", HOME=str(root / "home"), TMPDIR=str(root / "tmp"),
               TZ="UTC", LC_ALL="C", NO_COLOR="1", CI="1", GIT_TERMINAL_PROMPT="0", GIT_CONFIG_NOSYSTEM="1",
               MISE_CEILING_PATHS=str(root), MISE_SYSTEM_CONFIG_FILE=str(root / "system/config.toml"),
               MISE_SYSTEM_INSTALLS_DIR=str(root / "system/installs"),
               MISE_GLOBAL_CONFIG_FILE=str(root / "config/mise/config.toml"),
               MISE_GITHUB_GH_CLI_TOKENS="0", MISE_GITHUB_USE_GIT_CREDENTIALS="0",
               MISE_HTTP_RETRIES="0", MISE_NO_HOOKS="1", MISE_NO_ENV="1")
    for folder in ("config", "data", "cache", "state"):
        env[f"XDG_{folder.upper()}_HOME"] = str(root / folder)
        env[f"MISE_{folder.upper()}_DIR"] = str(root / folder / "mise")
    if override:
        env["MISE_MINIMUM_RELEASE_AGE"] = "0s"
    return env


def _command(argv, cwd, env):
    child = subprocess.Popen(argv, cwd=cwd, env=env, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                             stderr=subprocess.PIPE, start_new_session=True, umask=0o022)
    try:
        out, err = child.communicate(timeout=900)
        return child.returncode, out, err
    finally:
        runtime_probe.reap(child)
        child.stdout.close()
        child.stderr.close()


class _Route:
    def __init__(self, root, name, report):
        self.root = root
        self.env = _environment(root, name == "override")
        self.log = report["routes"][name] = {
            "minimum_release_age": self.env.get("MISE_MINIMUM_RELEASE_AGE", "default"),
            "settings": {key: value.replace(str(root), "$ROUTE") for key, value in self.env.items()},
            "commands": [], "executed": False,
        }

    def call(self, operation, *argv, may_fail=False):
        entry = {"operation": operation, "start": _stamp(_now()), "status": "unavailable"}
        self.log["commands"].append(entry)
        try:
            code, out, err = _command(argv, self.root / "work", self.env)
        except subprocess.TimeoutExpired:
            entry["status"] = "timeout"
            raise _Rejected(f"{operation} timed out") from None
        entry.update(status=code, end=_stamp(_now()), stdout_sha256=hashlib.sha256(out).hexdigest(),
                     stderr_sha256=hashlib.sha256(err).hexdigest())
        require(not code or may_fail, f"{operation} failed")
        return code, out, err


def _listing(raw, tool, requested, env):
    result = json.loads(raw, object_pairs_hook=identity._object)
    require(type(result) is dict and list(result) == [tool] and type(result[tool]) is list
            and len(result[tool]) == 1, "wrong or ambiguous mise repository")
    item = result[tool][0]
    require(type(item) is dict and item.get("installed") is True and item.get("active") is True
            and item.get("requested_version") == requested
            and item.get("source") == {"type": "mise.toml", "path": env["MISE_GLOBAL_CONFIG_FILE"]}
            and not {"broken", "symlinked_to", "scheduled_for_pruning"} & item.keys(),
            "wrong mise selection or config")
    version = item.get("version")
    require(type(version) is str and type(item.get("install_path")) is str, "missing mise identity")
    targets.version("v" + version)
    tree = Path(item["install_path"])
    installs = Path(env["MISE_DATA_DIR"]) / "installs"
    require(tree.parent.parent == installs and tree.name == version and tree.resolve(strict=True) == tree
            and tree.is_dir(), "unexpected mise installation path")
    metadata = tree.parent / ".mise.backend.toml"
    require(archives.size(metadata) <= 8192, "unexpected backend metadata")
    backend = tomllib.loads(metadata.read_text(encoding="utf-8"))
    require(backend.get("short") == backend.get("full") == tool and backend.get("explicit_backend") is True
            and not backend.get("opts"), "wrong mise backend metadata")
    return version, tree


def _which(raw, tree, requested):
    entry = Path(os.fsdecode(raw.removesuffix(b"\n")))
    require(raw == os.fsencode(entry) + b"\n" and entry in (tree / APP, tree.parent / requested / APP)
            and entry.resolve(strict=True) == tree / APP, "wrong mise executable")
    return entry


def _inventory(tree, receipt, published_at, *, mise):
    files = archives.inventory(tree)
    metadata = []
    if mise:
        for name, value in ((".mise.published-at", published_at), (".mise.checksum", "sha256:" + receipt["sha256"])):
            if name in files and name not in receipt["files"]:
                expected = value.encode("ascii")
                require(files.pop(name) == dict(type="file", size=len(expected), mode=0o644,
                        sha256=hashlib.sha256(expected).hexdigest()), "incorrect mise metadata")
                metadata.append(name)
    require(files == receipt["files"], "installed tree differs from the verified release")
    for program in identity.BINARIES:
        targets.check_header(tree / program, receipt["target"])
    return metadata


def _exercise(route, tree, entry, receipt, published_at, version, *, mise):
    metadata = _inventory(tree, receipt, published_at, mise=mise)
    route.log.update(installer_metadata=metadata, entry=str(entry.relative_to(route.root)),
                     file_count=len(receipt["files"]), executable=receipt["files"][APP]["sha256"])
    # Exercise the actual resolved entry and linked command first. The full
    # relocation and transport controls intentionally mutate private copies.
    direct = runtime_probe.Fixture(route.root / "direct", tree)
    direct.app = entry
    route.log["execution_started"] = True
    runtime_probe.command_line(direct, version)
    runtime_probe.local(direct, version)
    for label, probe, arg in (("runtime", runtime_probe.exercise, version),
                              ("transport", transport_probe.exercise, receipt["target"])):
        scratch = route.root / label
        scratch.mkdir()
        route.log[label] = probe(tree, scratch, arg)
    require(_inventory(tree, receipt, published_at, mise=mise) == metadata, "installation changed under test")
    route.log["executed"] = True


def _check_transport(err):
    text = " ".join(err.decode("utf-8", "replace").split())
    if re.search(r"\b(timed? out|timeout|could not resolve|network|connection|transport|rate limit|"
                 r"unauthorized|forbidden|http [45]\d\d|failed to (fetch|download))\b", text, re.I):
        raise _Rejected("mise transport failure")
    return text


def _age_refusal(code, err, tool, version, published):
    # Match the pinned release_age_hid diagnostic, including who and when.
    # A generic failure mentioning an age setting is not sufficient.
    text = _check_transport(err)
    age = f"no versions found for {tool} matching minimum_release_age (24h): it hid "
    hidden = (f"the newest being {version} (released {published:%Y-%m-%d}, "
              f"eligible {published + AGE:%Y-%m-%d %H:%M} UTC)")
    require(code == 1 and text.count(age) == 1 and re.search(
        re.escape(age) + r"[1-9][0-9]* releases?, " + re.escape(hidden), text), "unproven mise age refusal")


def _release(route, repository, version, *, latest):
    path = "latest" if latest else "tags/v" + version
    entry = dict(operation="public-" + path, status="unavailable")
    route.log["commands"].append(entry)
    with _get(f"https://api.github.com/repos/{repository}/releases/{path}", "application/vnd.github+json") as response:
        entry["status"] = response.status
        raw = response.read(4 << 20)
        require(response.status == 200 and len(raw) < 4 << 20, "public release lookup failed")
    entry["sha256"] = hashlib.sha256(raw).hexdigest()
    obj = json.loads(raw, object_pairs_hook=identity._object)
    require(type(obj) is dict and type(obj.get("id")) is int and obj["id"] > 0
            and obj.get("tag_name") == "v" + version and obj.get("draft") is False
            and obj.get("prerelease") is False and obj.get("assets")
            and obj.get("html_url") == f"https://github.com/{repository}/releases/tag/v{version}",
            "changed or unexpected public release")
    _time(obj.get("published_at"))
    return {key: obj[key] for key in ("id", "tag_name", "published_at")}


def _eligible(route, mise, tool):
    _, raw, err = route.call("ls-remote", mise, "ls-remote", "--json", "--no-versions-host",
                             "--strict-metadata", tool)
    _check_transport(err)
    listing = json.loads(raw, object_pairs_hook=identity._object)
    require(type(listing) is list and all(type(item) is dict and type(item.get("version")) is str
            for item in listing), "invalid eligible version listing")
    versions = {item["version"]: item for item in listing}
    require(len(versions) == len(listing), "duplicate eligible version")
    return versions


def _other_selection(route, mise, report, selected, started, published):
    """Classify a successful installation of a different version without running it."""
    repo, expected = report["repository"], report["version"]
    tool = "github:" + repo
    newer = tuple(map(int, selected.split("."))) > tuple(map(int, expected.split(".")))
    release = _release(route, repo, selected, latest=newer)
    date = _time(release["published_at"])
    listed = _eligible(route, mise, tool)
    item = listed.get(selected, {})
    require(release["id"] != report["release_id"] and item.get("created_at") == release["published_at"]
            and item.get("prerelease") is False
            and item.get("release_url") == f"https://github.com/{repo}/releases/tag/v{selected}"
            and date + AGE < started, "mise selected an ineligible or unverified version")
    route.log["selected_release"] = release
    if newer:
        require(date > published, "unexpected newer version chronology")
        route.log.update(reason="newer eligible public Latest release", observed_at=_stamp(_now()))
        return "superseded"
    require(date < published and expected not in listed and _now() < published + AGE,
            "mise selected a wrong older version")
    for version in listed:
        targets.version("v" + version)
        require(tuple(map(int, version.split("."))) <= tuple(map(int, selected.split("."))),
                "fallback skipped an eligible release")
    # A filtered list alone can also mean stale metadata. Require the same
    # default policy to explicitly identify the hidden candidate by name.
    code, _, err = route.call("age-evidence", mise, "install", "--dry-run",
                              f"{tool}@prefix:{expected}", may_fail=True)
    _age_refusal(code, err, tool, expected, published)
    route.log["reason"] = "older eligible fallback while the target is filtered"
    return "pending"


def _mise(route, mise, report, receipt, published, name):
    version = report["version"]
    tool = "github:" + report["repository"]
    requested = version if name == "exact" else "latest"
    argument = tool + "@" + version if name == "exact" else tool
    route.log.update(request=argument, policy="24h" if name != "override" else "0s")
    _client(mise, receipt["target"])
    _, out, err = route.call("version", mise, "--version")
    client = f'{PIN["version"]} {receipt["target"]}'
    require(not err and re.fullmatch(re.escape(client.encode()) + rb" \(\d{4}-\d\d-\d\d\)\n", out),
            "unexpected mise version or platform")
    route.log["client"] = out.decode("ascii").strip()
    started = _now()
    if name == "override":
        require(started < published + AGE, "age window elapsed before the approved override")
        report["override_executed"] = True
    code, _, err = route.call("use", mise, "use", "-g", argument, may_fail=True)
    _check_transport(err)
    if code:
        require(name == "unchanged", "exact or overridden mise install failed")
        _age_refusal(code, err, tool, version, published)
        require(not _eligible(route, mise, tool), "age refusal despite eligible releases")
        route.log["reason"] = "all versions hidden by the 24h minimum age"
        result = "pending"
    else:
        _, listing, errors = route.call("ls", mise, "ls", "--json")
        _check_transport(errors)
        selected, tree = _listing(listing, tool, requested, route.env)
        route.log.update(selected=selected, installation=str(tree.relative_to(route.root)))
        if selected == version:
            require(name != "unchanged" or published + AGE < started, "unexpected early unpinned selection")
            _, which, errors = route.call("which", mise, "which", "repoconductor")
            _check_transport(errors)
            entry = _which(which, tree, requested)
            _exercise(route, tree, entry, receipt, report["published_at"], version, mise=True)
            return "passed"
        require(name == "unchanged", "wrong exact or overridden version")
        result = _other_selection(route, mise, report, selected, started, published)
    if result == "pending":
        current = _release(route, report["repository"], version, latest=True)
        require(current["id"] == report["release_id"] and current["published_at"] == report["published_at"]
                and _now() < published + AGE, "age refusal no longer matches the release")
    return result


def verify(bundle: Path, record: dict, target: str, workspace: Path, mise: Path,
           repository: str, published_at: str, *, allow_override: bool) -> dict:
    """Return separate manual, exact, unchanged and (if used) override evidence.

    The caller holds the trusted record digest and must persist InstallError.report
    on failure. A pending result never credits the unchanged command.
    """
    identity._validate_record(record)
    run = record["run"]
    require(run["repository"] == repository and run["mode"] == "attach", "wrong published run")
    require(type(allow_override) is bool, "explicit age decision required")
    targets.check_host(target)
    require(workspace.resolve(strict=True) == workspace and not any(workspace.iterdir())
            and not workspace.is_relative_to(bundle.resolve(strict=True)), "need a fresh separate workspace")
    receipt, = [r for r in record["receipts"] if r["target"] == target]
    archive = bundle.resolve(strict=True) / receipt["asset"]
    require(archives.size(archive) == receipt["size"] and archives.digest(archive) == receipt["sha256"],
            "wrong authenticated public archive")
    published = _time(published_at)
    require(published <= _now(), "publication time is in the future")
    version = targets.version(run["tag"])
    report = dict(repository=repository, target=target, version=version, published_at=published_at,
                  tag=run["tag"], tag_object=run["tag_object"], source=run["source"], tooling=run["tooling"],
                  checksums_sha256=record["sums"], mise_source=PIN["source"],
                  release_id=run["draft_id"], manifest_sha256=hashlib.sha256(identity.encode(record)).hexdigest(),
                  archive_sha256=receipt["sha256"], override_allowed=allow_override, override_executed=False,
                  eligibility_after=_stamp(published + AGE), earliest_whole_second=_stamp(published + AGE + timedelta(seconds=1)),
                  routes={}, status="failed", execution_complete=False)
    try:
        report["mise"] = _client(mise, target)
        outcome = None
        for name in ("manual", "exact", "unchanged", "override"):
            if name == "override" and (outcome != "pending" or not allow_override):
                break
            with tempfile.TemporaryDirectory(dir=workspace) as temp:
                route = _Route(Path(temp), name, report)
                if name == "manual":
                    dest = route.root / "install"
                    dest.mkdir()
                    _, out, err = route.call("tar", "/usr/bin/tar", "-xpf", archive, "-C", dest)
                    require(not out and not err, "unexpected tar diagnostic")
                    _exercise(route, dest, dest / APP, receipt, published_at, version, mise=False)
                    status = "passed"
                else:
                    status = _mise(route, mise, report, receipt, published, name)
                route.log["status"] = status
                if name == "unchanged":
                    outcome = status
        report["execution_complete"] = outcome == "passed" or report["override_executed"]
        report["status"] = outcome
        return report
    except (OSError, ValueError, RuntimeError, AssertionError, subprocess.SubprocessError) as error:
        reason = str(error) if isinstance(error, _Rejected) else type(error).__name__
        report["failure"] = reason
        raise InstallError(reason, report) from None
