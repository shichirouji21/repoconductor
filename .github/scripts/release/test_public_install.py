"""Synthetic installer observations only. Never invoke tar, mise or the product."""

from contextlib import ExitStack
import copy
import hashlib
import io
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import public_install as check
from test_identity import entries, record, run
from test_bundle import synthetic_header


TARGET = "linux-x64"
REPO = "sandbox/tool"
TOOL = "github:" + REPO
PUBLISHED = "2026-12-10T12:13:14Z"
DATES = {"1.4.0": "2025-01-01T00:00:00Z", "2.0.0": PUBLISHED, "2.1.0": "2026-12-14T00:00:00Z"}
HIDDEN = (f"mise ERROR no versions found for {TOOL} matching minimum_release_age (24h): "
          "it hid 1 release, the newest being 2.0.0 (released 2026-12-10, eligible 2026-12-11 12:13 UTC).").encode()


def _client(pin, root):
    data = synthetic_header(TARGET)
    pin["assets"][TARGET].update(size=len(data), sha256=hashlib.sha256(data).hexdigest())
    path = root / "mise"
    path.write_bytes(data)
    path.chmod(0o700)
    return path


def _tree(path):
    for name, item in entries().items():
        dest = path / name
        dest.parent.mkdir(parents=True, exist_ok=True)
        if item["type"] == "file":
            dest.write_bytes(name.encode())
        else:
            dest.mkdir(exist_ok=True)
        dest.chmod(item["mode"])


def scenario(root, case):
    work = root / "workspace"
    bundle = root / "bundle"
    work.mkdir()
    bundle.mkdir()
    manifest = record(run("attach", REPO))
    row, = [r for r in manifest["receipts"] if r["target"] == TARGET]
    row["size"] = len(TARGET)
    archive = bundle / row["asset"]
    archive.write_bytes(TARGET.encode())
    pin = copy.deepcopy(check.PIN)
    client = _client(pin, root)
    now = "2026-12-20T00:00:00Z" if case in ("eligible", "late", "newer") else "2026-12-10T13:00:00Z"
    chosen = {"older": "1.4.0", "stale": "1.4.0", "late": "1.4.0", "newer": "2.1.0",
              "ineligible_newer": "2.1.0"}.get(case, "2.0.0")
    homes, executions = set(), []

    def command(argv, cwd, env):
        assert not {"GITHUB_TOKEN", "MISE_GITHUB_TOKEN", "GH_TOKEN", "SSH_AUTH_SOCK"} & env.keys()
        assert str(cwd.parent / "home") == env["HOME"]
        operation = argv[1]
        if operation in ("-xpf", "--version"):
            assert env["HOME"] not in homes
            homes.add(env["HOME"])
        if operation == "-xpf":
            assert argv[:4] == ("/usr/bin/tar", "-xpf", archive, "-C")
            _tree(argv[-1])
            return 0, b"", b""
        assert argv[0] == client
        if operation == "--version":
            return 0, f'{pin["version"]} {TARGET} (2026-12-23)\n'.encode(), b""
        if operation == "install":
            assert argv[2:] == ("--dry-run", TOOL + "@prefix:2.0.0")
            return (0, b"", b"") if case == "stale" else (1, b"", HIDDEN)
        if operation == "ls-remote":
            data = [] if chosen == "2.0.0" else [dict(version=chosen, created_at=DATES[chosen],
                release_url=f"https://github.com/{REPO}/releases/tag/v{chosen}", prerelease=False)]
            return 0, json.dumps(data).encode(), b""
        if operation == "use":
            nonlocal requested, version, tree
            assert argv[2] == "-g" and argv[3] in (TOOL, TOOL + "@2.0.0")
            requested = "latest" if argv[3] == TOOL else "2.0.0"
            version = "2.0.0"
            if "MISE_MINIMUM_RELEASE_AGE" in env:
                assert requested == "latest" and env["MISE_MINIMUM_RELEASE_AGE"] == "0s"
                if case == "override_failure":
                    return 1, b"", b"network failed"
            elif requested == "latest":
                if case in ("hidden", "blocked", "override_failure", "changed"):
                    return 1, b"", HIDDEN
                if case == "network":
                    return 1, b"", HIDDEN + b"\nconnection timeout"
                version = chosen
            elif case == "wrong_exact":
                version = "1.4.0"
            tree = Path(env["MISE_DATA_DIR"]) / "installs/github-sandbox-tool" / version
            tree.mkdir(parents=True)
            _tree(tree)
            (tree.parent / ".mise.backend.toml").write_text(
                f'short = "{TOOL}"\nfull = "{TOOL}"\nexplicit_backend = true\n')
            (tree / ".mise.published-at").write_text(DATES[version])
            (tree / ".mise.published-at").chmod(0o644)
            (tree.parent / "latest").symlink_to(tree.name)
            if case == "mode":
                (tree / check.APP).chmod(0o644)
            if case == "tamper":
                (tree / "libexec/ssh/ssh").write_bytes(b"other")
            if case == "metadata":
                (tree / ".mise.published-at").write_text("wrong")
            return 0, b"", b""
        if operation == "ls":
            if case == "unavailable":
                raise OSError("listing unavailable")
            item = dict(version=version, requested_version=requested, install_path=str(tree),
                        installed=True, active=True, source={"type": "mise.toml", "path": env["MISE_GLOBAL_CONFIG_FILE"]})
            listing = {"github:other/tool" if case == "repo" else TOOL: [item]}
            return 0, json.dumps(listing).encode(), b""
        assert operation == "which"
        entry = tree.parent / requested / check.APP
        return 0, os.fsencode(root / "wrong" if case == "which" else entry) + b"\n", b""

    requested = version = tree = None

    def release(route, repository, version, *, latest):
        assert repository == REPO
        return dict(tag_name="v" + version, id=124 if version == "2.0.0" and case != "changed" else 125,
                    published_at=DATES[version])

    with ExitStack() as stack:
        for module, name, value in ((check, "_now", lambda: check._time(now)), (check, "PIN", pin),
                                    (check, "_command", command), (check, "_release", release),
                                    (check.targets, "check_host", lambda target: None),
                                    (check.targets, "check_header", lambda path, target: None),
                                    (check.runtime_probe, "command_line", lambda f, version: executions.append(f.prefix.name)),
                                    (check.runtime_probe, "local", lambda *args: None),
                                    (check.runtime_probe, "exercise", lambda *args: {"fixture": True}),
                                    (check.transport_probe, "exercise", lambda *args: {"fixture": True})):
            stack.enter_context(patch.object(module, name, value))
        stack.enter_context(patch.object(check, "_get", side_effect=AssertionError("unexpected network")))
        try:
            report = check.verify(bundle, manifest, TARGET, work, client, REPO, PUBLISHED,
                                  allow_override=case != "blocked")
        except check.InstallError as error:
            report = error.report
        assert not list(work.iterdir())
        assert str(root) not in json.dumps(report)
        assert not set(executions) - {"install", "2.0.0"}
        print(json.dumps({"result": report, "executions": executions, "homes": len(homes)}))
        return int(report["status"] == "failed")


class PublicInstallTests(unittest.TestCase):
    def run_case(self, case, status, count):
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp).resolve()
            test = subprocess.run([sys.executable, "-BS", Path(__file__).resolve(), "--scenario", case],
                                  cwd=home, env={"PATH": str(home), "HOME": str(home), "TMPDIR": str(home)},
                                  capture_output=True, stdin=subprocess.DEVNULL, timeout=10)
            self.assertEqual(test.returncode, int(status == "failed"), test.stderr)
            result = json.loads(test.stdout)
            self.assertEqual(result["result"]["status"], status)
            self.assertEqual(len(result["executions"]), count)
            self.assertEqual(result["homes"], len(result["result"]["routes"]))
            self.assertFalse(list((home / "workspace").iterdir()))
            return result["result"]

    def test_exact_and_unchanged(self):
        result = self.run_case("eligible", "passed", 3)
        self.assertTrue(result["execution_complete"])
        self.assertFalse(result["override_executed"])
        self.assertTrue(result["routes"]["unchanged"]["entry"].endswith("/latest/bin/repoconductor"))

    def test_pending_override_and_fallback(self):
        for case in ("older", "hidden", "blocked"):
            out = self.run_case(case, "pending", 2 if case == "blocked" else 3)
            self.assertEqual(out["override_executed"], case != "blocked")
            self.assertEqual(out["execution_complete"], case != "blocked")
            self.assertEqual(out["earliest_whole_second"], "2026-12-11T12:13:15Z")
            self.assertFalse(out["routes"]["unchanged"]["executed"])

    def test_newer_supersedes_only_unpinned(self):
        out = self.run_case("newer", "superseded", 2)
        self.assertEqual(out["routes"]["unchanged"]["selected_release"]["tag_name"], "v2.1.0")
        self.assertTrue(out["routes"]["exact"]["executed"])
        self.assertFalse(out["override_executed"])

    def test_block_wrong_or_missing_installation_before_execution(self):
        for case in ("mode", "metadata", "tamper", "which", "repo", "unavailable", "wrong_exact"):
            with self.subTest(case=case):
                out = self.run_case(case, "failed", 1)
                self.assertFalse(out["routes"]["exact"]["executed"])

    def test_do_not_retry_or_override_uncertain_failure(self):
        for case in ("network", "stale", "late", "override_failure", "changed", "ineligible_newer"):
            with self.subTest(case=case):
                out = self.run_case(case, "failed", 2)
                self.assertEqual(out["override_executed"], case == "override_failure")

    def test_age_error_must_match_policy_tool_and_timestamp(self):
        for wrong in (HIDDEN.replace(b"24h", b"1h"), HIDDEN.replace(b"2.0.0", b"2.1.0"),
                      HIDDEN.replace(b"12:13", b"12:12"), HIDDEN.replace(b"sandbox", b"other")):
            with self.assertRaises(ValueError):
                check._age_refusal(1, wrong, TOOL, "2.0.0", check._time(PUBLISHED))

    def test_public_identity(self):
        data = dict(id=14, tag_name="v2.1.0", prerelease=False, draft=False, assets=[{}],
                    html_url=f"https://github.com/{REPO}/releases/tag/v2.1.0", published_at=DATES["2.1.0"])
        with tempfile.TemporaryDirectory() as tmp, patch.object(check, "_get") as get:
            route = check._Route(Path(tmp), "unchanged", {"routes": {}})
            for mutation in ({"tag_name": "v2.0.0"}, {"id": True}, {"prerelease": True}, {"draft": True},
                             {"assets": []}, {"html_url": "https://else.invalid"}, {}):
                get.return_value = io.BytesIO(json.dumps(data | mutation).encode())
                get.return_value.status = 200
                if mutation:
                    with self.assertRaises(ValueError):
                        check._release(route, REPO, "2.1.0", latest=True)
                else:
                    self.assertEqual(check._release(route, REPO, "2.1.0", latest=True)["id"], 14)

    def test_fetch_pinned_and_no_clobber(self):
        with tempfile.TemporaryDirectory() as tmp, patch.object(check.targets, "check_host"), \
                patch.object(check, "PIN", copy.deepcopy(check.PIN)), patch.object(check, "_get") as get:
            root = Path(tmp).resolve()
            expected = _client(check.PIN, root).read_bytes()
            path = root / "private"
            for body in (expected[:-1], b"x" + expected[1:], expected):
                get.return_value = io.BytesIO(body)
                get.return_value.status = 200
                if body != expected:
                    with self.assertRaises(ValueError):
                        check.download(path, TARGET)
                    self.assertFalse(path.exists())
                else:
                    check.download(path, TARGET)
            with self.assertRaises(ValueError):
                check.download(path, TARGET)
            self.assertEqual(path.read_bytes(), expected)
            self.assertEqual(get.call_count, 3)


if __name__ == "__main__":
    if sys.argv[1:2] == ["--scenario"]:
        raise SystemExit(scenario(Path.cwd(), sys.argv[2]))
    unittest.main()
