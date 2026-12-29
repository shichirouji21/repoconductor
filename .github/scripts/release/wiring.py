"""Audit the tracked release jobs and action pins without dispatching anything."""

import json
from pathlib import Path
import re
import shutil
import subprocess
import sys

import targets
import workflow
from gmp import need

ACTIONS = {
    "actions/checkout": "3d3c42e5aac5ba805825da76410c181273ba90b1",
    "actions/setup-python": "6d4fd22b20465ccc0f7354476588e8df7c9ca0e0",
    "actions/upload-artifact": "cf430e030ddbb5b0abf93d22962f4752f3646cd9",
    "actions/download-artifact": "9000827ccba6bdab643e8b6fd33ac0654aef8333",
}
ADAPTERS = ("release-version", "check-release-inputs", "package-release-asset", "verify-release-asset",
            "collect-release-assets", "release-control", "verify-published-release")
ROOT = Path(__file__).resolve().parents[3]


def parse(path):
    # Parse real YAML with the runner's Ruby standard library, including
    # aliases, before comparing the expanded jobs. Reject duplicate keys.
    ruby = shutil.which("ruby")
    need(ruby is not None, "Ruby with Psych is required for offline workflow inspection")
    code = """
def walk(node)
  children = node.children || []
  if node.mapping?
    keys = children.each_slice(2).map { |pair| pair.first.value }
    raise 'duplicate key' unless keys.uniq.length == keys.length
  end
  children.each { |item| walk(item) }
end
raw = STDIN.read
walk(Psych.parse_stream(raw))
print JSON.generate(YAML.safe_load(raw, aliases: true))
"""
    proc = subprocess.run([ruby, "-ryaml", "-rjson", "-e", code], input=path.read_bytes(),
                          capture_output=True, timeout=15)
    need(proc.returncode == 0, "could not parse unambiguous workflow YAML")
    return json.loads(proc.stdout)


def audit(doc):
    need(set(doc) == {"on","name","run-name","permissions","concurrency","defaults","jobs"}
         and not doc["permissions"] and set(doc["on"]) == {"workflow_dispatch"}, "unexpected workflow trigger")
    inputs = doc["on"]["workflow_dispatch"]["inputs"]
    need(set(inputs) == {"mode","correlation","digest","intent"} and all(
        item["required"] is True for item in inputs.values()) and
        inputs["mode"]["options"] == list(workflow.dispatch.MODES), "wrong workflow inputs")
    need(doc["run-name"] == "release ${{ inputs.mode }} ${{ inputs.correlation }} ${{ inputs.digest }}"
         and doc["concurrency"]["cancel-in-progress"] is False, "lost correlation or cancellation guard")
    jobs = doc["jobs"]
    need(set(jobs) == {x.replace("-","_") for x in workflow.PROFILE}, "missing or extra release jobs")
    builds = {"linux_arm64","linux_x64","macos_arm64"}
    for key, job in jobs.items():
        name = job["name"]
        need(key == name.replace("-","_") and name in workflow.PROFILE, "wrong release job name")
        role = workflow.PROFILE[name]
        authorized = role in ("draft","attach")
        need(job["permissions"] == {"actions":"read","contents":"write" if authorized else "read"},
             "wrong job permissions")
        condition = job["if"]
        if authorized or role == "gate":
            for guard in ("github.event_name == 'workflow_dispatch'", "github.run_attempt == 1",
                          "github.triggering_actor == github.actor", "!github.event.repository.fork",
                          "github.event.repository.default_branch", "github.workflow_sha == github.sha",
                          "github.workflow_ref == format(", "'shichirouji21'"):
                need(guard in condition, "missing event or owner guard")
        if role != "gate":
            need("needs.gate.outputs.approved == inputs.digest" in condition, "missing preflight binding")
        if authorized:
            need("needs.gate.outputs.mode == 'attach'" in condition and "inputs.mode == 'attach'" in condition,
                 "privileged mode widened")
        needs = job.get("needs", [])
        needs = {needs} if type(needs) is str else set(needs)
        dependencies = {"gate":set(), "draft":{"gate"}, "build":{"gate","draft"},
                        "collect":{"gate","draft"} | builds, "attach":{"gate","draft","collect"} | builds,
                        "public":{"gate"}}
        need(needs == dependencies[role], "wrong job dependencies")
        if role in ("build","public"):
            target = name.removeprefix("public-")
            need(job["env"]["RC_TARGET"] == target and job["runs-on"] == targets.TARGETS[target].runner,
                 "runner or architecture mismatch")
        if role == "public":
            need("inputs.mode == 'public'" in condition, "wrong public trigger")
        observed, scripts = [], []
        for step in job["steps"]:
            if "uses" in step:
                action, _, commit = step["uses"].partition("@")
                need(action in ACTIONS and ACTIONS[action] == commit, "unknown or unpinned action")
                observed.append(action)
                options = step["with"]
                if action == "actions/checkout":
                    path = options["path"]
                    need(options["persist-credentials"] is False and
                         (path == "tools" and options["ref"] == "${{ github.workflow_sha }}" or
                          path == "product" and role == "build" and options["ref"] == "${{ needs.gate.outputs.source }}"),
                         "unbound checkout or credentials")
                if action == "actions/setup-python":
                    need(options == {"python-version":workflow.review.HOSTED_PYTHON,"check-latest":False}, "implicit cache or changed Python")
                if action == "actions/upload-artifact":
                    need(role in ("build","collect") and options["overwrite"] is False and
                         options["archive"] is False and options["if-no-files-found"] == "error" and
                         "success()" in step["if"] and "local_digest != ''" in step["if"], "unsafe upload")
                    if role == "build":
                        need("(inputs.mode == 'candidate' || inputs.mode == 'attach')" in step["if"],
                             "report can transfer a bundle")
                if action == "actions/download-artifact":
                    need(options["skip-decompress"] is True and options["digest-mismatch"] == "error"
                         and "artifact-ids" in options and "name" not in options, "unbound artifact retrieval")
            else:
                scripts.append(step["run"])
                need(step["env"].get("RC_PYTHON") == "${{ steps.python.outputs.python-path }}" and
                     step["env"].get("RC_PYTHON_VERSION") == "${{ steps.python.outputs.python-version }}",
                     "unbound Python selection")
                need("${{" not in step["run"] and "continue-on-error" not in step,
                     "untrusted interpolation or ignored status")
        common = ["actions/checkout","actions/setup-python"]
        extra = {"gate":[], "draft":[], "build":["actions/checkout","actions/upload-artifact"],
                 "collect":["actions/download-artifact","actions/upload-artifact"],
                 "attach":["actions/download-artifact"], "public":[]}
        need(observed == common + extra[role] and len(scripts)==1, "wrong action sequence")
        entry = {"build":"workflow.py job build", "public":"verify-published-release.sh",
                 "gate":"workflow.py job gate", "draft":"release-control.sh draft",
                 "collect":"collect-release-assets.sh", "attach":"release-control.sh attach"}
        need(entry[role] in scripts[0], "wrong workflow adapter")


def inspect(root=ROOT):
    directory = root / ".github/scripts"
    for name in ADAPTERS:
        script = directory / (name + ".sh")
        need(script.is_file() and not script.is_symlink() and "set -euo pipefail" in script.read_text(),
             "missing release adapter " + name)
        subprocess.run(["/bin/bash", "-n", script], check=True, timeout=10)
    path = root / workflow.dispatch.PATH
    doc = parse(path)
    audit(doc)
    return doc


def documentation(root):
    readme = (root / "README.md").read_text()
    install = (root / "docs/installation.md").read_text()
    procedure = (root / "docs/releasing.md").read_text()
    unpinned = "mise use -g github:" + workflow.identity.PRODUCT
    exact = unpinned + "@2.0.0"
    for text in (readme, install):
        need(text.splitlines().count(exact) == 1, "wrong or missing exact mise command")
    need(install.splitlines().count(unpinned) == 1 and
         install.splitlines().count('/usr/bin/tar -xpf "$archive" -C "$dest"') == 1,
         "wrong discovery or extraction command")
    for target, spec in targets.TARGETS.items():
        name = targets.asset("v2.0.0", target)
        need(install.count(f"`{name}`") == 1 and
             procedure.count(f"| `{target}` | `{spec.runner}` | `{name}` |") == 1,
             "wrong platform, runner or file in installation documentation")
    need(f"`{exact}`" in procedure and f"`{unpinned}`" in procedure, "wrong public installer example")
