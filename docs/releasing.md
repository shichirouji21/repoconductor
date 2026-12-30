# Releasing RepoConductor 2.0.0

This procedure takes an authorized publisher from the accepted commit to verified public downloads of `v2.0.0`.

**Stop before the first write unless the Operator has authorized this release in this repository.** The Operator integrates the accepted revision. The publisher checks the integration, creates the tag and draft, supervises attachment, inspects the actual files and publishes only within the recorded grant. Keep other writers out throughout. GitHub cannot check a tag and create a draft in one transaction.

## What to collect before starting

Read the accepted handoff, the [preparation guide](https://github.com/shichirouji21/agent-workspace/blob/07c379459974c7f8dc1ca490526c4279b0ba9ef5/guidelines/release-assets-guidelines.md) and the [publication guide](https://github.com/shichirouji21/agent-workspace/blob/07c379459974c7f8dc1ca490526c4279b0ba9ef5/guidelines/release-publication-guidelines.md). Preserve the files, paths and full guideline commit used for the decision. Report changes and resolve any disagreement before proceeding.

Obtain the following from the Operator and the independent reviewer.

- The repository and owner IDs, authorized actor, default branch, integrated PR and head, full accepted commit and Git tree IDs, reviewed tooling commit and intended Latest designation. Initial publication requires the accepted commit at the tip of `master`, with tooling at that same commit.
- The scope and time window for each operation, including dispatch, public transfer, annotation, tag reference, draft, attachment, publication and later verification. Identify any steps reserved for separate approval. An approval digest identifies the grant. Read the grant itself.
- The **designated final rehearsal candidate**, its original repository, run ID and attempt, `run.json`, full `record.json`, independently retained SHA-256, four exact files and supporting evidence. Only that untagged candidate may cross from rehearsal to initial production. A trial, another attempt or a job in the attaching run cannot replace it.
- The full [Verify results](development.md), test counts, failures and dispositions, native runtime and replacement results, independent source and notice comparisons and negative controls for each target. Review the [notice inventory](../.github/scripts/release/NOTICE.md) and [rebuild instructions](../.github/scripts/release/REBUILD.md). Stop on unresolved rights, missing materials, unknown identities or a missing gate.

The public attachments are exactly these three files and `SHA256SUMS`. Intel macOS support ended with v2.0.0.

| Target | Native runner | Archive |
| --- | --- | --- |
| `macos-arm64` | `macos-15` | `repoconductor-v2.0.0-macos-arm64.tar.gz` |
| `linux-arm64` | `ubuntu-24.04-arm` | `repoconductor-v2.0.0-linux-arm64.tar.gz` |
| `linux-x64` | `ubuntu-24.04` | `repoconductor-v2.0.0-linux-x64.tar.gz` |

Keep the approvals, requests, journals, command outputs and individual exit statuses in a durable private directory outside the clone. Record UTC times, actor, run and job links, artifact IDs, digests and every failure before Actions retention expires. Keep a second trusted copy of the full records, manifests and digests away from the service that distributes the files. A checksum downloaded alongside an archive cannot establish independent trust.

## Start with a fresh clone

Hosted release jobs require standard 64-bit CPython **3.13.17** on all three platforms. Before dispatch, confirm the runner image or [Python tool manifest](https://github.com/actions/python-versions/blob/main/versions-manifest.json) still provides that build for each target. Exclude free-threaded variants. The workflow compares the setup action’s path and version with the running interpreter, an isolated child, the OS and CPU. Keep the executable digest from each job. Local development used CPython 3.13.18 and cannot establish availability on the runners.

Use a private Bash session with Python 3.13, Ruby with Psych, Git, curl, a trusted HTTPS certificate store and enough space for the original bundles and extracted trees. Disable tracing. Never give release write credentials to application code, installation tests, build jobs or downloaded files. Use the existing authorized Git name and email for the tagger. Stop if that identity is unavailable.

Set `E` to an existing, empty, owner-only directory with an absolute physical path and mode `0700`. Set `SOURCE_SHA`, `SOURCE_TREE` and `TOOLING_SHA` to the approved 40-digit hexadecimal IDs. Use the production values below only after integration. In a rehearsal substitute the expressly approved scratch repository and branch. Use a fresh evidence directory and clone for a later verification session, keeping the original handoff and journals intact.

```bash
set +x
set -euo pipefail
set -C
umask 077
REPO=shichirouji21/RepoConductor
BRANCH=master
TAG=v2.0.0
URL="https://github.com/$REPO.git"
WORK=$(mktemp -d)
WORK=$(cd "$WORK" && pwd -P)
git ls-remote --symref "$URL" HEAD "refs/heads/$BRANCH" >"$E/default.refs"
git clone --no-tags --single-branch --branch "$BRANCH" "$URL" "$WORK/tools"
cd "$WORK/tools"
test "$(git rev-parse HEAD)" = "$TOOLING_SHA"
git checkout --detach "$TOOLING_SHA"
test "$(git rev-parse "$SOURCE_SHA^{tree}")" = "$SOURCE_TREE"
git status --porcelain --ignored --untracked-files=all >"$E/status"
test ! -s "$E/status"
S=.github/scripts/release
git show "$SOURCE_SHA:CHANGELOG.md" >"$E/CHANGELOG.md"
python3.13 -IB "$S/review.py" "$SOURCE_SHA" "$SOURCE_TREE" "$TOOLING_SHA" >"$E/reviews.json"
```

Check the remote symbolic HEAD, branch and SHA in `default.refs`. For initial production, set `PR` to the approved integration PR number. Confirm the response shows that exact PR merged into this repository’s default branch. Compare its actual head, base and integration result with the handoff. A pull request’s synthetic merge check does not verify its head. If the branch advanced, the merge produced a different commit, or only a feature branch was integrated, stop.

```bash
test "$SOURCE_SHA" = "$TOOLING_SHA"
curl -q --proto '=https' --fail --silent --show-error \
  "https://api.github.com/repos/$REPO/pulls/$PR" >"$E/pr.json"
git ls-remote origin "refs/tags/$TAG" "refs/tags/$TAG^{}" >"$E/before.refs"
test ! -s "$E/before.refs"
python3.13 -IB ci/check_version.py "$TAG"
```

The scratch rehearsal has its own integration evidence and does not require a production PR. Repeat the remote checks before each change, checking the existing tag once created. The publisher also checks the owner, default tip and authenticated paginated release state. A failed lookup, including a 404, never proves absence.

## Prepare one request per operation

Use a new label for each authorized operation. Write the proposed JSON object to `$E/LABEL.input.json`, replacing `LABEL` with the label used in the commands below. Omit credentials and private notes. Workflow inputs can appear in public records. Preserve each original unchanged.

All requests carry `repository`, `repository_id`, `owner_id`, `actor_id`, `default_branch`, `source`, `tooling`, `tag`, `correlation`, `not_before` and `not_after`. The two commits are full Git IDs. The owner and actor are `shichirouji21` with the same numeric ID. Use positive JSON integers for GitHub IDs, UTC times in `YYYY-MM-DDTHH:MM:SSZ` form, and a fresh 32-digit lowercase hexadecimal correlation value per request.

```bash
python3.13 -IB -c 'import secrets; print(secrets.token_hex(16))'
```

### Workflow intents

Add these fields to the common fields. Use JSON booleans and explicit `null` values.

- Set `schema` to `1`, `actor` to `shichirouji21`, `tree` to the approved Git tree ID, `approval` to the authorization’s SHA-256, and `reviews` to the reviewed object from `reviews.json`. Check all three digests against independently approved inputs.
- Set `clearance` to an object mapping the three target names to the SHA-256 digests of their approved clearance records. Only `report` uses `null`. These approvals must cover source, notices, public logs and any transfer.
- Set `deferred` and `override` to `false` unless the public check below specifically authorizes a different value.

| `mode` | `tag_object` | `release_id` | `baseline` |
| --- | --- | --- | --- |
| `report` | `null` before tagging | `null` | `null` |
| `candidate` | `null` before tagging, original annotated object for recovery | `null` | `null` |
| `attach` | Verified annotated object ID | Empty draft ID | Independent candidate |
| `public` | Same annotated object ID | Same release ID | Retained attachment |

Each baseline is an object with `record` set to the compact JSON object and `digest` set to the independently retained SHA-256 of the **original full record**. Never hash the compact form in its place. The complete dispatch body must fit the workflow input limit.

### Publisher requests

Add `action` and only the extra fields for that action. The `tag` action creates an annotated object. The separate `ref` action makes the tag visible.

| `action` | Extra fields |
| --- | --- |
| `tag` | `tagger` object with approved `name`, `email` and UTC `date` within the grant |
| `ref` | `tag_object` from the verified annotation response |
| `draft` | `tag_object` and `body_sha256` |
| `inspect` | Draft fields plus `release_id`, `created_at`, attachment `run_id` and full attachment `record_sha256` |
| `publish` | Inspection fields plus the returned `inspection_sha256` and `latest` set to `true` |

Use GitHub’s observed `created_at` exactly. It can differ from the time of the draft command. Review the [changelog](../CHANGELOG.md#200) from the accepted source. The draft uses only the version section, without the heading or surrounding blank lines, with LF line endings. This prints the digest of those exact bytes.

```bash
python3.13 -IB - "$S" "$E/CHANGELOG.md" "$TAG" <<'PY'
import hashlib, pathlib, sys
sys.path.insert(0, sys.argv[1])
import publisher
body = publisher.section(pathlib.Path(sys.argv[2]).read_bytes(), sys.argv[3])
print(hashlib.sha256(body.encode()).hexdigest())
PY
```

### Seal, authorize and record

Define these helpers once in the private shell. Before each operation run `seal_request` with its label, for example `seal_request tag`. It validates the fields, writes canonical UTF-8 JSON with a final LF and prints its SHA-256. Compare the bytes and digest with the approval. Use the independently approved value for the corresponding shell variable. A locally computed digest alone grants no permission.

```bash
seal_request() {
  python3.13 -IB - "$S" "$E/$1.input.json" "$E/$1.json" <<'PY'
import hashlib, json, pathlib, sys
sys.path.insert(0, sys.argv[1])
import identity, intent, publisher
value = json.loads(pathlib.Path(sys.argv[2]).read_text("utf-8"), object_pairs_hook=identity._object)
raw = identity.encode(value)
digest = hashlib.sha256(raw).hexdigest()
if "action" in value:
    publisher._validate(value["action"], value, digest)
else:
    intent.parse(raw, digest)
with open(sys.argv[3], "xb") as out:
    out.write(raw)
print(digest)
PY
}

owner_call() {
  local receipt="$E/$1" status=0
  shift
  python3.13 -IB -Werror -c 'import getpass; print(getpass.getpass("Owner credential: "))' |
    python3.13 -IB "$@" >"$receipt.out" 2>"$receipt.err" || status=$?
  printf '%s\n' "$status" >"$receipt.status"
  return "$status"
}
```

Supply one authorized owner token at the hidden prompt. It travels to the reviewed command on standard input. Scope access to this repository. Require Actions write for dispatch, Contents write for publication changes and the narrowest approved access for reads. Confirm the authenticated owner can see drafts. Stop if visibility is uncertain.

Check stdout, stderr, status, journal and remote postcondition individually. Never continue on failure. Use a fresh receipt name for each read. A journal path must be absent for a new operation.

## Run and retain a manual workflow

The [release workflow](../.github/workflows/release-binaries.yml) uses `workflow_dispatch` from the approved default branch. Set `LABEL` to the sealed intent’s label and `INTENT_SHA256` to its approved digest. The same sequence applies to each mode. **Dispatch once.**

```bash
INTENT="$E/$LABEL.json"
JOURNAL="$E/$LABEL.dispatch-journal"
owner_call "$LABEL.dispatch" "$S/workflow.py" dispatch "$INTENT" "$INTENT_SHA256" "$JOURNAL"
```

Save the returned ID. Watch that run through completion, then read it back.

```bash
owner_call "$LABEL.completed" "$S/workflow.py" observe "$INTENT" "$INTENT_SHA256" "$JOURNAL"
```

Require exactly one correlated run, attempt 1, the owner and triggering actor, repository and workflow IDs, `workflow_dispatch`, reviewed head and creation window. The title must be `release MODE CORRELATION INTENT_SHA256`. Compare the workflow’s actual event and input evidence as well. A title alone cannot prove inputs omitted from the API. Read every required job and step, including producer IDs and runner identities. A skipped job is acceptable only when its mode excludes it. Never select by newest run, filename or badge.

### Rehearsal and export

Require `gate` in all modes. In `report`, require the three native jobs and skipped export steps. In `candidate`, require the three native exports and `collect`. In `attach`, also require `draft` and `attach`. In `public`, require the three `public-` jobs named for the targets. Confirm all other jobs were skipped. Check runner capacity, billing and authorization before committing to a run.

For an approved trial, start with `report` before any artifact export. Review only sanitized evidence. Resolve all target-specific dependencies, obligations and failures before authorizing a `candidate` transfer. Compare program, Git and helper hashes from both independent untagged builds of the same trial source and tools before spending the trial tag. Keep trial and final rehearsals in distinct approved repositories. The final rehearsal uses one untagged candidate after the exact revision passes Verify. Neither mode creates a release.

For `candidate` and `attach`, find the successful `collect` job’s `retained-record` line. Record the full `RECORD_SHA256`, `BUNDLE_SHA256` and `RUN_ID` and confirm attempt 1. In `$E/$LABEL.completed.out`, find the `artifacts` entry named `release-RUN_ID-1-bundle.zip` for that run. Compare its digest with the job’s digest. Set `BUNDLE_ID` and `BUNDLE_SIZE` to the observed artifact ID and byte count.

Keep all three original native transports and the collected ZIP. Match each numeric ID, size and digest to the corresponding upload output and the attempt-scoped job evidence. Before dispatching another operation, download the four exact files while they are available. The signed redirects stay private. Only the API request carries the Actions read credential.

```bash
NATIVE="$E/$LABEL.native"
mkdir -m 700 "$NATIVE"
BUNDLE_ZIP="$E/release-$RUN_ID-1-bundle.zip"
python3.13 -IB -Werror - "$REPO" "$RUN_ID" "$NATIVE" "$BUNDLE_ZIP" \
  "$E/$LABEL.completed.out" "$BUNDLE_ID" "$BUNDLE_SHA256" "$BUNDLE_SIZE" <<'PY'
import getpass, hashlib, http.client, json, pathlib, sys, urllib.parse
repo, number, directory, bundle, receipt, bundle_id, digest, size = sys.argv[1:]
report = json.loads(pathlib.Path(receipt).read_bytes())
files = report["artifacts"]
expected = {f"release-{int(number)}-1-{name}.zip" for name in
            ("bundle", "linux-x64", "linux-arm64", "macos-arm64")}
if files.keys() != expected or str(report["run"]["run_id"]) != number:
    sys.exit("Unexpected job identity or artifact list")
if files[pathlib.Path(bundle).name] != dict(id=int(bundle_id), sha256=digest, size=int(size)):
    sys.exit("Collected ZIP does not match the reviewed observation")
token = getpass.getpass("Actions read credential: ")
for name, entry in sorted(files.items()):
    if not 0 < entry["size"] < 4 * 1024**3:
        sys.exit("Unexpected artifact size")
    api = http.client.HTTPSConnection("api.github.com", timeout=90)
    api.request("GET", f"/repos/{repo}/actions/artifacts/{int(entry['id'])}/zip",
                headers={"Authorization": "Bearer " + token, "User-Agent": "RepoConductor-publisher",
                         "X-GitHub-Api-Version": "2026-03-10"})
    response = api.getresponse()
    if response.status != 302:
        sys.exit("Unexpected artifact response")
    url = urllib.parse.urlsplit(response.getheader("Location", ""))
    api.close()
    if url.scheme != "https" or not url.hostname or url.username or url.password or url.port not in (None, 443):
        sys.exit("Unexpected redirect")
    download = http.client.HTTPSConnection(url.hostname, timeout=180)
    download.request("GET", url.path + ("?" + url.query if url.query else ""))
    body = download.getresponse()
    if body.status != 200:
        sys.exit("Artifact download failed")
    path = pathlib.Path(bundle) if name.endswith("-bundle.zip") else pathlib.Path(directory) / name
    with path.open("xb") as out:
        while block := body.read(1024**2):
            if out.tell() + len(block) > entry["size"]:
                sys.exit("Oversized download")
            out.write(block)
        if out.tell() != entry["size"]:
            sys.exit("Incomplete download")
    download.close()
    with path.open("rb") as saved:
        if hashlib.file_digest(saved, "sha256").hexdigest() != entry["sha256"]:
            sys.exit("Artifact digest mismatch")
PY
RETAINED="$E/$LABEL.bundle"
owner_call "$LABEL.retain" "$S/workflow.py" retain "$INTENT" "$INTENT_SHA256" "$JOURNAL" \
  "$RETAINED" "$NATIVE" "$BUNDLE_ZIP" "$BUNDLE_ID" "$BUNDLE_SHA256" "$RECORD_SHA256"
```

Expect one raw ZIP per artifact. Stop on a wrapper ZIP, expired artifact, wrong digest or other difference. The collected ZIP contains the four public assets and a separate `record.json`. The native ZIPs include job evidence. Keep that evidence separate from the public attachments.

`retain` requires a new destination and rechecks the completed run and all three original transports against the collection. Preserve the resulting directory, including `native/`, `assets/`, `bundle.zip`, `intent.json`, `observation.json`, `record.json`, `run.json` and `retention.json`. Independently record the returned `retention` digest as `RETENTION_SHA256`. Keep that digest, the ZIP digest, the full record digest and the SHA-256 of `SHA256SUMS` distinct. Keep the approved source, reviewed tools, external inputs, proof records, authorizations, logs, journals and observations privately outside the checkout and before CI retention expires.

Use the same reviewed tooling and trusted retention digest to repeat the checks offline. The replay compares the job evidence with the actual retained archives and their pinned inputs. Hosted linker maps may replace only the displayed string-literal bodies with the original displayed byte count and SHA-256 of each occurrence. That includes discarded strings that cannot be recovered later. Preserve every occurrence, owner, order, section, address and extent, the live or discarded status and the original map size and hash. Compare live data with the corresponding image. Printed labels can differ from the loaded bytes. Preserve exact private originals for local builds. Stop if a decision requires an omitted string. Obtain independent evidence and explicit disclosure clearance before relying on it.

```bash
python3.13 -IB "$S/workflow.py" offline "$RETAINED" "$RETENTION_SHA256" >"$E/$LABEL.offline.json"
```

To recheck a retained bundle, set `B` to its private directory, `FULL_SHA256` to the trusted full record digest and `WITNESS` to a new output label. Independently match `run.json` to the approved repository, run, attempt, source, tree, tooling, reviews and intent first.

```bash
python3.13 -IB "$S/identity.py" "$B/run.json" "$B/record.json" "$FULL_SHA256" \
  --bundle "$B/assets" --work "$WORK" >"$E/$WITNESS.sums"
cmp "$E/$WITNESS.sums" "$B/assets/SHA256SUMS"
python3.13 -IB "$S/witness.py" compact "$B/run.json" "$B/record.json" "$FULL_SHA256" \
  >"$E/$WITNESS.compact.json"
```

The record binds every extracted path, type, permission and file digest. On **each target**, check the six reports covering build, linkage, runtime, provenance, replacement and negative tests. Require the actual CPU, interpreter and loaded library identities, relocation with direct and linked entry points, private Git and helper selection even with host decoys, and working local status, fetch and mutation tests. Check the dashboard, Manual Journal, exclusions, tag preservation and noninteractive refusal. Local fixtures do not establish real-server authentication.

Reconcile the plan, registrations, selected objects, inlining and generated inputs against version-matched upstream trees and supplied notices. Require the tests for substituted GHC licences, wrong versions, omitted embedded works, missing credits, altered sources and unusable replacement materials. Preserve the evidence that the packaged instructions selected a compatible replacement. Keep binaries and source kits private until explicitly cleared for transfer. Any unexplained difference goes back to engineering.

In each native transport, compare `interfaces.json` with the compiler evidence digest in `dashboard.json`. Check the GHC source paths and declarations against the pinned source archive. Two Unix modules re-export dynamic loading functions. The compiler can register those exports even when the application never calls them. Check the incoming imports, identifier uses, aliases and inlined references for both modules and both `System.Process.CommunicationHandle` interfaces. Stop if a linked member or an application module can reach any of the four.

Match each selected `unix` and `process` object to its archive position, defining unit, section and symbol evidence. Names such as `ByteString.o` and `Common.o` repeat. Check discarded regions separately, including the C helpers for dynamic loading. Inspect the packaged sources and notices for copied material, even in files that were never compiled. If a contribution remains unclear or a registration, source or tool changes, stop and return the evidence for review.

In `compiler.json`, compare each recorded argument list with the corresponding build log entry. Toybox prints arguments after the shell has processed them. Its object builds and final link must each pass the literal argument `-DTOYBOX_VERSION="0.8.15"`, including both quote characters. Parsing that display as a shell command would remove them. Check each definition against the package, source and output it belongs to. Match dependency records to full object paths and reconcile copied headers, generated inputs and static library members against the approved sources.

Check `builds` in `relink-links.json` against the kit and the active substitution tests. The verifier builds marked GMP twice. After the first process finishes and its children are accounted for, it moves the entire first workspace aside, preserving its directory identity. The relink uses a fresh directory at the original path. This holds the build path constant while keeping the files separate. Require the complete provider bytes to match, including any UUID and signature. The relink uses the second library at link time. Both active fixtures use copies of the first library. Check the original and relinked executables separately.

## Create the tag and draft

For production, first recheck the designated final rehearsal bundle using the preceding commands. Reconfirm integration, authorization and exclusive access. Prepare and approve each request only after verifying the preceding result.

```bash
owner_call tag "$S/publisher.py" tag "$E/tag.json" "$TAG_SHA256" "$E/tag.journal"
```

The publisher reads the object back and verifies the message `RepoConductor v2.0.0`, tagger and accepted commit. Check `result.source` and `result.tag_object` in `tag.out`. Use that exact object ID in the `ref` request.

```bash
owner_call ref "$S/publisher.py" ref "$E/ref.json" "$REF_SHA256" "$E/ref.journal"
git ls-remote --exit-code origin "refs/tags/$TAG" "refs/tags/$TAG^{}" >"$E/tag.refs"
```

Require both remote rows. The direct ref must equal the annotation and the peeled ref must equal `SOURCE_SHA`. The tag is now public. Create the empty, non-prerelease draft only against that existing tag.

```bash
owner_call draft "$S/publisher.py" draft "$E/draft.json" "$DRAFT_SHA256" "$E/draft.journal" \
  --changelog "$E/CHANGELOG.md"
```

Record `result.release_id`, `result.created_at` and the draft fingerprint from `draft.out`. Require exactly one mutable, unpublished draft with that ID, the approved author, title, notes and zero assets.

## Attach once, inspect, then publish

Seal and approve `attach` with the verified candidate baseline. Run [dispatch, observation and retention](#run-and-retain-a-manual-workflow) with `LABEL=attach`. The workflow rebuilds the exact peeled source. The privileged jobs discover the draft and attach the verified files. They must never run the product. Confirm the candidate and attaching runs have distinct IDs and identical approved source, tree, tooling, review digests and complete payloads. A variant requires new engineering evidence and approval.

Attachment is a sequence of four writes. Check the original draft and expected partial set between uploads, then compare every asset ID, API digest, size and re-download. Save the original attachment journal in `$E/attachment.journal` from the exact attaching job’s `attachment-journal` line. Remove the log prefix and its separating space, preserving the canonical JSON and one final LF. Follow [recovery](#recover-without-repeating-a-write) after any interruption.

Recheck and compact the **attachment** bundle as above. Keep `RECORD_SHA256` and its original manifest separately before publication. Set `A` to that retained attachment directory. The inspection downloads must go to an absent, private destination.

```bash
owner_call inspect "$S/publisher.py" inspect "$E/inspect.json" "$INSPECT_SHA256" "$E/inspect.journal" \
  --changelog "$E/CHANGELOG.md" --record "$A/record.json" --downloads "$E/draft-assets"
```

Review the downloaded files and evidence again. Require the unchanged tag, draft ID, body, asset IDs and exact verified bytes. Present `result.inspection_sha256` from `inspect.out` and the checks to the Operator. Wait for any reserved publication approval. This procedure designates the stable release **Latest**. Stop if the approved policy differs.

```bash
owner_call publish "$S/publisher.py" publish "$E/publish.json" "$PUBLISH_SHA256" "$E/publish.journal" \
  --changelog "$E/CHANGELOG.md" --record "$A/record.json" --downloads "$E/draft-assets"
```

The publisher checks the inspection again, then requests publication and anonymously verifies the released bytes. Record the observed UTC `published_at`, release URL, tag object and peeled commit, Latest status, exact files and API digests. Publication and installation verification are separate outcomes.

## Verify public installations

Use the compact **attachment** baseline and full attachment digest. Approve a fresh `public` intent with `deferred=false`. Use the [dispatch and observation commands](#run-and-retain-a-manual-workflow) with `LABEL=public`. No bundle retention, rebuilding or uploading occurs in this mode.

Check all three native reports against the [installation instructions](installation.md). Require anonymous downloads and the retained manifest, then manual extraction and both mise selections in independent homes, configurations, caches and data directories. Confirm the selected repository, system, CPU, complete installed tree and executable path before execution. Verify the version, dashboard and real private Git behavior. Record the pinned [mise client](../.github/scripts/release/mise.json), settings, observed selections, command statuses and failures.

The exact request is `mise use -g github:shichirouji21/RepoConductor@2.0.0`. Unpinned discovery uses `mise use -g github:shichirouji21/RepoConductor`. The pinned client excludes releases aged **24 hours or less**. An older fallback or empty selection requires explicit age-filter evidence for this release. Transport failures and wrong installations are failures. Never run another selection as this release.

Only an expressly approved `override=true` permits a separate isolated `MISE_MINIMUM_RELEASE_AGE=0s` check while filtered. Label that result **overridden**. Keep the unchanged command pending and assign an owner. Check each `public-check` or `installation-failure` log entry. An age refusal without an executed unpinned route stops the workflow. Preserve the evidence and wait for the eligible check or an Operator decision.

For a delayed check use the recorded `earliest_whole_second`, normally `published_at` plus 24 hours and one second. Reconfirm the actual client policy, tag, peeled source, release ID, four files and retained attachment digest. Obtain a fresh read-only verification grant. If the default branch has advanced, use its separately reviewed tooling commit and recalculate `reviews` against the original source and tree. Set `mode=public`, `deferred=true`, `override=false` and the unchanged attachment baseline. Seal and approve `followup` and run once.

```bash
owner_call followup.dispatch "$S/workflow.py" dispatch "$E/followup.json" "$FOLLOWUP_SHA256" \
  "$E/followup.dispatch-journal"
```

After that exact run completes, read it back.

```bash
owner_call followup.completed "$S/workflow.py" observe "$E/followup.json" "$FOLLOWUP_SHA256" \
  "$E/followup.dispatch-journal"
```

Only selection and execution of the same approved version and bytes passes the original unpinned check. If a newer eligible public release supersedes it, record **superseded / not applicable** with the selection, UTC date and reason. Preserve the earlier manual and exact-version results. Verify the newer release separately.

## Recover without repeating a write

An interrupted native job may leave a private directory on its disposable runner. Stop if a worker, wait, process group, session or ownership record is unresolved. Preserve the approved diagnostics and keep the workspace private. Do not copy raw output into a public report, restore over active files, launch another worker in that directory or treat runner disposal as proof of cleanup. Reconcile ownership and the outstanding work under separate authorization before removing anything.

On macOS, `ps` can report `?` or `?E` for a child whose session lookup then fails with `ESRCH`. The verifier keeps that child in the observed family only if it can trace the full parent chain to the registered worker in the same process group. The child must disappear at the next complete observation and stay absent. Neither the state nor the lookup failure proves exit. Check the actual wait results for the worker and each reader, then both final observations.

Stop on failed checks, missing evidence, drift, partial state or uncertainty. Preserve the approved inputs, original journal, responses, failure and remote observations. A timeout does not prove a write failed. Use only separately authorized readback. Never dispatch again to find a lost run, create a replacement journal, rerun a failed attempt to obtain a pass, force a tag, overwrite an asset or clean up a draft.

- For uncertain dispatch, use the original intent, digest and dispatch journal. Require exactly one matching repository, workflow, actor, head, window, title, correlation, inputs and attempt. If no ID was returned, do not infer one from list order.

```bash
owner_call "$LABEL.reconcile" "$S/workflow.py" reconcile "$INTENT" "$INTENT_SHA256" "$JOURNAL"
```

- For attachment, set `ATTACH_SHA256` to the approved attaching intent digest. Use the exact attachment journal and independently retained full attachment record. A failed run cannot use the successful-run `retain` path. If either original is unavailable, stop. A matching pending upload establishes visible bytes without proving which request created them. A missing upload may still arrive.

```bash
owner_call attachment.readback "$S/workflow.py" attachment-state "$E/attach.json" "$ATTACH_SHA256" \
  "$E/attachment.journal" "$A/record.json" "$RECORD_SHA256"
```

- For publisher operations run **only the matching line** with its original files. A lost annotation ID can leave an unreferenced object that cannot be established from tag listings. Stop if the journal lacks that ID. Inspection has no remote write to reconcile.

```bash
owner_call tag.readback "$S/publisher.py" reconcile "$E/tag.json" "$TAG_SHA256" "$E/tag.journal"
owner_call ref.readback "$S/publisher.py" reconcile "$E/ref.json" "$REF_SHA256" "$E/ref.journal"
owner_call draft.readback "$S/publisher.py" reconcile "$E/draft.json" "$DRAFT_SHA256" "$E/draft.journal" \
  --changelog "$E/CHANGELOG.md"
owner_call publish.readback "$S/publisher.py" reconcile "$E/publish.json" "$PUBLISH_SHA256" "$E/publish.journal" \
  --changelog "$E/CHANGELOG.md" --record "$A/record.json" --downloads "$E/draft-assets"
```

Readback does not authorize another write. If the original attachment record or journal cannot be recovered, stop. A diagnosed infrastructure or transport failure requires retained evidence and a separately approved recovery plan. A tagged-source defect requires a version decision. For an approved tooling-only correction, keep the same annotated object and original source and tree. Rehearse the corrected tooling, run a new non-attaching `candidate` against that tag in the same repository and independently verify its retained record before considering a new attachment grant. A nonempty draft still blocks attachment.

Once public, preserve the tag and assets. Report **published, verification incomplete** or **published, verification failed** as appropriate. Return defects to engineering. Seek approval for any user-facing notice or later version. If publication is abandoned, flag the installation, version and release claims for an approved documentation correction.

Report engineering acceptance, remote integration, public tag, publication and public verification separately. Include timestamps, evidence links, checksums, remaining limitations and the owner and date of each pending check. Provide a timestamped release summary for project records. After securing durable evidence, remove only the temporary paths the publication session created.
