# Releasing RepoConductor

This is the procedure for an authorized publisher, from an accepted commit to a checked public release. The examples use version 2.0.0.

A release has three stages. A **candidate** run on GitHub builds and tests the archives and writes nothing to the repository. The **publisher** then runs four commands with their own login. A **public check** installs the published files the way a user does. The tested files are the released files. Nothing is built again from the tag.

**Do not start the second stage without an authorization for this version in this repository.** Keep everybody else from pushing, tagging and editing releases until it is done. GitHub cannot check something and change it in one step.

## What a release contains

| File | Built and tested on |
| --- | --- |
| `repoconductor-v2.0.0-macos-arm64.tar.gz` | `macos-15` |
| `repoconductor-v2.0.0-linux-arm64.tar.gz` | `ubuntu-24.04-arm` |
| `repoconductor-v2.0.0-linux-x64.tar.gz` | `ubuntu-24.04` |
| `SHA256SUMS` | |

An archive has the program in `bin`, the GMP library in `lib`, and the licences, GMP's source and the instructions for replacing it in `licenses`. Git is not in it. Users [install Git themselves](installation.md#git).

## 1. Build a candidate

The commit has to be the accepted one, at the tip of `master`, with a complete [Verify run](development.md#ci) of its own. Set these names once. The later commands use them.

```bash
REPOSITORY=shichirouji21/RepoConductor
VERSION=2.0.0
COMMIT=<full accepted commit>
```

Start the workflow once and find its run.

```bash
gh workflow run release.yml --repo "$REPOSITORY" --ref master -f mode=candidate
gh run list --repo "$REPOSITORY" --workflow release.yml --commit "$COMMIT"
```

All three platforms and the job `collect` have to succeed in the first attempt. The collecting job refuses a second one, because it could mix two builds. After a failure, find the cause and start a new run.

Download the result and note the digest of `SHA256SUMS`.

```bash
gh run download <run ID> --repo "$REPOSITORY" --name release --dir candidate
shasum -a 256 candidate/release/SHA256SUMS
```

`candidate/release` has the four files. `candidate/record.json` names the commit, the digests and the checks behind each archive. The digest has to be the one in this record. The artifacts `macos-arm64`, `linux-arm64` and `linux-x64` of the same run have the raw observations. Download them as well and keep everything outside GitHub, because artifacts expire.

A person who did not build the candidate reviews these files and approves the digest. From here on it stands for the release.

```bash
DIGEST=<approved SHA-256 of SHA256SUMS>
```

## 2. Publish

Work in a new clone of the accepted commit. The commands refuse a checkout with any other file in it. They need Python 3.9 or later and a `gh` login that may push to the repository. Without that right GitHub hides drafts.

```bash
git clone "https://github.com/$REPOSITORY.git" release-clone
cd release-clone
git checkout --detach "$COMMIT"
```

Each command checks what it depends on, makes its one change, reads it back and prints an ID that the next one needs. Compare each output with the record before you go on.

```bash
python3 -B ci/release/publish.py tag "$REPOSITORY" "$VERSION" "$COMMIT" "$DIGEST"
```

This creates the annotated tag and prints the ID of the tag object.

```bash
TAG_OBJECT=<tag object>
python3 -B ci/release/publish.py draft "$REPOSITORY" "$VERSION" "$COMMIT" "$DIGEST" --tag-object "$TAG_OBJECT"
```

This creates an empty draft with the section of the changelog and prints the ID of the release.

```bash
RELEASE=<release>
python3 -B ci/release/publish.py attach "$REPOSITORY" "$VERSION" "$COMMIT" "$DIGEST" --tag-object "$TAG_OBJECT" --release "$RELEASE" ../candidate/release
```

This uploads the four files, downloads them again and compares them. Read the draft on GitHub now. The last command makes it public.

```bash
python3 -B ci/release/publish.py publish "$REPOSITORY" "$VERSION" "$COMMIT" "$DIGEST" --tag-object "$TAG_OBJECT" --release "$RELEASE"
```

### When a command stops

A refusal before the change says so and has changed nothing. If the message says that a change *may have happened*, the answer from GitHub was lost or was not the expected one. The command then shows what is there. It never repeats, overwrites or deletes anything, and a second start refuses what the first one left.

What to do next is a decision for the person who authorized the release. An unpublished draft with some of the files can be deleted by hand. Then go on with `draft`. Do not move or replace a tag, and do not change a public release. A defect in a public release needs a new version.

## 3. Check the public release

Run the check on the tag. `check_commit` is the reviewed commit of the check itself, here the released one.

```bash
gh workflow run release.yml --repo "$REPOSITORY" --ref "v$VERSION" -f mode=public -f version="$VERSION" -f commit="$COMMIT" \
  -f digest="$DIGEST" -f tag_object="$TAG_OBJECT" -f release="$RELEASE" -f check_commit="$COMMIT"
```

It refuses if the tag, the release or the check is not the one you named, even if the files are the same. On each platform it downloads the files without a login, runs the commands of the [installation guide](installation.md) as they are written, compares the installed files with the approved ones and opens the dashboard on a disposable repository.

The mise command without a version can be `pending`. mise hides releases that are less than 24 hours old. The record then has the time from which the command can work. Start the check again after that time. Only then has the command as written been tested. Once a newer version is out, this one result is `superseded`. The others still count.

## What the archive check shows

`ci/release/check.py` starts from the packed file on the platform it is for. It checks the members, the two binaries and the notices before anything from the archive runs. Then it drives the unpacked program through the terminal tests of the suite, replaces GMP by following the archive's own instructions, and shows that wrong archives are refused.

`ci/release/check_notices.py` works out from Cabal's plan and the linker's record which works are in the program. It takes their texts from the pinned sources and compares them with the archive. It also searches those sources for statements about other authors and origins. `ci/release/components.json` has the reviewed answers. The search reads line by line and knows only certain words. It cannot find code that was copied without a word about it, and it is not legal advice.

## Build an archive on your machine

This takes about five minutes and needs a C compiler, `make`, `m4`, `curl`, Python and a clean checkout. The pinned compiler stays in the new directory.

```bash
python3 -B ci/release/build.py fetch ../sources
python3 -B ci/release/build.py build ../sources ../work
rm -r ../work/private
python3 -B ci/release/check.py ../work/out/*.tar.gz --out ../work/out --sources ../sources --evidence ../evidence
```

The tests of the release steps need neither a compiler nor GitHub.

```bash
python3 -B ci/release/test_release.py
```

When a dependency changes, change its version, source and digest in `components.json`, then the constraints in the Verify workflow. A test compares the two. Run the notice check and answer each statement that it reports from the source itself.
