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

Check that GitHub knows this workflow. The answer has to be `.github/workflows/release.yml active`. GitHub can have the file on `master` and still not know the workflow, and an older release workflow doesn't count. If the answer is `Not Found`, stop and find out why.

```bash
gh api "repos/$REPOSITORY/actions/workflows/release.yml" --jq '.path + " " + .state'
```

Start the workflow once.

```bash
gh workflow run release.yml --repo "$REPOSITORY" --ref master -f mode=candidate
```

### Find your run and wait for it

gh prints the address of the new run. The number at its end is the run's ID. If you don't see an address, list the runs. Look for the title `candidate` with your commit and a creation time after your command. If two runs fit, don't guess. Open both.

```bash
gh run list --repo "$REPOSITORY" --workflow release.yml --json databaseId,displayTitle,attempt,createdAt,status,conclusion
```

Use the ID from here on. The second command waits and fails if the run fails. You can start it again at any time, because it only looks.

```bash
RUN=<run ID>
gh run watch "$RUN" --repo "$REPOSITORY" --compact --interval 60 --exit-status
```

All three platforms and the job `collect` have to succeed in the first attempt. The collecting job accepts archives from its own run and attempt only. After a failure, find the cause and start a new run. Don't use GitHub's button to run failed jobs again.

### Take the files

Download the result. The second command compares it with your commit and prints the digest of `SHA256SUMS`.

```bash
gh run download "$RUN" --repo "$REPOSITORY" --name release --dir candidate
python3 - "$COMMIT" <<'EOF'
import hashlib, json, sys
record = json.load(open("candidate/record.json"))
digest = hashlib.sha256(open("candidate/release/SHA256SUMS", "rb").read()).hexdigest()
if record["commit"] != sys.argv[1] or record["SHA256SUMS"] != digest:
    sys.exit("STOP: these files were built from " + record["commit"] + ", or are not those of the record")
print("built from this commit, SHA256SUMS is", digest)
EOF
```

**If it says `STOP`, don't go on with these files.** The publisher's commands check the digest that you give them, but they can't see which commit the files were built from.

`candidate/release` has the four files. `candidate/record.json` names the commit, the run, the digests and the checks behind each archive. The artifacts `macos-arm64`, `linux-arm64` and `linux-x64` of the same run have the raw observations. Download them as well and keep everything outside GitHub, because artifacts expire.

### Compare Ubuntu's revisions

**The release waits for this step.** The C compiler puts a few files of glibc and GCC into the Linux programs. They come from the runner's Ubuntu packages. The check refuses a version other than glibc 2.39 and GCC 13.3.0, but it lets another Ubuntu revision of them pass. Any revision can carry a patch to these files. The runners can get a new revision at any time, and two jobs of the same run can have different revisions.

`linux-arm64/record/runtime.txt` and `linux-x64/record/runtime.txt` name the package and revision behind each file. The patches of these revisions have been compared and touch none of the files:

- glibc `2.39-0ubuntu8.12`, `2.39-0ubuntu8.13` and `2.39-0ubuntu8.14`
- GCC `13.3.0-6ubuntu2~24.04.1` and `13.3.0-6ubuntu2~24.04.2`

For any other revision, get the patches of its source package from Launchpad's archive and look for the files. This is the comparison for glibc.

```bash
REVISION=2.39-0ubuntu8.14
curl --fail --silent --show-error --location --remote-name \
  "https://launchpad.net/ubuntu/+archive/primary/+sourcefiles/glibc/$REVISION/glibc_$REVISION.debian.tar.xz"
mkdir glibc-patches
tar -xf "glibc_$REVISION.debian.tar.xz" -C glibc-patches
grep -rhE '^(\+\+\+|---) ' glibc-patches/debian/patches | sort -u > glibc-files
wc -l glibc-files
grep -E 'csu/|/start\.S|/crt[in]\.S|/at(_quick_)?exit\.c|/stack_chk_fail_local\.c|/pthread_atfork\.c' glibc-files
```

The last command has to find nothing, and the count before it must not be zero. For GCC, use `gcc-13` instead of `glibc` in the address and the file names, and look for `libgcc/(crtstuff\.c|libgcc2\.|config/aarch64/(lse|sync-cache))`. The entries `glibc` and `gcc` under `runtime` in `ci/release/components.json` name the files and the reasons.

If a patch touches one of the files, stop. It raises a new question about the licence and the contents of the program, which the person who authorizes the release has to decide. Otherwise note the revision and the result with the records of this release.

### Approve the digest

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

Each command checks what it depends on, makes its one change, reads it back and prints an ID that the next one needs. GitHub can show a change a moment late. The command then looks again for about a minute and says so. It never makes the change twice. Compare each output with the record before you go on.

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

Only a message that begins with `publish: refused:` means that nothing was changed. Correct the cause and start the command again.

**After every other end the change may have happened.** That includes `publish: stopped:`, an interrupt, a traceback, a closed terminal and a computer that went down. Directly before it changes something, each command prints a line that ends with "it may have happened". Only the result with the IDs after that line shows that the change was made and checked.

Don't start the command again yet. The last line of a stopped command shows what GitHub had at that moment. If it says `nothing certain`, or if you have no such line, look yourself. These two commands only read.

```bash
gh api "repos/$REPOSITORY/git/matching-refs/tags/v$VERSION" --jq '.[] | .ref + " " + .object.type + " " + .object.sha'
gh api --paginate "repos/$REPOSITORY/releases?per_page=100" --jq '.[] | "\(.id) draft=\(.draft) \(.tag_name) \(.name) \([.assets[].name])"'
```

The first shows the tag with its type and `sha`, or nothing if there is no tag. The second shows each release with its `id`, whether it is a draft, and its files. A failed command shows nothing about GitHub, so repeat it until it succeeds. Look at the release page as well, wait five minutes and look again. Then compare.

| Command | The change was made if GitHub shows | Then |
| --- | --- | --- |
| `tag` | one tag of the type `tag`, and no release | go on with `draft` and the `sha` shown as `TAG_OBJECT` |
| `draft` | one draft for this tag, without files | go on with `attach` and the `id` shown as `RELEASE` |
| `attach` | the same draft with all four files | go on with `publish` |
| `publish` | the same `id`, no longer a draft, with all four files | go on with the public check |

This is safe because the next command checks the tag, the draft and every byte of the files again before it does anything. If GitHub shows nothing of the change after five minutes, start the same command again.

Everything else is a decision for the person who authorized the release: two releases, another ID, or only some of the files. An unpublished draft can be deleted by hand. Then go on with `draft`. Do not move or replace a tag, and do not change a public release. A defect in a public release needs a new version.

## 3. Check the public release

### Wait for mise

For the list of releases, mise asks the public server `mise-versions.jdx.dev` before GitHub. That server can be some hours behind, and it remembers for up to a day that it did not find a repository. So **don't ask mise or this server about a new repository before its release is public**.

After `publish`, compare the two answers.

```bash
gh api "repos/$REPOSITORY/releases/$RELEASE" --jq .published_at
curl --fail --silent --show-error "https://mise-versions.jdx.dev/data/github/$(printf %s "$REPOSITORY" | tr '[:upper:]' '[:lower:]')/releases.json" \
  | python3 -m json.tool | grep -A 1 "\"tag\": \"v$VERSION\""
```

Go on when the second one shows the version with the date from the first. Until then the check can fail even if the release is right. Look again after an hour. If you deleted a release of this version and made it again, wait another hour after the date is right.

### Start the check

Run it on the tag. `check_commit` is the reviewed commit of the check itself, here the released one.

```bash
gh workflow run release.yml --repo "$REPOSITORY" --ref "v$VERSION" -f mode=public -f version="$VERSION" -f commit="$COMMIT" \
  -f digest="$DIGEST" -f tag_object="$TAG_OBJECT" -f release="$RELEASE" -f check_commit="$COMMIT"
```

[Find the run and wait for it](#find-your-run-and-wait-for-it) as before. Its title begins with `public`.

The check refuses if the tag, the release or the check is not the one you named, even if the files are the same. On each platform it downloads the files without a login, runs the commands of the [installation guide](installation.md) as they are written, compares the installed files with the approved ones and opens the dashboard on a disposable repository.

Then read the result of the mise command without a version. It is in the entry `mise without a version` of each platform's record.

```bash
gh run download "$RUN" --repo "$REPOSITORY" --pattern 'public-*' --dir public
grep -H "mise without a version" public/*/record.json
```

It can be `pending until` a time in UTC, because mise hides releases that are less than 24 hours old. The check says so only if the command itself gave that reason or installed an older version. Any other failure of the command fails the check, also in the first 24 hours. Start the check again after the time shown. Only then has the command as written been tested. Once a newer version is out, this one result is `superseded`. The others still count.

## What the archive check shows

`ci/release/check.py` starts from the packed file on the platform it is for. It checks the members, the two binaries and the notices before anything from the archive runs. Then it drives the unpacked program through the terminal tests of the suite, replaces GMP by following the archive's own instructions, and shows that wrong archives are refused.

On Linux it also starts the program with glibc 2.34, the oldest version that the archives are for. That C library comes from an old Ubuntu package that serves only this test. The kernel and the rest of the system are those of Ubuntu 24.04, so this is no test of an older distribution.

`ci/release/check_notices.py` works out from Cabal's plan and the linker's record which works are in the program. It takes their texts from the pinned sources and compares them with the archive. It also searches those sources for statements about other authors and origins. For every object that the linker took from a library, it needs a searched source file of the same name that a compiler or generator reads. GHC generates one of these files during its build. `components.json` names it with the program that writes it, and that program is searched instead. The check compares names only, so a file for another processor or from another directory of that library is enough. `ci/release/components.json` has the reviewed answers. The search reads line by line and knows only certain words. It cannot find code that somebody copied without saying so, and it is not legal advice.

## Build an archive on your machine

The build takes about five minutes and the check about ten. You need a C compiler, `make`, `m4`, `curl`, Python and a clean checkout. The pinned compiler stays in the new directory. On Linux use Ubuntu 24.04, because the check accepts only the glibc and GCC versions of that system.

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
