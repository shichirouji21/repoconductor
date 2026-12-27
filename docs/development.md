# Verifying a change

Use these commands to build a checkout, run the tests and read the CI results.

## Local development

Run the dashboard only from a [trusted checkout](status.md#choosing-a-root).

Build from the root of the checkout.

```bash
cabal build
```

Start the dashboard.

```bash
cabal run repoconductor
```

Run the test suite.

```bash
cabal test
```

The tests need Git and a pseudo-terminal. They work in a temporary directory with their own home, Git configuration and local remotes, and drive the executable that was just built. To drive another one:

```bash
REPOCONDUCTOR_EXE=/path/to/repoconductor cabal test --test-options='-p terminal'
```

To remove the build output, run the following command.

```bash
cabal clean
```

With Nix, drop into a development shell that pins `cabal-install`, `haskell-language-server`, and `git`:

```bash
nix develop
```

## The complete check

From the root of a checkout:

```bash
python3 ci/verify.py
```

It can take ten minutes or more and goes through these steps:

1. Build the program and the test suite from scratch in a temporary directory. The log must show GHC compiling both entry points. Project warnings fail the build.
2. Check `--version`, `--help` and the refusal of an unknown option.
3. Run the whole suite against that build. Repeat the timing-sensitive tests and two cases that each failed once for an unknown reason (a merge and a push to two addresses).
4. Compare the results with the list of tests. A test without a result, a skipped test or a result that is not on the list is a failure.
5. Print a record of what was tested and remove the temporary directory.

A test that fails in either run fails the check, even if it passes in the other. Exit status 0 means that everything passed.

With `--threads 4` four tests run at a time instead of two. `--keep` keeps the build and the logs and prints where they are.

A CI job runs the same script with stricter input. It insists on a clean checkout of one commit and on a platform, a compiler version and a Cabal version, and it fixes the package index and the direct dependencies. Without those options the script only records what it found, so a local run can use other package versions than CI.

You need:

- GHC and Cabal on your `PATH`. CI uses GHC 9.10.3 and Cabal 3.18.1.0. Another compiler version may issue different warnings.
- A Git that knows the reftable format and `git refs migrate`. The script tries both before it builds anything.
- Python 3.9 or later. The flake does not name it for the development shell, so use the one of your system.
- The locale `en_US.UTF-8`, on Linux also `C.UTF-8`.
- The system's command-line tools in `/bin`, `/usr/bin`, `/sbin` and `/usr/sbin`, on macOS including `lsof`. The tests take their tools from there, and Git from your `PATH`.

At the start of any run Cabal may contact its package servers to get Haskell packages. The build and the tests after that need no network.

`ci/verify.py` has tests of its own, which show what it refuses. They need no compiler:

```bash
python3 ci/test_verify.py
```

One of them applies to macOS only and is skipped on Linux.

### What the tests can touch

The suite and the program under test get an environment made from nothing: a temporary home, their own Git configuration, and remotes that are local directories. Git may use the file protocol only. A test fails before it starts the program if it cannot establish that every repository and remote lies inside the temporary directory.

The [local tag tests](tags.md) use private stores. They make two editors contend for the same lock and stop a writer just before or after it replaces the file. They then check which labels survived. They need a local filesystem with directory birth times and a user subject to ordinary file permissions.

The tests of [parallel actions](git-actions.md) hold a real Git at a known point. They check what the other repositories do in the meantime, the refs afterwards and the report. The sign-in tests run Git's own credential code with made-up data and stand-ins for a helper and an agent, and check that nothing could read from the terminal. A stand-in for the signing program looks for the name of the terminal and would write there if it found one. For submodules a recorder at each transport notes which SSH command Git was given. None of these commands is ever started. Other tests change a file before Git's answer to a question has arrived, or leave the receiver of a push running after the push has failed.

### The question before a publication

Commit & Push and the review of old tags both require a fresh key at the question. On macOS the system tells when the terminal has received the question. On Linux it does not, so the program asks the terminal itself. The group `reader for Linux` tests that part on macOS as well. Two cases that need it in the whole program run on Linux only, so the suite has two more cases there.

### Open files and leftover processes

Before setting up fixtures, the test runner caps its own soft open-file limit at 1024, even under `cabal test`. It keeps any lower limit. The hard limit and the limits in your shell and build stay the same. The verifier enforces the cap independently. Tests of other limits, including an unlimited setting, run in separate processes and report which settings the system accepted.

If a fixture inherits another test’s pipe, that test can time out waiting for the end of its output. Fixture launches close extra descriptors below the soft limit. At a limit of about a million, closing them took about a tenth of a second per launch on one Mac. With an unlimited setting, some descriptors can stay open.

Lowering the limit leaves existing descriptors open. If the runner needs to lower it and finds an inheritable descriptor numbered 1024 or higher, it stops before starting fixtures. Run the tests from a shell where that descriptor is closed.

After each run of the suite the check looks for processes that still work in the temporary directory. It gives them about three minutes to end; a look that has begun by then is finished first. If it still finds one, the run fails, and the message names the directory and the process numbers. It does not kill them, because a number can belong to another program by then. A process that has moved to another directory is not found.

### First menu measurements

The `first menu` tests try quit, Ctrl-C and external SIGTERM with startup refresh enabled and skipped. Each case uses a separate pseudo-terminal. Look under each result for the exit status and the echo and canonical input flags (`ECHO`, `ICANON`) before launch, at the waiting menu and after the program exits. The host stays alive to measure the flags before any repair. Quit and Ctrl-C must restore both. Check the SIGTERM results for changes in behavior. The test allows either outcome.

## CI

The [Verify workflow](../.github/workflows/verify.yml) runs when a branch is pushed and when a pull request is opened, updated or reopened, not for tags. GitHub does not start it for a pull request with merge conflicts, and it can ask a maintainer to approve the run first. It has one job for each platform, each on a machine of that kind and without emulation:

| Job | Runner |
|---|---|
| `darwin-aarch64` | `macos-15` |
| `linux-x86_64` | `ubuntu-24.04` |
| `linux-aarch64` | `ubuntu-24.04-arm` |

A job first runs the script's own tests. Then it installs GHC, Cabal and, on Linux, a library or locale that the machine lacks, and runs the complete check. It fails if its machine, compiler or program is for another platform. Its GitHub token can only read the repository's contents. The jobs download the compiler, Cabal and packages, use no secrets, keep no cache and upload nothing.

The versions of GHC, Cabal, the package index and the four direct dependencies outside GHC are set in the workflow file.

The script gives the build and the tests 33 minutes together. The last look for leftover processes, the cleanup and the report come after that, and the limits of the step and the job leave them time. When a job is cancelled, the script ends the suite and reports, if GitHub gives it the time.

### Reading a failure

Open the run under **Actions**, then the job of the platform, then the step that failed. If that is **Build and test**, its last lines name what went wrong:

- `FAILED: whole suite: FAIL: '…'` names a test. Search the step's log for that name to find the test's message.
- `FAILED: whole suite: no result: '…'` means that no result of that test was seen, for example because the suite reached its time limit. The record shows the last test with a result.
- `FAILED: new compiler message …` names the component, file and message code.
- `FAILED: missing here: …` lists what the machine lacks.

The same problems appear as `PROBLEM:` where they were found. After a failure in an earlier step, such as the installation of GHC, the suite has not run and there is no record. A job that GitHub ended by force can also be without one.

The tests under `fresh key` / `in recorded order` print the order in which the prompt, the keys and changes of the terminal's echo followed each other, even when they pass.

### The verification record

Near the end of the step **Build and test** there is a JSON block, `Verification record`. After a complete check it holds the commit, the platform and image, the versions of the compiler and all packages, the number of tests in each group, the results of both runs, and the size and SHA-256 checksum of the tested program. If the check stopped early, it holds what was known by then.

- For a pull request, the tested commit is the merge that GitHub makes of the base and the pull request. The record names it as `commit` and the pull request's own commit as `pull request head`.
- The checksum identifies the program that these tests ran against. The job discards that program, and a later build of the same commit can have another checksum. It does not identify a release.

## What this does not cover

- The flake supports `x86_64-darwin`, but no CI job tests it.
- CI builds with Cabal. The Nix package is a separate build that skips the tests on purpose, and CI does not build it. After a change to `flake.nix` or `completions/`, build the package yourself and check that the installed program starts and that the completion files for bash, zsh and fish are in place.
- Nothing checks that the completion files still match the program's options, or how completion behaves in a shell.
- No test uses a real server, a real password or the real `lazygit`. Limits on connections and connections that hang are not tested either.

## When you change something

- **A test is added:** raise the number of its group in `LEAST_CASES` in `ci/verify.py`. The check fails when a group has fewer tests than that, so a lost test is noticed.
- **A test depends on timing, or failed without a known cause:** add it to `AGAIN` in the same file, so that it runs twice.
- **Compiler output changes.** Keep both entry points in `ENTRY_POINTS` aligned with the Cabal components. The project build treats warnings as errors. The verifier also checks the captured diagnostics. Its tests use a synthetic warning list to exercise the count checks.
- **GHC, Cabal or a dependency is updated:** change the versions in the workflow file together with the flake, so that both keep using the same ones.

## Release Checklist

For a binary release consumed by `repoconductor-bin` on AUR:

```text
1. Update version metadata and changelog.
2. Build the release binary.
3. Create a GitHub tag and release.
4. Upload the binary as the release asset named repoconductor.
5. Update AUR PKGBUILD pkgver and sha256sums.
6. Regenerate .SRCINFO with makepkg --printsrcinfo > .SRCINFO.
7. Verify with makepkg --verifysource.
8. Commit and push the AUR package repository.
```
