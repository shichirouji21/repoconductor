# Verifying a change

Build and test a checkout locally, then compare the results with the native CI jobs.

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

For a focused check of the numbered dashboard and input boundaries, run the navigation cases.

```bash
cabal test --test-options='--num-threads 2 -p navigation'
```

The suite needs Git and a pseudo-terminal. It uses a temporary home, private Git configuration and local remotes. Terminal tests drive the executable built alongside the suite. To check a different build, set `REPOCONDUCTOR_EXE` to its absolute path for the test run. Leave off the test pattern to run the entire suite.

The release archives are built with a pinned compiler and a shared GMP library. [Releasing](releasing.md#build-an-archive-on-your-machine) explains how to build and check one.

Remove the local Cabal build output when you’ve finished.

```bash
cabal clean
```

The flake’s default development shell includes Cabal, Haskell Language Server, Git and the test dependencies. Python is separate.

## The complete check

Run the verifier from a clean checkout. This form keeps the temporary build and logs so you can inspect them.

```bash
python3 ci/verify.py --keep
```

Allow ten minutes or more for these steps.

1. Check the version and release notes, then build the program and the test suite from scratch in a temporary directory. The log must show GHC compiling both entry points. Project warnings fail the build.
2. Check `--version`, `--help` and the refusal of an unknown option.
3. Run the whole suite against that build. Repeat the timing-sensitive tests and two cases that each failed once for an unknown reason (a merge and a push to two addresses).
4. Compare the results with the list of tests. A test without a result, a skipped test or a result that is not on the list is a failure.
5. Print the verification record and, with `--keep`, the path to the saved directory. Without it, the verifier removes that directory only after a run without a single problem. After any failure the directory stays and is named, because a program that a test started may still use it. For the same reason the suite removes none of its own sandboxes when the verifier runs it.

A test that fails in either run fails the check, even if it passes in the other. Exit status 0 means that everything passed.

Use `--threads 4` to run four tests at a time instead of two. Remove the directory saved by `--keep` after reviewing the logs and confirming that no process is still using it.

CI runs the same script against a clean checkout of a specific commit. The workflow pins the platform, the compiler, Cabal, the package index and every package that does not come with GHC. Without those options the script only records what it found, so a local run can use other package versions than CI.

You need:

- GHC and Cabal on your `PATH`. CI uses GHC 9.10.3 and Cabal 3.18.1.0. Another compiler version may issue different warnings.
- A Git that knows the reftable format and `git refs migrate`. The script tries both before it builds anything.
- Python 3.9 or later. The development shell doesn’t supply it, so check that your system provides it.
- The locale `en_US.UTF-8`, on Linux also `C.UTF-8`.
- For the writer tests, Linux headers and a kernel with `pidfd_open` and polling on process descriptors, or permission to watch a process exit with `EVFILT_PROC` and `NOTE_EXIT` on macOS. These checks distinguish an exited writer from a live one even while its process number is still visible. The installed program doesn’t require these test facilities.
- The system's command-line tools in `/bin`, `/usr/bin`, `/sbin` and `/usr/sbin`, on macOS including `lsof`. The tests take their tools from there, and Git from your `PATH`.

At the start of any run Cabal may contact its package servers to get Haskell packages. The build and the tests after that need no network.

`ci/verify.py` has tests of its own, which show what it refuses. They need no compiler:

```bash
python3 ci/test_verify.py -v
```

One of them applies to macOS only and is skipped on Linux.

### What the tests can touch

The suite and the program under test run in a clean environment with a temporary home, private Git configuration and local remotes. Git may use the file protocol only. A test fails before it starts the program if it cannot establish that every repository and remote lies inside the temporary directory.

The navigation tests change the terminal size, send keys while work is held and check the final visible screen. The Journal tests compare frozen selections, ordered streams and the byte limits. Discovery fixtures check that excluded trees stay out of the scan and that later jobs refuse redirected targets.

The [local tag tests](tags.md) use private stores. They make two editors contend for the same lock and stop a writer just before or after it replaces the file. They then check which labels survived. They need a local filesystem with directory birth times and a user subject to ordinary file permissions.

The [parallel action tests](git-actions.md) pause a real Git process at a known point. They check what the other repositories do in the meantime, the refs afterwards and the report. The sign-in tests run Git's own credential code with made-up data and stand-ins for a helper and an agent, and check that nothing could read from the terminal. A stand-in for the signing program looks for the name of the terminal and would write there if it found one. For submodules a recorder at each transport notes which SSH command Git was given. None of these commands is ever started. Other tests change a file before Git's answer to a question has arrived, or leave the receiver of a push running after the push has failed.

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

A job first runs the script's own tests and those of the [release steps](releasing.md). Then it installs GHC, Cabal and, on Linux, a library or locale that the machine lacks, and runs the complete check. It fails if its machine, compiler or program is for another platform. Its GitHub token can only read the repository's contents. The jobs download the compiler, Cabal and packages, use no secrets, keep no cache and upload nothing.

The versions of GHC, Cabal, the package index and every package outside GHC are set in the workflow file. The release archives use the same ones, and a test compares the two lists.

The script gives the build and the tests 33 minutes together. The last look for leftover processes, the cleanup and the report come after that, and the limits of the step and the job leave them time. When a job is cancelled, the script ends the suite and reports, if GitHub gives it the time.

### Reading a failure

Open the run under **Actions**, then the job of the platform, then the step that failed. If that is **Build and test**, its last lines name what went wrong:

- `FAILED: whole suite: FAIL: '…'` names a test. Search the step's log for that name to find the test's message.
- `FAILED: whole suite: no result: '…'` means that no result of that test was seen, for example because the suite reached its time limit. The record shows the last test with a result.
- `FAILED: new compiler message …` names the component, file and message code.
- `FAILED: missing here: …` lists what the machine lacks.

Look for `PROBLEM:` at the point of failure. If an earlier step such as GHC installation failed, the suite didn’t run and there’s no verification record. Forced cancellation can also leave a job without a record.

The tests under `fresh key` / `in recorded order` print the order in which the prompt, the keys and changes of the terminal's echo followed each other, even when they pass.

### The verification record

Near the end of the step **Build and test** there is a JSON block, `Verification record`. After a complete check it holds the commit, the platform and image, the versions of the compiler and all packages, the number of tests in each group, the results of both runs, and the size and SHA-256 checksum of the tested program. If the check stopped early, it holds what was known by then.

- For a pull request, the tested commit is the merge that GitHub makes of the base and the pull request. The record names it as `commit` and the pull request's own commit as `pull request head`.
- The checksum identifies the program that these tests ran against. The job discards that program, and a later build of the same commit can have another checksum. It does not identify a release.

## Packaging checks

The [native jobs](#ci) build with Cabal. The flake skips the suite only for the installed package. The tests need Git and a pseudo-terminal and haven’t been verified inside Linux Nix build sandboxes.

After changing packaging, check that `packages`, `apps` and `devShells` expose exactly `aarch64-darwin`, `x86_64-linux` and `aarch64-linux`. On each host check both `default` and `repoconductor` package names, the default app and the development shell. The overlay should add `repoconductor` only on supported hosts. The verifier’s source checks complement the [local Nix build](installation.md#from-a-checkout). Inspect the installed files and run the installed program’s help, version and dashboard on a trusted test tree.

Run the overlay check from the root of a clean, trusted Git checkout. Nix can then select tracked files. Importing an ordinary directory can copy private files into the store. The inputs from `flake.lock` must already be in your local Nix store.

```bash
nix eval --offline --no-write-lock-file --no-allow-import-from-derivation --json .#lib.overlayCheck
```

The check imports nixpkgs with and without the overlay for six systems. Look for `repoconductor` on each supported system and empty name lists on the other three. An evaluation error leaves that result unknown. The check builds no packages.

Read the host from the previous package set (`prev`) when deciding which names to add. Looking it up in `final` can cause infinite recursion because `final` already depends on those names. The package itself still takes its dependencies from the final set.

## What this does not cover

The tests use local Git remotes, synthetic credentials and a stand-in for lazygit. They don’t exercise live servers, real credentials, connection limits or stalled connections.

## Checking a release version

Run the version check from the repository root before a release build. Supply the intended tag even if it doesn’t exist yet.

```bash
python3 -B ci/check_version.py v2.0.0
```

The check compares the proposed tag with the Cabal version, badges, examples, changelog and test expectations. The executable and dashboard both read the version Cabal generates. Verify also checks their actual output.

## When you change something

- **A test is added:** raise the number of its group in `LEAST_CASES` in `ci/verify.py`. The check fails when a group has fewer tests than that, so a lost test is noticed.
- **A test depends on timing, or failed without a known cause:** add it to `AGAIN` in the same file, so that it runs twice.
- **Compiler output changes.** Keep both entry points in `ENTRY_POINTS` aligned with the Cabal components. The project build treats warnings as errors. The verifier also checks the captured diagnostics. Its tests use a synthetic warning list to exercise the count checks.
- **GHC, Cabal or a dependency is updated:** change the versions in the workflow file together with the flake and `ci/release/components.json`, so that all three keep using the same ones.
