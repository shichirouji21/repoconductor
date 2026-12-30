## Unreleased

## 2.0.0

### Dashboard and discovery

* Number repositories once per scan. Use `d` for Details and `j` for the [Manual Journal](docs/manual.md) from the same menu. Both views support paging and preserve notices
* Keep the last three Manual invocations in memory. Show a short summary on the dashboard and retain failures and warnings separately
* Discard early input at menus and text prompts. Keep the original scan numbers in filtered tag review
* Skip configured directory trees with [`discovery.ignored_paths`](docs/discovery.md). Recheck direct targets before work and preserve saved tags
* Support Apple Silicon macOS and x86-64 and ARM64 Linux. Remove Intel Mac flake outputs, the three shell completion scripts and their installation
* Explain [trusted scan roots](docs/status.md#choosing-a-root), hidden directories and Git helpers that can run during refresh or preview. Correct `--no-recurse` help when the root has a `.git` marker
* Diagnose an unusable literal `~` or `~/` path and exit unsuccessfully. Keep using a real literal directory
* Remove the unused Windows implementation. The supported systems are macOS and Linux
* Use the `git` on your `PATH` in every build, the release archives included. [Git is installed separately](docs/installation.md#git). If it is missing or cannot start, the dashboard says so once and names `git --version` as the check
* Ship archives with the program, the GNU MP library as a file you can replace, and the licences and sources that belong to them. They need macOS 11 or glibc 2.34, or a later version
* Explain [how to recover](README.md#if-the-terminal-stops-echoing) if external SIGTERM leaves echo and line input off

### Local tags and migration

* Read local tags without changing the file. Serialize edits across windows and publish complete files by atomic replacement
* Bind labels to working directories and review old records with `t` then `v`. Conversion saves a backup. Older builds can overwrite the new format, so close them before editing
* Exclude unresolved rows from tag filters and refuse tag-filtered work when a directory changes. See [Local tags and recovery](docs/tags.md)

### Status and selection

* Add a `Status` column. `ok` now appears only after a successful status of a clean branch that is in sync with its upstream, as last fetched, and has no unfinished operation. Other states are named, such as `no upstream`, `detached`, `merge` or `not read`
* Mark a row as `stale` when its status fails, and keep the last reading. A repository whose status never succeeded reads `failed`
* Dirty shows every repository that is not `ok`, so bulk actions under Dirty can reach more repositories than before. A line after `a` and `t` says how many are selected
* `u` refreshes every repository found by the scan, including any that a filter hides
* A status counts untracked files and submodule changes even if the Git configuration hides them, and keeps Git from rewriting the index and from starting a transfer. It counts as failed when `git status` writes to stderr
* A status, Fetch, Pull and Switch are refused where Git would work on a different repository than the selected one. Pull and Switch no longer run where `core.worktree` names another directory
* Keep action and status failures visible by repository after refresh, with bounded output from both streams and a Details view
* Run Manual input as a noninteractive shell command and show its output. Use the explicit lazygit action for interactive work

### Credentials, concurrency and failures

* Run built-in Git without a terminal and without passing on `GPG_TTY`, so it can no longer ask for a password behind the dashboard. Use a credential helper, an SSH agent or, for signed commits, the agent of the signing program. An action does not start if a setting tells Git to prompt or to write a trace, also in a submodule that Git could contact. SSH commands from your settings are left alone, those of submodules included. See [Running Git in many repositories](docs/git-actions.md)
* Do not run jobs together that could write to the same local repository: linked worktrees, submodules, and a push into another selected repository. Others run at the same time, up to `--jobs`
* Stop a job if its directory, checked-out branch, packed branches or Git settings changed after Git was asked and before it writes. Commit & Push also checks the commits of the branch and its upstream, the push addresses and, until the commit, the index
* Say that the remote state is unknown after a failed push, and report what is really staged after a failed index command
* End with a report and exit status 1 if a failed Git may have left a process running, or if the terminal can no longer be used
* Hide passwords, queries and fragments of addresses in the output of every built-in action
* Discard keys typed while working before reading the next main menu command

### Commit & Push

* Handle incomplete Git input and output explicitly during Commit & Push so lost diagnostics do not obscure a known outcome
* Commit & Push shows a preview with every repository it would change and every path of each new commit, counts the existing local commits that go out with it, and waits for a fresh `y` before staging, committing or pushing
* On Linux, Commit & Push takes an answer only after the terminal has replied that it received the question, and refuses to publish if no reply comes
* Commit & Push includes tracked files only; `u` at the question includes untracked files for that run
* Commit & Push refuses repositories with conflicts or an unfinished merge, rebase, cherry-pick, revert, `git am` or bisect, and skips branches without a usable upstream, behind it, or with another push destination
* Commit & Push pushes existing local commits of a clean branch, and reports a branch in sync as nothing to do
* Commit & Push pushes one branch to its upstream only: no tags, other branches or submodules, whatever the Git configuration says
* Commit & Push reads each repository again before changing it and checks a new commit before pushing it
* Commit & Push reports the outcome for each repository, and the report stays through view changes until the next ordinary menu key
* Commit & Push no longer runs from a manual command that starts with `git commit-and-push`

### Verification

* Run the new test suite with `cabal test`

## 1.4.0
* Support multi-term name, branch, and tag filters by splitting filter text on spaces and requiring every term to match
* Support negative filter terms with `!`, such as `!Cou` or `!Cou si`

## 1.3.1
* Fix tag persistence so adding, removing, or clearing tags from one subfolder no longer deletes the on-disk tags of repositories discovered from a different subfolder

## 1.3.0
* Add a Nix flake at the repository root: `nix run github:shichirouji21/RepoConductor`, `nix profile install github:shichirouji21/RepoConductor`, `nix shell github:shichirouji21/RepoConductor`
* Install bash, zsh, and fish completion files via the flake's `postInstall`
* Provide a Haskell development shell via `nix develop` with `cabal-install`, `haskell-language-server`, and `git`

## 1.2.0
* Add command-line flags: `--version`, `--path`, `--no-recurse`, `--jobs`, `--no-startup-refresh`, `--debug`
* Ship shell completion scripts for bash, zsh, and fish in `completions/`
* Allow scanning a directory other than the current working directory via `--path`
* Allow non-recursive discovery of immediate child repositories via `--no-recurse`
* Allow overriding the concurrent job cap via `--jobs`
* Allow skipping the initial status refresh via `--no-startup-refresh`
* Print full captured failure output when `--debug` is set; otherwise truncate to 200 characters

## 1.1.0
* Refresh repository status concurrently with a CPU-relative job cap
* Run built-in actions (fetch, pull, switch, commit & push, manual) concurrently across filtered repositories
* Show per-repo job state in a dedicated `Job` column (`wait`, `run`, `ok`, `err`) with a live-updating dashboard
* Print captured failure output for each failed repository after a run completes
* Build the executable threaded with `-N` so concurrency uses available CPU cores

## 1.0.0
* Improve startup behavior by refreshing local status without fetching from remotes
* Restore terminal state safely during single-key input
* Execute built-in Git actions without shell-interpolating repository paths, branch names, or commit messages
* Store RepoConductor tags by repository path and preserve tags outside the current scan
* Show exact checked-out Git tags instead of plain HEAD in detached repositories
* Use a faster status refresh based on `git status --porcelain=v2 --branch`
* Refactor repository status and filters into named records
* Add complete product documentation

## 0.2.0
* Discover git repositories recursively from the current working directory instead of reading configured paths
* Remove the TOML config dependency for repository targeting

## 0.1.1
* "Dirty" filter works as a toggle from now on

## 0.1.0

* The very first release. Made in Haskell <3
