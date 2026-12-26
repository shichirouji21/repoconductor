# RepoConductor

[![Version](https://img.shields.io/badge/version-1.4.0-blue)](https://github.com/shichirouji21/RepoConductor/releases/tag/v1.4.0)
[![AUR](https://img.shields.io/badge/AUR-repoconductor--bin-1793d1)](https://aur.archlinux.org/packages/repoconductor-bin)
[![License](https://img.shields.io/badge/license-BSD--2--Clause-green)](LICENSE)

RepoConductor is a terminal dashboard for managing many Git repositories at once.

Run it from a directory such as `~/repos`, and it recursively discovers Git repositories below the current working directory. From there, you can inspect status, filter repositories, run common Git actions, open `lazygit`, and organize repositories with local tags.

```text
[RepoConductor] (v1.4.0)

Name          Branch       Status      <-   ->   M    Job   Tag

RepoConductor master       ok
my-service    feature/auth no upstream -    -    2          work
old-release   v1.2.0       at tag      -    -
website       main         behind      3

(F)ilter, (A)ction, (U)pdate, (T)ag, (Q)uit
```

## Why

If you keep many projects locally, small maintenance tasks become repetitive:

```bash
cd repo-a && git fetch
cd repo-b && git status
cd repo-c && git pull
```

RepoConductor turns that pile of repositories into one focused terminal view. It is built for quickly answering questions like:

```text
Which repositories are dirty?
Which repositories are behind upstream?
Which repos are on this branch?
Which work repos need attention today?
```

## Features

| Feature | Description |
|---|---|
| Recursive discovery | Finds Git repositories under the current working directory. No repository path config is required. |
| Multi-repo status | Shows branch or checked-out tag, state, behind count, ahead count, and changed file count. `ok` appears only for a clean branch that was measured and is in sync with its upstream, as last fetched. |
| Concurrent operations | Refreshes status and runs built-in actions concurrently with a CPU-relative job cap. Jobs that could write to the same local repository take turns. |
| Live progress | A `Job` column shows per-repo state (`wait`, `run`, `ok`, `err`) and the dashboard redraws while work is in flight. |
| Read-only refresh | For a status, RepoConductor changes nothing and keeps Git from fetching and from rewriting the index. |
| Filters | Show only repositories that are not `ok`, or filter by repository name, branch, or RepoConductor tag. |
| Actions | Run `fetch`, `pull`, `switch`, commit and push, `lazygit`, or a manual command across filtered repositories. |
| Deliberate publishing | Commit & Push shows every repository it would change and every path of each new commit, counts the local commits that go out with it, and changes nothing before you confirm. |
| Failure reporting | Captures stderr from failed Git actions and prints it after the run completes. |
| Tags | Add, remove, and clear local tags for groups of repositories. |
| Safer built-ins | Built-in Git actions use argument-list process execution instead of shell string interpolation. They do not run where Git would work on a different repository than the selected one. |
| Terminal-safe input | Terminal mode is restored even if input handling is interrupted. |

## Installation

### Arch Linux

```bash
paru -S repoconductor-bin
```

or with another AUR helper:

```bash
yay -S repoconductor-bin
```

### GitHub Release

Download the latest `repoconductor` binary from the releases page:

```text
https://github.com/shichirouji21/RepoConductor/releases
```

Then place it somewhere on your `PATH`, for example:

```bash
chmod +x repoconductor
mkdir -p ~/.local/bin
mv repoconductor ~/.local/bin/
```

### Nix

RepoConductor ships a flake. With Nix installed and flakes enabled:

```bash
# Run without installing
nix run github:shichirouji21/RepoConductor

# Install into your user profile
nix profile install github:shichirouji21/RepoConductor

# Drop into an ephemeral shell that has it on PATH
nix shell github:shichirouji21/RepoConductor
```

The flake installs the binary plus bash, zsh, and fish completion files. It works on `x86_64-linux`, `aarch64-linux`, `x86_64-darwin`, and `aarch64-darwin`.

For NixOS, nix-darwin, or Home Manager flakes, add RepoConductor as an input:

```nix
inputs.RepoConductor.url = "github:shichirouji21/RepoConductor";
```

Then install the package directly from the input:

```nix
environment.systemPackages = [
  inputs.RepoConductor.packages.${pkgs.stdenv.hostPlatform.system}.default
];
```

Home Manager uses `home.packages` instead:

```nix
home.packages = [
  inputs.RepoConductor.packages.${pkgs.stdenv.hostPlatform.system}.default
];
```

Or enable the overlay and install it as `pkgs.repoconductor`:

```nix
nixpkgs.overlays = [
  inputs.RepoConductor.overlays.default
];

environment.systemPackages = with pkgs; [
  repoconductor
];
```

### From Source

Requirements:

```text
GHC
Cabal
Git
```

Build locally:

```bash
cabal build
```

Run the built executable:

```bash
cabal run repoconductor
```

Install with Cabal:

```bash
cabal install exe:repoconductor
```

## Usage

Open RepoConductor from the directory that contains your repositories:

```bash
cd ~/repos
repoconductor
```

RepoConductor scans recursively from the current directory. If `~/repos` contains `RepoConductor`, `my-api`, `sandbox/tool`, and `archive/project`, they are all included.

When a repository itself is found, RepoConductor treats that directory as the repository root and does not keep walking inside it.

## Command-Line Flags

| Flag | Description |
|---|---|
| `-V`, `--version` | Show version and exit. |
| `-h`, `--help` | Show built-in help and exit. |
| `-p DIR`, `--path DIR` | Scan `DIR` instead of the current working directory. |
| `--no-recurse` | Only treat immediate children of the path as candidates. |
| `-j N`, `--jobs N` | Maximum concurrent repository jobs. Default: `max(4, capabilities * 2)`. |
| `--no-startup-refresh` | Skip the initial status refresh. Rows say `not read` until you press `U` or run an action. |
| `--debug` | Show all retained stdout and stderr, with capture limits marked. |

Examples:

```bash
repoconductor --version
repoconductor --path ~/work --no-recurse
repoconductor --jobs 16 --debug
```

## Shell Completion

RepoConductor ships completion for bash, zsh, and fish. The Arch package installs them automatically. For manual installation:

```bash
# bash
sudo install -Dm644 completions/repoconductor.bash /usr/share/bash-completion/completions/repoconductor

# zsh
sudo install -Dm644 completions/_repoconductor /usr/share/zsh/site-functions/_repoconductor

# fish
sudo install -Dm644 completions/repoconductor.fish /usr/share/fish/vendor_completions.d/repoconductor.fish
```

## Dashboard

| Column | Meaning |
|---|---|
| `Name` | Repository directory name. |
| `Branch` | Current branch, checked-out tag, or `HEAD` when detached without an exact tag. |
| `Status` | `ok`, or what keeps the repository from being `ok`. |
| `<-` | Commits behind upstream. |
| `->` | Commits ahead of upstream. |
| `M` | Modified, added, deleted, untracked, or otherwise changed files. |
| `Job` | During work, shows `wait`, `run`, `ok`, `warn`, or `err`. At the menu, `err` marks a retained action or status failure. `warn` marks a successful action with an output capture warning when no retained failure takes precedence. |
| `Tag` | Local RepoConductor labels. Check the message or Details if the column shows `?`. |

`ok` means that the last status succeeded and found a branch without local changes or an unfinished operation, neither ahead of nor behind its upstream. The upstream is the one you last fetched, not the current state of the server. Other states are named, such as `no upstream`, `detached`, `merge` or `unmerged 2`. In the number columns `-` means that there is nothing to compare with, and `?` that nothing was measured. [What the status says](docs/status.md) lists every state and what a status looks at.

A failed action stays marked after status refresh. The report names the repository, operation and cause even if the repository is filtered out. A failed refresh has its own report. The row then keeps the last reading and is marked `stale`, or reads `failed` if there was none. A later action that runs for the same repository replaces its previous action result. Update replaces status results only.

Results appear above the main menu. When space is limited, the dashboard favors known failure details and recognizable diagnostics over progress. Compact previews can miss context from arbitrary command output. Use `D` when Details is offered to read retained output, with `N` and `P` to move between pages. When the table is too long for the menu, Details also lists the full filtered selection, and actions still apply to that selection. A reference such as [#2] distinguishes paths with the same name or names shortened in a compact report. Details pairs the reference with the full path, and the reference stays stable for the current scan. Literal names that look like references are quoted. Output is labelled by stream and terminal controls are escaped. For long streams, RepoConductor keeps the beginning, the end and a limited sample of recognizable diagnostics from the middle. It favors Git conflicts and refusals over progress and marks truncation. A sampled long line can keep its beginning and ending with an explicit omission marker between them. An incomplete capture warning means a pipe could not be read to the end. The report shows a known successful exit or publication alongside that warning. A status query with incomplete capture counts as a failed refresh.

After startup or other work, wait for the next menu before pressing a key. RepoConductor discards earlier input at the menu boundary. Commit & Push also requires a fresh confirmation at every preview.

## Controls

### Main Menu

| Key | Action |
|---|---|
| `F` | Open filters. |
| `A` | Open actions. |
| `U` | Refresh the status of every repository found by the scan, including any that a filter hides. Does not fetch. |
| `T` | Add, remove or clear local tags, or review old labels with `V`. |
| `Q` | Quit. |

### Filters

| Key | Filter |
|---|---|
| `A` | Clear all filters. |
| `D` | Toggle Dirty: only repositories that are not `ok`, including those without an upstream and those whose status failed or has not run. |
| `N` | Filter by repository name. |
| `B` | Filter by branch or checked-out tag text. |
| `T` | Filter by RepoConductor tag. |

Filters affect both the displayed repositories and subsequent actions. After `A`, a line says how many repositories are selected. Check it before a bulk action under Dirty, which also selects repositories without local changes.

Name, branch, and tag filters accept multiple space-separated terms. All terms must match. Prefix a term with `!` to exclude repositories containing that term:

```text
Cou        show entries containing "Cou"
!Cou       hide entries containing "Cou"
!Cou si    hide entries containing "Cou" and show only entries containing "si"
api !old   show entries containing "api" but not "old"
```

### Actions

| Key | Action |
|---|---|
| `F` | Run `git fetch`. |
| `P` | Run `git pull`. |
| `S` | Prompt for a branch and run `git switch -- <branch>`. |
| `C` | Prompt for a commit message, show what would be committed and pushed, and do it after you press `y`. See [Commit & Push](#commit--push). |
| `L` | Open `lazygit` for each filtered repository, one at a time. |
| `M` | Prompt for a manual shell command and run it in each filtered repository. |

Actions run in each repository selected when the action begins. RepoConductor refreshes those same repositories after Fetch, Pull, Switch, Manual and lazygit, including when an action fails. A confirmed Commit & Push refreshes its preview candidates. Startup and Update refresh every repository found by the scan. Filter changes, tag edits and cancellations do not run a status refresh.

**Git cannot ask you for a password here.** Built-in actions run Git without a terminal. Use a credential helper or an SSH agent, or run Git in a shell. If a setting tells Git to prompt, the action does not start and the report says which kind of setting it is. See [Signing in](docs/git-actions.md#signing-in).

Linked worktrees, submodules and repositories that push into one another do not run together. A row that has to wait shows `wait`. Others run at the same time, up to `--jobs`. RepoConductor does not wait for a second RepoConductor or another Git program. See [Running Git in many repositories](docs/git-actions.md).

Fetch, Pull and Switch work only on the selected directory's own repository. Pull and Switch also need the directory to be its working tree, so they are refused where `core.worktree` names another place. See [Which repository Git works on](docs/status.md#which-repository-git-works-on).

Manual passes the whole line to the shell, so quoting, pipes, redirections and operators work as they do in a shell. Even commands named `update` or `lazygit` use the shell in Manual. An empty line cancels. Commands run concurrently within the job limit with EOF on stdin and without a controlling terminal. Use a shell outside RepoConductor for password prompts or editors, or choose the explicit lazygit action for its interactive UI. A background process can outlive the command that started it. It cannot rely on its output pipes staying open or a later status refresh.

Successful Manual output and failure diagnostics are available from the dashboard. Commands can print sensitive data, so review what a command prints before sharing its output.

### Commit & Push

`A` then `C` asks for a message and then shows, for the repositories the filters currently show:

- those that will be changed: branch and upstream, every path of the new commit with the kind of change, and how many existing local commits go out with it
- those that will not, each with the reason
- whether untracked files are included

Nothing is changed until you press `y` at that question. Keys you typed earlier do not count. `u` includes untracked files or leaves them out again and shows a new preview; any other key cancels. An empty message cancels, too.

```text
Commit message: Fix the parser
Includes: all staged and unstaged changes to tracked files. Untracked files are NOT included.

Not changed (1):
  notes
      skipped: its branch has no upstream

Will be changed (1):
  api
      main -> origin/main
      new commit, 2 paths:
        modified      src/Main.hs
        deleted       src/Old.hs
      1 untracked file, not included

Publish 1 repository, tracked files only? y = yes, u = include untracked files, any other key = cancel:
```

Afterwards a report says what happened to each repository. It stays on the dashboard until you press a key.

**What is committed.** Every change to a tracked file, staged or not, as `git commit -a` does. If you staged only part of your changes, that distinction is gone after a successful commit. With `u`, the untracked files named in the preview are added as well. Ignored files never are. Some untracked files cannot be added and are listed as left out: a Git repository inside the repository, a file whose removal from the index is staged, and a file that has the name of a tracked path that is gone from disk.

**What is pushed.** Exactly one branch, to its upstream, never by force. This is less than your Git configuration may ask for: no tags (`push.followTags`), no other branches (`push.default=matching`), and no submodules. With `push.recurseSubmodules` set to `on-demand` or `only`, or with `submodule.recurse`, Git only checks that the submodule commits are published already, and the push stops if they are not. If the push goes to another address than the fetch, or to several, the preview names them all, with passwords masked. During a confirmed publication, RepoConductor masks credentials from that repository’s confirmed addresses in Git diagnostics before retaining the output.

**What is not touched.**

| Repository | Result |
|---|---|
| Unresolved conflicts, or an unfinished merge, rebase, cherry-pick, revert, `git am` or bisect, also after you resolved the conflicts | refused; finish or abort it yourself |
| State cannot be read, or the directory is not a repository of its own | refused |
| Detached `HEAD`, no commit yet, no upstream, or an upstream that is local or gone | skipped |
| Behind its upstream, as last fetched | skipped; pull first |
| Git would push the branch somewhere other than its upstream, or the remote is a mirror | skipped |
| In sync, with no changes | nothing to do |

RepoConductor never sets an upstream or picks a remote for you.

**Good to know.**

- Each repository is checked again when its turn comes. If it no longer matches the preview, it is refused. The check compares paths and kinds of change, not content: if you edit a listed file after the preview, the newer content is committed. An edit to another tracked file after this check can still get into the commit. In that case this run does not push the commit.
- Existing local commits are counted, not listed.
- Before the push, the new commit is compared with the preview. If a hook added a file, or another program committed in between, the commit stays local and the report says why. The next Commit & Push offers it as an existing commit.
- Git does not mark a `git merge --squash`, `git cherry-pick --no-commit` or `git stash pop` as an operation in progress. Once their conflicts are resolved, they are changes like any other.
- "Upstream" means its state at the last fetch. If the branch was deleted on the remote since then, the push creates it again.
- If a push fails, the commit is kept. The remote, or some of several push addresses, may have been updated anyway, even if the report says 0 commits ahead. [Check before you repeat it](docs/git-actions.md#when-an-action-fails).
- If a commit fails, for example because a hook rejects it, RepoConductor tries to take the untracked files that it had added out of the index again. The report names those that are still staged or may be. Whatever your own hooks changed is not undone.
- Hooks and signing programs started by Commit & Push have no terminal, and RepoConductor does not pass on `GPG_TTY`, which would name yours. A signing key with a passphrase needs an agent. An agent that remembers your terminal from earlier can still ask there. See [Signing commits](docs/git-actions.md#signing-commits).
- If Git fails and something it started may still be running two seconds later, RepoConductor reports what it knows about each repository and ends. A hook that leaves a job in the background can cause that. See [RepoConductor stops here](docs/git-actions.md#repoconductor-stops-here).
- If something else moves `HEAD` while a commit fails, nothing is taken back. The report names untracked files that RepoConductor had added and that may still be staged.
- If you interrupt RepoConductor during the run, there is no report, and whatever Git had finished stays. Untracked files you had included may remain staged. The next preview lists them as added. RepoConductor gives Git time to release its locks before escalating. Git may leave a lock if it has to be stopped forcibly.
- On Linux in a locale without UTF-8, a repository whose branch or remote name is not plain ASCII is refused.
- On Linux, `y` and `u` count only after the terminal has replied that it received the question. If no reply comes within 10 seconds, or the size of the terminal is unknown or tiny, Commit & Push refuses and changes nothing. So it cannot be used in a terminal that does not answer cursor position requests, or from a script that only sends keys. The reply does not mean that you have read the question. After a refusal or Ctrl-C, a late reply can appear as text such as `^[[12;40R` at the next prompt.

## Tags

RepoConductor keeps local labels in `~/.config/repoconductor/tags.shi`, separate from Git tags. Opening the dashboard leaves the store alone. Use `T` to check the selected count, then `A` to add, `R` to remove or `C` to clear. To find work projects, try `F` then `T` and enter `work !archive`.

**Close older copies of RepoConductor before you edit tags.** Starting one can overwrite your converted labels. In this unreleased build, use `T` then `V` to review old labels and confirm which directory owns them. An edit that converts the file makes a private backup. Tag filters exclude unavailable or unresolved rows, even for an exclusion like `!archive`.

You see the same labels whichever path you use to open a working directory. Linked worktrees and different clones keep their own. If a directory changes during a session, reopen the dashboard. See [Local tags and recovery](docs/tags.md) for directory requirements, concurrent edits, conflicts and how to recover without losing later changes.

## Notes

RepoConductor does not use a repository list config file. The current working directory is the source of truth.

RepoConductor does not fetch on startup. Startup performs a local status refresh only. Use `A` then `F` when you want to fetch from remotes.

`lazygit` support is optional. Missing lazygit, launch errors and unsuccessful exits are reported for the affected repository.

## Development

Build:

```bash
cabal build
```

Run:

```bash
cabal run repoconductor
```

Test:

```bash
cabal test
```

The tests need Git and a pseudo-terminal. They work in a temporary directory with their own home, Git configuration and local remotes, and drive the executable that was just built. To drive another one:

```bash
REPOCONDUCTOR_EXE=/path/to/repoconductor cabal test --test-options='-p terminal'
```

`python3 ci/verify.py` runs the complete check that CI runs on macOS and Linux. [Verifying a change](docs/development.md) explains what it needs, what CI covers and how to read a failure.

Clean build output:

```bash
cabal clean
```

With Nix, drop into a development shell that pins `cabal-install`, `haskell-language-server`, and `git`:

```bash
nix develop
```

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

## License

RepoConductor is licensed under the BSD-2-Clause license. See [LICENSE](LICENSE).
