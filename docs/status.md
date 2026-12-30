# Discovery and dashboard status

The scan root determines which repositories can appear. Filters determine which ones an action can reach.

## Choosing a root

**Scan only trees whose Git setups you trust.** An archive, a synchronized folder or a copy from someone else can contain repositories you’ve never opened. Git’s `safe.directory` check concerns ownership. It cannot establish where the contents came from or whether their settings are safe.

RepoConductor starts in the current working directory unless you supply `-p DIR` or `--path DIR`. An optional [discovery file](discovery.md) excludes directory trees before the checks below. An excluded root gives a message and a successful exit. Only repositories that pass the scan get numbers.

1. If a path named `.git` exists at the root, the root itself is the only candidate. This holds even with `--no-recurse`. A `.git` file, as in a linked worktree, counts too. Even an invalid marker can stop the search and lead to a failed status.
2. Otherwise the scan checks immediate child directories. By default it continues down each branch until it finds the first `.git` marker. With `--no-recurse` it stops after checking the children.
3. Hidden directories count at every depth. The scan skips the `.git` entry itself and symlinked child directories. The root you supply can itself be a symlink. Inaccessible paths can be missed. Worktrees, links and Git settings can point outside the tree.

For example, if `~/work` has no marker and contains repositories at `api`, `.archive/tool` and `api/example`, the default scan finds `api` and `.archive/tool`. With `--no-recurse` it finds only `api`. Neither scan looks inside `api` for another repository.

**Keep those paths trusted for the whole session.** The scan remembers paths. If a directory is replaced or a root link is redirected, Git can run against the new target on a later refresh, including one after an action. A warning about the identity of a [tagged directory](tags.md#which-directory-owns-the-labels) alone does not block that status read. With exclusions active, the program checks the new destination and refuses an excluded or uncertain match. Quit and reopen after changes, once you’ve checked the paths.

### Passing a home directory

```bash
repoconductor --path "$HOME/work"
```

With a separate argument, as in `--path ~/work`, the shell can expand `~`. Bash and zsh can pass a literal tilde in `--path=~/work`, `-p~/work` or `--path "~/work"`.

If the literal `~` or `~/` path names a directory, RepoConductor uses it. That includes empty directories and working symlinks, even when a different directory exists under your home. If that spelling can’t resolve to a directory, the program explains the problem on stderr and exits unsuccessfully before running Git. It never substitutes your home directory. Use `./~/work` to make the relative spelling explicit. Other paths, including `~name`, follow the usual scan rules. An ordinary missing or empty directory can give the same “No Git repositories found” result.

## What runs when

RepoConductor discovers paths and reads or edits local labels without running Git. A dashboard refresh asks Git about the paths already found. Update does not discover new repositories.

| Step | Dashboard status refresh |
|---|---|
| Startup | All scanned paths unless you use `--no-startup-refresh`. Skipped rows start as `not read`. |
| Update (`u` at the main menu) | All scanned paths, including filtered-out rows. |
| Fetch, Pull, Switch, Manual or lazygit | On return, the original selection, even after ordinary failures or if the filters would now select different rows. |
| Confirmed Commit & Push | The preview candidates, including repositories skipped for publication. |
| Filters, Details, Journal, page changes, tag edits or review, cancellation | None. |

An interruption or a fatal stop can prevent the follow-up refresh. Skipping startup postpones only that first pass. Actions can run Git themselves. A [Commit & Push preview](git-actions.md#commit--push) can run `git status` before you confirm anything. Pressing `u` to toggle untracked files starts a new preview and can run it again. Cancelling won’t undo those reads. A row can still say `not read` afterwards.

For built-in Git jobs, RepoConductor passes arguments directly to Git and [limits prompts](git-actions.md#signing-in). Both user and repository settings can tell Git to run other programs. Even a status can invoke a file system monitor (`core.fsmonitor`) or a clean filter to compare files. Git can also inspect submodules. Actions such as committing and pushing can run hooks. The [limits on Git’s own index writes and transfers](#what-is-looked-at) don’t control the side effects of those programs. [Manual](git-actions.md#actions) runs the shell command you enter.

## Command-Line Flags

| Flag | Description |
|---|---|
| `-V`, `--version` | Show version and exit. |
| `-h`, `--help` | Show built-in help and exit. |
| `-p DIR`, `--path DIR` | Scan `DIR` instead of the current working directory. |
| `--no-recurse` | Check the root first. If it has no `.git` marker, check only immediate children. |
| `-j N`, `--jobs N` | Maximum concurrent repository jobs. Default: `max(4, capabilities * 2)`. |
| `--no-startup-refresh` | Skip the initial Git status pass. Update or an action can still refresh rows. |
| `--debug` | Show extra diagnostics. Successful Manual output stays in the Journal. |

Run these from a trusted directory.

```bash
repoconductor --version
repoconductor --path ~/work --no-recurse
repoconductor --jobs 16 --debug
```

## Dashboard

| Column | Meaning |
|---|---|
| `#` | Number in the original scan, starting at 1. Filtering, sorting errors first and refreshing keep it fixed. |
| `Name` | Repository directory name. |
| `Branch` | Current branch, checked-out tag, or `HEAD` when detached without an exact tag. |
| `Status` | `ok`, or what keeps the repository from being `ok`. |
| `<-` | Commits behind upstream. |
| `->` | Commits ahead of upstream. |
| `M` | Modified, added, deleted, untracked, or otherwise changed files. |
| `Job` | During work, shows `wait`, `run`, `ok`, `warn`, or `err`. At the menu, `err` marks a retained action or status failure. `warn` marks a successful action with an output capture warning when no retained failure takes precedence. |
| `Tag` | Local RepoConductor labels. Check the message or Details if the column shows `?`. |

### Reports and Details

A failed action stays marked after status refresh. Even if you filter out the row, the report names the repository, operation and cause. A failed refresh has its own report. The row then keeps the last reading and is marked `stale`, or reads `failed` if there was none. A later action that runs for the same repository replaces its previous action result. Update replaces status results only.

Results appear above the main menu. When space is limited, the dashboard favors known failure details and recognizable diagnostics over progress. Compact previews can miss context from arbitrary command output. Use `d` for Details, including clipped fields, notices and retained diagnostics. Use `j` for the [Manual Journal](manual.md). When the table is too long for the menu, Details also lists the full filtered selection, and actions still apply to that selection.

The `#` column uses the full scan’s path order. If a filter leaves rows 2, 5 and 9, references `[#2]`, `[#5]` and `[#9]` still mean those directories. Reports can include paths hidden by a filter. Details and Journal give the full paths for their references. Literal names that look like references are quoted. Numbers identify rows. Only the [tag review prompt](tags.md#review-old-labels) asks you to enter one.

Output is labelled by stream and terminal controls are escaped. For long streams, RepoConductor keeps the beginning, the end and a limited sample of recognizable diagnostics from the middle. It favors Git conflicts and refusals over progress and marks truncation. A sampled long line can keep its beginning and ending with an explicit omission marker between them. An incomplete capture warning means a pipe could not be read to the end. The report shows a known successful exit or publication alongside that warning. A status query with incomplete capture counts as a failed refresh.

Wait for each menu or prompt before typing. RepoConductor discards earlier input at the boundary, including keys typed during work. On Linux a normal menu is ready once written. Keys can count before the terminal displays it. Commit & Push and tag binding require a fresh confirmation and [additional terminal checks on Linux](git-actions.md#before-you-confirm).

## Controls

The capitals in the menus are labels. Press the lowercase key for the current prompt. For instance, uppercase `U` does not run Update. To fetch, press `a` then `f`. See [all actions](git-actions.md#actions).

### Main Menu

| Key | Action |
|---|---|
| `f` | Open filters. |
| `a` | Open actions. |
| `u` | Refresh the status of every repository found by the scan, including any that a filter hides. Does not fetch. |
| `t` | Add, remove or clear local tags, or review old labels with `v`. |
| `d` | Open Details or close it if already open. |
| `j` | Open the Manual Journal or close it if already open. |
| `q` | Quit. |

In either view, `n` goes to the next page and `p` goes back one. Pages stop at the first and last. Switch directly with `d` or `j`. The other main menu keys still work. Turning pages and switching views preserve your selection and notices. They run no Git commands.

On small screens, the menu can shrink to `(F) (A) (U) (T) (D) (J) (Q)`. In Details and Journal, look for `n/p` and the return key above it. On the dashboard, `Showing 1 of 12 selected` means you can see one row but a bulk action can reach all 12. Enlarge the window if you see `Resize` or need more room for the table.

### Filters

| Key | Filter |
|---|---|
| `a` | Clear all filters. |
| `d` | Toggle Dirty: only repositories that are not `ok`, including those without an upstream and those whose status failed or has not run. |
| `n` | Filter by repository name. |
| `b` | Filter by branch or checked-out tag text. |
| `t` | Filter by RepoConductor tag. |

Filters affect both the displayed repositories and subsequent actions. A bulk action can reach the entire filtered selection, even beyond the visible rows, subject to the action’s checks and any required confirmation.

Name, branch, and tag filters accept multiple space-separated terms. All terms must match. Prefix a term with `!` to exclude repositories containing that term. Matching ignores case.

```text
Cou        show entries containing "Cou"
!Cou       hide entries containing "Cou"
!Cou si    hide entries containing "Cou" and show only entries containing "si"
api !old   show entries containing "api" but not "old"
```

**Dirty** shows every repository that is not `ok`. That includes branches without an upstream, detached tags, and rows that are `stale`, `failed` or `not read`. The other filters still apply. A failed action alone does not make a repository dirty, but its report stays visible.

A bulk action under Dirty can therefore reach repositories with no changed files. Press `a` and check the count above the actions. With Dirty on, the message also counts selected rows without a current upstream comparison if there are any.

```text
Selected: 3 of 4 repositories. Dirty includes 2 without a current comparison.
(F)etch, (P)ull, (S)witch, (C)ommit & Push, (L)azygit, (M)anual
```

[Local tag filters](tags.md) exclude rows whose labels are unavailable. Before starting a tag-filtered action in each directory, RepoConductor checks that the directory still matches the scan. Update checks hidden rows too. A tag identity problem alone doesn’t stop a status read. [Discovery exclusions](discovery.md) apply independently.

The branch filter matches the branch or tag in `Branch`, or `HEAD` for a detached `HEAD` without a tag. It uses the last measured name even when stale, and empty text before the first reading. Status words do not count.

## When a row is ok

A row reads `ok` only when the latest status check succeeded and all these conditions hold.

- a branch with at least one commit is checked out
- the branch has an upstream that Git can compare it with, and is neither ahead nor behind
- no tracked file is changed, nothing is staged, and there are no untracked files
- no merge, rebase or other operation is unfinished

The comparison uses the upstream as you last fetched it. Git does not fetch for a dashboard status, so `ok` does not mean that the server has nothing new. If a branch was deleted on the server and you have not pruned it, Git still compares with the old copy.

[Commit & Push](git-actions.md#commit--push) looks at each repository again and decides for itself.

## The other states

| Status | Meaning |
|---|---|
| `changed` | In sync with the upstream, with local changes. `M` counts them. |
| `ahead`, `behind`, `diverged` | Compared with the upstream. `->` and `<-` have the numbers. |
| `no upstream` | The branch has none configured. This includes a branch that was never pushed. |
| `upstream ?` | One is configured, but Git has nothing to compare with. It may have been pruned or never fetched, or the remote does not fetch that branch. |
| `no commit` | The branch has no commit yet. |
| `at tag` | `HEAD` is detached at a commit with a tag. `Branch` shows the tag. |
| `detached` | `HEAD` is detached at a commit without a tag. `Branch` shows `HEAD`. |
| `merge`, `rebase`, `cherry-pick`, `revert`, `am`, `bisect` | That operation is unfinished, also after you resolved its conflicts. `rebase/am` and `sequencer` appear when Git does not say which one it is. |
| `unmerged 2` | Two paths have unresolved conflicts. |
| `not read` | No dashboard status has run yet, for example after `--no-startup-refresh`. |
| `failed` | Every status so far has failed. Nothing is known. |
| `stale` | The last status failed. The row shows the last one that succeeded. |

Several can apply at once, as in `merge, unmerged 2, ahead`. A narrow table can shorten or omit fields. Details has the full status.

In the count columns a blank means zero, `-` means that there is nothing to compare with, and `?` means that nothing was measured. `M` counts changed, staged, untracked and unmerged entries.

Git does not mark every operation as in progress. A `git merge --squash`, for example, shows `unmerged` while it has conflicts, and once they are resolved it looks like ordinary changes.

## When a status fails

After a failure the row keeps its last branch, numbers and operations and is marked `stale`. The next status that succeeds replaces all of it. The report above the menu gives the reason, even when a filter hides the repository. Action reports are separate. A status check can fail after a successful Pull, and a later successful check won’t clear a failed Pull.

A status also counts as failed when `git status` succeeds but writes something to stderr. It does that when it could not read a directory, and then changes can be missing from its answer. Because the wording depends on the language and the Git version, RepoConductor does not try to tell harmless warnings apart. A warning that your configuration causes everywhere therefore makes every row `stale` or `failed` until you fix its cause. This rule is only for `git status`. Other Git commands that RepoConductor runs for a row, such as the one that looks for a tag, are judged by exit status and output.

If Git itself is missing or cannot start, every status fails. The dashboard then shows the reason once and suggests `git --version` as a check. Details adds that RepoConductor uses the `git` on your `PATH`. [Install Git](installation.md#git) or correct your `PATH`, then press `u` or start again.

## What is looked at

- **Untracked files** count as Git counts them by default: an untracked directory is one entry, and ignored files do not count. `status.showUntrackedFiles` is not used. If you set it to `no` to save time in a large repository, a status takes longer here than in your shell.
- **Submodules** that are checked out count as one entry each if they have changes, untracked files or another commit. This holds even if `submodule.<name>.ignore` or `diff.ignoreSubmodules` hides them elsewhere. Git runs a status in each of them, which takes time.

Settings inside a submodule still apply to what it contains. A status is Git's local view, not a check of every file in every nested repository.

For a dashboard status, RepoConductor disables optional locks so Git skips the usual index rewrite. If a tool has touched many files without changing them, Git therefore reads them again on every status, until something else updates the index, such as `git status` in a shell.

RepoConductor also restricts Git transport and disables lazy fetching for these reads, even in a partial clone that lacks an object. If a status needs such an object, it fails. These limits are for Git itself. Content filters, file system monitors and other helpers that your Git configuration names can still run, and RepoConductor does not control what they do.

These dashboard status checks have been tested with Git 2.56.1 and with Apple's Git 2.50.1 and 2.39.5. RepoConductor does not check your Git version.

## Which repository Git works on

If the selected directory has an invalid `.git` directory, Git can find a repository higher up the tree. A variable such as `GIT_DIR` can also send it elsewhere. A status, Fetch, Pull and Switch therefore first check that Git finds the repository of the selected directory:

- Variables that select a repository are not passed on. Variables that carry configuration are.
- Git's own checks apply first, including `safe.directory`. If Git refuses a repository, so does RepoConductor.
- A status, Pull and Switch also need the directory to be the repository's working tree. They are refused in a directory that only holds a bare `.git`, and where `core.worktree` names another place. Fetch works in both.

If the check fails, a status fails, and the report of an action says `Not started`. RepoConductor has not started the requested write. Linked worktrees, submodules and separate Git directories pass the check. A built-in Git action looks again before each write. [When something changes meanwhile](git-actions.md#when-something-changes-meanwhile) lists what it compares.

Manual and lazygit start in the selected directory with your environment as it is. What they do there is up to the command. The check cannot control hooks or catch a change made just after the last check.
