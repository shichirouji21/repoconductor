# What the status says

This page explains the `Status` column of the dashboard, what a status looks at, and which repositories an action reaches. The columns and keys are in the [README](../README.md#dashboard).

## When a row is ok

A row reads `ok` only if the last status of that repository succeeded and found that:

- a branch with at least one commit is checked out
- the branch has an upstream that Git can compare it with, and is neither ahead nor behind
- no tracked file is changed, nothing is staged, and there are no untracked files
- no merge, rebase or other operation is unfinished

The comparison uses the upstream as you last fetched it. RepoConductor does not contact the server for a status, so `ok` does not mean that the server has nothing new. If a branch was deleted on the server and you have not pruned it, Git still compares with the old copy.

`ok` is about the state of the repository, not about publishing. [Commit & Push](../README.md#commit--push) looks at each repository again and decides for itself.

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
| `not read` | No status has run yet, for example after `--no-startup-refresh`. |
| `failed` | Every status so far has failed. Nothing is known. |
| `stale` | The last status failed. The row shows the last one that succeeded. |

Several can apply at once, as in `merge, unmerged 2, ahead`. When a row has no room for all of them it ends in `...`, and Details has the full text.

In the number columns a blank means zero, `-` means that there is nothing to compare with, and `?` means that nothing was measured. `M` counts changed, staged, untracked and unmerged entries.

Git does not mark every operation as in progress. A `git merge --squash`, for example, shows `unmerged` while it has conflicts, and once they are resolved it looks like ordinary changes.

## When a status fails

After a failure the row keeps its last branch, numbers and operations and is marked `stale`. The next status that succeeds replaces all of it. The report above the menu gives the reason, even when a filter hides the repository. It is separate from the result of an action: a successful Pull can be followed by a failed status, and a status that succeeds does not clear a failed Pull.

A status also counts as failed when `git status` succeeds but writes something to stderr. It does that when it could not read a directory, and then changes can be missing from its answer. Because the wording depends on the language and the Git version, RepoConductor does not try to tell harmless warnings apart. A warning that your configuration causes everywhere therefore makes every row `stale` or `failed` until you fix its cause. This rule is only for `git status`. Other Git commands that RepoConductor runs for a row, such as the one that looks for a tag, are judged by exit status and output.

## What is looked at

- **Untracked files** count as Git counts them by default: an untracked directory is one entry, and ignored files do not count. `status.showUntrackedFiles` is not used. If you set it to `no` to save time in a large repository, a status takes longer here than in your shell.
- **Submodules** that are checked out count as one entry each if they have changes, untracked files or another commit. This holds even if `submodule.<name>.ignore` or `diff.ignoreSubmodules` hides them elsewhere. Git runs a status in each of them, which takes time.

Settings inside a submodule still apply to what it contains. A status is Git's local view, not a check of every file in every nested repository.

For a status, RepoConductor changes nothing in the repository and tells Git to take no optional lock, so Git does not rewrite the index. If a tool has touched many files without changing them, Git therefore reads them again on every status, until something else updates the index, such as `git status` in a shell.

It also keeps Git from starting a transfer, even in a partial clone that lacks an object. If a status needs such an object, it fails. These limits are for Git itself. Content filters, file system monitors and other helpers that your Git configuration names still run, and RepoConductor does not control what they do.

This behavior is tested with Git 2.56.1 and with Apple's Git 2.50.1. RepoConductor does not check your Git version.

## Which repositories are reached

| Step | Repositories |
|---|---|
| Startup, `U` | Every repository found by the scan, whatever the filters show |
| Fetch, Pull, Switch, Manual, lazygit | Those that the filters show when you start the action |
| The status after such an action | The same ones, even if the action failed or they no longer match the filters |
| Commit & Push | Those in the preview. Their status follows only if you confirm |
| Filters, tags, Details, a cancelled action | No status |

**Dirty** shows every repository that is not `ok`. That includes branches without an upstream, detached tags, and rows that are `stale`, `failed` or `not read`. The other filters still apply. A failed action alone does not make a repository dirty, but its report stays visible.

So a bulk action under Dirty can reach more repositories than those with changed files. After `A`, a line above the actions says how many are selected and how many of them have no current comparison with an upstream:

```text
Selected: 3 of 4 repositories. Dirty includes 2 without a current comparison.
(F)etch, (P)ull, (S)witch, (C)ommit & Push, (L)azygit, (M)anual
```

[Local tag filters](tags.md) exclude rows whose labels are unavailable. Before starting a tag-filtered action in each directory, RepoConductor checks that the directory still matches the scan. Update checks hidden rows too.

The branch filter compares with the text in `Branch`: the branch, the tag, or `HEAD` for a detached `HEAD` without a tag. It never compares with the status words.

## Which repository Git works on

If the `.git` directory of a selected directory is not a repository, Git can go on to one in a directory above. A variable such as `GIT_DIR` can also send it elsewhere. A status, Fetch, Pull and Switch therefore first check that Git finds the repository of the selected directory:

- Variables that select a repository are not passed on. Variables that carry configuration are.
- Git's own checks apply first, including `safe.directory`. If Git refuses a repository, so does RepoConductor.
- A status, Pull and Switch also need the directory to be the repository's working tree. They are refused in a directory that only holds a bare `.git`, and where `core.worktree` names another place. Fetch works in both.

If the check fails, a status fails, and the report of an action says `Not started`. Nothing in the repository has changed at that point. Linked worktrees, submodules and separate Git directories pass the check. An action looks again before each write. [When something changes meanwhile](git-actions.md#when-something-changes-meanwhile) lists what it compares.

Manual and lazygit start in the selected directory with your environment as it is. What they do there is up to the command. The check does not cover hooks, or another program that changes the repository right after the last look.
