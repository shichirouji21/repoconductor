# Local tags

Local tags let you group working directories independently of Git tags. RepoConductor stores them in `~/.config/repoconductor/tags.shi`. Editing them runs no Git command.

Keep `tags.shi` separate from `config.toml`. You can use symlinks to different files. If both names lead to one file, or if RepoConductor can’t tell, tags are unavailable. Check the links and restart after correcting them.

## Select and edit

To label one project, open its directory. The examples below use a trusted repository at `~/work/project`. Skipping startup still allows [later Git reads](status.md#what-runs-when). Use lowercase keys at the menus.

```bash
repoconductor --path "$HOME/work/project" --no-startup-refresh
```

Check the count after `t`. Use `a` to append a label once, `r` to remove every exact match or `c` to clear the selected directories. Capitalization and spaces matter. Press Enter at a blank label prompt to enter an empty string. A label can contain a literal `|`, which is also the display separator.

`f` then `t` searches the displayed string, ignoring case. For example, `work !archive` requires `work` and excludes `archive`. This selection controls edits, actions and the Commit & Push preview. If adding a label makes a row disappear, the edit still applies to the original selection.

A question mark in the Tag column can mean the labels are unavailable. Check the message above the menu or press `d` for Details. Affected rows stay out of tag searches, including exclusions such as `!archive`. Spaces alone or a single `!` place no restriction. Clear filters with `f` then `a` to see all rows. You can still use the name, branch and Dirty filters.

## Review old labels

**Close older versions before you edit.** They can rewrite the file on startup and destroy converted records. Check the executable your shell selects with `repoconductor --version`. The published v1.4.0 predates this format, although some development builds with the new format also reported `1.4.0`.

1. Open the intended directory with the command above. Opening, filtering and reviewing leave the file alone. A missing file means no labels.
2. Press `t`, then `v`. If several repositories are selected, enter the number from the dashboard’s `#` column. Filtering keeps the original numbers. Only numbers in the displayed selection can open a review. Check the original keys, resolved directory and ordered labels. For instance, `["a|b"]` is one label and `["a","b"]` is two. `[]` and `[""]` differ too.
3. Wait for the question, then press `y` only if every listed record belongs to that directory. Any other key cancels. Linux also requires the terminal to answer cursor-position requests, as for [Commit & Push](git-actions.md#commit--push). A changed source, destination or conflict can make a preview stale. Review it again.
4. After binding, try the filter and check the count. If you postpone the review, those records stay pending even when you edit another repository.

An old basename or absolute path cannot prove what it pointed to in the past. One empty placeholder can take a first label directly. An empty list alongside a populated one might record a deliberate clear. RepoConductor keeps both. You’ll need to resolve different lists, multiple plausible owners or incompatible bindings offline. Identical lists still require confirmation before combining them.

## Which directory owns the labels

[Discovery exclusions](discovery.md) leave saved tags in place. Remove the exclusion and reopen the dashboard to see them again if the directory still matches. RepoConductor skips tag identity checks on excluded owners. If a known name could belong to more than one directory, the program refuses to bind or edit the record, even when its old list is empty. For example, a saved link named `other` that resolves to an excluded `project` can prevent the visible `project` from claiming a record by name.

A partial scan cannot reveal every other repository with the same name. RepoConductor doesn’t search excluded trees to find them. Verify the history before confirming a match. If a known competitor disappears during a review or save, that alone won’t free its name. Reopen after resolving the conflict.

A binding records the resolved directory path, device, inode and creation time, including nanoseconds. The filesystem decides which spellings reach that directory. A link followed by `..` goes to the target's parent. A scan can start through a symlink but still skips symlinked child directories. Different clones and linked worktrees have their own labels.

If you redirect a link from A to B, reopen to see B's labels. A keeps its own. If you replace A at its original path, the old binding needs investigation. Missing directories and records outside the scan stay in the file. Reopen after restoring a directory, moving it or changing devices. There is no automatic tracking of moves. A new Git history in the same directory leaves the binding intact.

On macOS the creation time comes from the directory’s birth time. On Linux the filesystem and kernel must report birth time through `statx`. Without usable evidence the affected row cannot use tags. Reuse of the same identity and birth time can be indistinguishable, particularly with coarse timestamps.

A window can show an earlier snapshot until its next tag read. At the main menu, `u` refreshes Git status and checks that the original directories still match. A label warning alone does not prevent Git from reading a replacement at a scanned path, including after an action. Exclusion checks can still block it.

An edit checks its targets again after waiting and before replacement. A tag-filtered action checks when each target starts, including each new preview and confirmed launch. If the check fails, the action skips that target and reports the reason. These checks cannot detect every external swap during an operation.

## What gets saved

RepoConductor protects both the configuration file it read at startup and the one a new session would read. It checks resolved paths and file identities before reading tags, after waiting for the lock and just before replacing the file. The settings stay fixed. If you move the original file or the filesystem reuses its identity, you may need to restart even when the files appear separate.

Before converting an older file, RepoConductor saves an exact copy beside the target as `tags.shi.backup-*`. Binding pending records also makes a private backup. A backup failure stops the change. More than one backup can be valid, including one made before an edit that later failed.

- The oldest files used `name/one/two`. Empty slash fields disappear. A literal carriage return is data. Later files used Haskell tuples such as `("/work/project",["one","two"])`, sometimes with just a basename. A complete valid tuple takes precedence even if it also looks like a slash record.
- Old files use UTF-8 and a final LF on every record. Zero bytes can be a valid empty file. Losing entire records from an old file may leave no detectable error.
- The new file begins with `RepoConductor tags 1`. Each `Pending Slash` or `Pending Tuple` line preserves an old key and list. Each `Bound` line includes a directory and its `Stamp`. Lines use Haskell escaping and end with LF. The last line is `End N` where `N` counts records, excluding the header and trailer.
- Malformed, duplicate, ambiguous, unsupported and unreadable data stop the edit. The file stays in place. The complete file and proposed result must fit in memory. Reads can update filesystem-managed access time.

Editors sharing a local store lock its resolved parent directory. An editor waits about three seconds for a busy lock, then reports failure. Wait for the other edit to finish, then try again. Each editor reads the latest whole file under that lock. An add after a clear can put a label back. A clear after an add removes it.

RepoConductor writes, syncs, closes and checks a private copy, then replaces the live file in one atomic rename. A working symlink stays in place. New files are private. The editor preserves the existing owner, group and ordinary mode. Use an ordinary writable file that you own, with one hard link and no extended ACLs. Broken links, inherited ACLs and unsupported protections can prevent saving. Do not rely on preservation of extra metadata such as extended attributes.

With cooperating editors and a stable configuration directory on an ordinary local filesystem, process interruption leaves either the old or the new file at the live name. If the message says **Tags saved**, a cleanup warning does not undo the change. Check the current file before repeating an interrupted edit. A killed writer releases its lock but can leave a private `.tags-*` directory. After closing all editors, inspect it and remove only debris you recognize. Its contents are not a recovery backup.

These guarantees do not cover a kernel crash, loss of power, a network or synced filesystem, hostile path changes or other writers.

## Recover without losing later edits

Close **every** editor first. Check that `config.toml` doesn’t point at the file you plan to replace. Keep both the current file and the backup you intend to use. Compare their contents, including records from other scan roots. Restoring an old file wholesale would also undo unrelated edits made since that backup.

The example below assumes a regular, single-link file you own, a private directory without ACLs, and that you want owner-only permissions. For a symlink, work directly in the target directory on the target file instead. Do not replace the link. If a command fails, stop and check why. Use a new recovery directory for each attempt.

```bash
(
  set -eu
  umask 077
  cd "$HOME/.config/repoconductor"
  test -f tags.shi
  test ! -L tags.shi
  mkdir tags-recovery
  cat tags.shi > tags-recovery/before
  cmp tags.shi tags-recovery/before
  cp tags-recovery/before tags-recovery/working
)
```

Edit only `tags-recovery/working`. Use a text editor that preserves LF and escaping. Keep the saved copies untouched.

- If the live file contains a populated `Pending Tuple` line and an empty pending alias, establish which history to keep from your copies. If you know the empty entry was a placeholder, remove just that line from the working copy and reduce the trailer count by one. Keep every other line, including newer `Bound` records. Review the surviving source in the dashboard after installation.
- If a basename could belong to two projects, check which one it belongs to and use that project’s absolute path in a pending tuple. A basename that looks like damaged tuple syntax needs manual translation. For example, the old slash line `("cut/red` can be written as `("(\"cut",["red"])` in an old file if you know the original name was `("cut`. For a versioned file use `Pending Tuple "(\"cut" ["red"]`. Never invent a stamp.
- To recover a mistaken binding, take the affected original record from its backup. Replace just the incorrect binding with the corresponding pending source. Reconcile any subsequent edits to that record by hand. Keep each key unique, preserve list order, and check the count. If you cannot establish ownership, leave the records unresolved.

After checking the working copy and confirming that nobody else is editing, install it. The comparison stops the example if the current data differs from the saved copy.

```bash
(
  set -eu
  cd "$HOME/.config/repoconductor"
  test -f tags.shi
  test ! -L tags.shi
  test -f tags-recovery/working
  test ! -L tags-recovery/working
  test -s tags-recovery/working
  chmod 600 tags-recovery/working
  cmp tags.shi tags-recovery/before
  mv tags-recovery/working tags.shi
)
```

Reopen the project and check the records, selection and other repositories before any further edit. If the file is still invalid, keep the copies and repair a fresh working copy.
