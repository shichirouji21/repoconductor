# Excluding directories from discovery

Use `~/.config/repoconductor/config.toml` to keep whole directory trees out of the scan. The file is optional. RepoConductor reads it once at startup and never creates or edits it.

## Choose the paths

For a scan of `~/work`, this example skips the archive and a temporary checkout. It still finds `~/work/archives` and `~/work/team/archive`.

```toml
[discovery]
ignored_paths = [
  "~/work/archive",
  "~/work/temporary-worktree",
]
```

- Use an absolute directory path or start with `~/` for your home. On the [command line](status.md#passing-a-home-directory), a literal tilde has different rules.
- Each entry covers the directory and all its descendants. Names are literal, including spaces, `*` and `?`. There’s no wildcard or basename matching. Repeated and overlapping entries are harmless.
- Existing paths follow filesystem identity and ancestry. A link and its target name the same directory. The path `link/..` leads to the parent of the link’s destination. Case and Unicode spellings match only as the filesystem treats them.
- You can name a directory before it exists. For example, `~/work/archive/next` can be absent below an existing directory. Avoid `..` after a missing component. RepoConductor can’t tell which parent a future link would reach.

If the file or the list is missing or empty, the scan has no exclusions. Opening the dashboard doesn’t change `tags.shi`. [Saved labels](tags.md#which-directory-owns-the-labels) stay in the store when you exclude a path.

Keep `config.toml` and `tags.shi` separate, even when both are empty. If both names lead to one file, RepoConductor applies valid settings but leaves tags unavailable. Check where each link leads, separate the files and restart.

## What gets skipped

Both scan modes check exclusions before looking for a `.git` marker or descending into a directory. If the scan root is an excluded directory or lies inside one, RepoConductor reports the exclusion and exits successfully without opening the dashboard or running Git. Excluded repositories have no rows or numbers.

The usual [first-marker and symlink rules](status.md#choosing-a-root) still apply elsewhere. Update refreshes the original scan. To pick up changes to the file or discover new repositories, quit and start again.

The list stays fixed for the session. A link can move while a job waits, so RepoConductor checks where the paths lead again before it starts a command. A newly created directory or a redirected link can therefore block a later refresh, Manual command, lazygit session, preview or write. A failed refresh leaves an earlier reading marked `stale`. The report tells you which work failed.

Git setup also runs in the directory where you started RepoConductor. If that directory is excluded, even an allowed `--path` can show failed Git readings. Restart from an allowed directory. Manual can still run in allowed rows.

## Why an allowed action can stop

A job can require checks in another repository or Git store. Examples include a working tree’s Git directory, a shared store, an inactive submodule, an included settings file or a local push destination. If a necessary check would enter an excluded tree, or RepoConductor can’t establish that the path is allowed, it refuses the affected work. It also checks files it explicitly asks Git to read or stage. When staging a symlink, it checks the entry and its directory. When reading through the link, it also checks the destination.

A refusal can come after earlier steps have succeeded. If cleanup after a failed commit is blocked, previously added files may still be staged. [Check the result](git-actions.md#when-an-action-fails) before retrying.

**Keep the whole tree trusted.** Exclusions control what RepoConductor selects, checks directly and starts. They don’t confine Git, hooks, submodules, helpers, lazygit or shell commands. For instance, an allowed parent’s status can inspect a submodule, and a commit can include tracked files under an excluded subdirectory. A last-moment change after a check, hostile replacements or mounts that hide ancestry can defeat the checks.

## Startup errors

Use a readable regular file in UTF-8. A link to one is fine. The only setting is `discovery.ignored_paths`, an array of strings. Unknown tables or keys, duplicate definitions, invalid TOML, bad encoding and a list with even one invalid entry stop startup before discovery or Git. Empty strings, NUL, relative names, bare `~`, `~user`, existing files, broken links and inaccessible required components are invalid.

The program exits with a nonzero status. Read the reason on standard error and check the named file, key or entry. Correct the whole list and restart. Check for a loop in a link, a file in place of a parent directory or a special file in place of the configuration. Help and version still work so you can check which program you’re running.
