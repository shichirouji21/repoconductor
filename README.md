<div align="center">

# RepoConductor

[![Version](https://img.shields.io/badge/version-1.4.0-blue)](https://github.com/shichirouji21/RepoConductor/releases/tag/v1.4.0)
[![AUR](https://img.shields.io/badge/AUR-repoconductor--bin-1793d1)](https://aur.archlinux.org/packages/repoconductor-bin)
[![License](https://img.shields.io/badge/license-BSD--2--Clause-green)](LICENSE)

Check many Git repositories and run actions on a filtered selection from one terminal dashboard.

</div>

## ✨ Why RepoConductor?

- See local changes and how far each branch is ahead of or behind its upstream as of the last fetch.
- Filter by name, branch or local tag, or show just the rows that need attention. Check the selected count before a bulk action.
- Fetch, pull or switch branches across projects. Jobs that could write to the same Git data take turns.
- Preview changed paths and the number of outgoing commits before you confirm Commit & Push. Check each repository’s result separately.

**Scan only directories you trust.** By default the scan starts in the current directory and descends into hidden folders too. Git can run configured programs during the first status refresh, even in a copy or archive you’ve never opened. Git’s `safe.directory` ownership check can’t tell you where a repository came from. [How the scan works](docs/status.md#choosing-a-root)

## ⚙️ Tech Stack

- Haskell and C, built with GHC and Cabal
- Nix flake for packaging and development

## 🔗 Dependencies

You need Git on your `PATH` and an interactive terminal. Install `lazygit` if you want to open it from the Actions menu. Built-in Git jobs run without a terminal, even with `--jobs 1`. Set up a [credential helper or SSH agent](docs/git-actions.md#signing-in) before using a private remote.

## 🖥️ Supported Platforms

- macOS on Apple Silicon (ARM64) and Intel (x86-64)
- Linux on ARM64 and x86-64

The flake supports all four systems. [CI](docs/development.md#ci) covers both Linux targets and Apple Silicon.

## 📦 Install

See [installation and shell completion](docs/installation.md) for the Arch Linux package, GitHub release binary, Nix and Cabal.

This guide describes the current source, including [Unreleased changes](CHANGELOG.md#unreleased). A packaged or released copy can behave differently even if it also says `1.4.0`.

## 🛠️ Build from Source

From a trusted checkout, use GHC and Cabal to build and run the dashboard.

```bash
cabal build
cabal run repoconductor
```

## ⌨️ Usage

Choose a trusted directory. If it contains a `.git` file or directory, the scan stops there. Otherwise the scan continues into subdirectories. Use `--no-recurse` to limit that search to immediate children.

```bash
repoconductor --help
repoconductor --path "$HOME/work"
repoconductor --path "$HOME/work" --no-recurse --no-startup-refresh
```

```text
[RepoConductor] (v1.4.0)

Name          Branch       Status      <-   ->   M    Job   Tag

RepoConductor master       ok
my-service    feature/auth no upstream -    -    2          work
old-release   v1.2.0       at tag      -    -
website       main         behind      3

(F)ilter, (A)ction, (U)pdate, (T)ag, (Q)uit
```

Wait for the menu, then press **lowercase** keys. Use `f` to filter, `a` for actions, `t` for tags and `q` to quit. Actions can reach every selected repository, even rows that don’t fit on screen. Manual runs your command in a shell in each selected directory.

Startup and Update (`u`) refresh the entire scan, including filtered-out rows. Skipping startup postpones the first pass. Fetch, Pull, Switch, Manual and lazygit refresh their original selection on return, even after ordinary failures. Filters, tag edits, Details and cancellation don’t schedule a refresh.

[Commit & Push](docs/git-actions.md#commit--push) runs Git during the preview, before you decide. Here `u` toggles untracked files and renews the preview. Only a fresh `y` confirms publication. Check carefully, as the commit includes unstaged changes to tracked files too. On return after confirmation the dashboard refreshes the preview candidates. An interruption or fatal stop can prevent a refresh.

If someone replaces a scanned directory or redirects a root link, a later refresh can run Git at the new location. Check the paths and reopen the dashboard after changes.

**Close older copies before editing tags.** Starting one can overwrite converted labels. Use `t` then `v` to review old labels. Conversion saves a private backup. See [local tags and recovery](docs/tags.md).

### If the terminal stops echoing

At the first main menu, quitting with `q` or pressing Ctrl-C restored echo and normal line input in tests, with or without startup refresh. External **SIGTERM can leave both off**. Don’t count on full restoration after forced termination or power loss.

Once RepoConductor is gone and the shell has control, type `stty sane` and press Enter, even if you can’t see what you’re typing. You can also open a fresh terminal. [Check interrupted Git work](docs/git-actions.md#after-ctrl-c) before repeating an action.

## 📚 Documentation

- [Discovery and dashboard status](docs/status.md) explains scan roots, flags, filters, keys and refreshes.
- [Running Git in many repositories](docs/git-actions.md) covers publication, signing in, concurrent jobs and failure recovery.
- [The tag guide](docs/tags.md) explains local labels, conversion and backups.
- [Development](docs/development.md) covers testing, CI and the release checklist.

## ⚖️ License

RepoConductor is licensed under the BSD-2-Clause license. See [LICENSE](LICENSE).
