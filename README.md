<div align="center">

# RepoConductor

[![Version 2.0.0](https://img.shields.io/badge/version-2.0.0-blue)](CHANGELOG.md#200)
[![BSD-2-Clause](https://img.shields.io/badge/license-BSD--2--Clause-green)](LICENSE)

**Check many Git repositories from one terminal and run commands in the ones you choose.**

</div>

## ✨ Why RepoConductor?

- See local changes and how far each branch is ahead of or behind its upstream as of the last fetch.
- Filter by name, branch or local tag. Use Dirty to hide rows marked `ok`. The numbers stay the same as you narrow the list.
- Fetch, pull or switch branches across projects. Jobs that could write to the same local Git data take turns.
- Check the outgoing commit count and changed paths before you confirm Commit & Push.
- Run a shell command across selected directories and read each result in the Manual Journal.

**Scan only directories you trust.** The default scan includes hidden folders. Git can run configured programs during the first refresh, even in a copy you’ve never opened. Git’s ownership check can’t tell you where a repository came from. [Choosing a root](docs/status.md#choosing-a-root)

## ⚙️ Tech Stack

- **Language** · Haskell · C
- **Toolchain** · GHC · Cabal
- **Build & packaging** · Nix

## 🔗 Dependencies

- **Git** is required, and you [install it separately](docs/installation.md#git), whichever way you install RepoConductor. RepoConductor runs the `git` on your `PATH`.
- **lazygit** is optional. The Actions menu can open it.
- An interactive terminal.

Built-in Git jobs run without a terminal, even with one job. Set up a [credential helper or SSH agent](docs/git-actions.md#signing-in) before using a private remote.

## 🖥️ Supported Platforms

- **macOS** on Apple Silicon (ARM64)
- **Linux** on x86-64 and ARM64

The release archives need macOS 11 or glibc 2.34, or a later version.

RepoConductor v2.0.0 discontinues support for Intel Macs.

## 📦 Install

**Install Git first.** None of the ways below brings it along. [Check that your shell finds it](docs/installation.md#git).

The v1.4.0 download predates the numbered dashboard and the new tag format. Check which executable your shell finds with `repoconductor --version`.

### Imperative (mise)

The archive installation requires the [v2.0.0 release](https://github.com/shichirouji21/RepoConductor/releases). Until the matching archive appears there, use a checkout or pin the Nix input to the source you want.

With [mise](https://mise.jdx.dev/) active in your shell, select this release explicitly.

```bash
mise use -g github:shichirouji21/RepoConductor@2.0.0
repoconductor --version
```

See [version selection](docs/installation.md#imperative-mise) for the latest eligible release, or [install the complete archive manually](docs/installation.md#manual-installation).

### Declarative (Nix)

Add the flake input.

```nix
inputs.RepoConductor.url = "github:shichirouji21/RepoConductor";
```

In a NixOS or nix-darwin module that receives `inputs` and `pkgs`, select the host package.

```nix
environment.systemPackages = [
  inputs.RepoConductor.packages.${pkgs.stdenv.hostPlatform.system}.default
];
```

Check the revision in your lock file. See [installation](docs/installation.md) for Home Manager, the overlay and local builds.

## 🛠️ Build from Source

From a trusted checkout with GHC and Cabal installed, build and start the dashboard.

```bash
cabal build
cabal run repoconductor
```

## ⌨️ Usage

Choose a trusted directory. With no path argument the scan starts in the current directory.

```bash
repoconductor --help
repoconductor --path "$HOME/work"
repoconductor --path "$HOME/work" --no-recurse --no-startup-refresh
```

To skip whole directory trees, put this optional setting in `~/.config/repoconductor/config.toml` and restart.

```toml
[discovery]
ignored_paths = [
  "~/work/archive",
  "~/work/temporary-worktree",
]
```

In this scan of `~/work`, `project` has a local change and `website` is one commit ahead.

```text
[RepoConductor] (v2.0.0)

# Name    Branch Status      <-   ->   M    Job   Tag

1 api     main   ok
2 project topic  no upstream -    -    1          work
3 website main   ahead            1

(F)ilter, (A)ction, (U)pdate, (T)ag, (D)etails, (J)ournal, (Q)uit
```

Wait for the menu and press **lowercase** keys. Filter with `f`, then press `a` and check the count. An action can reach rows beyond the screen. Update (`u`) refreshes every original row, including hidden ones. If a directory is replaced or a link moves, a later refresh can run Git at the new location. Check the paths and reopen to scan again.

Press `a` then `m` to run a shell command. Press `d` for Details or `j` for the Manual Journal. Turn pages with `n` and `p`. Press the view’s key again to return. Commands, output and scrollback can contain secrets.

[Commit & Push](docs/git-actions.md#commit--push) runs Git during preview. Here `u` toggles untracked files and renews the preview. Only a fresh `y` confirms. The commit includes unstaged changes to tracked files too.

**Close older copies before editing tags.** Starting one can overwrite converted labels. Use `t` then `v` to review old labels. Conversion saves a private backup. See [local tags and recovery](docs/tags.md).

### If the terminal stops echoing

At the first menu, `q` and Ctrl-C restored echo and normal line input in tests with either startup mode. External SIGTERM can leave both off. Once the program has exited and the shell has control, type `stty sane` and press Enter, or open a fresh terminal. [Check interrupted Git work](docs/git-actions.md#after-ctrl-c) before repeating it.

## 📚 Documentation

- [Installation](docs/installation.md) covers Git, tested systems, mise, archives and Nix.
- [Discovery exclusions](docs/discovery.md) covers path matching, startup errors and trust limits.
- [Dashboard and status](docs/status.md) covers flags, keys, filters and refreshes.
- [Manual commands](docs/manual.md) explains the Journal, output limits and privacy.
- [Git actions](docs/git-actions.md) explains publication, concurrency, sign-in and recovery.
- [Local tags](docs/tags.md) covers ownership, migration and backups.
- [Development](docs/development.md) covers local checks, packaging and CI.
- [Releasing](docs/releasing.md) is the procedure for publishers.

## ⚖️ License

RepoConductor uses the [BSD 2-Clause license](LICENSE).
