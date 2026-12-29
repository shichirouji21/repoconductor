# Installing RepoConductor

[RepoConductor 2.0.0](../CHANGELOG.md#200) includes the numbered dashboard, Manual Journal, discovery settings and new tag format. The v1.4.0 download predates those changes. Run `repoconductor --version` to check the executable your shell selects. For this release it prints

```text
repoconductor 2.0.0
```

**Close older copies before editing tags.** Starting an older build can overwrite converted labels. Read the [tag recovery instructions](tags.md#recover-without-losing-later-edits) before switching builds.

## Systems and dependencies

RepoConductor supports macOS on Apple Silicon (`aarch64-darwin`) and Linux on x86-64 (`x86_64-linux`) and ARM64 (`aarch64-linux`). RepoConductor discontinued Intel macOS support with v2.0.0.

Use an interactive terminal. Source and Nix builds need Git on `PATH`. The interactive lazygit action needs the `lazygit` executable. For private remotes, [set up credentials](git-actions.md#signing-in) before starting. Built-in Git jobs run without a terminal.

Choose a [trusted working directory](status.md#choosing-a-root). Without a path option, RepoConductor scans the current directory and can run Git in repositories below it, including hidden ones.

## Git in the archive

Keep the complete v2 archive tree together. You can put a symbolic link to `bin/repoconductor` on your `PATH`. RepoConductor follows the link to find its own Git, helpers and [portable SSH client](git-actions.md#ssh-in-the-archive). Keep this installation trusted and intact while the dashboard is open. If a required tool is missing, reinstall the complete archive.

Two conditions can stop built-in Git jobs before the first status check.

- A colon in the resolved installation path splits Git’s helper search path. Move the whole installation to a path without a colon. Spaces and apostrophes work. This restriction does not apply to repository names or locations.
- A nonempty `GIT_EXEC_PATH` must match the resolved `libexec/git-core` directory exactly. RepoConductor rejects even a different spelling of the same path. Leave the variable unset or empty. To unset it for one invocation, run `env -u GIT_EXEC_PATH repoconductor`.

Git puts its private helpers first when it starts child processes. Your hooks, signing tools and credential helpers must be reachable by their configured command or on your original `PATH`. If a helper is installed only in another Git’s private directory, you may need to give its full path. Manual and lazygit inherit the dashboard’s original environment. If you type `git` in Manual, your shell must be able to find it.

The archive’s Git reads `/etc/gitconfig` by default. It honors `GIT_CONFIG_SYSTEM` and `GIT_CONFIG_NOSYSTEM`. Another Git installation can use a different system file or [HTTPS library](git-actions.md#https-in-the-archive). If you need that Git for built-in jobs, use the [Nix package](#declarative-nix) or [build from a checkout](#from-a-checkout) and put it on your `PATH`.

## Imperative (mise)

Archive installation depends on publication of the [v2.0.0 release](https://github.com/shichirouji21/RepoConductor/releases). If you don’t see an archive for your platform, use a checkout or select a Nix input that includes the changes.

## Declarative (Nix)

With flakes enabled, add this input to your flake. The unpinned GitHub reference follows the default branch. Your lock file selects the revision you actually build.

```nix
inputs.RepoConductor.url = "github:shichirouji21/RepoConductor";
```

In a NixOS or nix-darwin module that receives `inputs` and `pkgs`, select the package for the host system.

```nix
environment.systemPackages = [
  inputs.RepoConductor.packages.${pkgs.stdenv.hostPlatform.system}.default
];
```

In a Home Manager module with those arguments, use `home.packages`.

```nix
home.packages = [
  inputs.RepoConductor.packages.${pkgs.stdenv.hostPlatform.system}.default
];
```

If you use an overlay, apply it to the package set that supplies `pkgs`. On a supported host, this makes `pkgs.repoconductor` available.

```nix
nixpkgs.overlays = [ inputs.RepoConductor.overlays.default ];
environment.systemPackages = [ pkgs.repoconductor ];
```

## From a checkout

To build the local flake without creating a result link, run this from its root.

```bash
nix build --no-link --print-out-paths
```

Look for `bin/repoconductor` in the directory Nix prints. The default package and the named `repoconductor` package are the same build. Nix can also run the default app, put the package on a temporary shell’s path, or install it in a profile. Choose the local flake for your checkout or the GitHub input above for a published revision.

With GHC and Cabal, build and start the executable from the checkout.

```bash
cabal build
cabal run repoconductor
```

Cabal’s install command can also put the executable in your user bin directory. Check which build your shell finds before opening a tag file shared with older versions. See [development and verification](development.md) for the toolchain, development shell and test commands.
