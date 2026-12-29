# Installing RepoConductor

[RepoConductor 2.0.0](../CHANGELOG.md#200) includes the numbered dashboard, Manual Journal, discovery settings and new tag format. The v1.4.0 download predates those changes. Run `repoconductor --version` to check the executable your shell selects. For this release it prints

```text
repoconductor 2.0.0
```

**Close older copies before editing tags.** Starting an older build can overwrite converted labels. Read the [tag recovery instructions](tags.md#recover-without-losing-later-edits) before switching builds.

## Systems and dependencies

RepoConductor supports macOS on Apple Silicon (`aarch64-darwin`) and Linux on x86-64 (`x86_64-linux`) and ARM64 (`aarch64-linux`). RepoConductor discontinued Intel macOS support with v2.0.0.

Use an interactive terminal and put Git on `PATH`, including when you use the Nix package. The interactive lazygit action also needs the `lazygit` executable. For private remotes, [set up credentials](git-actions.md#signing-in) before starting. Built-in Git jobs run without a terminal.

Choose a [trusted working directory](status.md#choosing-a-root). Without a path option, RepoConductor scans the current directory and can run Git in repositories below it, including hidden ones.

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
