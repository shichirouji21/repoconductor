# Installation and shell completion

The [README](../README.md) lists the systems supported by the source. Check that the release binary you download matches your system. Packaged versions may predate the [unreleased changes](../CHANGELOG.md#unreleased).

**Choose a trusted working directory before running RepoConductor.** With no path argument, it can run Git throughout that directory tree, including under hidden folders. See [choosing a root](status.md#choosing-a-root).

## Arch Linux

```bash
paru -S repoconductor-bin
```

or with another AUR helper:

```bash
yay -S repoconductor-bin
```

## GitHub Release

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

## Nix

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

## From Source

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
