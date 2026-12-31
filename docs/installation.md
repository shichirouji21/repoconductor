# Installing RepoConductor

[RepoConductor 2.0.0](../CHANGELOG.md#200) includes the numbered dashboard, Manual Journal, discovery settings and new tag format. The v1.4.0 download predates those changes. Run `repoconductor --version` to check the executable your shell selects. For this release it prints

```text
repoconductor 2.0.0
```

**Close older copies before editing tags.** Starting an older build can overwrite converted labels. Read the [tag recovery instructions](tags.md#recover-without-losing-later-edits) before switching builds.

## Systems and dependencies

RepoConductor supports macOS on Apple Silicon (`aarch64-darwin`) and Linux on x86-64 (`x86_64-linux`) and ARM64 (`aarch64-linux`). RepoConductor discontinued Intel macOS support with v2.0.0.

Use an interactive terminal. RepoConductor needs [Git](#git), which you install separately. The interactive lazygit action needs the `lazygit` executable. For private remotes, [set up credentials](git-actions.md#signing-in) before starting. Built-in Git jobs run without a terminal.

Choose a [trusted working directory](status.md#choosing-a-root). Without a path option, RepoConductor scans the current directory and can run Git in repositories below it, including hidden ones.

## Git

**Install Git yourself, whichever way you install RepoConductor.** The archives, the mise installation and the Nix package do not bring it along. RepoConductor runs the `git` that it finds on your `PATH`, with your configuration, credential helpers and SSH. It does not look anywhere else.

Check that your shell finds a working Git.

```bash
command -v git
git --version
```

If Git is missing or cannot start, the dashboard says so and names this check. Install Git with your system’s package manager. With Nix it is `pkgs.git`. On macOS, `xcode-select --install` gives you Apple’s Git. Then start RepoConductor from a shell that finds it.

On macOS, a directory named `git` inside an earlier directory of your `PATH` is taken for Git. A shell skips it. So `git --version` works, and RepoConductor still reports `not found or not executable on PATH`. Rename that directory, or put the real Git before it.

The whole test suite ran with Git 2.56.1 on macOS and Linux. Status and Fetch were also tried with Apple’s Git 2.50.1 and 2.39.5. Other versions have not been tested, and we don’t know the oldest one that works.

## Lowest system versions

| | Needs | Tested on |
| --- | --- | --- |
| macOS archive | macOS 11 or later | macOS 15.8.3 and 26.5.1 |
| Linux archives | glibc 2.34 or later | Ubuntu 24.04, and a start with glibc 2.34 |

On Linux, `ldd --version` shows your glibc. We haven’t tried the archives on any other system. These versions are about the archives only. The Nix package and your own builds use the libraries of the system or package set they are built with.

## Imperative (mise)

[Install Git](#git) first. mise installs only RepoConductor, from the same archives as the manual installation.

Archive installation depends on publication of the [v2.0.0 release](https://github.com/shichirouji21/RepoConductor/releases). If you don’t see an archive for your platform, use a checkout or select a Nix input that includes the changes.

Activate [mise](https://mise.jdx.dev/) in your shell. The release procedure uses mise 2026.12.16. To select this exact version of RepoConductor, run

```bash
mise use -g github:shichirouji21/RepoConductor@2.0.0
mise which repoconductor
repoconductor --version
```

For the latest release eligible under your mise settings, use this command instead.

```bash
mise use -g github:shichirouji21/RepoConductor
```

The client used for release checks normally waits until a release is more than 24 hours old. During that interval the unpinned command may select an older version or report no match. The older version can be v1.4.0, whose program runs on Linux x86-64 only. mise installs it on other systems as well. Check the selected version before opening a repository. Use the exact command above, or wait until the interval is over. A new release can take some hours to appear in mise. The [manual installation](#manual-installation) does not depend on that.

## Manual installation

[Install Git](#git) first, because the archives do not contain it. Then check that your system has at least the [lowest version](#lowest-system-versions).

When v2.0.0 is released, download `SHA256SUMS` and the matching file from the same trusted release into a new directory. Use a native shell on Apple Silicon.

| System | Archive |
| --- | --- |
| Apple Silicon | `repoconductor-v2.0.0-macos-arm64.tar.gz` |
| Linux x86-64 | `repoconductor-v2.0.0-linux-x64.tar.gz` |
| Linux ARM64 | `repoconductor-v2.0.0-linux-arm64.tar.gz` |

In that directory, use Bash to check the file and unpack it into a fresh private destination. A checksum detects a changed download. You still need to trust the release and its checksum file.

```bash
set -eu
case "$(uname -s)-$(uname -m)" in
  Darwin-arm64) target=macos-arm64 ;;
  Linux-x86_64) target=linux-x64 ;;
  Linux-aarch64) target=linux-arm64 ;;
  *) exit 1 ;;
esac
archive="repoconductor-v2.0.0-$target.tar.gz"
expected="$(awk -v file="$archive" '$2 == file { print $1 }' SHA256SUMS)"
[[ "$expected" =~ ^[0-9a-f]{64}$ ]]
if [[ "$target" == macos-arm64 ]]; then
  actual="$(shasum -a 256 "$archive")"
else
  actual="$(sha256sum "$archive")"
fi
test "${actual%% *}" = "$expected"
dest="$HOME/.local/opt/repoconductor-2.0.0"
mkdir -p "$HOME/.local/opt"
mkdir -m 700 "$dest"
/usr/bin/tar -xpf "$archive" -C "$dest"
"$dest/bin/repoconductor" --version
```

If a destination already exists, stop and choose a new directory. Keep `bin`, `lib` and `licenses` together. The program finds its library relative to itself. A symbolic link to `bin/repoconductor` works too. Add the directory to the current shell’s search path with `export PATH="$dest/bin:$PATH"`. Check `command -v repoconductor` before using it. See `licenses/README.md` inside the installation for the licences and for replacing the GMP library.

## Declarative (Nix)

The package brings the libraries that RepoConductor needs, but neither Git nor lazygit. If your system doesn’t have [Git](#git) yet, add `pkgs.git` to the same list as the package.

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
