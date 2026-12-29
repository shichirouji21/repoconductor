# Rebuild or replace a private library

Start from an intact archive whose checksum you checked against a trusted release record. Keep the whole directory together. Use a disposable copy for experiments. You may inspect, debug and modify the bundled libraries and replace them with compatible builds. Keep the accompanying licences and notices with any copy you distribute.

## Prepare a workspace

Use the native CPU and operating system named in `source/build.json`. These commands assume Bash and Python 3.13. Set `installation` to the absolute path of the extracted tree. Use a private, local filesystem with enough room for the compiler, sources and two separate builds. Put the workspace outside the installation. Keep spaces and shell metacharacters out of the temporary build path because upstream makefiles interpret them.

On macOS use the Apple command-line developer tools, including the SDK, compiler, linker and local ad-hoc signing tools. On Linux use an Ubuntu 24.04 build environment with a C and C++ toolchain, glibc development headers, GNU binutils, autotools, libtool and pkg-config macros, Python 3, Perl, make, awk, sed, m4, bison, flex, tar, xz, patch and standard shell tools. Use the system certificate store for HTTPS downloads. Building on a different SDK or distribution can change both the output and the minimum system version.

```bash
set -eu
installation="$(cd "$installation" && pwd -P)"
kit="$installation/licenses/source"
recipe="$kit/scripts/rebuild.py"
parent="$(mktemp -d)"
parent="$(cd "$parent" && pwd -P)"
cat "$kit/build.json"
python3.13 -IB "$recipe" fetch "$parent/tools"
```

Only `fetch` needs network access. It retrieves the pinned external tools listed in `source/scripts/sources.json`. You can supply an existing directory of those exact downloads instead. The build rechecks the input digests before using them. The archive supplies the project sources, its Hackage dependencies and generators, and the native components for this target under `source/project` and `source/archives`. The external compiler and SDK are prerequisites. The GHC source distribution and comparison inputs in the lock are for provenance review.

## Relink the dashboard

```bash
python3.13 -IB "$recipe" relink "$parent/relink" "$parent/tools"
```

Use a new directory each time. The recipe installs the pinned GHC and Cabal into the private workspace, builds shared GMP, and builds the application with `+archive` and no remote package index. On Apple Silicon it removes the competing embedded GMP objects from the verified private compiler copy and retains one load-time reference per required GMP function. See `source/scripts/gmp.py` and `gmp_table.py`. The resulting dashboard is `$parent/relink/stage/bin/repoconductor`. Its map and Cabal plan are in `$parent/relink/program`.

To rebuild every program and private library, run the following command separately. The result is a runtime tree under `$parent/full/stage`. Keep the notices and corresponding source with that tree. It has not been through the release checks.

```bash
python3.13 -IB "$recipe" all "$parent/full" "$parent/tools"
"$parent/full/stage/bin/repoconductor" --version
```

## Test a replacement

For most changes to GMP, keep the same architecture, ABI, exported functions and install name. The Darwin provider uses `@loader_path/../lib/libgmp.10.dylib` with compatibility and current version 16.0.0. Linux uses `libgmp.so.10`. The recipe signs the rebuilt Darwin library locally with an ad-hoc signature. It requires no personal signing identity. Use normal platform checks.

```bash
case "$(uname -s)" in
  Darwin) library=libgmp.10.dylib ;;
  Linux) library=libgmp.so.10 ;;
  *) exit 1 ;;
esac
python3.13 -IB "$recipe" gmp "$parent/alternate" --test-marker
cp -R "$installation" "$parent/copy"
cp "$parent/alternate/prefix/lib/$library" "$parent/copy/lib/$library"
RC_TEST_GMP=1 "$parent/copy/bin/repoconductor" --version
```

The example adds a test marker in the temporary GMP source copy. Expect `RepoConductor replacement GMP loaded` on standard error. To exercise multiplication, open a real terminal and run the next command in the same shell. Press `q` after the dashboard appears. The large decimal option exercises the integer parser on one empty fixture. The log should include `RepoConductor replacement GMP mpn_mul`.

```bash
mkdir -p "$parent/fixture/.git"
jobs="$(python3.13 -IB -c 'print("9" * 1200)')"
RC_TEST_GMP=1 "$parent/copy/bin/repoconductor" --jobs "$jobs" \
  --path "$parent/fixture" --no-recurse 2>"$parent/trace"
grep -F 'RepoConductor replacement GMP mpn_mul' "$parent/trace"
```

To repeat the relink against the test library, add `--test-marker` to `relink` in a fresh directory. Copy both the new dashboard and its provider into their respective locations in another disposable installation. For a permanent local change, edit a private copy of the build recipe to apply your changes after it checks and unpacks the source. Keep your changes and their dates. Never install a diagnostic provider over a live copy.

Other Linux shared objects can also be replaced with compatible builds. Keep the original SONAME, symbol versions, relative dependencies and module layout. Inspect the ELF records before use. To change statically linked parts, including the security-key helper's private crypto, CBOR and FIDO inputs, rebuild the affected programs from their sources using the full recipe. No special key, service or permission from the project is needed to rebuild. Delete only your own temporary workspace when you have finished.
