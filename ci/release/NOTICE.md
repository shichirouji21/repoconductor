# Licences in this archive

RepoConductor is distributed under the BSD 2-Clause licence. The program also contains the libraries below, each under its own terms. The texts come from the source of the version that was built. A `CREDITS.txt` beside a licence repeats what the library's source files say about further authors and origins. Keep this directory with the program when you pass it on.

Git, lazygit and SSH are not part of the archive.

## GNU MP

RepoConductor uses the GNU MP library (GMP), which is covered by the GNU Lesser General Public License, version 3. Copyright 1991-2023 Free Software Foundation, Inc. The library is the separate file `lib/LIBRARY`. The directory `gmp-6.3.0` has the LGPL and the GPL, GMP's complete and unchanged source, and the script that built the library from it. You may change GMP and use your version with this program, and you may reverse engineer the program to debug such changes.

To build a changed library and put it in the place of the one supplied, use a C compiler, `make` and `m4` on the same kind of system. On macOS, Apple's command line tools have all three. Start in the directory that contains `bin`, `lib` and `licenses`.

```sh
set -eu
tree=$PWD
work=$(mktemp -d "${TMPDIR:-/tmp}/gmp.XXXXXX")
tar -xf "$tree/licenses/gmp-6.3.0/gmp-6.3.0.tar.xz" -C "$work"
# Change the files in "$work/gmp-6.3.0" here.
sh "$tree/licenses/gmp-6.3.0/build-gmp.sh" "$work/gmp-6.3.0" "$work/new"
cp "$work/new/LIBRARY" "$tree/lib/LIBRARY.new"
mv "$tree/lib/LIBRARY.new" "$tree/lib/LIBRARY"
"$tree/bin/repoconductor" --version
```

The replacement must keep GMP's interface. The program itself does not change. The directory in `$work` can go afterwards.

RUNTIME
## Credits without terms of their own

The sources credit the passages below to other projects, authors or pages. They state no terms for them besides the library's own licence, and we found none that settle the matter. The credits are repeated here so that you can judge for yourself.

OPEN

## Contents

| Component | Version | Licence | Text | Where |
| --- | --- | --- | --- | --- |
TABLE
