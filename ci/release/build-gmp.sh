#!/bin/sh
# Builds GNU MP as the shared library that RepoConductor loads. RepoConductor's own build runs this file, and each
# release archive carries it so that you can replace the library: sh build-gmp.sh SOURCE NEWDIRECTORY
set -eu
mkdir "$2"
result=$(cd "$2" && pwd)
cd "$1"
# The named machine keeps the build from using instructions that only this computer's processor has.
case "$(uname -s)-$(uname -m)" in
  Darwin-arm64) machine=aarch64-apple-darwin library=libgmp.10.dylib; export MACOSX_DEPLOYMENT_TARGET=11.0 ;;
  Linux-aarch64) machine=aarch64-unknown-linux-gnu library=libgmp.so.10 ;;
  Linux-x86_64) machine=x86_64-pc-linux-gnu library=libgmp.so.10 ;;
  *) echo "no build for this system" >&2; exit 1 ;;
esac
# Nothing is installed under the prefix. It is the same everywhere because its length moves the code in the library.
./configure --build="$machine" --prefix=/repoconductor --enable-shared --disable-static CC="cc -std=gnu17"
if [ $library = libgmp.so.10 ]; then
  # Since version 2.38 glibc's headers give strtol another name in one of GMP's files, and the library would not load
  # with an older glibc. This header takes that back. GMP's own files stay as they are.
  printf '%s\n' '#define _GNU_SOURCE' '#include <features.h>' '#undef __GLIBC_USE_C2X_STRTOL' '#define __GLIBC_USE_C2X_STRTOL 0' \
    '#undef __GLIBC_USE_C23_STRTOL' '#define __GLIBC_USE_C23_STRTOL 0' > old-strtol.h
  make -j4 CC="cc -std=gnu17 -include old-strtol.h"
else
  make -j4
fi
cp .libs/$library "$result/$library"
if [ $library = libgmp.10.dylib ]; then
  # The program asks for its library by this name, relative to itself. The change needs a new local signature.
  install_name_tool -id @loader_path/../lib/$library "$result/$library"
  codesign --force --sign - "$result/$library"
fi
