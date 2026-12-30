#!/bin/sh
# Builds GNU MP as the shared library that RepoConductor loads. RepoConductor's own build runs this file, and each
# release archive carries it so that you can replace the library: sh build-gmp.sh SOURCE PREFIX
set -eu
prefix=$2
cd "$1"
# The named machine keeps the build from using instructions that only this computer's processor has.
case "$(uname -s)-$(uname -m)" in
  Darwin-arm64) machine=aarch64-apple-darwin; export MACOSX_DEPLOYMENT_TARGET=11.0 ;;
  Linux-aarch64) machine=aarch64-unknown-linux-gnu ;;
  Linux-x86_64) machine=x86_64-pc-linux-gnu ;;
  *) echo "no build for this system" >&2; exit 1 ;;
esac
./configure --build="$machine" --prefix="$prefix" --enable-shared --disable-static CC="cc -std=gnu17"
make -j4
make install
if [ "$machine" = aarch64-apple-darwin ]; then
  # The program asks for its library by this name, relative to itself. The change needs a new local signature.
  install_name_tool -id @loader_path/../lib/libgmp.10.dylib "$prefix/lib/libgmp.10.dylib"
  codesign --force --sign - "$prefix/lib/libgmp.10.dylib"
fi
