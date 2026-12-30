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
make -j4
cp .libs/$library "$result/$library"
if [ $library = libgmp.10.dylib ]; then
  # The program asks for its library by this name, relative to itself. The change needs a new local signature.
  install_name_tool -id @loader_path/../lib/$library "$result/$library"
  codesign --force --sign - "$result/$library"
fi
