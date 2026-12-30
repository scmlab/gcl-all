#!/usr/bin/env bash
# Downloads z3, which gcl uses for proofs, with its license. The dev image and
# the VS Code extension both use this script, so that they have the same z3.
#
#   bash download-z3.sh <platform> <directory>
#
# To upgrade, pick a release on https://github.com/Z3Prover/z3/releases, then
# update the version and the names below, and the wiki page windows-dev-setup.
# The number after glibc or osx is the system that z3 was built on. If it is too
# new, z3 may not start in the dev image or on our users' computers.
set -euo pipefail

VERSION=4.16.0
BIN=z3
case "$1" in
  linux-amd64)   NAME=z3-$VERSION-x64-glibc-2.39 ;;
  linux-arm64)   NAME=z3-$VERSION-arm64-glibc-2.38 ;;
  macos-arm64)   NAME=z3-$VERSION-arm64-osx-15.7.3 ;;
  windows-amd64) NAME=z3-$VERSION-x64-win; BIN=z3.exe ;;
  *) echo "unsupported platform: $1" >&2; exit 1 ;;
esac

mkdir -p "$2"
cd "$2"
curl -fsSL -o z3.zip "https://github.com/Z3Prover/z3/releases/download/z3-$VERSION/$NAME.zip"
# z3.exe is standalone too: libz3.dll is only for API bindings.
if [ "$1" = windows-amd64 ]; then
  # 7z is on the GitHub runner; unzip isn't guaranteed there.
  7z e z3.zip "$NAME/bin/$BIN" "$NAME/LICENSE.txt" -y
else
  unzip -jo z3.zip "$NAME/bin/$BIN" "$NAME/LICENSE.txt"
fi
rm z3.zip
mv LICENSE.txt z3-LICENSE.txt
"./$BIN" --version
