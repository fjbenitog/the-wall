#!/bin/bash
# Packs the native build (run native/build.sh first) into target/dist for download, marked experimental:
# Linux .tar.gz, Windows .zip (binary + the libraries next to it), macOS Wall.app in a .zip.
set -e
cd "$(dirname "$0")/.."
source native/env.sh
VERSION="${1:-1.0.0}"
ARCH=$(uname -m | sed 's/aarch64/arm64/; s/x86_64/x64/')
NAME="the-wall-$VERSION-$OS-$ARCH-native-experimental"
mkdir -p target/dist
case "$OS" in
  macos)
    native/app.sh
    ditto -c -k --keepParent target/native/Wall.app "target/dist/$NAME.zip" ;;
  linux)
    rm -rf "target/$NAME" && mkdir "target/$NAME"
    cp -R target/native/. "target/$NAME/" # the binary and the libraries native-image put next to it
    tar -czf "target/dist/$NAME.tar.gz" -C target "$NAME" ;;
  windows)
    rm -rf "target/$NAME" && mkdir "target/$NAME"
    cp -R target/native/. "target/$NAME/"
    powershell -NoProfile -Command "Compress-Archive -Path 'target/$NAME' -DestinationPath 'target/dist/$NAME.zip' -Force" ;;
esac
ls -la target/dist
