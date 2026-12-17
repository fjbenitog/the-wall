#!/bin/bash
# Builds the native executable target/native/wall (wall.exe on Windows) with GraalVM native-image.
set -e
cd "$(dirname "$0")/.."
source native/env.sh
sbt -batch stageJars
mkdir -p target/native
rm -f target/native/*.dylib
"$NIK/bin/native-image$EXE" \
  -cp "$(classpath)" \
  -H:+UnlockExperimentalVMOptions \
  -H:ConfigurationFileDirectories="$CONFIG" \
  -H:IncludeResources='backgrounds/.*\.png' \
  --no-fallback \
  -o target/native/wall \
  wall.Main

# macOS: AWT is compiled into the binary, but the JDK still loads its libraries by name at start-up and they need
# libjvm. GraalVM makes a stand-in libjvm on Linux/Windows (and copies the libraries it needs next to the binary
# by itself) but not on macOS, so there we ship the JDK's own. Only the ones the game opens (checked with lsof
# while playing) and what they link to; fonts, images and preferences are compiled into the binary.
if [ "$OS" = macos ]; then
  for lib in awt awt_lwawt java jsound osxapp; do cp "$NIK/lib/lib$lib.dylib" target/native/; done
  cp "$NIK/lib/server/libjvm.dylib" target/native/
fi
echo "Built target/native/wall"
