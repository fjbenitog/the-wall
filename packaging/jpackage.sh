#!/bin/bash
# Builds the downloads for the OS it runs on, each with its own trimmed Java inside (jpackage, from the JDK in
# JAVA_HOME, 21+): Linux .deb and .tar.gz, Windows .zip (and .msi when the WiX 3 toolset is installed), macOS .dmg.
# Output in target/dist. Usage: packaging/jpackage.sh [version]   (numbers only; on macOS the first can't be 0)
set -e
cd "$(dirname "$0")/.."
VERSION="${1:-1.0.0}"
JDK="${JAVA_HOME:-$HOME/.sdkman/candidates/java/21-tem}"
command -v cygpath >/dev/null && JDK=$(cygpath -u "$JDK")
ARCH=$(uname -m | sed 's/aarch64/arm64/; s/x86_64/x64/')

sbt -batch stageJars
rm -rf target/dist target/jpackage && mkdir -p target/dist target/jpackage

# Only the Java modules the game uses (found with jdeps), without debug info, headers, man pages or tools.
common() {
  "$JDK/bin/jpackage" --app-version "$VERSION" --vendor fjbenitog --description "The Wall, a brick-breaker game" \
    --input target/jars --main-jar the-wall.jar --main-class wall.Main \
    --add-modules java.base,java.desktop,java.prefs \
    --jlink-options "--strip-debug --no-header-files --no-man-pages --strip-native-commands" "$@"
}

case "$(uname -s)" in
  Linux)
    common --name the-wall --type deb --icon packaging/icons/the-wall.png --linux-package-name the-wall \
      --linux-shortcut --linux-menu-group Game --license-file LICENSE --dest target/dist
    common --name the-wall --type app-image --icon packaging/icons/the-wall.png --dest target/jpackage
    tar -czf "target/dist/the-wall-$VERSION-linux-$ARCH.tar.gz" -C target/jpackage the-wall ;;
  MINGW* | MSYS* | CYGWIN*)
    common --name "The Wall" --type app-image --icon packaging/icons/the-wall.ico --dest target/jpackage
    powershell -NoProfile -Command \
      "Compress-Archive -Path 'target/jpackage/The Wall' -DestinationPath 'target/dist/the-wall-$VERSION-windows-$ARCH.zip' -Force"
    if command -v candle.exe >/dev/null; then
      common --name "The Wall" --type msi --icon packaging/icons/the-wall.ico --win-menu --win-shortcut \
        --win-dir-chooser --license-file LICENSE --dest target/dist
    fi ;;
  Darwin)
    common --name "The Wall" --type dmg --icon packaging/icons/the-wall.icns \
      --mac-package-identifier io.github.fjbenitog.thewall --dest target/dist
    mv "target/dist/The Wall-$VERSION.dmg" "target/dist/the-wall-$VERSION-macos-$ARCH.dmg" ;;
esac
ls -la target/dist
